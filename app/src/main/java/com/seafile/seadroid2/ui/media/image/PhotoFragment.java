package com.seafile.seadroid2.ui.media.image;

import static android.view.View.GONE;
import static android.view.View.INVISIBLE;
import static android.view.View.VISIBLE;

import android.content.Context;
import android.content.res.Configuration;
import android.graphics.RectF;
import android.graphics.drawable.Drawable;
import android.net.Uri;
import android.os.Bundle;
import android.os.VibrationEffect;
import android.os.Vibrator;
import android.text.TextUtils;
import android.view.LayoutInflater;
import android.view.View;
import android.view.ViewGroup;
import android.widget.FrameLayout;
import android.widget.ImageView;
import android.widget.LinearLayout;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.annotation.OptIn;
import androidx.core.view.OneShotPreDrawListener;
import androidx.exifinterface.media.ExifInterface;
import androidx.lifecycle.Observer;
import androidx.lifecycle.ViewModelProvider;
import androidx.media3.common.MediaItem;
import androidx.media3.common.PlaybackException;
import androidx.media3.common.Player;
import androidx.media3.common.util.UnstableApi;
import androidx.media3.exoplayer.ExoPlayer;
import androidx.media3.ui.PlayerView;

import com.blankj.utilcode.util.BarUtils;
import com.blankj.utilcode.util.ScreenUtils;
import com.blankj.utilcode.util.SizeUtils;
import com.blankj.utilcode.util.SpanUtils;
import com.blankj.utilcode.util.TimeUtils;
import com.bumptech.glide.load.DataSource;
import com.bumptech.glide.load.engine.DiskCacheStrategy;
import com.bumptech.glide.load.engine.GlideException;
import com.bumptech.glide.load.resource.drawable.DrawableTransitionOptions;
import com.bumptech.glide.load.resource.gif.GifDrawable;
import com.bumptech.glide.request.RequestListener;
import com.bumptech.glide.request.target.Target;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.SeafException;
import com.seafile.seadroid2.annotation.Unstable;
import com.seafile.seadroid2.compat.ContextCompatKt;
import com.seafile.seadroid2.config.Constants;
import com.seafile.seadroid2.databinding.FragmentPhotoViewBinding;
import com.seafile.seadroid2.databinding.ViewImageExifContainerBinding;
import com.seafile.seadroid2.databinding.ViewPhotoDetailsBinding;
import com.seafile.seadroid2.databinding.ViewPhotoErrorBinding;
import com.seafile.seadroid2.framework.db.entities.DirentModel;
import com.seafile.seadroid2.framework.glide.GlideApp;
import com.seafile.seadroid2.framework.util.SLogs;
import com.seafile.seadroid2.framework.util.Toasts;
import com.seafile.seadroid2.framework.util.Utils;
import com.seafile.seadroid2.jni.HeicNative;
import com.seafile.seadroid2.ui.base.fragment.BaseFragment;
import com.seafile.seadroid2.ui.file_profile.FileProfileEditorActivity;
import com.seafile.seadroid2.view.DocProfileView;
import com.seafile.seadroid2.view.photoview.OnPhotoTapListener;
import com.seafile.seadroid2.view.photoview.OnViewActionEndListener;
import com.seafile.seadroid2.view.photoview.OnViewDragListener;
import com.seafile.seadroid2.view.photoview.PhotoView;
import com.seafile.seadroid2.view.photoview.ScrollDirection;

import java.io.File;
import java.util.HashMap;
import java.util.Locale;

@OptIn(markerClass = UnstableApi.class)
public class PhotoFragment extends BaseFragment {
    public static final String TAG = "PhotoFragment";
    private static final String ARG_VIEWPORT_KEY = "viewport_key";
    private FragmentPhotoViewBinding binding;
    private ViewPhotoDetailsBinding details;
    private ViewPhotoErrorBinding error;
    private String repoId, repoName, fullPath;
    private String imageUrl;
    private String viewportKey;
    private boolean isNightMode = false;
    private boolean canScrollBottomLayout = true;

    private ImagePreviewHelper detailDrag;
    private String serverUrl;
    private File destinationFile;
    private boolean notEdit;

    public static PhotoFragment newInstance(String url) {
        Bundle args = new Bundle();
        args.putString("image_url", url);
        PhotoFragment fragment = new PhotoFragment();
        fragment.setArguments(args);
        return fragment;
    }

    public static PhotoFragment newInstance(String serverUrl, String repoId, String repoName, String fullPath, boolean notEdit) {
        Bundle args = new Bundle();
        args.putString("repoId", repoId);
        args.putString("repoName", repoName);
        args.putString("fullPath", fullPath);
        args.putString("serverUrl", serverUrl);
        args.putBoolean("notEdit", notEdit);
        PhotoFragment fragment = new PhotoFragment();
        fragment.setArguments(args);
        return fragment;
    }

    public static PhotoFragment newInstance(String serverUrl, DirentModel direntModel) {
        boolean notEdit = direntModel.is_freezed || direntModel.is_locked || !direntModel.hasWritePermission();
        return newInstance(serverUrl, direntModel.repo_id, direntModel.repo_name, direntModel.full_path, notEdit);
    }

    private ImagePreviewViewModel parentViewModel;
    private PhotoViewModel viewModel;

    public PhotoViewModel getViewModel() {
        return viewModel;
    }

    public ImagePreviewViewModel getParentViewModel() {
        return parentViewModel;
    }

    void setViewportKey(@Nullable String key) {
        viewportKey = key;
        Bundle args = getArguments();
        if (args != null && key != null) {
            args.putString(ARG_VIEWPORT_KEY, key);
        }
    }

    @Nullable
    String getViewportKey() {
        if (viewportKey == null) {
            Bundle args = getArguments();
            if (args != null) {
                viewportKey = args.getString(ARG_VIEWPORT_KEY);
            }
        }
        return viewportKey;
    }

    private void syncViewportToParent() {
        PhotoViewport current = captureViewport();
        String key = getViewportKey();
        if (parentViewModel != null && key != null) {
            parentViewModel.saveViewport(key, current);
        }
    }

    @Override
    public void onSaveInstanceState(@NonNull Bundle outState) {
        super.onSaveInstanceState(outState);
        // FragmentStateAdapter can evict this page while the carousel stays open.
        syncViewportToParent();
    }

    @Override
    public void onCreate(@Nullable Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);

        Bundle args = requireArguments();
        repoId = args.getString("repoId");
        repoName = args.getString("repoName");
        fullPath = args.getString("fullPath");
        imageUrl = args.getString("image_url");
        serverUrl = args.getString("serverUrl");
        notEdit = args.getBoolean("notEdit", true);
        viewportKey = args.getString(ARG_VIEWPORT_KEY, viewportKey);

        int currentNightMode = getResources().getConfiguration().uiMode & Configuration.UI_MODE_NIGHT_MASK;
        isNightMode = currentNightMode == Configuration.UI_MODE_NIGHT_YES;

        if (TextUtils.isEmpty(repoId) && TextUtils.isEmpty(imageUrl)) {
            throw new IllegalStateException("the args is invalid");
        }

        if (!TextUtils.isEmpty(imageUrl)) {
            canScrollBottomLayout = false;
        }


    }


    @Nullable
    @Override
    public View onCreateView(@NonNull LayoutInflater inflater, @Nullable ViewGroup container, @Nullable Bundle savedInstanceState) {
        binding = FragmentPhotoViewBinding.inflate(inflater, container, false);
        return binding.getRoot();
    }

    @Override
    public void onViewCreated(@NonNull View view, @Nullable Bundle savedInstanceState) {
        super.onViewCreated(view, savedInstanceState);

        viewModel = new ViewModelProvider(this).get(PhotoViewModel.class);
        parentViewModel = new ViewModelProvider(requireActivity()).get(ImagePreviewViewModel.class);

        intViewModel();

        initView();

        load(false);
    }

    private void intViewModel() {
        getViewModel().getSeafExceptionLiveData().observe(getViewLifecycleOwner(), new Observer<SeafException>() {
            @Override
            public void onChanged(SeafException e) {
                if (e == null) {
                    return;
                }
                showImageError();
            }
        });

        getViewModel().getDownloadedPathLiveData().observe(getViewLifecycleOwner(), new Observer<String>() {
            @Override
            public void onChanged(String rawPath) {
                if (rawPath == null) {
                    return;
                }
                hideImageError();
                destinationFile = new File(rawPath);
                if (Utils.isGif(fullPath)) {
                    loadLocalGifFile(destinationFile.getAbsolutePath());
                } else {
                    loadLocalImageFile(destinationFile.getAbsolutePath());
                }
            }
        });

        // photo data
        getViewModel().getMotionPhotoParseLiveData().observe(getViewLifecycleOwner(), new Observer<PhotoViewModel.MotionPhotoParseResult>() {
            @Override
            public void onChanged(PhotoViewModel.MotionPhotoParseResult result) {
                applyMotionPhotoParseResult(result);
            }
        });

        // video data
        getViewModel().getMotionPhotoVideoLiveData().observe(getViewLifecycleOwner(), this::handleMotionPhotoVideoResult);

        getParentViewModel().getToolbarVisible().observe(getViewLifecycleOwner(),
                visible -> updateLiveBadge(isBottomShowing ? 0f : 1f));
    }

    private void initView() {
        // live photo
        FrameLayout.LayoutParams fl = (FrameLayout.LayoutParams) binding.btnLivePhoto.getLayoutParams();
        fl.topMargin = BarUtils.getStatusBarHeight() + CarouselImagePreviewActivity.actionbarHeight + Constants.DP.DP_8;
        fl.leftMargin = Constants.DP.DP_8;
        binding.btnLivePhoto.setLayoutParams(fl);

        initPhotoView();
        if (canScrollBottomLayout) {
            binding.bottomLayout.setVisibility(VISIBLE);
            initBottomDetailLayout();
        } else {
            binding.bottomLayout.setVisibility(GONE);
        }
    }

    private PhotoViewport restoredViewport;
    private boolean viewportPending;

    void restoreViewport(@NonNull PhotoViewport viewport) {
        restoredViewport = viewport;
        viewportPending = true;
    }

    @Nullable
    PhotoViewport captureViewport() {
        if (viewportPending || getView() == null || binding == null) {
            return restoredViewport;
        }
        PhotoViewport current = PhotoViewport.capture(binding.photoView, restoredViewport);
        restoredViewport = current;
        return current;
    }

    private void applyPendingViewport() {
        if (!viewportPending) {
            return;
        }
        // Glide invokes its listener before setting the drawable, which resets the matrix.
        PhotoView photo = binding.photoView;
        OneShotPreDrawListener.add(photo, () -> {
            if (viewportPending && getView() != null && binding.photoView == photo) {
                restoredViewport.apply(photo);
                viewportPending = false;
            }
        });
    }

    private void initPhotoView() {
        binding.photoView.setZoomable(true);
        binding.photoView.setZoomTransitionDuration(300);
        binding.photoView.setMaximumScale(3f);
        binding.photoView.setMinimumScale(1f);
        binding.photoView.setOnScaleChangeListener((scaleFactor, focusX, focusY) -> {
            if (!viewportPending) {
                if (restoredViewport != null) {
                    restoredViewport = null;
                }
                float nextScale = binding.photoView.getScale() * scaleFactor;
                String key = getViewportKey();
                if (PhotoViewport.isDefaultScale(nextScale, binding.photoView.getMinimumScale())
                        && parentViewModel != null && key != null) {
                    parentViewModel.removeViewport(key);
                }
            }
        });
        binding.photoView.setOnViewActionEndListener(new OnViewActionEndListener() {
            @Override
            public void onEnd() {
                stopPlay();

                onActionEnd(false);
            }

            @Override
            public void onCancel() {
                stopPlay();

                onActionEnd(true);
            }
        });

        binding.photoView.setOnPhotoTapListener(new OnPhotoTapListener() {
            @Override
            public void onPhotoTap(ImageView view, float x, float y) {
                if (isBottomShowing) {
                    return;
                }

                getParentViewModel().toggleToolbar();
            }
        });

        binding.photoView.setOnViewDragListener(new OnViewDragListener() {
            @Override
            public void onDrag(ScrollDirection direction, float dx, float dy) {
                onPhotoViewDrag(dy);
            }

            @Override
            public boolean onVerticalDrag(ScrollDirection direction, float dx, float dy) {
                return onPhotoViewDrag(dy);
            }
        });

        binding.photoView.setOnLongClickListener(new View.OnLongClickListener() {
            @Override
            public boolean onLongClick(View v) {
                playLivePhotoVideo();
                return false;
            }
        });
    }

    /**
     * bottomLayout's height is 2/3 of screen height
     */
    private void initBottomDetailLayout() {
        int height = screenHeight - screenHeight / 3;
        detailDrag = new ImagePreviewHelper(height / 2f, SizeUtils.dp2px(100));
        FrameLayout.LayoutParams flp = (FrameLayout.LayoutParams) binding.bottomLayout.getLayoutParams();
        flp.height = height;
        binding.bottomLayout.setLayoutParams(flp);
        binding.bottomLayout.setTranslationY(screenHeight);
    }

    private void ensureDetails() {
        if (details != null) {
            return;
        }
        details = ViewPhotoDetailsBinding.bind(binding.detailStub.inflate());
        getViewModel().getFileDetailExceptionLiveData().observe(getViewLifecycleOwner(), failure -> {
            details.bottomProgressBar.setVisibility(failure == null ? VISIBLE : GONE);
            details.bottomErrorView.setVisibility(failure == null ? GONE : VISIBLE);
            if (failure != null) {
                details.bottomErrorDesc.setText(failure.getMessage());
            }
        });
        getViewModel().getExif().observe(getViewLifecycleOwner(), data -> {
            try {
                addTextView(data);
            } catch (NumberFormatException e) {
                SLogs.e(TAG, "Invalid EXIF number");
            }
        });
        getViewModel().getFileDetailLiveData().observe(getViewLifecycleOwner(), model -> {
            details.bottomProgressBar.setVisibility(GONE);
            DocProfileView profile = new DocProfileView(requireContext());
            profile.parseData(model);
            details.profileActionbarContainer.setVisibility(model.isMetadataEnabled() && !notEdit ? VISIBLE : INVISIBLE);
            details.edit.setOnClickListener(v ->
                    startActivity(FileProfileEditorActivity.getIntent(requireContext(), repoId, model)));
            details.bottomDetailsContainer.addView(profile, 1, new LinearLayout.LayoutParams(-1, -2));
        });

        details.bottomScrollView.setOnViewActionEndListener(new OnViewActionEndListener() {
            @Override
            public void onEnd() {
                onActionEnd(false);
            }

            @Override
            public void onCancel() {
                onActionEnd(true);
            }
        });

        details.bottomScrollView.setOnViewDragListener(new OnViewDragListener() {
            @Override
            public void onDrag(ScrollDirection direction, float dx, float dy) {
                // Modify the scroll threshold judgment logic
                if (direction == ScrollDirection.RIGHT || direction == ScrollDirection.LEFT) {
                    details.bottomScrollView.requestDisallowInterceptTouchEvent(false);
                } else {
                    details.bottomScrollView.requestDisallowInterceptTouchEvent(true);
                    onPhotoViewDrag(dy);
                }
            }
        });
    }

    private boolean isBottomShowing = false;

    public boolean isBottomShowing() {
        return isBottomShowing;
    }

    private final int screenHeight = ScreenUtils.getScreenHeight();

    private static final int DETAIL_ANIMATION_MS = 200;
    private boolean draggingDetails;

    private void onActionEnd(boolean cancelled) {
        if (!draggingDetails) {
            return;
        }
        binding.bottomLayout.requestDisallowInterceptTouchEvent(false);
        boolean toggle = !cancelled && detailDrag != null && detailDrag.shouldToggle();
        settleDetails(toggle ? !isBottomShowing : isBottomShowing);
    }

    private boolean onPhotoViewDrag(float dy) {
        if (!canScrollBottomLayout || detailDrag == null) {
            return false;
        }
        if (!detailDrag.drag(isBottomShowing, dy)) {
            return draggingDetails;
        }
        if (!draggingDetails) {
            binding.photoView.animate().cancel();
            binding.bottomLayout.animate().cancel();
            draggingDetails = true;
        }
        float fraction = detailDrag.openFraction(isBottomShowing);
        binding.bottomLayout.setTranslationY(screenHeight - fraction * (screenHeight - screenHeight / 3));
        binding.photoView.setTranslationY(fraction * expandedPhotoOffset());
        updateDetailAppearance(detailDrag.appearance(isBottomShowing));
        return true;
    }

    private float expandedPhotoOffset() {
        RectF bounds = binding.photoView.getDisplayRect();
        return bounds == null ? 0f : screenHeight / 6f - bounds.centerY();
    }

    public void toggle() {
        if (binding != null && canScrollBottomLayout && detailDrag != null) {
            settleDetails(!isBottomShowing);
        }
    }

    private void settleDetails(boolean open) {
        boolean cancelled = open == isBottomShowing;
        draggingDetails = false;
        detailDrag.reset();
        isBottomShowing = open;
        if (open && !cancelled) {
            ensureDetails();
            getViewModel().getFileDetail(repoId, fullPath);
            if (currentLocalImagePath != null) {
                getViewModel().requestExif(currentLocalImagePath);
            }
        }
        updateDetailAppearance(DetailLayoutShowModel.settled(open, cancelled));
        binding.photoView.animate()
                .translationY(open ? expandedPhotoOffset() : 0f)
                .setDuration(DETAIL_ANIMATION_MS)
                .start();
        binding.bottomLayout.animate()
                .translationY(open ? screenHeight / 3 : screenHeight)
                .setDuration(DETAIL_ANIMATION_MS)
                .start();
    }

    private void updateDetailAppearance(DetailLayoutShowModel appearance) {
        getParentViewModel().getScrolling().setValue(appearance);
        updateLiveBadge(appearance.toolbarAlpha);
    }

    private void showImageError() {
        binding.progressBar.setVisibility(GONE);
        if (error == null) {
            error = ViewPhotoErrorBinding.bind(binding.errorStub.inflate());
            SpanUtils.with(error.desc)
                    .append(getString(R.string.error_image_load))
                    .setForegroundColor(ContextCompatKt.getColorCompat(requireContext(),
                            isNightMode ? R.color.material_grey_100 : R.color.material_grey_911))
                    .append(",  ")
                    .append(getString(R.string.retry_with_click))
                    .setClickSpan(ContextCompatKt.getColorCompat(requireContext(), R.color.fancy_orange),
                            true, v -> load(true))
                    .create();
        }
        error.getRoot().setVisibility(VISIBLE);
    }

    private void hideImageError() {
        if (error != null) {
            error.getRoot().setVisibility(GONE);
        }
    }

    private void load(boolean retry) {
        if (binding.progressBar.getVisibility() == GONE) {
            binding.progressBar.setVisibility(VISIBLE);
        }

        hideImageError();

        if (!TextUtils.isEmpty(imageUrl)) {
            loadUrl(imageUrl);
        } else {
            getViewModel().loadPhoto(repoId, repoName, fullPath, retry);
        }
    }

    //remote url
    private void loadUrl(String url) {
        GlideApp.with(this)
                .load(url)
                .diskCacheStrategy(DiskCacheStrategy.AUTOMATIC)
                .transition(DrawableTransitionOptions.withCrossFade())
                .listener(new RequestListener<Drawable>() {
                    @Override
                    public boolean onLoadFailed(@Nullable GlideException e, @Nullable Object model, @NonNull Target<Drawable> target, boolean isFirstResource) {
                        showImageError();
                        return false;
                    }

                    @Override
                    public boolean onResourceReady(@NonNull Drawable resource, @NonNull Object model, Target<Drawable> target, @NonNull DataSource dataSource, boolean isFirstResource) {
                        binding.progressBar.setVisibility(GONE);
                        applyPendingViewport();
                        return false;
                    }
                })
                .into(binding.photoView);
    }

    // local image file
    private void loadLocalImageFile(String oriUrl) {
//        String thumbnailUrl = convertThumbnailUrl(fullPath);
//        String thumbKey = EncryptUtils.encryptMD5ToString(thumbnailUrl);
//        // load thumbnail first
//        GlideRequest<Drawable> thumbnailRequest = GlideApp.with(this)
//                .load(thumbnailUrl)
//                .diskCacheStrategy(DiskCacheStrategy.ALL)
//                .signature(new ObjectKey(thumbKey))
//                .addListener(new RequestListener<Drawable>() {
//                    @Override
//                    public boolean onLoadFailed(@Nullable GlideException e, @Nullable Object model, @NonNull Target<Drawable> target, boolean isFirstResource) {
//                        return false;
//                    }
//
//                    @Override
//                    public boolean onResourceReady(@NonNull Drawable resource, @NonNull Object model, Target<Drawable> target, @NonNull DataSource dataSource, boolean isFirstResource) {
////                        SLogs.e("thumbnail: " + dataSource.name() + ": " + isFirstResource + ": " + thumbKey + ": " + thumbnailUrl);
//                        return false;
//                    }
//                });

//        String oriCacheKey = EncryptUtils.encryptMD5ToString(repoId + fullPath);
        //new GlideImage()
        GlideApp.with(this)
                .load(oriUrl)
                .diskCacheStrategy(DiskCacheStrategy.NONE)
                .transition(DrawableTransitionOptions.withCrossFade())
                .listener(new RequestListener<Drawable>() {
                    @Override
                    public boolean onLoadFailed(@Nullable GlideException e, @Nullable Object model, @NonNull Target<Drawable> target, boolean isFirstResource) {
                        showImageError();
                        return false;
                    }

                    @Override
                    public boolean onResourceReady(@NonNull Drawable resource, @NonNull Object model, Target<Drawable> target, @NonNull DataSource dataSource, boolean isFirstResource) {
                        binding.progressBar.setVisibility(GONE);
                        applyPendingViewport();
                        handleLocalImageLoaded(oriUrl);
                        return false;
                    }
                })
                .into(binding.photoView);
    }


    // no load yet.
    private int motionPhotoType = -1;
    private String currentLocalImagePath;

    /**
     * Pure UI: update the "Live" button according to the motion photo type. Must be called on the main thread.
     */
    private void updateLiveBadge(float alpha) {
        boolean motion = motionPhotoType == HeicNative.MOTION_PHOTO_TYPE_HEIC
                || motionPhotoType == HeicNative.MOTION_PHOTO_TYPE_JPEG;
        boolean visible = motion && alpha > 0f && Boolean.TRUE.equals(getParentViewModel().getToolbarVisible().getValue());
        if (visible) {
            binding.btnLivePhoto.setAlpha(alpha);
        }
        binding.btnLivePhoto.setVisibility(visible ? VISIBLE : GONE);
    }

    private void handleLocalImageLoaded(String oriUrl) {
        if (TextUtils.isEmpty(oriUrl)) {
            return;
        }

        releasePlayer();
        currentLocalImagePath = oriUrl;
        motionPhotoType = -1;
        updateLiveBadge(0f);

        detectVisibleMotionPhoto();
        if (isBottomShowing) {
            getViewModel().requestExif(oriUrl);
        }
    }

    private void applyMotionPhotoParseResult(PhotoViewModel.MotionPhotoParseResult result) {
        if (!TextUtils.equals(currentLocalImagePath, result.localPath)) {
            return;
        }

        motionPhotoType = result.type;
        updateLiveBadge(isBottomShowing ? 0f : 1f);
    }

    private PlayerView playerView;
    private ExoPlayer exoPlayer;

    @Override
    public void onResume() {
        super.onResume();
        detectVisibleMotionPhoto();
    }

    private void detectVisibleMotionPhoto() {
        // ViewPager2 keeps adjacent pages STARTED. Only inspect the selected photo.
        if (!isResumed() || currentLocalImagePath == null || motionPhotoType != -1) {
            return;
        }
        getViewModel().parseMotionPhoto(currentLocalImagePath);
    }

    @Override
    public void onDestroyView() {
        syncViewportToParent();
        releasePlayer();
        playerView = null;
        GlideApp.with(this).clear(binding.photoView);
        binding.photoView.animate().cancel();
        binding.bottomLayout.animate().cancel();
        detailDrag = null;
        draggingDetails = false;
        binding = null;
        currentLocalImagePath = null;
        motionPhotoType = -1;
        details = null;
        error = null;
        isBottomShowing = false;
        super.onDestroyView();
    }

    @Override
    public void onPause() {
        releasePlayer();
        super.onPause();
    }

    @OptIn(markerClass = Unstable.class)
    private void playLivePhotoVideo() {
        if (motionPhotoType == -1 || motionPhotoType == HeicNative.MOTION_PHOTO_TYPE_NONE) {
            return;
        }

        if (exoPlayer != null && exoPlayer.isPlaying()) {
            return;
        }

        if (HeicNative.isNativeUnavailable()) {
            return;
        }

        if (!isResumed()) {
            return;
        }

        final File imageFile = destinationFile;
        final String imagePath = currentLocalImagePath;
        final int imageMotionPhotoType = motionPhotoType;
        if (imageFile == null || !TextUtils.equals(imageFile.getAbsolutePath(), imagePath)) {
            return;
        }

        getViewModel().extractMotionPhotoVideo(imageFile, imageMotionPhotoType);
    }

    private void handleMotionPhotoVideoResult(@Nullable PhotoViewModel.MotionPhotoRequest request) {
        if (request == null) {
            return;
        }
        if (!isResumed() || binding == null || !TextUtils.equals(currentLocalImagePath, request.imagePath)) {
            getViewModel().cancelMotionPhotoVideo();
            return;
        }

        File video = getViewModel().videoForPlayback(request);
        if (video == null) {
            getViewModel().cancelMotionPhotoVideo();
            Toasts.show(R.string.not_available);
            return;
        }
        startLivePhotoPlayback(video);
    }

    private void startLivePhotoPlayback(File videoFile) {
        if (playerView == null) {
            playerView = (PlayerView) binding.playerStub.inflate();
        }
        if (exoPlayer == null) {
            ExoPlayer player = new ExoPlayer.Builder(requireContext()).build();
            exoPlayer = player;
            player.setRepeatMode(Player.REPEAT_MODE_ALL);
            player.addListener(new Player.Listener() {
                @Override
                public void onPlayerError(@NonNull PlaybackException error) {
                    if (exoPlayer == player) {
                        stopPlay();
                        getViewModel().releaseMotionPhotoVideo();
                        Toasts.show(R.string.not_available);
                    }
                }

                @Override
                public void onPlaybackStateChanged(int playbackState) {
                    if (exoPlayer != player || !isResumed() || playerView == null) {
                        return;
                    }
                    switch (playbackState) {
                        case Player.STATE_READY:
                            playerView.setVisibility(VISIBLE);
                            binding.photoView.setVisibility(GONE);
                            break;
                        case Player.STATE_ENDED:
                            binding.photoView.setVisibility(VISIBLE);
                            playerView.setVisibility(GONE);
                            break;
                    }
                }
            });
            playerView.setPlayer(player);
        }

        exoPlayer.setMediaItem(MediaItem.fromUri(Uri.fromFile(videoFile)));
        exoPlayer.prepare();
        exoPlayer.play();
        vibrateOnce();
    }

    private void vibrateOnce() {
        try {
            Vibrator vibrator = (Vibrator) requireContext().getSystemService(Context.VIBRATOR_SERVICE);
            if (vibrator == null) return;
            long durationMs = 30L;
            VibrationEffect effect = VibrationEffect.createOneShot(durationMs, VibrationEffect.DEFAULT_AMPLITUDE);
            vibrator.vibrate(effect);
        } catch (Throwable ignored) {
        }
    }

    private void stopPlay() {
        getViewModel().cancelMotionPhotoVideo();
        if (exoPlayer == null) {
            return;
        }

        exoPlayer.stop();
        exoPlayer.clearMediaItems();

        playerView.setVisibility(GONE);
        binding.photoView.setVisibility(VISIBLE);
    }

    private void releasePlayer() {
        stopPlay();
        if (exoPlayer != null) {
            playerView.setPlayer(null);
            exoPlayer.release();
            exoPlayer = null;
        }

        getViewModel().releaseMotionPhotoVideo();
    }


    // local gif file
    private void loadLocalGifFile(String rawUrl) {
        GlideApp.with(this)
                .asGif()
                .load(rawUrl)
                .diskCacheStrategy(DiskCacheStrategy.NONE)//
                .placeholder(binding.photoView.getDrawable())
                .listener(new RequestListener<GifDrawable>() {
                    @Override
                    public boolean onLoadFailed(@Nullable GlideException e, @Nullable Object model, @NonNull Target<GifDrawable> target, boolean isFirstResource) {
                        showImageError();
                        return false;
                    }

                    @Override
                    public boolean onResourceReady(@NonNull GifDrawable resource, @NonNull Object model, Target<GifDrawable> target, @NonNull DataSource dataSource, boolean isFirstResource) {
                        binding.progressBar.setVisibility(GONE);
                        applyPendingViewport();
                        SLogs.d(TAG, "loadOriGifUrl()", dataSource.name() + ": " + isFirstResource + ": " + rawUrl);
                        return false;
                    }
                })
                .into(binding.photoView);
    }

    private String getMapContent(HashMap<String, String> map, String key) {
        if (map == null || map.isEmpty()) {
            return "-";
        }
        String value = map.get(key);
        if (TextUtils.isEmpty(value)) {
            return "-";
        }

        return value;
    }

    private void addTextView(HashMap<String, String> map) {
        if (map == null || map.isEmpty()) {
            return;
        }

        View view = LayoutInflater.from(requireContext()).inflate(R.layout.view_image_exif_container, null);
        ViewImageExifContainerBinding exifBinding = ViewImageExifContainerBinding.bind(view);

        String imageCaptureTime = getResources().getString(R.string.image_capture_time);
        String imageDimensions = getResources().getString(R.string.image_dimensions);
        String captureTime = imageCaptureTime + ": " + getMapContent(map, "_datetime");
        String imageSize = imageDimensions + ": " + getMapContent(map, "_width_height");

        exifBinding.exifModel.setText(getMapContent(map, "_model"));
        exifBinding.exifDatetime.setText(captureTime);
        exifBinding.exifWh.setText(imageSize);

        String colorSpace = getMapContent(map, "_color_space");
        if (TextUtils.equals(colorSpace, "-")) {
            exifBinding.exifColorSpace.setText(R.string.image_color_space_undefined);
        } else {
            int colorSpaceValue = Integer.parseInt(colorSpace);
            switch (colorSpaceValue) {
                case ExifInterface.COLOR_SPACE_S_RGB:
                    exifBinding.exifColorSpace.setText(R.string.image_color_space_rgb);
                    break;
                case ExifInterface.COLOR_SPACE_UNCALIBRATED:
                    exifBinding.exifColorSpace.setText(R.string.image_color_space_uncalibrated);
                    break;
                default:
                    exifBinding.exifColorSpace.setText(R.string.image_color_space_undefined);
                    break;
            }
        }

        String focalLength = getMapContent(map, "_focal_length");
        if (TextUtils.equals(focalLength, "-")) {
            exifBinding.exifFocalLength.setText(focalLength);
        } else if (focalLength.contains("/")) {
            String[] parts = focalLength.split("/");
            if (parts.length == 2) {
                float numerator = Float.parseFloat(parts[0]);
                float denominator = Float.parseFloat(parts[1]);
                float focalLengthValue = numerator / denominator;
                exifBinding.exifFocalLength.setText(focalLengthValue + " mm");

            } else {
                SLogs.d(TAG, "ExifData", "Focal length: " + focalLength + " mm");
                exifBinding.exifFocalLength.setText(focalLength + " mm");
            }
        } else {
            exifBinding.exifFocalLength.setText(focalLength + " mm");
        }

        String apertureValue = getMapContent(map, "_aperture_value");
        if (TextUtils.equals(apertureValue, "-")) {
            exifBinding.exifApertureValue.setText(apertureValue);
        } else if (apertureValue.contains("/")) {
            String[] parts = apertureValue.split("/");
            if (parts.length == 2) {
                float numerator = Float.parseFloat(parts[0]);
                float denominator = Float.parseFloat(parts[1]);
                float aperture = numerator / denominator;
                String r = String.format(Locale.getDefault(), "%.2f", aperture);
                exifBinding.exifApertureValue.setText(r);

            } else {
                exifBinding.exifApertureValue.setText(apertureValue);
            }
        } else {
            exifBinding.exifApertureValue.setText(apertureValue);
        }

        //
        String fNumber = getMapContent(map, "_f_nubmer");
        if (TextUtils.equals(fNumber, "-")) {
            exifBinding.exifFNumber.setText(fNumber);
        } else {
            exifBinding.exifFNumber.setText("f/" + fNumber);
        }

        String formattedExposureTime = getMapContent(map, "_exposure_time");
        if (TextUtils.equals(formattedExposureTime, "-")) {
            exifBinding.exifExposureTime.setText(formattedExposureTime);
        } else {
            exifBinding.exifExposureTime.setText(formattedExposureTime + "s");
        }

        if (isNightMode) {
            exifBinding.getRoot().setBackgroundResource(R.drawable.shape_solid_grey900_radius_8);
            exifBinding.exifModel.setBackgroundResource(R.drawable.shape_solid_grey700_radius_8);
        } else {
            exifBinding.getRoot().setBackgroundResource(R.drawable.shape_solid_grey200_radius_8);
            exifBinding.exifModel.setBackgroundResource(R.drawable.shape_solid_grey309_radius_8);
        }

        LinearLayout.LayoutParams vl = new LinearLayout.LayoutParams(-1, -2);
        vl.topMargin = Constants.DP.DP_16;
        vl.leftMargin = Constants.DP.DP_16;
        vl.rightMargin = Constants.DP.DP_16;

        details.bottomDetailsContainer.addView(exifBinding.getRoot(), vl);
    }


}
