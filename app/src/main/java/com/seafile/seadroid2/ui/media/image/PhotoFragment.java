package com.seafile.seadroid2.ui.media.image;

import static android.view.View.GONE;
import static android.view.View.INVISIBLE;
import static android.view.View.VISIBLE;

import android.content.Context;
import android.content.Intent;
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
import android.widget.TextView;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.annotation.OptIn;
import androidx.core.graphics.Insets;
import androidx.core.view.ViewCompat;
import androidx.core.view.WindowInsetsCompat;
import androidx.exifinterface.media.ExifInterface;
import androidx.lifecycle.Observer;
import androidx.lifecycle.ViewModelProvider;
import androidx.media3.common.MediaItem;
import androidx.media3.common.Player;
import androidx.media3.common.util.UnstableApi;
import androidx.media3.exoplayer.ExoPlayer;

import com.blankj.utilcode.util.FileUtils;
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
import com.seafile.seadroid2.account.Account;
import com.seafile.seadroid2.account.SupportAccountManager;
import com.seafile.seadroid2.annotation.Unstable;
import com.seafile.seadroid2.compat.ContextCompatKt;
import com.seafile.seadroid2.config.Constants;
import com.seafile.seadroid2.databinding.FragmentPhotoViewBinding;
import com.seafile.seadroid2.databinding.ViewImageExifContainerBinding;
import com.seafile.seadroid2.framework.datastore.DataManager;
import com.seafile.seadroid2.framework.db.entities.DirentModel;
import com.seafile.seadroid2.framework.glide.GlideApp;
import com.seafile.seadroid2.framework.model.sdoc.FileProfileConfigModel;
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
import com.seafile.seadroid2.view.photoview.ScrollDirection;
import com.seafile.seadroid2.view.photoview.ScrollStatus;

import java.io.File;
import java.io.IOException;
import java.util.HashMap;
import java.util.Locale;

@OptIn(markerClass = UnstableApi.class)
public class PhotoFragment extends BaseFragment {
    public static final String TAG = "PhotoFragment";
    private FragmentPhotoViewBinding binding;
    private FileProfileConfigModel configModel;
    private String repoId, repoName, fullPath;
    private String imageUrl;
    private boolean isNightMode = false;
    private boolean canScrollBottomLayout = true;

    private ImagePreviewHelper imagePreviewHelper;
    private OnPhotoTapListener onPhotoTapListener;
    private String serverUrl;
    private File destinationFile;
    private boolean notEdit;

    public void setOnPhotoTapListener(OnPhotoTapListener onPhotoTapListener) {
        this.onPhotoTapListener = onPhotoTapListener;
    }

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

    @Override
    public void onSaveInstanceState(@NonNull Bundle outState) {
        super.onSaveInstanceState(outState);
        outState.putString("repoId", repoId);
        outState.putString("repoName", repoName);
        outState.putString("fullPath", fullPath);
        outState.putString("image_url", imageUrl);
    }

    @Override
    public void onCreate(@Nullable Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);

        if (savedInstanceState != null) {
            repoId = savedInstanceState.getString("repoId");
            repoName = savedInstanceState.getString("repoName");
            fullPath = savedInstanceState.getString("fullPath");
            imageUrl = savedInstanceState.getString("image_url");
            notEdit = savedInstanceState.getBoolean("notEdit", true);
        } else {
            Bundle args = getArguments();
            if (args == null) {
                return;
            }

            repoId = args.getString("repoId");
            repoName = args.getString("repoName");
            fullPath = args.getString("fullPath");
            imageUrl = args.getString("image_url");
            serverUrl = args.getString("serverUrl");
            notEdit = args.getBoolean("notEdit", true);
        }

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

        initHelper();

        load();
    }

    private void initHelper() {
        if (canScrollBottomLayout) {
            imagePreviewHelper = new ImagePreviewHelper(requireContext());
        }
    }

    private File getLocalDestinationFile(String repoId, String repoName, String fullPathInRepo) {
        Account account = SupportAccountManager.getInstance().getCurrentAccount();
        return DataManager.getLocalFileCachePath(account, repoId, repoName, fullPathInRepo);
    }

    private void intViewModel() {
        getViewModel().getSeafExceptionLiveData().observe(getViewLifecycleOwner(), new Observer<SeafException>() {
            @Override
            public void onChanged(SeafException e) {
                binding.progressBar.setVisibility(GONE);
                binding.errorView.setVisibility(VISIBLE);
            }
        });

        getViewModel().getFileDetailExceptionLiveData().observe(getViewLifecycleOwner(), new Observer<SeafException>() {
            @Override
            public void onChanged(SeafException e) {
                binding.bottomProgressBar.setVisibility(GONE);
                binding.bottomErrorView.setVisibility(VISIBLE);
                binding.bottomErrorDesc.setText(e.getMessage());

            }
        });

        getViewModel().getCheckLocalLiveData().observe(getViewLifecycleOwner(), new Observer<DirentModel>() {
            @Override
            public void onChanged(DirentModel direntModel) {
                if (direntModel == null) {
                    binding.photoView.setImageResource(R.drawable.icon_image_error_filled);
                    binding.progressBar.setVisibility(GONE);
                    return;
                }

                if (TextUtils.isEmpty(direntModel.local_file_id)) {
                    getViewModel().download(direntModel);
                } else {
                    destinationFile = getLocalDestinationFile(direntModel.repo_id, direntModel.repo_name, direntModel.full_path);
                    if (FileUtils.isFileExists(destinationFile)) {
                        if (Utils.isGif(fullPath)) {
                            loadLocalGifFile(destinationFile.getAbsolutePath());
                        } else {
                            loadLocalImageFile(destinationFile.getAbsolutePath());
                        }
                    } else {
                        getViewModel().download(direntModel);
                    }
                }
            }
        });


        getViewModel().getDownloadedPathLiveData().observe(getViewLifecycleOwner(), new Observer<String>() {
            @Override
            public void onChanged(String rawPath) {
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

        // photo detail data
        getViewModel().getFileDetailLiveData().observe(getViewLifecycleOwner(), new Observer<FileProfileConfigModel>() {
            @Override
            public void onChanged(FileProfileConfigModel configModel) {
                binding.bottomProgressBar.setVisibility(GONE);

                //
                PhotoFragment.this.configModel = configModel;

                DocProfileView detailView = new DocProfileView(requireContext());
                detailView.parseData(configModel);

                if (configModel.isMetadataEnabled() && !notEdit) {
                    binding.profileActionbarContainer.setVisibility(VISIBLE);
                } else {
                    binding.profileActionbarContainer.setVisibility(INVISIBLE);
                }

                LinearLayout.LayoutParams lp = new LinearLayout.LayoutParams(-1, -2);
                binding.bottomDetailsContainer.addView(detailView, 1, lp);

            }
        });

        getParentViewModel().getTapLiveData().observe(requireActivity(), new Observer<Integer>() {
            @Override
            public void onChanged(Integer unused) {
                if (motionPhotoType == HeicNative.MOTION_PHOTO_TYPE_NONE || motionPhotoType == -1) {
                    return;
                }
                if (imagePreviewHelper != null) {
                    imagePreviewHelper.tap();
                }
            }
        });
    }

    private void initView() {
        binding.edit.setOnClickListener(new View.OnClickListener() {
            @Override
            public void onClick(View v) {
                if (configModel == null) {
                    SLogs.d(TAG, "configModel is null, can not click.");
                    return;
                }
                Intent intent = FileProfileEditorActivity.getIntent(requireContext(), repoId, configModel);
                startActivity(intent);
            }
        });

        // Position the Live Photo badge below the status bar / display cutout and toolbar.
        ViewCompat.setOnApplyWindowInsetsListener(binding.btnLivePhoto, (v, insets) -> {
            Insets safeArea = insets.getInsets(WindowInsetsCompat.Type.statusBars()
                    | WindowInsetsCompat.Type.displayCutout());
            FrameLayout.LayoutParams fl = (FrameLayout.LayoutParams) v.getLayoutParams();
            int actionBarHeight = CarouselImagePreviewActivity.actionbarHeight > 0
                    ? CarouselImagePreviewActivity.actionbarHeight
                    : CarouselImagePreviewActivity.getActionBarSize(v.getContext());
            fl.topMargin = safeArea.top + actionBarHeight + Constants.DP.DP_8;
            fl.leftMargin = safeArea.left + Constants.DP.DP_8;
            v.setLayoutParams(fl);
            return insets;
        });
        ViewCompat.requestApplyInsets(binding.btnLivePhoto);

        // desc
        TextView descTextView = binding.errorView.findViewById(R.id.desc);
        SpanUtils.with(descTextView)
                .append(getString(R.string.error_image_load))
                .setForegroundColor(ContextCompatKt.getColorCompat(requireContext(), isNightMode ? R.color.material_grey_100 : R.color.material_grey_911))
                .append(",")
                .append("  ")
                .append(getString(R.string.retry_with_click))
                .setClickSpan(ContextCompatKt.getColorCompat(requireContext(), R.color.fancy_orange), true, new View.OnClickListener() {
                    @Override
                    public void onClick(View v) {
                        load();
                    }
                })
                .create();

        initPhotoView();
        initBottomDetailLayout();
    }

    private void initPhotoView() {
        binding.photoView.setZoomable(true);
        binding.photoView.setZoomTransitionDuration(300);
        binding.photoView.setMaximumScale(3f);
        binding.photoView.setMinimumScale(1f);
        binding.photoView.setOnViewActionEndListener(new OnViewActionEndListener() {
            @Override
            public void onEnd() {
                stopPlay();

                onActionUp();
            }
        });

        binding.photoView.setOnPhotoTapListener(new OnPhotoTapListener() {
            @Override
            public void onPhotoTap(ImageView view, float x, float y) {
                if (isBottomShowing) {
                    return;
                }

                getParentViewModel().getTapLiveData().setValue(0);
            }
        });

        binding.photoView.setOnViewDragListener(new OnViewDragListener() {
            @Override
            public void onDrag(ScrollDirection direction, float dx, float dy) {
                onPhotoViewDrag(direction, dy);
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
        int height = screenHeight / 3 * 2;
        FrameLayout.LayoutParams flp = (FrameLayout.LayoutParams) binding.bottomLayout.getLayoutParams();
        flp.height = height;
        binding.bottomLayout.setLayoutParams(flp);
        binding.bottomLayout.setTranslationY(screenHeight);

        binding.bottomScrollView.setOnViewActionEndListener(new OnViewActionEndListener() {
            @Override
            public void onEnd() {
                onActionUp();
            }
        });

        binding.bottomScrollView.setOnViewDragListener(new OnViewDragListener() {
            @Override
            public void onDrag(ScrollDirection direction, float dx, float dy) {
                // Modify the scroll threshold judgment logic
                if (direction == ScrollDirection.RIGHT || direction == ScrollDirection.LEFT) {
                    binding.bottomScrollView.requestDisallowInterceptTouchEvent(false);
                } else {
                    binding.bottomScrollView.requestDisallowInterceptTouchEvent(true);
                    onPhotoViewDrag(direction, dy);
                }
            }
        });
    }

    private boolean isBottomShowing = false;

    public boolean isBottomShowing() {
        return isBottomShowing;
    }

    private final int screenHeight = ScreenUtils.getScreenHeight();

    private int photoTranslationY;
    private int bottomTranslationY = screenHeight;

    private final int animateDuration = 200;
    /**
     * current scroll distance
     */
    private float totalDistance = 0;

    /**
     * if the scroll exceeds this distance, when the gesture is ACTION_UP, it will automatically expand or close
     */
    private final int triggerDistance = SizeUtils.dp2px(100);

    private void onActionUp() {
        if (!canScrollBottomLayout) {
            return;
        }

        if (totalDistance == 0) {
            return;
        }

        ScrollDirection scrollDirection;
        if (isBottomShowing) {
            scrollDirection = ScrollDirection.DOWN;
        } else {
            scrollDirection = ScrollDirection.UP;
        }

        binding.bottomLayout.requestDisallowInterceptTouchEvent(false);
        if (totalDistance < triggerDistance) {

            DetailLayoutShowModel showModel = new DetailLayoutShowModel((int) totalDistance, scrollDirection, ScrollStatus.CANCELLED, isBottomShowing);
            getParentViewModel().getScrolling().setValue(showModel);

            if (imagePreviewHelper != null) {
                imagePreviewHelper.gradientLayout(showModel);
            }

            //notice:
            //toggle first, in order to show the animation
            toggleBottomShowingValue();

            //
            toggleDetailLayout();

            //toggle again
            toggleBottomShowingValue();
            return;
        }

        DetailLayoutShowModel showModel = new DetailLayoutShowModel((int) totalDistance, scrollDirection, ScrollStatus.FINISHED, isBottomShowing);
        getParentViewModel().getScrolling().setValue(showModel);

        if (imagePreviewHelper != null) {
            imagePreviewHelper.gradientLayout(showModel);
        }

        toggleDetailLayout();
        toggleBottomShowingValue();
    }

    private void onPhotoViewDrag(ScrollDirection scrollDirection, float dY) {
        if (!canScrollBottomLayout) {
            return;
        }

        //When the bottomLayout is already fully displayed, no further scrolling up is allowed
        if (bottomTranslationY == screenHeight && dY > 0) {
            return;
        }

        //When the bottomLayout is already fully hidden, no further scrolling down is allowed
        if (bottomTranslationY <= screenHeight / 3 && dY < 0) {
            return;
        }

        totalDistance += Math.abs(dY);

        DetailLayoutShowModel showModel = new DetailLayoutShowModel((int) totalDistance, scrollDirection, ScrollStatus.SCROLLING, isBottomShowing);
        getParentViewModel().getScrolling().setValue(showModel);

        if (imagePreviewHelper != null) {
            imagePreviewHelper.gradientLayout(showModel);
        }

        photoTranslationY += (int) (dY);
        bottomTranslationY += (int) (dY * 2f);

        binding.photoView.setTranslationY(photoTranslationY);
        binding.bottomLayout.setTranslationY(bottomTranslationY);

//        SLogs.e("totalDis = " + totalDistance + ", photoTY = " + photoTranslationY + ", bottomTY = " + bottomTranslationY + ", dY = " + dY);
    }

    public void toggle() {
        toggleDetailLayout();
        toggleBottomShowingValue();
    }

    private void toggleDetailLayout() {
        if (!canScrollBottomLayout) {
            return;
        }

//        if (binding.errorView.getVisibility() == VISIBLE) {
//            return;
//        }

        if (isBottomShowing) {
            //Automatically scroll to the bottom of the screen
            photoTranslationY = 0;
            bottomTranslationY = screenHeight;
        } else {
            //Automatically scrolls to 1/3 of the screen
            bottomTranslationY = screenHeight / 3;

            //
            RectF displayRect = binding.photoView.getDisplayRect();
            if (displayRect != null) {
                float imageCenterY = (displayRect.top + displayRect.bottom) / 2;
                photoTranslationY = (int) (screenHeight / 6f - imageCenterY);
            }
        }
        totalDistance = 0;

        binding.photoView.animate()
                .translationY(photoTranslationY)
                .setDuration(animateDuration)
                .start();

        binding.bottomLayout.animate()
                .translationY(bottomTranslationY)
                .setDuration(animateDuration)
                .start();
    }

    private void toggleBottomShowingValue() {
        isBottomShowing = !isBottomShowing;
    }


    private void load() {
        if (binding.progressBar.getVisibility() == GONE) {
            binding.progressBar.setVisibility(VISIBLE);
        }

        if (binding.errorView.getVisibility() == VISIBLE) {
            binding.errorView.setVisibility(GONE);
        }

        if (!TextUtils.isEmpty(imageUrl)) {
            loadUrl(imageUrl);
        } else {
            loadThumbnailAndRequestRawUrl();
        }

        getViewModel().getFileDetail(repoId, fullPath);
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
                        binding.progressBar.setVisibility(GONE);
                        binding.errorView.setVisibility(VISIBLE);
                        return false;
                    }

                    @Override
                    public boolean onResourceReady(@NonNull Drawable resource, @NonNull Object model, Target<Drawable> target, @NonNull DataSource dataSource, boolean isFirstResource) {
                        binding.progressBar.setVisibility(GONE);
                        return false;
                    }
                })
                .into(binding.photoView);
    }

    private void loadThumbnailAndRequestRawUrl() {
        getViewModel().checkLocal(repoId, fullPath);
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
                        binding.progressBar.setVisibility(GONE);
                        binding.errorView.setVisibility(VISIBLE);
                        return false;
                    }

                    @Override
                    public boolean onResourceReady(@NonNull Drawable resource, @NonNull Object model, Target<Drawable> target, @NonNull DataSource dataSource, boolean isFirstResource) {
                        binding.progressBar.setVisibility(GONE);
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
    private void applyMotionPhotoUi(int type) {
        if (type == HeicNative.MOTION_PHOTO_TYPE_HEIC || type == HeicNative.MOTION_PHOTO_TYPE_JPEG) {
            binding.btnLivePhoto.setVisibility(VISIBLE);
            if (canScrollBottomLayout && imagePreviewHelper != null) {
                imagePreviewHelper.setActionViews(binding.btnLivePhoto);
            }
        } else {
            binding.btnLivePhoto.setVisibility(GONE);
        }
    }

    /**
     * After the local image is loaded successfully: perform motion photo detection and EXIF parsing on a background thread (to avoid blocking the main thread,
     * especially on slow/low-memory devices), then return to the main thread to update the UI.
     */
    private void handleLocalImageLoaded(String oriUrl) {
        if (TextUtils.isEmpty(oriUrl)) {
            return;
        }

        currentLocalImagePath = oriUrl;
        stopPlay();
        motionPhotoType = -1;
        applyMotionPhotoUi(HeicNative.MOTION_PHOTO_TYPE_NONE);

        getViewModel().parseMotionPhoto(oriUrl);
    }

    private void applyMotionPhotoParseResult(PhotoViewModel.MotionPhotoParseResult result) {
        if (!TextUtils.equals(currentLocalImagePath, result.localPath)) {
            return;
        }

        motionPhotoType = result.type;
        applyMotionPhotoUi(result.type);
        try {
            addTextView(result.exif);
        } catch (Exception e) {
            SLogs.e(e.getMessage());
        }
    }

    private ExoPlayer exoPlayer;

    /**
     * Temporary file of the motion photo video, cleaned up in releasePlayer after playback ends.
     */
    private File livePhotoVideoFile;

    /**
     * Whether the motion photo video is being extracted in the background, to prevent repeated triggering on long press.
     */
    private boolean isLivePhotoExtracting = false;

    @Override
    public void onDestroyView() {
        super.onDestroyView();

        releasePlayer();
    }

    @Override
    public void onPause() {
        super.onPause();

        stopPlay();
    }

    @OptIn(markerClass = Unstable.class)
    private void playLivePhotoVideo() {
        if (motionPhotoType == -1 || motionPhotoType ==  HeicNative.MOTION_PHOTO_TYPE_NONE) {
            return;
        }

        if (exoPlayer != null && exoPlayer.isPlaying()) {
            return;
        }

        if (HeicNative.isNativeUnavailable()) {
            return;
        }

        if (isLivePhotoExtracting) {
            return;
        }

        final File imageFile = destinationFile;
        final String imagePath = currentLocalImagePath;
        final int imageMotionPhotoType = motionPhotoType;
        if (imageFile == null || !TextUtils.equals(imageFile.getAbsolutePath(), imagePath)) {
            return;
        }

        isLivePhotoExtracting = true;
        getViewModel().extractMotionPhotoVideo(imageFile, imageMotionPhotoType);
    }

    private void handleMotionPhotoVideoResult(PhotoViewModel.MotionPhotoVideoResult result) {
        isLivePhotoExtracting = false;
        if (result == null) {
            return;
        }

        if (!isAdded() || getView() == null ||
                !TextUtils.equals(currentLocalImagePath, result.imagePath)) {
            FileUtils.delete(result.videoFile);
            return;
        }

        if (result.videoFile == null) {
            Toasts.show(R.string.not_available);
            return;
        }

        startLivePhotoPlayback(result.videoFile);
    }

    private void startLivePhotoPlayback(File videoFile) {
        if (livePhotoVideoFile != null && !livePhotoVideoFile.equals(videoFile)) {
            FileUtils.delete(livePhotoVideoFile);
        }

        livePhotoVideoFile = videoFile;

        if (exoPlayer == null) {
            exoPlayer = new ExoPlayer.Builder(requireContext()).build();
            exoPlayer.setRepeatMode(Player.REPEAT_MODE_ALL);
            exoPlayer.addListener(new Player.Listener() {
                @Override
                public void onPlaybackStateChanged(int playbackState) {
                    switch (playbackState) {
                        case Player.STATE_BUFFERING: //loading

                            break;
                        case Player.STATE_READY:
                            binding.playerView.setVisibility(VISIBLE);
                            binding.photoView.setVisibility(GONE);
                            break;
                        case Player.STATE_ENDED:
                            binding.photoView.setVisibility(VISIBLE);
                            binding.playerView.setVisibility(GONE);
                            break;
                    }
                }
            });
            binding.playerView.setPlayer(exoPlayer);
        }

        exoPlayer.setMediaItem(MediaItem.fromUri(Uri.fromFile(videoFile)));
        exoPlayer.prepare();
        exoPlayer.play();
        //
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
        if (exoPlayer == null) {
            return;
        }

        exoPlayer.stop();
        exoPlayer.clearMediaItems();

        binding.playerView.setVisibility(GONE);
        binding.photoView.setVisibility(VISIBLE);
    }

    private void releasePlayer() {
        if (exoPlayer != null) {
            exoPlayer.release();
            exoPlayer = null;
        }

        if (livePhotoVideoFile != null) {
            FileUtils.delete(livePhotoVideoFile);
            livePhotoVideoFile = null;
        }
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
                        binding.progressBar.setVisibility(GONE);
                        binding.errorView.setVisibility(VISIBLE);
                        return false;
                    }

                    @Override
                    public boolean onResourceReady(@NonNull GifDrawable resource, @NonNull Object model, Target<GifDrawable> target, @NonNull DataSource dataSource, boolean isFirstResource) {
                        binding.progressBar.setVisibility(GONE);
                        // Image loaded successfully
                        SLogs.d(TAG, "loadOriGifUrl()", dataSource.name() + ": " + isFirstResource + ": " + rawUrl);
                        return false;
                    }
                })
                .into(binding.photoView);
    }

    @SuppressWarnings("unused")
    private HashMap<String, String> loadExifMeta(String localPath) {
        HashMap<String, String> exifMap = new HashMap<>();

        try {
            ExifInterface exifInterface = new ExifInterface(localPath);

            if (!exifInterface.hasAttribute(ExifInterface.TAG_MODEL)) {
                return exifMap;
            }

            // 1. Read camera model
            String cameraModel = exifInterface.getAttribute(ExifInterface.TAG_MODEL);
            SLogs.d(TAG, "ExifData", "Camera model: " + cameraModel);
            if (!TextUtils.isEmpty(cameraModel)) {
                exifMap.put("_model", cameraModel);
            }

            // 2. Read creation time
            String dateTime = exifInterface.getAttribute(ExifInterface.TAG_DATETIME);
            if (TextUtils.isEmpty(dateTime)) {
                dateTime = exifInterface.getAttribute(ExifInterface.TAG_DATETIME_ORIGINAL);
            }
            SLogs.d(TAG, "ExifData", "Creation time: " + dateTime);
            if (!TextUtils.isEmpty(dateTime)) {
                long m = TimeUtils.string2Millis(dateTime, "yyyy:MM:dd HH:mm:ss");
                String d = TimeUtils.millis2String(m, "yyyy-MM-dd HH:mm:ss");
                exifMap.put("_datetime", d);
            }


            // 3. Read dimensions (requires extra handling)
            int width = exifInterface.getAttributeInt(ExifInterface.TAG_IMAGE_WIDTH, 0);
            int height = exifInterface.getAttributeInt(ExifInterface.TAG_IMAGE_LENGTH, 0);
            String wh = width + "x" + height;
            exifMap.put("_width_height", wh);
            SLogs.d(TAG, "ExifData", "Dimensions: " + wh);

            // 4. Read color space
            String colorSpace = exifInterface.getAttribute(ExifInterface.TAG_COLOR_SPACE);
            SLogs.d(TAG, "ExifData", "Color space: " + colorSpace);
            if (!TextUtils.isEmpty(colorSpace)) {
                exifMap.put("_color_space", colorSpace);
            }

//            if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.P) {
//                ImageDecoder.Source source = ImageDecoder.createSource(new File(localPath));
//                ImageDecoder.decodeBitmap(source, new ImageDecoder.OnHeaderDecodedListener() {
//                    @Override
//                    public void onHeaderDecoded(@NonNull ImageDecoder decoder, @NonNull ImageDecoder.ImageInfo info, @NonNull ImageDecoder.Source source) {
//                        ColorSpace colorSpace1 = info.getColorSpace();
//                        colorSpace1.getName();
//                    }
//                });
//            }

            // 5. Read focal length
            String focalLength = exifInterface.getAttribute(ExifInterface.TAG_FOCAL_LENGTH);
            SLogs.d(TAG, "ExifData", "Focal length: " + focalLength);
            if (!TextUtils.isEmpty(focalLength)) {
                exifMap.put("_focal_length", focalLength);
            }

            // 6. Read aperture value
            String apertureValue = exifInterface.getAttribute(ExifInterface.TAG_APERTURE_VALUE);
            SLogs.d(TAG, "ExifData", "Aperture value: " + apertureValue);
            if (!TextUtils.isEmpty(apertureValue)) {
                exifMap.put("_aperture_value", apertureValue);
            }

            // 7. Read f-number
            String fNumber = exifInterface.getAttribute(ExifInterface.TAG_F_NUMBER);
            SLogs.d(TAG, "ExifData", "F-number: " + fNumber);
            if (!TextUtils.isEmpty(fNumber)) {
                try {
                    double fDouble = Double.parseDouble(fNumber);
                    exifMap.put("_f_nubmer", String.format(Locale.getDefault(), "%.2f", fDouble));
                } catch (NumberFormatException e) {
                    SLogs.d(TAG, "ExifData", "invalid f-number: " + fNumber);
                }
            }

            // 8. Read exposure time
            String exposureTime = exifInterface.getAttribute(ExifInterface.TAG_EXPOSURE_TIME);
            SLogs.d(TAG, "ExifData", "Exposure time: " + exposureTime);
            if (!TextUtils.isEmpty(exposureTime)) {
                try {
                    double exposureValue = Double.parseDouble(exposureTime);

                    String formattedExposureTime;
                    if (exposureValue < 1.0) {
                        double reciprocal = 1.0 / exposureValue;
                        long roundedReciprocal = Math.round(reciprocal);
                        formattedExposureTime = "1/" + roundedReciprocal;
                    } else {
                        formattedExposureTime = String.format(Locale.getDefault(), "%.2f sec", exposureValue);
                    }

                    SLogs.d(TAG, "ExifData", "Formatted Exposure Time: " + formattedExposureTime);
                    exifMap.put("_exposure_time", formattedExposureTime);
                } catch (NumberFormatException e) {
                    SLogs.d(TAG, "ExifData", "invalid exposure time: " + exposureTime);
                }
            }
        } catch (IOException e) {
            throw new RuntimeException(e);
        }

        return exifMap;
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

    private void addTextView(HashMap<String, String> map) throws Exception {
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

        binding.bottomDetailsContainer.addView(exifBinding.getRoot(), vl);
    }


}
