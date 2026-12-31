package com.seafile.seadroid2.ui.media.image;

import android.animation.ValueAnimator;
import android.app.Activity;
import android.content.Context;
import android.content.Intent;
import android.content.res.Configuration;
import android.graphics.Color;
import android.os.Bundle;
import android.text.TextUtils;
import android.util.Pair;
import android.util.TypedValue;
import android.view.View;
import android.view.animation.LinearInterpolator;

import androidx.activity.OnBackPressedCallback;
import androidx.activity.result.ActivityResultLauncher;
import androidx.activity.result.contract.ActivityResultContracts;
import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.appcompat.widget.Toolbar;
import androidx.lifecycle.Observer;
import androidx.lifecycle.ViewModelProvider;
import androidx.viewpager2.widget.ViewPager2;

import com.blankj.utilcode.util.BarUtils;
import com.blankj.utilcode.util.CollectionUtils;
import com.blankj.utilcode.util.NetworkUtils;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.account.Account;
import com.seafile.seadroid2.account.SupportAccountManager;
import com.seafile.seadroid2.compat.ContextCompatKt;
import com.seafile.seadroid2.config.ObjKey;
import com.seafile.seadroid2.databinding.ActivityCarouselImagePreviewBinding;
import com.seafile.seadroid2.framework.db.entities.DirentModel;
import com.seafile.seadroid2.framework.db.entities.RepoModel;
import com.seafile.seadroid2.framework.db.entities.StarredModel;
import com.seafile.seadroid2.framework.glide.GlideApp;
import com.seafile.seadroid2.framework.http.HttpManager;
import com.seafile.seadroid2.framework.model.activities.ActivityModel;
import com.seafile.seadroid2.framework.model.search.SearchModel;
import com.seafile.seadroid2.framework.util.ThumbnailUtils;
import com.seafile.seadroid2.framework.util.Toasts;
import com.seafile.seadroid2.framework.util.Utils;
import com.seafile.seadroid2.ui.WidgetUtils;
import com.seafile.seadroid2.ui.base.BaseActivityWithVM;
import com.seafile.seadroid2.ui.dialog_fragment.DeleteFileDialogFragment;
import com.seafile.seadroid2.ui.dialog_fragment.viewmodel.CopyMoveViewModel;
import com.seafile.seadroid2.ui.selector.OpSelectorActivity;
import com.seafile.seadroid2.view.photoview.ScrollStatus;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;

public class CarouselImagePreviewActivity extends BaseActivityWithVM<ImagePreviewViewModel> {
    private ActivityCarouselImagePreviewBinding binding;
    private Toolbar toolbar;
    private PhotoPagerAdapter<DirentModel> pagerAdapter;
    private ThumbnailAdapter thumbnailAdapter;
    private static final String KEY_CURRENT_PAGE = "current_page";
    private static final String KEY_COPY_NAME = "pending_copy_name";
    private static final String KEY_COPY_ACCOUNT = "pending_copy_account";
    private static final String KEY_DELETED_UIDS = "deleted_uids";
    private static final String DELETE_RESULT = "preview_delete";
    private String pendingCopyName;
    private String pendingCopyAccount;
    private int initialPage;
    public static int actionbarHeight = -1;

    /**
     * actionbar: toolBar/statusBar/navBar/bottomActionBar/thumbnailListBar
     */
    private boolean isActionBarVisible = true;
    private boolean isNightMode = false;

    private String repoId, repoName, parentDir, name;
    private boolean load_other_images_in_same_directory = false;
    private ActivityResultLauncher<Intent> copyMoveLauncher;

    public static Intent startThisFromObjs(Context context, DirentModel direntModel, boolean load_other_images_in_same_directory) {
        Intent intent = new Intent(context, CarouselImagePreviewActivity.class);
        intent.putExtra("repo_id", direntModel.repo_id);
        intent.putExtra("repo_name", direntModel.repo_name);
        intent.putExtra("parent_dir", direntModel.parent_dir);
        intent.putExtra("name", direntModel.name);
        boolean notEdit = direntModel.is_freezed || direntModel.is_locked || !direntModel.hasWritePermission();
        intent.putExtra("notEdit", notEdit);
        intent.putExtra("load_other_images_in_same_directory", load_other_images_in_same_directory);//Load other images in the same folder
        return intent;
    }

    public static Intent startThisFromStarred(Context context, StarredModel model) {
        Intent intent = new Intent(context, CarouselImagePreviewActivity.class);
        intent.putExtra("repo_id", model.repo_id);
        intent.putExtra("repo_name", model.repo_name);
        intent.putExtra("parent_dir", Utils.getParentPath(model.path));
        intent.putExtra("name", model.obj_name);
        intent.putExtra("notEdit", true);
        intent.putExtra("load_other_images_in_same_directory", false);//Load other images in the same folder
        return intent;
    }

    public static Intent startThisFromActivities(Context context, ActivityModel model) {
        Intent intent = new Intent(context, CarouselImagePreviewActivity.class);
        intent.putExtra("repo_id", model.repo_id);
        intent.putExtra("repo_name", model.repo_name);
        intent.putExtra("parent_dir", Utils.getParentPath(model.path));
        intent.putExtra("name", model.name);
        intent.putExtra("notEdit", true);
        intent.putExtra("load_other_images_in_same_directory", false);//Load other images in the same folder
        return intent;
    }

    public static Intent startThisFromSearch(Context context, SearchModel model) {
        Intent intent = new Intent(context, CarouselImagePreviewActivity.class);
        intent.putExtra("repo_id", model.repo_id);
        intent.putExtra("repo_name", model.repo_name);
        intent.putExtra("parent_dir", Utils.getParentPath(model.fullpath));
        intent.putExtra("name", model.name);
        intent.putExtra("notEdit", true);
        intent.putExtra("load_other_images_in_same_directory", false);//Load other images in the same folder
        return intent;
    }


    @Nullable
    static String viewportKey(@Nullable DirentModel dirent) {
        if (dirent == null) {
            return null;
        }
        if (dirent.uid != null && !dirent.uid.isEmpty()) {
            return dirent.uid;
        }
        if (dirent.repo_id != null && !dirent.repo_id.isEmpty()
                && dirent.full_path != null && !dirent.full_path.isEmpty()) {
            return dirent.repo_id + ":" + dirent.full_path;
        }
        return dirent.name;
    }

    @Override
    protected void onSaveInstanceState(@NonNull Bundle outState) {
        super.onSaveInstanceState(outState);
        outState.putString(KEY_COPY_NAME, pendingCopyName);
        outState.putString(KEY_COPY_ACCOUNT, pendingCopyAccount);
        DirentModel selected = getSelectedDirent();
        // A second recreation can happen before the directory has loaded.
        outState.putString("name", selected == null ? name : selected.name);
        outState.putInt(KEY_CURRENT_PAGE, selected == null ? initialPage : binding.pager.getCurrentItem());
        if (pagerAdapter != null) {
            pagerAdapter.captureAttachedViewports();
        }
        getViewModel().saveViewports(outState);
        ArrayList<String> deleted = getViewModel().getDeletedUids();
        if (!deleted.isEmpty()) {
            outState.putStringArrayList(KEY_DELETED_UIDS, deleted);
        }
    }

    public static int getActionBarSize(Context context) {
        TypedValue tv = new TypedValue();
        if (context.getTheme().resolveAttribute(androidx.appcompat.R.attr.actionBarSize, tv, true)) {
            return TypedValue.complexToDimensionPixelSize(
                    tv.data, context.getResources().getDisplayMetrics());
        }
        return 0;
    }

    @Override
    protected void onCreate(Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);

        binding = ActivityCarouselImagePreviewBinding.inflate(getLayoutInflater());
        setContentView(binding.getRoot());
        initToolbar();

        applyEdgeToEdge(binding.getRoot());
        registerCopyMoveLauncher();

        initParams(savedInstanceState);

        initStatusBar();
        initNightMode();
        initSelfToolbar();
        initView();
        initPager();
        initThumbnailList();

        initViewModel();


        if (actionbarHeight == -1) {
            actionbarHeight = getActionBarSize(this);
        }

        getViewModel().load(repoId, repoName, parentDir, name, load_other_images_in_same_directory);
    }

    private void registerCopyMoveLauncher() {
        // Keep an in-flight copy across rotations without resubmitting the server request.
        CopyMoveViewModel copyModel = new ViewModelProvider(this).get(CopyMoveViewModel.class);
        copyModel.getRefreshLiveData().observe(this, loading -> {
            if (Boolean.TRUE.equals(loading)) {
                showLoadingDialog(false);
            } else {
                dismissLoadingDialog();
            }
        });
        copyModel.getResultLiveData().observe(this, result -> {
            if (result != null) {
                copyModel.getResultLiveData().setValue(null);
                setResult(RESULT_OK);
                Toasts.show(R.string.copied_successfully);
            }
        });
        copyModel.getSeafExceptionLiveData().observe(this, error -> {
            if (error != null) {
                copyModel.getSeafExceptionLiveData().setValue(null);
                Toasts.show(error.getMessage());
            }
        });
        copyMoveLauncher = registerForActivityResult(new ActivityResultContracts.StartActivityForResult(), result -> {
            String sourceName = pendingCopyName;
            String sourceAccount = pendingCopyAccount;
            pendingCopyName = null;
            pendingCopyAccount = null;
            Intent data = result.getData();
            if (result.getResultCode() != Activity.RESULT_OK || data == null || TextUtils.isEmpty(sourceName)) {
                return;
            }

            Account account = SupportAccountManager.getInstance().getCurrentAccount();
            if (account == null || !account.getEncryptSignature().equals(sourceAccount)) {
                Toasts.show(R.string.choose_an_account);
                return;
            }
            String dstRepoId = data.getStringExtra(ObjKey.REPO_ID);
            String dstDir = data.getStringExtra(ObjKey.DIR);
            if (TextUtils.isEmpty(dstRepoId) || TextUtils.isEmpty(dstDir)) {
                Toasts.show(R.string.choose_a_library);
                return;
            }
            if (!NetworkUtils.isConnected()) {
                Toasts.show(R.string.network_error);
                return;
            }

            // The selector can return before the directory reload completes.
            DirentModel source = new DirentModel();
            source.name = sourceName;
            copyModel.copy(account, dstDir, dstRepoId, data.getStringExtra(ObjKey.REPO_NAME),
                    parentDir, repoId, repoName, CollectionUtils.newArrayList(source));
        });
    }

    private void checkBack() {
        PhotoFragment photoFragment = getCurrentPhotoFragment();
        if (photoFragment != null && photoFragment.isBottomShowing()) {
            photoFragment.toggle();
            return;
        }

        setResult(RESULT_OK);

        finish();
    }


    private void initParams(Bundle savedInstanceState) {
        Intent intent = getIntent();
        repoId = intent.getStringExtra("repo_id");
        if (TextUtils.isEmpty(repoId)) {
            throw new RuntimeException("repoId is empty");
        }

        repoName = intent.getStringExtra("repo_name");
        parentDir = intent.getStringExtra("parent_dir");
        name = intent.getStringExtra("name");
        load_other_images_in_same_directory = intent.getBooleanExtra("load_other_images_in_same_directory", false);
        if (savedInstanceState != null) {
            name = savedInstanceState.getString("name", name);
            initialPage = savedInstanceState.getInt(KEY_CURRENT_PAGE, 0);
            getViewModel().restoreViewports(savedInstanceState);
            getViewModel().restoreDeletedUids(savedInstanceState.getStringArrayList(KEY_DELETED_UIDS));
            pendingCopyName = savedInstanceState.getString(KEY_COPY_NAME);
            pendingCopyAccount = savedInstanceState.getString(KEY_COPY_ACCOUNT);

            PhotoPagerAdapter.removeRestoredPhotos(getSupportFragmentManager());
            // Avoid submitting the retained list and then inserting the reloaded list again.
            getViewModel().getRepoAndListLiveData().setValue(null);
        }
    }

    private void initStatusBar() {
        //init status bar
        int color = ContextCompatKt.getColorCompat(this, R.color.bar_background_color);
        BarUtils.setStatusBarColor(this, color);
        BarUtils.setStatusBarLightMode(this, !isNightMode);
        BarUtils.setNavBarColor(this, color);
        BarUtils.setNavBarLightMode(this, !isNightMode);
    }

    private void initNightMode() {
        int currentNightMode = getResources().getConfiguration().uiMode & Configuration.UI_MODE_NIGHT_MASK;
        isNightMode = currentNightMode == Configuration.UI_MODE_NIGHT_YES;
    }

    private void initSelfToolbar() {

        toolbar = getActionBarToolbar();
        toolbar.setNavigationOnClickListener(v -> checkBack());
        toolbar.setTitle(null);

        getOnBackPressedDispatcher().addCallback(new OnBackPressedCallback(true) {
            @Override
            public void handleOnBackPressed() {
                checkBack();
            }
        });
    }

    private void initView() {
        View.OnClickListener onClickListener = v -> {
            int id = v.getId();
            if (id == R.id.gallery_delete_photo) {
                deleteFile();
            } else if (id == R.id.gallery_star_photo) {
                starFile();
            } else if (id == R.id.gallery_share_photo) {
                shareFile();
            } else if (id == R.id.gallery_detail) {
                toggleChildFragmentDetailLayout();
            } else if (id == R.id.gallery_copy_photo) {
                copy();
            }
        };

        binding.galleryDeletePhoto.setOnClickListener(onClickListener);
        binding.galleryDetail.setOnClickListener(onClickListener);
        binding.galleryStarPhoto.setOnClickListener(onClickListener);
        binding.gallerySharePhoto.setOnClickListener(onClickListener);
        binding.galleryCopyPhoto.setOnClickListener(onClickListener);
    }

    private void initViewModel() {
        getViewModel().getRefreshLiveData().observe(this, new Observer<Boolean>() {
            @Override
            public void onChanged(Boolean aBoolean) {
                if (aBoolean) {
                    showLoadingDialog();
                } else {
                    dismissLoadingDialog();
                }
            }
        });

        getViewModel().getRepoAndListLiveData().observe(this, new Observer<Pair<RepoModel, List<DirentModel>>>() {
            @Override
            public void onChanged(Pair<RepoModel, List<DirentModel>> pair) {
                submitData(pair);
            }
        });

        getSupportFragmentManager().setFragmentResultListener(DELETE_RESULT, this, (key, result) -> {
            String uid = result.getString(DeleteFileDialogFragment.DELETED_UID);
            if (!TextUtils.isEmpty(uid)) {
                onImageDeleted(uid);
            }
        });

        getViewModel().getStarredLiveData().observe(this, result -> {
            if (pagerAdapter != null) {
                result.applyTo(pagerAdapter.pages());
            }
            notifyCurrentStarredStatus();
        });

        getViewModel().getScrolling().observe(this, new Observer<DetailLayoutShowModel>() {
            @Override
            public void onChanged(DetailLayoutShowModel model) {
                gradientLayout(model);
            }
        });

        getViewModel().getToolbarVisible().observe(this, this::hideOrShowToolbar);
    }

    private void initPager() {
        // FragmentStateAdapter otherwise parcels the state of every previously visited page.
        binding.pager.setSaveEnabled(false);
        binding.pager.setOffscreenPageLimit(1);
        binding.pager.registerOnPageChangeCallback(new ViewPager2.OnPageChangeCallback() {
            @Override
            public void onPageSelected(int position) {
                super.onPageSelected(position);
                updateCurrentPage();
                if (!suppressThumbnailScroll) {
                    getCenterScaleLayoutManager().scrollToPositionWithCenter(position);
                }
            }
        });
        setPagerColor(!isNightMode);
    }

    private boolean suppressThumbnailScroll;

    private void updateCurrentPage() {
        DirentModel selected = getSelectedDirent();
        if (selected == null) {
            return;
        }
        toolbar.setTitle(selected.name);
        animateToolbar();
        notifyCurrentStarredStatus();
    }

    private void initThumbnailList() {
        // The selected photo is the only scroll anchor across configuration changes.
        binding.thumbnailRecyclerView.setSaveEnabled(false);
        binding.thumbnailRecyclerView.addOnLayoutChangeListener((view, left, top, right, bottom,
                                                                oldLeft, oldTop, oldRight, oldBottom) -> {
            if (right - left != oldRight - oldLeft) {
                getCenterScaleLayoutManager().resizeStrip(view, binding.pager.getCurrentItem());
            }
        });
        binding.thumbnailRecyclerView.setLayoutManager(getCenterScaleLayoutManager());

        CenterSnapHelper snapHelper = new CenterSnapHelper();
        snapHelper.attachToRecyclerView(binding.thumbnailRecyclerView);
    }

    private CenterScaleLayoutManager decorationManager;

    @NonNull
    private CenterScaleLayoutManager getCenterScaleLayoutManager() {
        if (decorationManager == null) {
            decorationManager = new CenterScaleLayoutManager(this);
            decorationManager.setOnCenterItemChangedListener(new CenterScaleLayoutManager.OnCenterItemChangedListener() {
                @Override
                public void onCenterItemChanged(int page) {
                    if (pagerAdapter == null || page < 0 || page >= pagerAdapter.getItemCount()
                            || page == binding.pager.getCurrentItem()) {
                        return;
                    }
                    suppressThumbnailScroll = true;
                    try {
                        binding.pager.setCurrentItem(page, false);
                    } finally {
                        suppressThumbnailScroll = false;
                    }
                }

                @Override
                public void onDragInterruptedWithoutScroll() {
                    if (pagerAdapter == null || pagerAdapter.getItemCount() == 0) {
                        return;
                    }
                    getCenterScaleLayoutManager().scrollToPositionWithCenter(binding.pager.getCurrentItem());
                }
            });
        }
        return decorationManager;
    }

    private void submitData(Pair<RepoModel, List<DirentModel>> pair) {
        if (pair == null) {
            return;
        }

        RepoModel repoModel = pair.first;
        if (repoModel == null) {
            return;
        }

        if (!repoModel.hasWritePermission()) {
            binding.galleryDeletePhoto.setVisibility(View.GONE);
        }

        if (CollectionUtils.isEmpty(pair.second)) {
            return;
        }
        List<DirentModel> direntList = new ArrayList<>(pair.second);
        direntList.removeIf(getViewModel()::isDeleted);
        if (direntList.isEmpty()) {
            finish();
            return;
        }
        getViewModel().applyStarredStates(direntList);

        int page = resolvePage(direntList, name, initialPage);
        String serverUrl = getServerUrl();
        pagerAdapter = new PhotoPagerAdapter<>(this, direntList,
                image -> PhotoFragment.newInstance(serverUrl, image),
                (id, image) -> viewportKey(image),
                getViewModel());

        thumbnailAdapter = new ThumbnailAdapter(pagerAdapter.pages(), GlideApp.with(this),
                ThumbnailUtils.forPreview(serverUrl, SupportAccountManager.getInstance().getCurrentServerInfo()),
                position -> binding.pager.setCurrentItem(position, false));
        binding.thumbnailRecyclerView.setAdapter(thumbnailAdapter);

        suppressThumbnailScroll = true;
        try {
            binding.pager.setAdapter(pagerAdapter);
            binding.pager.setCurrentItem(page, false);
        } finally {
            suppressThumbnailScroll = false;
        }
        getCenterScaleLayoutManager().centerOnNextLayout(page);
    }

    private String server_url;
    private final boolean isLogin = SupportAccountManager.getInstance().isLogin();

    private String getServerUrl() {
        if (!TextUtils.isEmpty(server_url)) {
            return server_url;
        }

        if (!isLogin) {
            return null;
        }

        server_url = HttpManager.getCurrentHttp().getCurrentServer();
        return server_url;
    }

    private ValueAnimator toolbarAnimator;

    private PhotoFragment getCurrentPhotoFragment() {
        return pagerAdapter == null ? null : pagerAdapter.attachedPhoto(binding.pager.getCurrentItem());
    }

    private void toggleChildFragmentDetailLayout() {
        PhotoFragment photoFragment = getCurrentPhotoFragment();
        if (photoFragment == null) {
            return;
        }

        photoFragment.toggle();
    }

    private void gradientLayout(DetailLayoutShowModel model) {
        // A retained ViewModel can replay a gesture from the previous activity.
        if (pagerAdapter == null || !isActionBarVisible) {
            return;
        }
        if (model.status == ScrollStatus.CANCELLED) {
            animateToolbar(model.toolbarAlpha == 1f);
        } else {
            cancelToolbarAnimation();
            alphaBar(model.toolbarAlpha);
        }
    }

    private float getToolbarAlpha() {
        return binding.toolbarActionbar.getAlpha();
    }

    private void alphaBar(float a) {
        if (!isActionBarVisible) {
            return;
        }

        if (a == 0f) {
            int v = binding.toolbarActionbar.getVisibility();
            if (v != View.GONE) {
                binding.toolbarActionbar.setVisibility(View.GONE);
                binding.toolbarActionbar.setAlpha(0f);
                binding.thumbnailRecyclerView.setVisibility(View.GONE);
                binding.thumbnailRecyclerView.setAlpha(0f);

//                binding.galleryDetail.setImageResource(R.drawable.baseline_info_grey_24);

                setStatusBarAlpha(0);
            }

        } else if (a == 1f) {
            float ca = binding.toolbarActionbar.getAlpha();
            if (ca != 1f) {
                binding.toolbarActionbar.setVisibility(View.VISIBLE);
                binding.toolbarActionbar.setAlpha(1f);
                binding.thumbnailRecyclerView.setVisibility(View.VISIBLE);
                binding.thumbnailRecyclerView.setAlpha(1f);

//                binding.galleryDetail.setImageResource(R.drawable.baseline_info_24);
                setStatusBarAlpha(255);
            }
        } else {
            binding.toolbarActionbar.setAlpha(a);
            binding.thumbnailRecyclerView.setAlpha(a);

            setStatusBarAlpha(a);

            int v = binding.toolbarActionbar.getVisibility();
            if (v != View.VISIBLE) {

                binding.thumbnailRecyclerView.setVisibility(View.VISIBLE);
                binding.toolbarActionbar.setVisibility(View.VISIBLE);
            }
        }

    }

    private void setStatusBarAlpha(float a) {
        int alpha = (int) (a * 255);
        setStatusBarAlpha(alpha);
    }

    private void setStatusBarAlpha(int alpha) {
        BarUtils.setNavBarColor(this, isNightMode
                ? ImagePreviewUtils.getGreyAlpha911(this, alpha)
                : ImagePreviewUtils.getGreyAlpha000(this, alpha));

        BarUtils.setStatusBarColor(this, isNightMode
                ? ImagePreviewUtils.getGreyAlpha911(this, alpha)
                : ImagePreviewUtils.getGreyAlpha000(this, alpha));
    }

    /**
     * when view pager changed, animate toolbar
     *
     */
    private void animateToolbar() {
        if (isActionBarVisible) {
            PhotoFragment photo = getCurrentPhotoFragment();
            animateToolbar(photo == null || !photo.isBottomShowing());
        }
    }

    private void animateToolbar(boolean showToolbar) {
        cancelToolbarAnimation();
        float target = showToolbar ? 1f : 0f;
        if (getToolbarAlpha() == target) {
            return;
        }
        toolbarAnimator = ValueAnimator.ofFloat(getToolbarAlpha(), target);
        toolbarAnimator.setDuration(200);
        toolbarAnimator.setInterpolator(new LinearInterpolator());
        toolbarAnimator.addUpdateListener(animation -> alphaBar((float) animation.getAnimatedValue()));
        toolbarAnimator.start();
    }

    private void cancelToolbarAnimation() {
        if (toolbarAnimator != null) {
            toolbarAnimator.cancel();
            toolbarAnimator = null;
        }
    }

    @Override
    public void onDestroy() {
        cancelToolbarAnimation();
        super.onDestroy();
    }

    // on tap
    private void hideOrShowToolbar(boolean visible) {
        isActionBarVisible = visible;
        binding.galleryToolBar.setVisibility(visible ? View.VISIBLE : View.GONE);
        binding.thumbnailRecyclerView.setVisibility(visible ? View.VISIBLE : View.GONE);
        binding.toolbarActionbar.setVisibility(visible ? View.VISIBLE : View.INVISIBLE);

        if (isNightMode) {
            //The background color has been set in the #initPager(), and no longer updated in night mode
        } else {
            setBarLightMode(visible);
            setPagerColor(visible);
        }
    }

    private void setPagerColor(boolean isGrey) {
        int pagerColor = isGrey ? ImagePreviewUtils.getGrey100(this) : ImagePreviewUtils.getGrey911(this);
        binding.pager.setBackgroundColor(pagerColor);
    }

    private void setBarLightMode(boolean visible) {
        int color = visible ? ImagePreviewUtils.getGrey000(this) : ImagePreviewUtils.getGrey911(this);
        BarUtils.setNavBarColor(this, visible ? color : Color.TRANSPARENT);
        BarUtils.setStatusBarColor(this, visible ? color : Color.TRANSPARENT);

        BarUtils.setStatusBarLightMode(this, visible);
        BarUtils.setNavBarLightMode(this, visible);
    }


    static int resolvePage(List<DirentModel> images, String name, int previousPage) {
        for (int i = 0; i < images.size(); i++) {
            if (Objects.equals(images.get(i).name, name)) {
                return i;
            }
        }

        // The selected image may have been removed while the activity was stopped.
        return Math.max(0, Math.min(previousPage, images.size() - 1));
    }

    private void notifyCurrentStarredStatus() {
        DirentModel direntModel = getSelectedDirent();
        if (direntModel == null) {
            return;
        }

        if (direntModel.starred) {
            binding.galleryStarPhoto.setImageResource(R.drawable.baseline_fav_filled);
        } else {
            binding.galleryStarPhoto.setImageResource(R.drawable.baseline_fav_outline);
        }
    }


    private DirentModel getSelectedDirent() {
        int index = binding.pager.getCurrentItem();
        if (pagerAdapter == null || index >= pagerAdapter.getItemCount()) {
            return null;
        }
        return pagerAdapter.pages().get(index);
    }

    private void deleteFile() {
        DirentModel direntModel = getSelectedDirent();
        if (direntModel == null) {
            return;
        }

        DeleteFileDialogFragment.newInstance(direntModel.uid, DELETE_RESULT)
                .show(getSupportFragmentManager(), DeleteFileDialogFragment.class.getSimpleName());
    }

    private void onImageDeleted(String uid) {
        setResult(RESULT_OK);
        // The result can precede the asynchronous directory reload after recreation.
        getViewModel().markDeleted(uid);
        getViewModel().removeViewport(uid);
        if (pagerAdapter == null) {
            return;
        }
        List<DirentModel> items = pagerAdapter.pages();
        for (int i = 0; i < items.size(); i++) {
            if (!uid.equals(items.get(i).uid)) {
                continue;
            }
            if (pagerAdapter.getItemCount() == 1) {
                finish();
                return;
            }
            int current = binding.pager.getCurrentItem();
            pagerAdapter.removeImage(i);
            thumbnailAdapter.notifyItemRemoved(i);
            int page = Math.min(i < current ? current - 1 : current, pagerAdapter.getItemCount() - 1);
            binding.pager.setCurrentItem(page, false);
            updateCurrentPage();
            getCenterScaleLayoutManager().centerOnNextLayout(page);
            return;
        }
    }

    private void starFile() {
        if (!NetworkUtils.isConnected()) {
            Toasts.show(R.string.network_down);
            return;
        }

        DirentModel direntModel = getSelectedDirent();
        if (direntModel == null) {
            return;
        }

        if (direntModel.starred) {
            getViewModel().unStar(direntModel.repo_id, direntModel.full_path);
        } else {
            getViewModel().star(direntModel.repo_id, direntModel.full_path);
        }
    }

    private void shareFile() {
        DirentModel direntModel = getSelectedDirent();
        if (direntModel == null) {
            return;
        }

        WidgetUtils.showCreateShareLinkDialog(this, getSupportFragmentManager(), direntModel, false);
    }

    private void copy() {
        DirentModel selected = getSelectedDirent();
        Account account = SupportAccountManager.getInstance().getCurrentAccount();
        if (selected == null || account == null) {
            return;
        }

        pendingCopyName = selected.name;
        pendingCopyAccount = account.getEncryptSignature();
        Intent intent = OpSelectorActivity.getCurrentAccountIntent(this, selected.repo_id,
                selected.parent_dir, selected.name, OpSelectorActivity.OpSelectorType.COPY);
        copyMoveLauncher.launch(intent);
    }
}
