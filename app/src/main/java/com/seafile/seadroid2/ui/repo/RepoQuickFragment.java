package com.seafile.seadroid2.ui.repo;

import android.Manifest;
import android.app.Activity;
import android.content.ContentResolver;
import android.content.Context;
import android.content.DialogInterface;
import android.content.Intent;
import android.content.res.Configuration;
import android.net.Uri;
import android.os.Bundle;
import android.os.SystemClock;
import android.provider.DocumentsContract;
import android.text.TextUtils;
import android.util.Pair;
import android.view.LayoutInflater;
import android.view.Menu;
import android.view.MenuInflater;
import android.view.MenuItem;
import android.view.View;
import android.view.ViewGroup;
import android.widget.ImageView;
import android.widget.LinearLayout;
import android.widget.TextView;

import androidx.activity.OnBackPressedCallback;
import androidx.activity.result.ActivityResult;
import androidx.activity.result.ActivityResultCallback;
import androidx.activity.result.ActivityResultLauncher;
import androidx.activity.result.contract.ActivityResultContracts;
import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.annotation.OptIn;
import androidx.appcompat.app.AppCompatActivity;
import androidx.appcompat.view.ActionMode;
import androidx.appcompat.widget.SearchView;
import androidx.core.view.MenuHost;
import androidx.core.view.MenuProvider;
import androidx.core.view.ViewCompat;
import androidx.core.view.WindowInsetsCompat;
import androidx.lifecycle.Lifecycle;
import androidx.lifecycle.Observer;
import androidx.lifecycle.ViewModelProvider;
import androidx.media3.common.util.UnstableApi;
import androidx.recyclerview.widget.GridLayoutManager;
import androidx.recyclerview.widget.RecyclerView;

import com.blankj.utilcode.util.CollectionUtils;
import com.blankj.utilcode.util.FileUtils;
import com.blankj.utilcode.util.KeyboardUtils;
import com.blankj.utilcode.util.NetworkUtils;
import com.github.panpf.recycler.sticky.StickyItemDecoration;
import com.google.android.material.dialog.MaterialAlertDialogBuilder;
import com.google.common.collect.Maps;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.SeafException;
import com.seafile.seadroid2.account.Account;
import com.seafile.seadroid2.account.SupportAccountManager;
import com.seafile.seadroid2.bus.BusHelper;
import com.seafile.seadroid2.config.AbsLayoutItemType;
import com.seafile.seadroid2.config.Constants;
import com.seafile.seadroid2.config.ObjKey;
import com.seafile.seadroid2.context.CopyMoveContext;
import com.seafile.seadroid2.context.GlobalNavContext;
import com.seafile.seadroid2.context.NavContext;
import com.seafile.seadroid2.databinding.LayoutFastRvBinding;
import com.seafile.seadroid2.enums.ActionModeCallbackType;
import com.seafile.seadroid2.enums.FileReturnActionEnum;
import com.seafile.seadroid2.enums.FileViewType;
import com.seafile.seadroid2.enums.OpType;
import com.seafile.seadroid2.enums.RefreshStatusEnum;
import com.seafile.seadroid2.enums.RepoDecryptResult;
import com.seafile.seadroid2.enums.SortBy;
import com.seafile.seadroid2.framework.datastore.DataManager;
import com.seafile.seadroid2.framework.datastore.sp_livedata.AlbumBackupSharePreferenceHelper;
import com.seafile.seadroid2.framework.db.entities.DirentModel;
import com.seafile.seadroid2.framework.db.entities.PermissionEntity;
import com.seafile.seadroid2.framework.db.entities.RepoModel;
import com.seafile.seadroid2.framework.model.BaseModel;
import com.seafile.seadroid2.framework.model.GroupItemModel;
import com.seafile.seadroid2.framework.model.ServerInfo;
import com.seafile.seadroid2.framework.model.dirents.DirentFileModel;
import com.seafile.seadroid2.framework.model.sdoc.FileProfileConfigModel;
import com.seafile.seadroid2.framework.model.search.SearchModel;
import com.seafile.seadroid2.framework.service.BackupThreadExecutor;
import com.seafile.seadroid2.framework.util.SLogs;
import com.seafile.seadroid2.framework.util.TakeCameras;
import com.seafile.seadroid2.framework.util.Toasts;
import com.seafile.seadroid2.framework.util.UnicodePathUtils;
import com.seafile.seadroid2.framework.util.Utils;
import com.seafile.seadroid2.framework.worker.TransferEvent;
import com.seafile.seadroid2.framework.worker.TransferWorker;
import com.seafile.seadroid2.jni.HeicNative;
import com.seafile.seadroid2.listener.OnBottomSheetItemClickListener;
import com.seafile.seadroid2.preferences.Settings;
import com.seafile.seadroid2.ui.WidgetUtils;
import com.seafile.seadroid2.ui.base.fragment.BaseFragmentWithVM;
import com.seafile.seadroid2.ui.dialog_fragment.BottomSheetNewDirFileDialogFragment;
import com.seafile.seadroid2.ui.dialog_fragment.BottomSheetNewRepoDialogFragment;
import com.seafile.seadroid2.ui.dialog_fragment.BottomSheetPasswordDialogFragment;
import com.seafile.seadroid2.ui.dialog_fragment.BottomSheetRenameDialogFragment;
import com.seafile.seadroid2.ui.dialog_fragment.CopyMoveDialogFragment;
import com.seafile.seadroid2.ui.dialog_fragment.DeleteFileDialogFragment;
import com.seafile.seadroid2.ui.dialog_fragment.DeleteRepoDialogFragment;
import com.seafile.seadroid2.ui.dialog_fragment.LeaveShareDialogFragment;
import com.seafile.seadroid2.ui.dialog_fragment.listener.OnRefreshDataListener;
import com.seafile.seadroid2.ui.dialog_fragment.listener.OnResultListener;
import com.seafile.seadroid2.ui.file.FileActivity;
import com.seafile.seadroid2.ui.file_profile.FileProfileDialog;
import com.seafile.seadroid2.ui.main.MainViewModel;
import com.seafile.seadroid2.ui.markdown.MarkdownActivity;
import com.seafile.seadroid2.ui.media.image.CarouselImagePreviewActivity;
import com.seafile.seadroid2.ui.media.player.CustomExoVideoPlayerActivity;
import com.seafile.seadroid2.ui.office_doc.OfficeDocumentWebActivity;
import com.seafile.seadroid2.ui.repo.sheetaction.BottomSheetMenuManager;
import com.seafile.seadroid2.ui.sdoc.SDocWebViewActivity;
import com.seafile.seadroid2.ui.selector.OpSelectorActivity;
import com.seafile.seadroid2.ui.star.StarredQuickFragment;
import com.seafile.seadroid2.view.TipsViews;
import com.seafile.seadroid2.view.ViewSortPopupWindow;

import org.apache.commons.io.FilenameUtils;

import java.io.File;
import java.io.FileInputStream;
import java.io.FileNotFoundException;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.function.Function;
import java.util.stream.Collectors;

import io.reactivex.Single;
import io.reactivex.SingleEmitter;
import io.reactivex.SingleOnSubscribe;
import io.reactivex.android.schedulers.AndroidSchedulers;
import io.reactivex.disposables.Disposable;
import io.reactivex.functions.Consumer;
import io.reactivex.schedulers.Schedulers;
import kotlin.ranges.IntRange;

public class RepoQuickFragment extends BaseFragmentWithVM<RepoViewModel> {

    private static final String TAG = "RepoQuickFragment";

    private static final String KEY_REPO_SCROLL_POSITION = "repo_scroll_position";
    private static final long REMOTE_REFRESH_INTERVAL_MS = 10_000L;
    private static final long RESUME_REMOTE_REFRESH_INTERVAL_MS = 15 * 60 * 1000L;
    private static final int PATH_LOAD_TIME_CACHE_MAX_SIZE = 100;
    private final int PADDING_128 = Constants.DP.DP_128;

    private LayoutFastRvBinding binding;
    private RepoQuickAdapter adapter;

    private MainViewModel mainViewModel;

    private final Map<String, ScrollState> scrollPositionMap = Maps.newHashMap();
    private final Map<String, Long> pathLoadTimeMap = new LinkedHashMap<>(PATH_LOAD_TIME_CACHE_MAX_SIZE, 0.75f, true) {
        @Override
        protected boolean removeEldestEntry(Entry<String, Long> eldest) {
            return size() > PATH_LOAD_TIME_CACHE_MAX_SIZE;
        }
    };
    private AppCompatActivity activity;
    private ActionMode actionMode;
    private int lastKnownOrientation = Configuration.ORIENTATION_UNDEFINED;
    private long lastVisibleElapsedRealtime;

    //result launcher
    private ActivityResultLauncher<String> cameraPermissionLauncher;
    private ActivityResultLauncher<String[]> singleFileAndImageChooseLauncher;
    private ActivityResultLauncher<String[]> multiFileAndImageChooserLauncher;
    private ActivityResultLauncher<Uri> takePhotoLauncher;
    private ActivityResultLauncher<Uri> takeVideoLauncher;
    private ActivityResultLauncher<Intent> fileActivityLauncher;
    private ActivityResultLauncher<Intent> saveAsLauncher;
    private ActivityResultLauncher<Intent> imagePreviewActivityLauncher;
    private ActivityResultLauncher<Intent> copyMoveLauncher;
    private BottomSheetMenuManager bottomSheetMenuManager;
    private String curObjKey;

    public static RepoQuickFragment newInstance() {
        Bundle args = new Bundle();
        RepoQuickFragment fragment = new RepoQuickFragment();
        fragment.setArguments(args);
        return fragment;
    }

    @Override
    public void onSaveInstanceState(@NonNull Bundle outState) {
        super.onSaveInstanceState(outState);
    }

    @Override
    public void onAttach(@NonNull Context context) {
        super.onAttach(context);
        activity = (AppCompatActivity) context;
        lastKnownOrientation = context.getResources().getConfiguration().orientation;
    }

    @Override
    public void onConfigurationChanged(@NonNull Configuration newConfig) {
        super.onConfigurationChanged(newConfig);

        if (lastKnownOrientation != newConfig.orientation) {
            boolean hasActiveSelection = adapter != null && adapter.isOnActionMode();
            boolean isMenuShowing = bottomSheetMenuManager != null
                    && bottomSheetMenuManager.isShowing();
            if (isMenuShowing || actionMode != null || hasActiveSelection) {
                removeFloatingView();
                closeActionMode();
            }
            lastKnownOrientation = newConfig.orientation;
        } else if (actionMode != null && activity != null) {
            activity.getWindow().getDecorView().post(this::constrainActionModeBarToContent);
        }
    }

    @Override
    public void onDetach() {
        super.onDetach();

        removeFloatingView();
        closeActionMode();
    }

    @Override
    public void onCreate(@Nullable Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);

        mainViewModel = new ViewModelProvider(requireActivity()).get(MainViewModel.class);

        bottomSheetMenuManager = new BottomSheetMenuManager(requireActivity(), new OnBottomSheetItemClickListener() {
            @Override
            public void onItemClick(MenuItem item) {
                onBottomSheetItemClick(item);
            }
        });
        registerResultLauncher();
    }

    @Override
    public View onCreateView(@NonNull LayoutInflater inflater, @Nullable ViewGroup container, @Nullable Bundle savedInstanceState) {
        binding = LayoutFastRvBinding.inflate(inflater, container, false);
        binding.swipeRefreshLayout.setSaveEnabled(false);
        binding.swipeRefreshLayout.setSaveFromParentEnabled(false);

        binding.swipeRefreshLayout.setOnRefreshListener(() -> {
            removeScrolledPosition();
            loadData(RefreshStatusEnum.ONLY_REMOTE, false);
        });

        return binding.getRoot();
    }

    @Override
    public void onViewCreated(@NonNull View view, @Nullable Bundle savedInstanceState) {
        super.onViewCreated(view, savedInstanceState);

        //
        requireActivity().getOnBackPressedDispatcher().addCallback(getViewLifecycleOwner(), _onBackPressedCallback);

        onCreateMenuHost();

        initRv();

        initAdapter();

        initViewModel();

        resetRvPadding();

        //
        enableBackDispatcher(canGoBack());

        loadData(RefreshStatusEnum.LOCAL_THEN_REMOTE, true);
    }

    private void enableBackDispatcher(boolean enableBack) {
        _onBackPressedCallback.setEnabled(enableBack);
    }

    private final OnBackPressedCallback _onBackPressedCallback = new OnBackPressedCallback(true) {
        @Override
        public void handleOnBackPressed() {
            backTo();
        }
    };

    @Override
    public void onOtherResume() {
        super.onOtherResume();

        if (hasBeenBackgroundedLongEnough()) {
            loadData(RefreshStatusEnum.ONLY_REMOTE, false);
        } else {
//            loadData(RefreshStatusEnum.ONLY_LOCAL, false);
        }
        lastVisibleElapsedRealtime = SystemClock.elapsedRealtime();
    }

    @Override
    public void onPause() {
        lastVisibleElapsedRealtime = SystemClock.elapsedRealtime();
        super.onPause();
    }

    private boolean hasBeenBackgroundedLongEnough() {
        return lastVisibleElapsedRealtime > 0
                && SystemClock.elapsedRealtime() - lastVisibleElapsedRealtime >= RESUME_REMOTE_REFRESH_INTERVAL_MS;
    }

    private StickyItemDecoration decoration;

    public StickyItemDecoration getDecoration() {
        if (decoration != null) {
            return decoration;
        }

        decoration = new StickyItemDecoration.Builder()
                .itemType(AbsLayoutItemType.GROUP_ITEM)
                .invisibleOriginItemWhenStickyItemShowing(false)
                .disabledScrollUpStickyItem(false)
                .showInContainer(binding.stickyContainer)
                .build();
        return decoration;
    }

    private void initRv() {
        binding.rv.setSaveEnabled(false);
        binding.rv.setSaveFromParentEnabled(false);
        binding.rv.addItemDecoration(getDecoration());
        binding.rv.addOnScrollListener(new RecyclerView.OnScrollListener() {
            @Override
            public void onScrollStateChanged(@NonNull RecyclerView recyclerView, int newState) {
                super.onScrollStateChanged(recyclerView, newState);
                if (RecyclerView.SCROLL_STATE_IDLE == newState) {
                    saveScrollPosition();
                }
            }
        });

        //layout manager
        binding.rv.setLayoutManager(getGridLayoutManager());

        binding.rv.setPadding(0, 0, 0, Constants.DP.DP_32);
        binding.rv.setClipToPadding(false);
        installAdaptiveSpan();
    }

    /**
     * to restore the state of Menu
     */
    private final HashMap<String, Boolean> menuIdState = new HashMap<>();

    public void onCreateMenuHost() {
        MenuHost menuHost = requireActivity();
        menuHost.addMenuProvider(mp, getViewLifecycleOwner(), Lifecycle.State.RESUMED);
    }

    @Override
    public void onDestroy() {
        super.onDestroy();

        closeMenuHost();
    }

    private void closeMenuHost() {
        MenuHost menuHost = requireActivity();
        menuHost.removeMenuProvider(mp);
    }

    private void collapseSearchView(boolean isCollapse) {
        if (searchMenuItem == null) {
            return;
        }

        if (isCollapse) {
            searchMenuItem.collapseActionView();
        } else {
            searchMenuItem.expandActionView();
        }

    }

    private MenuItem searchMenuItem, sortMenuItem;
    private boolean sortPopupShowing;
    private final MenuProvider mp = new MenuProvider() {
        @Override
        public void onCreateMenu(@NonNull Menu menu, @NonNull MenuInflater menuInflater) {
            menuInflater.inflate(R.menu.fragment_browser_menu, menu);

            //search item
            searchMenuItem = menu.findItem(R.id.menu_action_search);
            Optional<ServerInfo> serverInfoOp = checkServerInfo();
            if (serverInfoOp.isEmpty()) {
                searchMenuItem.setVisible(false);
            } else if (serverInfoOp.get().isProEdition() && !serverInfoOp.get().isEnableSearch()) {
                searchMenuItem.setVisible(false);
            } else if (serverInfoOp.get().isProEdition() && serverInfoOp.get().isEnableSearch()) {
                //search view
                final SearchView searchView = new SearchView(requireContext());
                searchView.setSaveEnabled(false);
                searchView.setSaveFromParentEnabled(false);
                searchView.setSubmitButtonEnabled(false);
                if (GlobalNavContext.getCurrentNavContext().inRepo()) {
                    searchView.setQueryHint(getString(R.string.search_in_this_library));
                } else {
                    searchView.setQueryHint(getString(R.string.search_menu_item));
                }
                searchView.setOnQueryTextListener(new SearchView.OnQueryTextListener() {
                    @Override
                    public boolean onQueryTextSubmit(String query) {
                        return false;
                    }

                    @Override
                    public boolean onQueryTextChange(String newText) {
                        if (TextUtils.isEmpty(newText)) {
                            clearSearchResults();
                            return true;
                        }
                        searchView.postDelayed(new Runnable() {
                            @Override
                            public void run() {
                                search(newText, true);
                            }
                        }, 500);
                        return false;
                    }
                });

                searchMenuItem.collapseActionView();
                searchMenuItem.setActionView(searchView);
                if (searchMenuItem.getActionView() != null) {
                    searchMenuItem.getActionView().setSaveEnabled(false);
                    searchMenuItem.getActionView().setSaveFromParentEnabled(false);
                }
                searchMenuItem.setOnActionExpandListener(new MenuItem.OnActionExpandListener() {
                    @Override
                    public boolean onMenuItemActionExpand(@NonNull MenuItem item) {
                        onMenuItemExpand(menu, item);
                        return true;
                    }

                    @Override
                    public boolean onMenuItemActionCollapse(@NonNull MenuItem item) {
                        onMenuItemCollapse(menu, item);
                        return true;
                    }
                });
            } else if (!serverInfoOp.get().isProEdition()) {
                if (GlobalNavContext.getCurrentNavContext().inRepo()) {
                    final SearchView searchView = new SearchView(requireContext());
                    searchView.setSaveEnabled(false);
                    searchView.setSaveFromParentEnabled(false);
                    searchView.setSubmitButtonEnabled(false);
                    searchView.setQueryHint(getString(R.string.search_in_this_library));
                    searchView.setOnQueryTextListener(new SearchView.OnQueryTextListener() {
                        @Override
                        public boolean onQueryTextSubmit(String query) {
                            return false;
                        }

                        @Override
                        public boolean onQueryTextChange(String newText) {
                            if (TextUtils.isEmpty(newText)) {
                                clearSearchResults();
                                return true;
                            }
                            searchView.postDelayed(new Runnable() {
                                @Override
                                public void run() {
                                    search(newText, false);
                                }
                            }, 500);
                            return false;
                        }
                    });

                    searchMenuItem.setVisible(true);
                    searchMenuItem.collapseActionView();
                    searchMenuItem.setActionView(searchView);
                    if (searchMenuItem.getActionView() != null) {
                        searchMenuItem.getActionView().setSaveEnabled(false);
                        searchMenuItem.getActionView().setSaveFromParentEnabled(false);
                    }
                    searchMenuItem.setOnActionExpandListener(new MenuItem.OnActionExpandListener() {
                        @Override
                        public boolean onMenuItemActionExpand(@NonNull MenuItem item) {
                            onMenuItemExpand(menu, item);
                            return true;
                        }

                        @Override
                        public boolean onMenuItemActionCollapse(@NonNull MenuItem item) {
                            onMenuItemCollapse(menu, item);
                            return true;
                        }
                    });
                } else {
                    searchMenuItem.setVisible(false);
                    searchMenuItem.collapseActionView();
                }
            } else {
                searchMenuItem.setVisible(false);
            }

            //sort pop view
            sortMenuItem = menu.findItem(R.id.menu_action_sort);
            sortMenuItem.setActionView(R.layout.menu_view_sort);
            if (sortMenuItem.getActionView() != null) {
                sortMenuItem.getActionView().setOnClickListener(v -> {
                    showCustomMenuView(v);
                });
            }

        }

        @Override
        public void onPrepareMenu(@NonNull Menu menu) {
            MenuProvider.super.onPrepareMenu(menu);

            if (GlobalNavContext.getCurrentNavContext().inRepo()) {
                menu.findItem(R.id.create_repo).setVisible(false);
                menu.findItem(R.id.create_file).setVisible(true);
                menu.findItem(R.id.create_folder).setVisible(true);
                menu.findItem(R.id.upload_file).setVisible(true);
                menu.findItem(R.id.take_photo).setVisible(true);
                checkCurrentPathHasWritePermission(new java.util.function.Consumer<Boolean>() {
                    @Override
                    public void accept(Boolean aBoolean) {
                        menu.findItem(R.id.create_file).setEnabled(aBoolean);
                        menu.findItem(R.id.create_folder).setEnabled(aBoolean);
                        menu.findItem(R.id.upload_file).setEnabled(aBoolean);
                        menu.findItem(R.id.take_photo).setEnabled(aBoolean);
                    }
                });
            } else {
                menu.findItem(R.id.create_repo).setVisible(true);
                menu.findItem(R.id.create_file).setVisible(false);
                menu.findItem(R.id.create_folder).setVisible(false);
                menu.findItem(R.id.upload_file).setVisible(false);
                menu.findItem(R.id.take_photo).setVisible(false);
            }
        }

        @Override
        public boolean onMenuItemSelected(@NonNull MenuItem menuItem) {
            // The search item needs no handling here: AppCompat expands a collapse-action-view
            // item itself after dispatching the click. Expanding it here as well would invoke
            // the expand listener twice and overwrite the cached menu visibility state.
            if (menuItem.getItemId() == R.id.menu_action_sort) {
                if (sortMenuItem != null && sortMenuItem.getActionView() != null) {
                    showCustomMenuView(sortMenuItem.getActionView());
                }
            } else if (menuItem.getItemId() == R.id.create_repo) {
                showNewRepoDialog();
            } else if (menuItem.getItemId() == R.id.create_file) {
                showNewFileDialog();
            } else if (menuItem.getItemId() == R.id.create_folder) {
                showNewDirDialog();
            } else if (menuItem.getItemId() == R.id.upload_file) {
                pickFile();
            } else if (menuItem.getItemId() == R.id.take_photo) {
                takePhoto();
            } else if (menuItem.getItemId() == R.id.select) {
                startOrUpdateContextualActionBar();
            } else if (menuItem.getItemId() == android.R.id.home) {
                backTo();
            }
            return true;
        }
    };

    public void onMenuItemExpand(Menu menu, MenuItem item) {
        if (menu == null) {
            return;
        }
        if (item != null && item.isActionViewExpanded()) {
            // The expand callback may be delivered again after the menu items have already
            // been hidden. Only the first callback sees the resting state; caching again
            // would store the hidden state and leave the toolbar empty after collapsing.
            return;
        }
        binding.stickyContainer.setVisibility(View.GONE);

        // cache item state
        setMenuVisibleStateById("search", menu.findItem(R.id.menu_action_search).isVisible());
        setMenuVisibleStateById("sort_group", menu.findItem(R.id.menu_action_sort).isVisible());
        setMenuVisibleStateById("create_repo", menu.findItem(R.id.create_repo).isVisible());
        setMenuVisibleStateById("create_file", menu.findItem(R.id.create_file).isVisible());
        setMenuVisibleStateById("create_folder", menu.findItem(R.id.create_folder).isVisible());
        setMenuVisibleStateById("upload_file", menu.findItem(R.id.upload_file).isVisible());
        setMenuVisibleStateById("take_photo", menu.findItem(R.id.take_photo).isVisible());
        setMenuVisibleStateById("select", menu.findItem(R.id.select).isVisible());

        // hide item
        visibleMenuById(menu, R.id.menu_action_search, false);
        visibleMenuById(menu, R.id.menu_action_sort, false);
        visibleMenuById(menu, R.id.create_repo, false);
        visibleMenuById(menu, R.id.create_file, false);
        visibleMenuById(menu, R.id.create_folder, false);
        visibleMenuById(menu, R.id.upload_file, false);
        visibleMenuById(menu, R.id.take_photo, false);
        visibleMenuById(menu, R.id.select, false);

    }

    public void onMenuItemCollapse(Menu menu, MenuItem item) {
        if (menu == null) {
            return;
        }
        binding.stickyContainer.setVisibility(View.VISIBLE);

        binding.getRoot().post(new Runnable() {
            @Override
            public void run() {
                visibleMenuById(menu, R.id.menu_action_search, "search");
                visibleMenuById(menu, R.id.menu_action_sort, "sort_group");
                visibleMenuById(menu, R.id.create_repo, "create_repo");
                visibleMenuById(menu, R.id.create_file, "create_file");
                visibleMenuById(menu, R.id.create_folder, "create_folder");
                visibleMenuById(menu, R.id.upload_file, "upload_file");
                visibleMenuById(menu, R.id.take_photo, "take_photo");
                visibleMenuById(menu, R.id.select, "select");
            }
        });

        adapter.notifySearchDataChanged(false, null);
    }

    private boolean getMenuVisibleStateById(String id) {
        Boolean b = menuIdState.getOrDefault(id, true);
        if (b == null) {
            return false;
        }
        return b;
    }

    private void visibleMenuById(Menu menu, int id, String menuName) {
        visibleMenuById(menu, id, getMenuVisibleStateById(menuName));
    }

    private void visibleMenuById(Menu menu, int id, boolean visible) {
        MenuItem item = menu.findItem(id);
        if (item == null) {
            return;
        }

        item.setVisible(visible);
    }

    private void clearSearchResults() {
        adapter.notifySearchDataChanged(false, null);
    }

    private void setMenuVisibleStateById(String id, boolean visible) {
        menuIdState.put(id, visible);
    }

    /**
     * @return 0: is pro edition, 1: is search enable
     */
    private Optional<ServerInfo> checkServerInfo() {
        ServerInfo serverInfo = SupportAccountManager.getInstance().getCurrentServerInfo();
        return Optional.of(serverInfo);
    }

    private void showCustomMenuView(View anchorView) {
        if (sortPopupShowing || anchorView == null) {
            return;
        }

        ViewSortPopupWindow popupWindow = new ViewSortPopupWindow(requireContext(), GlobalNavContext.getCurrentNavContext());
        sortPopupShowing = true;
        popupWindow.setOnDismissListener(() -> sortPopupShowing = false);
        int x = -popupWindow.getW() / 2;
        popupWindow.showAsDropDown(anchorView, x, Constants.DP.DP_8);
    }

    private int SPAN_COUNT = 1;
    private boolean layoutInRepo;
    private int lastSpanWidth;

    private GridLayoutManager getGridLayoutManager() {
        FileViewType fileViewType = Settings.FILE_LIST_VIEW_TYPE.queryValue();
        layoutInRepo = GlobalNavContext.getCurrentNavContext().inRepo();
        int widthPx = getContentWidth();
        RepoGridLayoutManager gridLayoutManager = new RepoGridLayoutManager(
                requireContext(), layoutInRepo, fileViewType, widthPx,
                () -> adapter == null ? Collections.emptyList() : adapter.getItems());
        SPAN_COUNT = gridLayoutManager.getSpanCount();
        lastSpanWidth = widthPx;
        return gridLayoutManager;
    }

    private int getContentWidth() {
        return Math.max(0, binding.rv.getWidth()
                - binding.rv.getPaddingLeft() - binding.rv.getPaddingRight());
    }

    private void installAdaptiveSpan() {
        binding.rv.addOnLayoutChangeListener((v, left, top, right, bottom,
                                              oldLeft, oldTop, oldRight, oldBottom) -> {
            int widthPx = getContentWidth();
            if (widthPx <= 0 || widthPx == lastSpanWidth) {
                return;
            }
            lastSpanWidth = widthPx;
            binding.rv.post(() -> applyAdaptiveSpan(widthPx));
        });
    }

    private void applyAdaptiveSpan(int widthPx) {
        if (!(binding.rv.getLayoutManager() instanceof RepoGridLayoutManager)) {
            return;
        }

        RepoGridLayoutManager layoutManager =
                (RepoGridLayoutManager) binding.rv.getLayoutManager();
        boolean inRepo = GlobalNavContext.getCurrentNavContext().inRepo();
        FileViewType fileViewType = Settings.FILE_LIST_VIEW_TYPE.queryValue();

        int anchorPosition = layoutManager.findFirstVisibleItemPosition();
        View anchorView = anchorPosition == RecyclerView.NO_POSITION
                ? null : layoutManager.findViewByPosition(anchorPosition);
        int anchorOffset = anchorView == null
                ? 0 : anchorView.getTop() - binding.rv.getPaddingTop();

        boolean changed = layoutManager.updateLayoutConfig(inRepo, fileViewType, widthPx);
        SPAN_COUNT = layoutManager.getSpanCount();

        if (changed && anchorPosition != RecyclerView.NO_POSITION) {
            layoutManager.scrollToPositionWithOffset(anchorPosition, anchorOffset);
        }
    }

    private void initAdapter() {
        adapter = new RepoQuickAdapter();
        adapter.setServerUrl(getCurrentAccount().getServer());

        lastViewType = Settings.FILE_LIST_VIEW_TYPE.queryValue();
        adapter.setFileViewType(lastViewType);

        adapter.setOnItemClickListener((baseQuickAdapter, view, i) -> {
            if (i >= adapter.getItemCount()) {
                return;
            }

            BaseModel baseModel = adapter.getItems().get(i);
            if (baseModel instanceof GroupItemModel groupItemModel) {
                groupItemModel.is_expanded = !groupItemModel.is_expanded;
                adapter.set(i, groupItemModel);

                expandRepoItem(groupItemModel, i);
                return;
            }


            if (adapter.isOnActionMode()) {
                // toggle item state
                toggleAdapterItemSelectedState(i);

                // update bar title
                startOrUpdateContextualActionBar();

                showBottomSheetWindow();
                return;
            }

            navTo(baseModel);
        });

        adapter.setOnItemLongClickListener((baseQuickAdapter, view, i) -> {
            if (i >= adapter.getItemCount()) {
                return true;
            }

            BaseModel baseModel = adapter.getItems().get(i);
            if (baseModel instanceof GroupItemModel) {
                return true;
            } else if (baseModel instanceof Account) {
                return true;
            }

            if (baseModel instanceof RepoModel) {
                curObjKey = ObjKey.REPO;
            } else if (baseModel instanceof DirentModel) {
                curObjKey = ObjKey.DIRENT;
            } else if (baseModel instanceof SearchModel) {
                curObjKey = ObjKey.SEARCH;
            }

            //return
            if (adapter.isOnActionMode()) {
                return true;
            }

            // keyboard
            KeyboardUtils.hideSoftInput(requireActivity());

            adapter.setOnActionMode(true);

            //toggle this item
            toggleAdapterItemSelectedState(i);

            if (baseModel instanceof SearchModel) {
                startOrUpdateContextualActionBar(false);
            } else {
                startOrUpdateContextualActionBar();
            }


            return true;
        });

        binding.rv.setAdapter(adapter);
    }

    private final Map<String, Boolean> _groupExpandMap = new HashMap<>();

    private void expandRepoItem(GroupItemModel groupItemModel, int position) {
        if (groupItemModel.is_expanded) {
            adapter.addAll(position + 1, groupItemModel.getRepoList());
        } else {
            adapter.removeAtRange(new IntRange(position + 1, position + groupItemModel.getRepoList().size()));
        }

        _groupExpandMap.put(groupItemModel.title, groupItemModel.is_expanded);
    }

    private void initViewModel() {
        getViewModel().getRefreshLiveData().observe(getViewLifecycleOwner(), new Observer<Boolean>() {
            @Override
            public void onChanged(Boolean aBoolean) {
                binding.swipeRefreshLayout.setRefreshing(aBoolean);
            }
        });

        getViewModel().getSecondRefreshLiveData().observe(getViewLifecycleOwner(), new Observer<Boolean>() {
            @Override
            public void onChanged(Boolean aBoolean) {
                showLoadingDialog(aBoolean);
            }
        });

        getViewModel().getShowLoadingDialogLiveData().observe(getViewLifecycleOwner(), new Observer<Boolean>() {
            @Override
            public void onChanged(Boolean aBoolean) {
                showLoadingDialog(aBoolean);
            }
        });

        getViewModel().getSeafExceptionLiveData().observe(getViewLifecycleOwner(), this::showErrorView);

        getViewModel().getStarredLiveData().observe(getViewLifecycleOwner(), aBoolean -> {

            closeActionMode();

            if (aBoolean) {
                loadData(RefreshStatusEnum.ONLY_REMOTE, false);

                // notify starred list need to change
                Bundle bundle = new Bundle();
                bundle.putBoolean(StarredQuickFragment.class.getSimpleName(), true);
                BusHelper.getCustomBundleObserver().post(bundle);
            }

        });

        getViewModel().getShowEmptyViewLiveData().observe(getViewLifecycleOwner(), new Observer<Boolean>() {
            @Override
            public void onChanged(Boolean aBoolean) {
                if (aBoolean) {
                    showEmptyView();
                } else {
                    disableErrorView();
                }
            }
        });
        getViewModel().getObjListLiveData().observe(getViewLifecycleOwner(), new Observer<List<BaseModel>>() {
            @Override
            public void onChanged(List<BaseModel> models) {
                //
                notifyDataChanged(models);

                restoreScrollPosition();
            }
        });

        getViewModel().getFileDetailLiveData().observe(getViewLifecycleOwner(), new Observer<Pair<DirentModel, FileProfileConfigModel>>() {
            @Override
            public void onChanged(Pair<DirentModel, FileProfileConfigModel> p) {
                boolean canNotEdit = p.first.is_freezed || p.first.is_locked || !p.first.hasWritePermission();
                FileProfileDialog dialog = FileProfileDialog.newInstance(p.second, canNotEdit);
                dialog.show(getChildFragmentManager(), FileProfileDialog.class.getSimpleName());
            }
        });

        mainViewModel.getOnForceRefreshRepoListLiveData().observe(getViewLifecycleOwner(), aBoolean -> {
            loadData(RefreshStatusEnum.ONLY_REMOTE, false);
        });

        getViewModel().getSearchListLiveData().observe(getViewLifecycleOwner(), new Observer<List<SearchModel>>() {
            @Override
            public void onChanged(List<SearchModel> searchModels) {
                notifySearchData(searchModels);
            }
        });

        Settings.FILE_LIST_VIEW_TYPE.observe(getViewLifecycleOwner(), new Observer<FileViewType>() {
            @Override
            public void onChanged(FileViewType fileViewType) {
                switchRecyclerViewLayout(fileViewType);
            }
        });

        Settings.FILE_LIST_SORT_BY.observe(getViewLifecycleOwner(), new Observer<SortBy>() {
            @Override
            public void onChanged(SortBy sortBy) {
                loadData(RefreshStatusEnum.ONLY_LOCAL, false);
            }
        });

        Settings.FILE_LIST_SORT_ASCENDING.observe(getViewLifecycleOwner(), new Observer<Boolean>() {
            @Override
            public void onChanged(Boolean aBoolean) {
                loadData(RefreshStatusEnum.ONLY_LOCAL, false);
            }
        });

        Settings.FILE_LIST_SORT_FOLDER_FIRST.observe(getViewLifecycleOwner(), new Observer<Boolean>() {
            @Override
            public void onChanged(Boolean aBoolean) {
                loadData(RefreshStatusEnum.ONLY_LOCAL, false);
            }
        });

        BusHelper.getTransferProgressObserver().observe(getViewLifecycleOwner(), new Observer<Bundle>() {
            @Override
            public void onChanged(Bundle bundle) {
                doBusWork(bundle);
            }
        });

        BusHelper.getNavContextObserver().observe(getViewLifecycleOwner(), new Observer<NavContext>() {
            @Override
            public void onChanged(NavContext navContext) {
                resetRvPadding();

                enableBackDispatcher(canGoBack());
            }
        });
    }


    private void resetRvPadding() {
        if (GlobalNavContext.getCurrentNavContext().inRepo()) {
            int paddingTop = binding.rv.getPaddingTop();
            int paddingBottom = binding.rv.getPaddingBottom();
            if (paddingTop == 0 || paddingBottom == PADDING_128) {
                binding.rv.setPadding(0, Constants.DP.DP_16, 0, Constants.DP.DP_32);
                binding.rv.setClipToPadding(false);
            }
        } else {
            int p = binding.rv.getPaddingTop();
            if (p != 0) {
                binding.rv.setPadding(0, 0, 0, Constants.DP.DP_32);
                binding.rv.setClipToPadding(false);
            }
        }
    }

    private void doBusWork(Bundle map) {
        String dataSource = map.getString(TransferWorker.KEY_DATA_SOURCE);
        String statusEvent = map.getString(TransferWorker.KEY_DATA_STATUS);
        String result = map.getString(TransferWorker.KEY_DATA_RESULT);
        String transferId = map.getString(TransferWorker.KEY_TRANSFER_ID);
        int transferCount = map.getInt(TransferWorker.KEY_TRANSFER_COUNT);

        SLogs.d(TAG, "on event: " + statusEvent, "dataSource: " + dataSource, "total count:" + transferCount);

        if (TextUtils.equals(statusEvent, TransferEvent.EVENT_SCANNING)) {

        } else if (TextUtils.equals(statusEvent, TransferEvent.EVENT_SCAN_COMPLETE)) {

        } else if (TextUtils.equals(statusEvent, TransferEvent.EVENT_FILE_IN_TRANSFER)) {

        } else if (TextUtils.equals(statusEvent, TransferEvent.EVENT_FILE_TRANSFER_FAILED)) {

        } else if (TextUtils.equals(statusEvent, TransferEvent.EVENT_FILE_TRANSFER_SUCCESS)) {

        } else if (TextUtils.equals(statusEvent, TransferEvent.EVENT_TRANSFER_TASK_COMPLETE)) {
            if (transferCount > 0) {
                loadData(RefreshStatusEnum.ONLY_REMOTE, false);
            }
        } else if (TextUtils.equals(statusEvent, TransferEvent.EVENT_TRANSFER_TASK_CANCELLED)) {

//            if (FeatureDataSource.ALBUM_BACKUP.name().equals(dataSource) || FeatureDataSource.FOLDER_BACKUP.name().equals(dataSource)) {
//                Toasts.show(R.string.upload_cancelled);
//            } else if (FeatureDataSource.DOWNLOAD.name().equals(dataSource)) {
//                Toasts.show(R.string.download_cancelled);
//            }

            loadData(RefreshStatusEnum.ONLY_REMOTE, false);
        }
    }

    private void showBottomSheetWindow() {
        List<BaseModel> selected = adapter.getSelectedList();
        bottomSheetMenuManager.showMenu(getCurrentAccount().getSignature(), curObjKey, selected);
    }

    private void removeFloatingView() {
        curObjKey = null;
        bottomSheetMenuManager.dismiss();
    }

    private void onBottomSheetItemClick(MenuItem item) {
        if (item == null) {
            return;
        }

        List<BaseModel> selectedList = adapter.getSelectedList();

        if (item.getItemId() == R.id.star) {
            getViewModel().multiStarOrNot(selectedList, true);
        } else if (item.getItemId() == R.id.unstar) {
            getViewModel().multiStarOrNot(selectedList, false);
        } else if (item.getItemId() == R.id.rename) {
            rename(selectedList);
        } else if (item.getItemId() == R.id.move) {
            RepoModel repoModel = GlobalNavContext.getCurrentNavContext().getRepoModel();
            if (repoModel == null) {
                Toasts.show(R.string.op_unable_to_with_exception);
                closeActionMode();
                return;
            }
            String parent_dir = GlobalNavContext.getCurrentNavContext().getNavPath();

            move(repoModel.repo_id, repoModel.repo_name, parent_dir, selectedList);
        } else if (item.getItemId() == R.id.copy) {
            RepoModel repoModel = GlobalNavContext.getCurrentNavContext().getRepoModel();
            if (repoModel == null) {
                Toasts.show(R.string.op_unable_to_with_exception);
                closeActionMode();
                return;
            }

            String parent_dir = GlobalNavContext.getCurrentNavContext().getNavPath();

            copy(repoModel.repo_id, repoModel.repo_name, parent_dir, selectedList);
        } else if (item.getItemId() == R.id.delete) {
            if (!GlobalNavContext.getCurrentNavContext().inRepo()) {
                deleteRepo(selectedList);
            } else {
                deleteDirents(selectedList);
            }
        } else if (item.getItemId() == R.id.upload) {
            reUploadFile(selectedList, true);
        } else if (item.getItemId() == R.id.download) {
            download(selectedList);
        } else if (item.getItemId() == R.id.share) {
            showShareDialog(selectedList);
        } else if (item.getItemId() == R.id.export) {
            exportFile(selectedList);
        } else if (item.getItemId() == R.id.open_with) {
            openWith(selectedList);
        } else if (item.getItemId() == R.id.save_as) {
            onSaveAs(selectedList);
        } else if (item.getItemId() == R.id.profile) {
            showFileProfileDialog(selectedList);
        } else if (item.getItemId() == R.id.leave_share) {
            showLeaveShareDialog(selectedList);
        }
    }

    private void onShowActionMode(ActionModeCallbackType actionModeType) {

        if (actionModeType == ActionModeCallbackType.CREATE) {
            if (GlobalNavContext.getCurrentNavContext().inRepo()) {
                binding.rv.setPadding(0, Constants.DP.DP_16, 0, PADDING_128);
            } else {
                binding.rv.setPadding(0, 0, 0, PADDING_128);
            }
        } else if (actionModeType == ActionModeCallbackType.DESTROY) {
            resetRvPadding();
        }

        if (actionModeType == ActionModeCallbackType.CREATE || actionModeType == ActionModeCallbackType.SELECT_ALL) {
            if (!adapter.isOnActionMode()) {
                adapter.setOnActionMode(true);
            }

            showBottomSheetWindow();
        } else if (actionModeType == ActionModeCallbackType.SELECT_NONE) {
            //
            showBottomSheetWindow();
        } else if (actionModeType == ActionModeCallbackType.DESTROY) {
            removeFloatingView();
            closeActionMode();
        } else {
            removeFloatingView();
            closeActionMode();
        }
    }


    private FileViewType lastViewType;

    private void switchRecyclerViewLayout(FileViewType newViewType) {
        if (newViewType == lastViewType) {
            return;
        }

        if (FileViewType.GALLERY != lastViewType && newViewType != FileViewType.GALLERY) {
        } else {
            adapter.notifyDataChanged(null);
        }

        if (binding.rv.getLayoutManager() instanceof RepoGridLayoutManager) {
            RepoGridLayoutManager layoutManager =
                    (RepoGridLayoutManager) binding.rv.getLayoutManager();
            layoutManager.updateLayoutConfig(
                    GlobalNavContext.getCurrentNavContext().inRepo(),
                    newViewType,
                    getContentWidth());
            SPAN_COUNT = layoutManager.getSpanCount();
        }

        adapter.setFileViewType(newViewType);

        if (FileViewType.GALLERY != lastViewType && newViewType != FileViewType.GALLERY) {
            adapter.notifyItemRangeChanged(0, adapter.getItemCount());
        } else {
            loadData(RefreshStatusEnum.ONLY_LOCAL, false);
        }

        //If SPAN_COUNT is updated, then the data in the ScrollPosition is meaningless
        removeScrolledPositionExcludeRoot();

        lastViewType = newViewType;
    }

    public void loadData(RefreshStatusEnum refreshStatus, boolean isBlank) {
        NavContext navContext = GlobalNavContext.getCurrentNavContext();
        String requestedPathKey = getPathCacheKey(navContext);
        Runnable onRemoteLoadSuccess = refreshStatus == RefreshStatusEnum.ONLY_LOCAL
                ? null
                : () -> markRemoteLoadSuccess(requestedPathKey);

        if (navContext.inRepo()) {
            RepoModel repoModel = navContext.getRepoModel();
            if (repoModel == null) {
                getViewModel().loadData(navContext, refreshStatus, isBlank, onRemoteLoadSuccess, () -> isCurrentPath(requestedPathKey));
            } else {
                decryptRepo(repoModel, repoDecryptResult -> {
                    if (!isCurrentPath(requestedPathKey)) {
                        return;
                    }

                    if (repoDecryptResult) {
                        getViewModel().loadData(navContext, refreshStatus, isBlank, onRemoteLoadSuccess, () -> isCurrentPath(requestedPathKey));
                    } else {
                        // Return to the home list only if the requested path is still current.
                        GlobalNavContext.popAll();
                        NavContext rootNavContext = GlobalNavContext.getCurrentNavContext();
                        String rootPathKey = getPathCacheKey(rootNavContext);
                        Runnable rootOnRemoteLoadSuccess = refreshStatus == RefreshStatusEnum.ONLY_LOCAL
                                ? null
                                : () -> markRemoteLoadSuccess(rootPathKey);
                        getViewModel().loadData(rootNavContext, refreshStatus, isBlank, rootOnRemoteLoadSuccess, () -> isCurrentPath(rootPathKey));
                    }
                });
            }
        } else {
            getViewModel().loadData(navContext, refreshStatus, isBlank, onRemoteLoadSuccess, () -> isCurrentPath(requestedPathKey));
        }
    }

    private void notifyDataChanged(List<BaseModel> models) {
        if (layoutInRepo != GlobalNavContext.getCurrentNavContext().inRepo()) {
            // File grids and full-width library rows have different span geometry.
            // Discard pre-layout state from the previous screen before applying its diff.
            binding.rv.stopScroll();
            if (binding.rv.getItemAnimator() != null) {
                binding.rv.getItemAnimator().endAnimations();
            }
            binding.rv.setLayoutManager(getGridLayoutManager());
        }
        if (CollectionUtils.isEmpty(models)) {
            adapter.notifyDataChanged(models);
        } else {
            adapter.notifyDataChanged(checkListByGroup(models));
        }
    }

    private void decryptRepo(RepoModel repoModel, androidx.core.util.Consumer<Boolean> consumer) {
        getViewModel().decryptRepo(repoModel, new Consumer<RepoDecryptResult>() {
            @Override
            public void accept(RepoDecryptResult repoDecryptResult) {
                if (RepoDecryptResult.SUCCESS == repoDecryptResult) {
                    if (consumer != null) {
                        consumer.accept(true);
                    }

                } else if (RepoDecryptResult.NEED_PASSWORD == repoDecryptResult || RepoDecryptResult.PASSWORD_EXPIRED == repoDecryptResult) {
                    showPasswordDialog(repoModel, new OnResultListener<RepoModel>() {
                        @Override
                        public void onResultData(RepoModel repoModel) {
                            if (consumer != null) {
                                consumer.accept(repoModel != null);
                            }
                        }
                    });
                } else { //failed
                    if (consumer != null) {
                        consumer.accept(false);
                    }
                }
            }
        });
    }

    private void showPasswordDialog(RepoModel repoModel, OnResultListener<RepoModel> onResultListener) {
        BottomSheetPasswordDialogFragment passwordDialogFragment = BottomSheetPasswordDialogFragment.newInstance(getCurrentAccount(), repoModel.repo_id, repoModel.repo_name);
        passwordDialogFragment.setResultListener(new OnResultListener<RepoModel>() {
            @Override
            public void onResultData(RepoModel repoModel) {
                if (onResultListener != null) {
                    onResultListener.onResultData(repoModel);
                }
            }
        });
        passwordDialogFragment.show(getChildFragmentManager(), BottomSheetPasswordDialogFragment.class.getSimpleName());
    }


    private List<BaseModel> checkListByGroup(List<BaseModel> models) {
        List<BaseModel> newList = new ArrayList<>();
        GroupItemModel lastGroup = null;
        for (BaseModel model : models) {
            if (model instanceof GroupItemModel g) {
                if (_groupExpandMap.containsKey(g.title)) {
                    g.is_expanded = Boolean.TRUE.equals(_groupExpandMap.get(g.title));
                }
                lastGroup = g;
                newList.add(g);
            } else if (model instanceof RepoModel r) {
                if (lastGroup != null && lastGroup.is_expanded) {
                    newList.add(r);
                }
            } else {
                newList.add(model);
            }
        }
        return newList;
    }

    private void search(String keyword, boolean isPro) {
        if (TextUtils.isEmpty(keyword)) {
            return;
        }

        //hide sticky view
        binding.stickyContainer.setVisibility(View.GONE);

        if (GlobalNavContext.getCurrentNavContext().inRepo()) {
            RepoModel repoModel = GlobalNavContext.getCurrentNavContext().getRepoModel();
            if (repoModel == null) {
                Toasts.show(R.string.op_unable_to_with_exception);
                return;
            }

            String repoId = repoModel.repo_id;
            String repoName = repoModel.repo_name;
            getViewModel().searchNext(repoId, repoName, keyword, isPro, 1, 20);
        } else {
            getViewModel().searchNext(null, null, keyword, isPro, 1, 20);
        }
    }

    private void notifySearchData(List<SearchModel> results) {
        adapter.notifySearchDataChanged(true, results);
    }

    private void showEmptyView() {
        if (!NetworkUtils.isConnected()) {
            showErrorView(SeafException.NETWORK_UNAVAILABLE);
        } else {
            FileViewType type = Settings.FILE_LIST_VIEW_TYPE.queryValue();
            if (FileViewType.GALLERY == type) {
                showErrorView(R.string.no_album_type_data);
            } else if (GlobalNavContext.getCurrentNavContext().inRepo()) {
                showErrorView(R.string.dir_empty);
            } else {
                showErrorView(R.string.no_repo);
            }
        }
    }

    private void showErrorView(SeafException seafException) {
        int strInt = !GlobalNavContext.getCurrentNavContext().inRepo() ? R.string.error_when_load_repos : R.string.error_when_load_dirents;
        showErrorView(strInt);
    }

    private void showErrorView(int textRes) {
        showErrorView(getString(textRes));
    }

    private void showErrorView(String msg) {
        adapter.submitList(null);
        TextView tipView = TipsViews.getTipTextView(requireContext());
        tipView.setOnClickListener(new View.OnClickListener() {
            @Override
            public void onClick(View v) {
                loadData(RefreshStatusEnum.LOCAL_THEN_REMOTE, false);
            }
        });
        tipView.setText(msg);
        adapter.setStateView(tipView);
        adapter.setStateViewEnable(true);
    }

    private void disableErrorView() {
        adapter.setStateViewEnable(false);
        adapter.setStateView(null);
    }

    private RefreshStatusEnum getRefreshStatus() {
        Long lastRemoteLoadTime = pathLoadTimeMap.get(getPathCacheKey(GlobalNavContext.getCurrentNavContext()));
        if (lastRemoteLoadTime != null
                && System.currentTimeMillis() - lastRemoteLoadTime < REMOTE_REFRESH_INTERVAL_MS) {
            return RefreshStatusEnum.ONLY_LOCAL;
        }
        return RefreshStatusEnum.LOCAL_THEN_REMOTE;
    }

    private String getPathCacheKey(NavContext navContext) {
        RepoModel repoModel = navContext.getRepoModel();
        Account account = getCurrentAccount();
        String accountKey = account == null ? "" : account.getSignature();
        String repoId = repoModel == null ? "" : repoModel.repo_id;
        String path = navContext.getNavPath();
        return accountKey + "|" + repoId + "|" + (path == null ? "/" : path);
    }

    private boolean isCurrentPath(String pathKey) {
        return TextUtils.equals(pathKey, getPathCacheKey(GlobalNavContext.getCurrentNavContext()));
    }

    private void markRemoteLoadSuccess(String pathKey) {
        if (isCurrentPath(pathKey)) {
            pathLoadTimeMap.put(pathKey, System.currentTimeMillis());
        }
    }

    private void navTo(BaseModel model) {
        //save
        if (model instanceof RepoModel repoModel) {
            decryptRepo(repoModel, new androidx.core.util.Consumer<Boolean>() {
                @Override
                public void accept(Boolean repoDecryptResult) {
                    if (repoDecryptResult) {
                        binding.stickyContainer.setVisibility(View.GONE);
                        GlobalNavContext.push(repoModel);
                        loadData(getRefreshStatus(), true);
                    }
                }
            });

        } else if (model instanceof DirentModel direntModel) {
            if (direntModel.isDir()) {
                GlobalNavContext.push(direntModel);
                loadData(getRefreshStatus(), true);
            } else {
                RepoModel repoModel = GlobalNavContext.getCurrentNavContext().getRepoModel();
                open(repoModel, direntModel);
            }
        } else if (model instanceof SearchModel searchModel) {
            navToForSearch(searchModel);
        }
    }

    private void navToForSearch(SearchModel searchModel) {
        RepoModel repoModel = GlobalNavContext.getCurrentNavContext().getRepoModel();
        if (searchModel.isDir()) { // it is a dir, switch into it
            switchPath(searchModel.repo_id, searchModel.fullpath, searchModel.isDir());
        } else if (repoModel != null && TextUtils.equals(repoModel.repo_id, searchModel.repo_id)) {
            //it is a file in same repo, open it
            DirentModel direntModel = SearchModel.convert2DirentModel(searchModel);
            open(repoModel, direntModel);
        } else {
            //it is a file in different repo, query repo from db and open it.
            getViewModel().getRepoModelAndPermissionEntity(searchModel.repo_id, new Consumer<Pair<RepoModel, PermissionEntity>>() {
                @Override
                public void accept(Pair<RepoModel, PermissionEntity> pair) {
                    //searchModel is a file
                    DirentModel direntModel = SearchModel.convert2DirentModel(searchModel);
                    Bundle bundle = new Bundle();
                    bundle.putBoolean("load_other_images_in_same_directory", false);
                    open(pair.first, direntModel, bundle);
                }
            });
        }
    }

    /**
     * switch to special path. if isDir is false, switch to the parent directory of the fullPath
     *
     * @param repoId
     * @param fullPath
     * @param isDir
     */
    public void switchPath(String repoId, String fullPath, boolean isDir) {
        RepoModel repoModel = GlobalNavContext.getCurrentNavContext().getRepoModel();
        if (repoModel != null && TextUtils.equals(repoModel.repo_id, repoId)) {
            switchToPath(repoModel, fullPath, isDir);
            return;
        }

        //different repo
        getViewModel().getRepoModelEntity(getCurrentAccount(), repoId, new Consumer<RepoModel>() {
            @Override
            public void accept(RepoModel repoModel) throws Exception {
                if (repoModel == null) {
                    Toasts.show(R.string.repo_not_found);
                    return;
                }

                decryptRepo(repoModel, new androidx.core.util.Consumer<Boolean>() {
                    @Override
                    public void accept(Boolean repoDecryptResult) {
                        if (repoDecryptResult) {
                            switchToPath(repoModel, fullPath, isDir);
                        }
                    }
                });
            }
        });
    }

    private void switchToPath(RepoModel repoModel, String fullPath, boolean isDir) {
        if (repoModel == null) {
            return;
        }

        if (isDir && "/".equals(fullPath)) {  // it is a REPO
            GlobalNavContext.switchToPath(repoModel, "/");
        } else if (isDir) { // it is a DIR
            GlobalNavContext.switchToPath(repoModel, fullPath);
        } else {//it is a file, switch to parent path
            String p = Utils.getParentPath(fullPath);
            GlobalNavContext.switchToPath(repoModel, p);
        }
        loadData(RefreshStatusEnum.LOCAL_THEN_REMOTE, true);
    }

    private boolean canGoBack() {
        return GlobalNavContext.getCurrentNavContext().inRepo();
    }

    /**
     * true: can continue to back
     */
    public void backTo() {
        if (!GlobalNavContext.getCurrentNavContext().inRepo()) {
            return;
        }

        if (adapter == null) {
            return;
        }

        if (adapter.isOnActionMode()) {
            adapter.setOnActionMode(false);
        } else {
            binding.swipeRefreshLayout.setRefreshing(false);

            getViewModel().clearAll();

            removeScrolledPosition();

            GlobalNavContext.pop();

            loadData(RefreshStatusEnum.ONLY_LOCAL, true);
        }

    }

    /**
     * true: can continue to back
     */
    public void backToRepoList() {
        if (adapter == null) {
            return;
        }

        if (GlobalNavContext.getCurrentNavContext().inRepo()) {

            //
            closeActionMode();

            binding.swipeRefreshLayout.setRefreshing(false);

            getViewModel().clearAll();

            removeScrolledPosition();

            GlobalNavContext.popAll();

            loadData(RefreshStatusEnum.ONLY_LOCAL, true);
        }
    }

    private void saveScrollPosition() {
        View vi = binding.rv.getChildAt(0);
        int top = (vi == null) ? 0 : vi.getTop();

        GridLayoutManager gridLayoutManager = (GridLayoutManager) binding.rv.getLayoutManager();
        if (gridLayoutManager == null) {
            return;
        }

        final int index = gridLayoutManager.findFirstVisibleItemPosition();
        final ScrollState state = new ScrollState(index, top);

        removeScrolledPosition();

        if (!GlobalNavContext.getCurrentNavContext().inRepo()) {
            scrollPositionMap.put(KEY_REPO_SCROLL_POSITION, state);
        } else {
            String k = GlobalNavContext.getCurrentNavContext().getNavPath();
            scrollPositionMap.put(k, state);
        }
    }

    private void removeScrolledPositionExcludeRoot() {
        if (!scrollPositionMap.isEmpty()) {
            ScrollState rootState = scrollPositionMap.get(KEY_REPO_SCROLL_POSITION);
            scrollPositionMap.clear();
            scrollPositionMap.put(KEY_REPO_SCROLL_POSITION, rootState);
        }
    }

    private void removeScrolledPosition() {
        if (!GlobalNavContext.getCurrentNavContext().inRepo()) {
            scrollPositionMap.remove(KEY_REPO_SCROLL_POSITION);
        } else {
            String k = GlobalNavContext.getCurrentNavContext().getNavPath();
            scrollPositionMap.remove(k);
        }
    }

    private void restoreScrollPosition() {
        ScrollState state;
        if (!GlobalNavContext.getCurrentNavContext().inRepo()) {
            state = scrollPositionMap.get(KEY_REPO_SCROLL_POSITION);
        } else {
            state = scrollPositionMap.get(GlobalNavContext.getCurrentNavContext().getNavPath());
        }

        GridLayoutManager gridLayoutManager = (GridLayoutManager) binding.rv.getLayoutManager();
        if (gridLayoutManager == null) {
            return;
        }

        if (null == state) {
            gridLayoutManager.scrollToPosition(0);
        } else {
            gridLayoutManager.scrollToPositionWithOffset(state.index, state.top);
        }
    }

    private void toggleAdapterItemSelectedState(int i) {
        BaseModel baseModel = adapter.getItems().get(i);
        if (baseModel instanceof RepoModel repoModel) {
            repoModel.is_checked = !repoModel.is_checked;
            adapter.set(i, repoModel);
        } else if (baseModel instanceof DirentModel direntModel) {
            direntModel.is_checked = !direntModel.is_checked;
            adapter.set(i, direntModel);
        } else if (baseModel instanceof SearchModel searchModel) {
            searchModel.is_checked = !searchModel.is_checked;
            adapter.set(i, searchModel);
        }
    }

    public void closeActionMode() {
        if (adapter != null && adapter.isOnActionMode()) {
            adapter.setOnActionMode(false);
        }

        collapseSearchView(true);

        if (actionMode != null) {
            actionMode.finish();
            actionMode = null;
            customView = null;
        }
    }

    public void startOrUpdateContextualActionBar() {
        startOrUpdateContextualActionBar(true);
    }

    /**
     * start or update state of contextual action bar (CAB)
     */
    public void startOrUpdateContextualActionBar(boolean isShowSelectAllBox) {
        if (actionMode == null) {
            // there are some selected items, start the actionMode
            actionMode = activity.startSupportActionMode(new ActionModeCallback(isShowSelectAllBox));
            constrainActionModeBarToContent();
        }

        if (customView != null) {
            int count = adapter.getSelectedList().size();
            TextView textView = customView.findViewById(R.id.title);
            textView.setText(getResources().getQuantityString(R.plurals.transfer_list_items_selected, count, count));
        }
    }

    private void constrainActionModeBarToContent() {
        View actionModeBar = activity.findViewById(androidx.appcompat.R.id.action_mode_bar);
        View contentContainer = activity.findViewById(R.id.content_container);
        if (actionModeBar == null || contentContainer == null || contentContainer.getWidth() <= 0) {
            return;
        }

        int topInset = 0;
        WindowInsetsCompat rootInsets = ViewCompat.getRootWindowInsets(actionModeBar);
        if (rootInsets != null) {
            topInset = rootInsets.getInsets(WindowInsetsCompat.Type.statusBars()
                    | WindowInsetsCompat.Type.displayCutout()).top;
        }

        ViewGroup.LayoutParams layoutParams = actionModeBar.getLayoutParams();
        if (layoutParams != null) {
            layoutParams.width = contentContainer.getWidth();
            if (layoutParams instanceof ViewGroup.MarginLayoutParams) {
                ((ViewGroup.MarginLayoutParams) layoutParams).topMargin = topInset;
                actionModeBar.setTranslationY(0f);
            } else {
                actionModeBar.setTranslationY(topInset);
            }
            actionModeBar.setLayoutParams(layoutParams);
        }
        actionModeBar.setTranslationX(contentContainer.getLeft());
    }

    private View customView;

    /**
     * Represents a contextual mode of the user interface.
     * Action modes can be used to provide alternative interaction modes and replace parts of the normal UI until finished.
     * A Callback configures and handles events raised by a user's interaction with an action mode.
     */
    private final class ActionModeCallback implements ActionMode.Callback {
        private boolean isShowSelectAllBox = true;

        public ActionModeCallback() {
            this.isShowSelectAllBox = true;
        }

        public ActionModeCallback(boolean isShowSelectAllBox) {
            this.isShowSelectAllBox = isShowSelectAllBox;
        }

        private boolean allItemsSelected = false;

        @Override
        public boolean onCreateActionMode(ActionMode mode, Menu menu) {
            LayoutInflater inflater = LayoutInflater.from(requireContext());
            customView = inflater.inflate(R.layout.view_toolbar_action_mode, null);
            mode.setCustomView(customView);
            activity.getWindow().getDecorView().post(RepoQuickFragment.this::constrainActionModeBarToContent);

            if (adapter == null) return true;

            LinearLayout checkLayout = customView.findViewById(R.id.check_container);
            if (isShowSelectAllBox) {
                checkLayout.setVisibility(View.VISIBLE);
                checkLayout.setOnClickListener(new View.OnClickListener() {
                    @Override
                    public void onClick(View v) {
                        onChecked();
                    }
                });
            } else {
                checkLayout.setVisibility(View.GONE);
            }

            onShowActionMode(ActionModeCallbackType.CREATE);
            return true;
        }

        private void onChecked() {
            if (customView == null) {
                return;
            }

            ImageView checkImageView = customView.findViewById(R.id.check_box);

            allItemsSelected = !allItemsSelected;

            adapter.setAllItemSelected(allItemsSelected);

            if (!allItemsSelected) {
                checkImageView.setImageResource(R.drawable.ic_checkbox_unchecked);
                onShowActionMode(ActionModeCallbackType.SELECT_NONE);
            } else {
                checkImageView.setImageResource(R.drawable.ic_checkbox_checked);
                onShowActionMode(ActionModeCallbackType.SELECT_ALL);
            }

            startOrUpdateContextualActionBar(isShowSelectAllBox);
        }

        @Override
        public boolean onPrepareActionMode(ActionMode mode, Menu menu) {
            return false;
        }

        @Override
        public boolean onActionItemClicked(ActionMode mode, MenuItem item) {
            return false;
        }

        @Override
        public void onDestroyActionMode(ActionMode mode) {
            if (adapter == null) return;

            customView = null;
            onShowActionMode(ActionModeCallbackType.DESTROY);
        }

    }

    private Account getCurrentAccount() {
        return SupportAccountManager.getInstance().getCurrentAccount();
    }

    /************ Files ************/
    private File getLocalDestinationFile(String repoId, String repoName, String fullPathInRepo) {
        Account account = getCurrentAccount();
        return DataManager.getLocalFileCachePath(account, repoId, repoName, fullPathInRepo);
    }

    private void showLeaveShareDialog(List<BaseModel> repoModels) {
        if (CollectionUtils.isEmpty(repoModels)) {
            return;
        }

        RepoModel repoModel = (RepoModel) repoModels.get(0);
        String repoId = repoModel.repo_id;
        LeaveShareDialogFragment dialogFragment = LeaveShareDialogFragment.newInstance(repoId, repoModel.owner_email);
        dialogFragment.setRefreshListener(isDone -> {
            closeActionMode();
            loadData(RefreshStatusEnum.ONLY_REMOTE, false);
        });
        dialogFragment.show(getChildFragmentManager(), LeaveShareDialogFragment.class.getSimpleName());
    }

    private void showFileProfileDialog(List<BaseModel> models) {
        if (CollectionUtils.isEmpty(models)) {
            return;
        }
        if (models.size() > 1) {
            return;
        }

        closeActionMode();

        BaseModel model = models.get(0);
        if (model instanceof DirentModel m) {
            getViewModel().loadFileDetail(m);
        } else {

        }
    }

    // SearchModel supported
    private void onSaveAs(List<BaseModel> models) {
        if (CollectionUtils.isEmpty(models)) {
            return;
        }

        closeActionMode();

        BaseModel model = models.get(0);
        operateFile(model, FileReturnActionEnum.SAVE_AS);
    }

    private void saveAsFor(File destinationFile) {
        String mime = Utils.getFileMimeType(destinationFile);

        Intent intent = new Intent(Intent.ACTION_CREATE_DOCUMENT);
        intent.addCategory(Intent.CATEGORY_OPENABLE);
        intent.setType(mime);
        intent.putExtra(Intent.EXTRA_TITLE, destinationFile.getName());
        intent.putExtra(DocumentsContract.EXTRA_EXCLUDE_SELF, true);

        //temp
        saveAsLauncherSourceFile = destinationFile;
        //launch
        saveAsLauncher.launch(intent);
    }

    private File saveAsLauncherSourceFile;

    private void saveAsTo(Uri destinationUri) {
        if (saveAsLauncherSourceFile == null || !saveAsLauncherSourceFile.exists()) {
            return;
        }

        showLoadingDialog();
        SLogs.e(TAG, "saveAsTo", "start copy");

        ContentResolver resolver = requireContext().getContentResolver();
        try (InputStream inputStream = new FileInputStream(saveAsLauncherSourceFile);
             OutputStream outputStream = resolver.openOutputStream(destinationUri)) {

            if (outputStream == null) {
                Toasts.show(R.string.failed);
                return;
            }

            byte[] buffer = new byte[8192]; // 8KB buffer
            int length;
            while ((length = inputStream.read(buffer)) > 0) {
                outputStream.write(buffer, 0, length);
            }
            outputStream.flush(); // Ensure all data is written
            Toasts.show(R.string.complete);
        } catch (FileNotFoundException e) {
            SLogs.e(TAG, "saveAsTo", "FileNotFoundException:" + e.getLocalizedMessage());
        } catch (IOException e) {
            SLogs.e(TAG, "saveAsTo", "IOException:" + e.getLocalizedMessage());
        } finally {
            SLogs.e(TAG, "saveAsTo", "end copy");
            dismissLoadingDialog();
        }
    }

    private void open(RepoModel repoModel, DirentModel dirent) {
        open(repoModel, dirent, null);
    }

    @OptIn(markerClass = UnstableApi.class)
    private void open(RepoModel repoModel, DirentModel dirent, Bundle extras) {

        Account account = getCurrentAccount();
        if (account == null) {
            return;
        }

        if (repoModel == null) {
            Toasts.show(R.string.op_unable_to_with_exception);
            return;
        }

        String fileName = dirent.name;
        String filePath = dirent.full_path;

        if (Utils.isViewableImage(fileName)) {
            boolean load_other_images_in_same_directory = true;
            if (extras != null) {
                load_other_images_in_same_directory = extras.getBoolean("load_other_images_in_same_directory");
            }

            Intent getIntent = CarouselImagePreviewActivity.startThisFromObjs(requireContext(), dirent, load_other_images_in_same_directory);
            imagePreviewActivityLauncher.launch(getIntent);

            return;
        }

        if (fileName.endsWith(Constants.FileExtensions.DOT_SDOC)) {
            String p = Utils.pathJoin(dirent.parent_dir, dirent.name);
            boolean canNotEdit = dirent.is_freezed || dirent.is_locked || !dirent.hasWritePermission();
            SDocWebViewActivity.openSdoc(getContext(), repoModel.repo_name, repoModel.repo_id, p, dirent.name, canNotEdit);
            return;
        }

        if (fileName.endsWith(Constants.FileExtensions.DOT_EXDRAW)) {
            String p = Utils.pathJoin(dirent.parent_dir, dirent.name);
            OfficeDocumentWebActivity.openDocument(getContext(), repoModel.repo_name, repoModel.repo_id, p, dirent.name);
            return;
        }

        ServerInfo serverInfo = SupportAccountManager.getInstance().getServerInfo(account);
        if (serverInfo.isEnableOnlineOffice() && Utils.isSupportOfficeFilePreview(fileName)) {
            String p = Utils.pathJoin(dirent.parent_dir, dirent.name);
            OfficeDocumentWebActivity.openDocument(getContext(), repoModel.repo_name, repoModel.repo_id, p, dirent.name);
            return;
        }

        if (Utils.isVideoFile(fileName)) {
            File local = getLocalDestinationFile(dirent.repo_id, dirent.repo_name, dirent.full_path);
            if (local.exists()) {
                CustomExoVideoPlayerActivity.startThis(getContext(), fileName, repoModel.repo_id, filePath);
                return;
            }


            MaterialAlertDialogBuilder builder = new MaterialAlertDialogBuilder(requireContext());
            builder.setItems(R.array.video_download_array, (dialog, which) -> {
                if (which == 0) {
                    CustomExoVideoPlayerActivity.startThis(getContext(), fileName, repoModel.repo_id, filePath);
                } else if (which == 1) {
                    Intent intent = FileActivity.start(requireContext(), dirent, FileReturnActionEnum.DOWNLOAD_VIDEO);
                    fileActivityLauncher.launch(intent);
                }
            }).show();

            return;
        }

        if (Utils.isTextMimeType(fileName)) {
            File local = getLocalDestinationFile(dirent.repo_id, dirent.repo_name, dirent.full_path);
            if (TextUtils.equals(dirent.id, dirent.local_file_id) && local.exists()) {
                MarkdownActivity.start(requireContext(), local.getAbsolutePath(), dirent.repo_id, dirent.full_path);
            } else {
                Intent intent = FileActivity.start(requireContext(), dirent, FileReturnActionEnum.OPEN_TEXT_MIME);
                fileActivityLauncher.launch(intent);
            }

            return;
        }

        //Open with another app
        openWith(CollectionUtils.newArrayList(dirent));
    }

    private void openWith(List<BaseModel> models) {
        if (CollectionUtils.isEmpty(models)) {
            return;
        }

        closeActionMode();

        BaseModel model = models.get(0);
        operateFile(model, FileReturnActionEnum.OPEN_WITH);
    }


    // SearchModel supported
    public void download(List<BaseModel> models) {
        if (!NetworkUtils.isConnected()) {
            Toasts.show(R.string.network_error);
            return;
        }

        if (CollectionUtils.isEmpty(models)) {
            return;
        }

        closeActionMode();

        List<DirentModel> direntModels = models.stream().map(new Function<BaseModel, DirentModel>() {
                    @Override
                    public DirentModel apply(BaseModel baseModel) {
                        if (baseModel instanceof DirentModel m) {
                            return m;
                        } else if (baseModel instanceof SearchModel m) {
                            return SearchModel.convert2DirentModel(m);
                        }
                        return new DirentModel();
                    }
                })
                .filter(f -> !TextUtils.isEmpty(f.uid))
                .collect(Collectors.toList());

        Account account = getCurrentAccount();

        RepoModel repoModel = GlobalNavContext.getCurrentNavContext().getRepoModel();
        getViewModel().preDownload(requireContext(), account, repoModel, direntModels);
    }

    public void rename(List<BaseModel> models) {
        closeActionMode();

        if (CollectionUtils.isEmpty(models)) {
            return;
        }

        BottomSheetRenameDialogFragment dialogFragment;

        BaseModel first = models.get(0);
        if (first instanceof DirentModel dirent) {
            dialogFragment = BottomSheetRenameDialogFragment.newInstance(dirent.name, dirent.full_path, dirent.repo_id, dirent.repo_name, dirent.type);
        } else if (first instanceof RepoModel repo) {
            dialogFragment = BottomSheetRenameDialogFragment.newInstance(repo.repo_name, repo.repo_id, "repo");
        } else {
            return;
        }

        dialogFragment.setRefreshListener(new OnRefreshDataListener() {
            @Override
            public void onActionStatus(boolean isDone) {
                if (isDone) {
                    Toasts.show(R.string.rename_successful);
                }

                loadData(RefreshStatusEnum.ONLY_REMOTE, false);
            }
        });
        dialogFragment.show(getChildFragmentManager(), BottomSheetRenameDialogFragment.class.getSimpleName());
    }

    public void deleteRepo(List<BaseModel> repoModels) {
        if (CollectionUtils.isEmpty(repoModels)) {
            return;
        }

        List<String> repoIds = repoModels.stream().map(m -> (RepoModel) m).map(m -> m.repo_id).collect(Collectors.toList());
        DeleteRepoDialogFragment dialogFragment = DeleteRepoDialogFragment.newInstance(repoIds);
        dialogFragment.setRefreshListener(isDone -> {
            if (isDone) {
                Toasts.show(R.string.delete_successful);
            }

            closeActionMode();
            loadData(RefreshStatusEnum.ONLY_REMOTE, false);
        });
        dialogFragment.show(getChildFragmentManager(), DeleteRepoDialogFragment.class.getSimpleName());
    }

    public void deleteDirents(List<BaseModel> dirents) {
        if (CollectionUtils.isEmpty(dirents)) {
            return;
        }

        List<String> direntUids = dirents.stream().map(m -> (DirentModel) m).map(m -> m.uid).collect(Collectors.toList());
        DeleteFileDialogFragment dialogFragment = DeleteFileDialogFragment.newInstance(direntUids);
        dialogFragment.setRefreshListener(new OnRefreshDataListener() {
            @Override
            public void onActionStatus(boolean isDone) {
                if (isDone) {
                    Toasts.show(R.string.delete_successful);
                }

                closeActionMode();

                loadData(RefreshStatusEnum.ONLY_REMOTE, false);
            }
        });
        dialogFragment.show(getChildFragmentManager(), DeleteFileDialogFragment.class.getSimpleName());
    }

    /**
     * Share a file. Generating a file share link and send the link or file to someone
     * through some app.
     */
    public void showShareDialog(List<BaseModel> objs) {
        if (CollectionUtils.isEmpty(objs)) {
            return;
        }

        //close action mode firstly
        closeActionMode();
        BaseModel baseModel = objs.get(0);
        if (baseModel instanceof RepoModel repoModel) {
            WidgetUtils.showRepoShareLinkDialog(requireContext(), getChildFragmentManager(), repoModel);
        } else if (baseModel instanceof DirentModel direntModel) {
            MaterialAlertDialogBuilder mBuilder = new MaterialAlertDialogBuilder(requireContext());

            boolean inChina = Utils.isInChina();
            String[] strings;

            //if user in China, system add WeChat share
            if (inChina) {
                strings = getResources().getStringArray(R.array.file_action_share_array_zh);
            } else {
                strings = getResources().getStringArray(R.array.file_action_share_array);
            }

            mBuilder.setItems(strings, (dialog, which) -> {
                if (!inChina) {
                    which++;
                }

                if (which == 0) {
                    shareFile(direntModel);
                } else if (which == 1) {
                    WidgetUtils.showCreateShareLinkDialog(requireContext(), getChildFragmentManager(), direntModel, false);
                } else if (which == 2) {
                    WidgetUtils.showCreateShareLinkDialog(requireContext(), getChildFragmentManager(), direntModel, true);
                }
            }).show();
        }
    }

    private void shareFile(DirentModel dirent) {
        if (!NetworkUtils.isConnected()) {
            Toasts.show(R.string.network_error);
            return;
        }

        if (dirent.isDir()) {
            WidgetUtils.showCreateShareLinkDialog(requireContext(), getChildFragmentManager(), dirent, false);
        } else {

            File local = getLocalDestinationFile(dirent.repo_id, dirent.repo_name, dirent.full_path);
            if (TextUtils.equals(dirent.id, dirent.local_file_id) && local.exists()) {
                WidgetUtils.shareDirToWeChat(this, dirent.repo_id, dirent.full_path);
            } else {
                Intent intent = FileActivity.start(requireActivity(), dirent, FileReturnActionEnum.SHARE);
                fileActivityLauncher.launch(intent);
            }

        }
    }

    // SearchModel supported
    private void exportFile(List<BaseModel> models) {
        closeActionMode();

        if (CollectionUtils.isEmpty(models)) {
            return;
        }

        BaseModel model = models.get(0);
        operateFile(model, FileReturnActionEnum.EXPORT);
    }

    private void operateFile(BaseModel model, FileReturnActionEnum actionEnum) {
        if (model instanceof DirentModel dirent) {
            if (dirent.isDir()) {
                Toasts.show(R.string.not_supported);
                return;
            }

            File localFile = getLocalDestinationFile(dirent.repo_id, dirent.repo_name, dirent.full_path);
            if (TextUtils.equals(dirent.id, dirent.local_file_id) && localFile.exists()) {
                if (actionEnum == FileReturnActionEnum.SAVE_AS) {
                    checkMotionPhotoAndExport(localFile, FileReturnActionEnum.SAVE_AS);
                } else if (actionEnum == FileReturnActionEnum.OPEN_WITH) {
                    WidgetUtils.openWith(requireActivity(), localFile);
                } else if (actionEnum == FileReturnActionEnum.EXPORT) {
                    checkMotionPhotoAndExport(localFile, FileReturnActionEnum.EXPORT);
                }
            } else {
                Intent intent = FileActivity.start(requireActivity(), dirent, actionEnum);
                fileActivityLauncher.launch(intent);
            }
        } else if (model instanceof SearchModel m) {
            if (m.isDir()) {
                Toasts.show(R.string.not_supported);
                return;
            }

            Intent intent = FileActivity.startFromSearch(requireActivity(), m, actionEnum);
            fileActivityLauncher.launch(intent);
        }
    }

    private Disposable disposable;

    private void checkMotionPhotoAndExport(File destinationFile, FileReturnActionEnum actionEnum) {
        if (disposable != null && !disposable.isDisposed()) {
            disposable.dispose();
        }

        disposable = Single.create(new SingleOnSubscribe<File>() {
                    @Override
                    public void subscribe(SingleEmitter<File> emitter) throws Exception {
                        if (!Utils.isHeic(destinationFile.getName())) {
                            emitter.onSuccess(destinationFile);
                            return;
                        }

                        int motionPhotoType = HeicNative.CheckMotionPhotoType(destinationFile.getAbsolutePath());
                        if (motionPhotoType == 0) {//JPEG MP
                            emitter.onSuccess(destinationFile);
                            return;
                        } else if (motionPhotoType == 1) {//HEIC MP
                            // convert to jpeg
                        } else if (motionPhotoType == 2) {// a File
                            emitter.onSuccess(destinationFile);
                            return;
                        }


                        try {
                            Path path = Files.createTempFile("tmp-jmp-", ".tmp");
                            File tmpFile = path.toFile();

                            String outPath = HeicNative.ConvertHeic2Jpeg(destinationFile.getAbsolutePath(), Utils.getVendorNormalized(), tmpFile.getAbsolutePath());
                            if (TextUtils.isEmpty(outPath)) {
                                FileUtils.delete(tmpFile);
                                emitter.onSuccess(destinationFile);
                                return;
                            }

                            SLogs.e(outPath);
                            // Rename to .jpg to ensure correct file type recognition
                            String baseName = FilenameUtils.getBaseName(destinationFile.getName());
                            Path targetPath = path.resolveSibling(baseName + ".jpg");

                            // Use REPLACE_EXISTING to handle cases where the file might already exist
                            Files.move(path, targetPath, StandardCopyOption.REPLACE_EXISTING);

                            emitter.onSuccess(targetPath.toFile());
                        } catch (IOException e) {
                            SLogs.e("Error converting motion photo", e);
                            emitter.onSuccess(destinationFile);
                        }
                    }
                })
                .subscribeOn(Schedulers.io())
                .observeOn(AndroidSchedulers.mainThread())
                .doOnSubscribe(d -> showLoadingDialog())
                .doFinally(this::dismissLoadingDialog)
                .subscribe(file -> {
                    if (actionEnum == FileReturnActionEnum.EXPORT) {
                        WidgetUtils.exportFile(RepoQuickFragment.this, file);
                    } else if (actionEnum == FileReturnActionEnum.SAVE_AS) {
                        saveAsFor(file);
                    }

                }, error -> {
                    SLogs.e("Check motion photo failed", error);
                    if (actionEnum == FileReturnActionEnum.EXPORT) {
                        WidgetUtils.exportFile(RepoQuickFragment.this, destinationFile);
                    } else if (actionEnum == FileReturnActionEnum.SAVE_AS) {
                        saveAsFor(destinationFile);
                    }
                });
    }


    /**
     * Copy multiple files
     */
    public void copy(String srcRepoId, String srcRepoName, String srcDir, List<BaseModel> models) {
        chooseCopyMoveDestForMultiFiles(srcRepoId, srcRepoName, srcDir, models, OpType.COPY);
    }


    /**
     * Move multiple files
     */
    public void move(String srcRepoId, String srcRepoName, String srcDir, List<BaseModel> models) {
        chooseCopyMoveDestForMultiFiles(srcRepoId, srcRepoName, srcDir, models, OpType.MOVE);
    }

    private CopyMoveContext copyMoveContext = null;

    /**
     * Choose copy/move destination for multiple files
     */
    private void chooseCopyMoveDestForMultiFiles(String repoID, String repoName,
                                                 String dirPath, List<BaseModel> models,
                                                 OpType opType) {
        closeActionMode();

        if (CollectionUtils.isEmpty(models)) {
            return;
        }

        List<DirentModel> ds = models.stream().map(new Function<BaseModel, DirentModel>() {
                    @Override
                    public DirentModel apply(BaseModel baseModel) {
                        if (baseModel instanceof DirentModel m) {
                            return m;
                        } else if (baseModel instanceof SearchModel m) {
                            return SearchModel.convert2DirentModel(m);
                        }
                        return new DirentModel();
                    }
                })
                .filter(f -> !TextUtils.isEmpty(f.name))
                .collect(Collectors.toList());


        copyMoveContext = new CopyMoveContext(repoID, repoName, dirPath, ds, opType);

        String fileName = null;
        if (ds.size() == 1) {
            fileName = ds.get(0).name;
        }

        OpSelectorActivity.OpSelectorType opSelectorType = opType == OpType.COPY ? OpSelectorActivity.OpSelectorType.COPY : OpSelectorActivity.OpSelectorType.MOVE;

        Intent intent = OpSelectorActivity.getCurrentAccountIntent(requireContext(), repoID, dirPath, fileName, opSelectorType);
        copyMoveLauncher.launch(intent);
    }


    private void registerResultLauncher() {
        copyMoveLauncher = registerForActivityResult(new ActivityResultContracts.StartActivityForResult(), new ActivityResultCallback<ActivityResult>() {
            @Override
            public void onActivityResult(ActivityResult o) {
                if (o.getResultCode() != Activity.RESULT_OK || o.getData() == null) {
                    return;
                }

                String dstRepoId = o.getData().getStringExtra(ObjKey.REPO_ID);
                String dstDir = o.getData().getStringExtra(ObjKey.DIR);
                String disRepoName = o.getData().getStringExtra(ObjKey.REPO_NAME);

                copyMoveContext.setDest(dstRepoId, dstDir, disRepoName);

                doCopyMove();
            }
        });

        imagePreviewActivityLauncher = registerForActivityResult(new ActivityResultContracts.StartActivityForResult(), new ActivityResultCallback<ActivityResult>() {
            @Override
            public void onActivityResult(ActivityResult o) {
                if (o.getResultCode() != Activity.RESULT_OK) {
                    return;
                }

                loadData(RefreshStatusEnum.LOCAL_THEN_REMOTE, false);
            }
        });

        saveAsLauncher = registerForActivityResult(new ActivityResultContracts.StartActivityForResult(), new ActivityResultCallback<ActivityResult>() {
            @Override
            public void onActivityResult(ActivityResult result) {


                if (result.getResultCode() != Activity.RESULT_OK || result.getData() == null) {
                    return;
                }
                Uri uri = result.getData().getData();
                if (uri == null) {
                    return;
                }

                saveAsTo(uri);
            }
        });
        fileActivityLauncher = registerForActivityResult(new ActivityResultContracts.StartActivityForResult(), new ActivityResultCallback<ActivityResult>() {
            @Override
            public void onActivityResult(ActivityResult o) {
                if (o.getResultCode() != Activity.RESULT_OK) {
                    loadData(RefreshStatusEnum.ONLY_REMOTE, false);
                    return;
                }

                Intent data = o.getData();
                if (o.getData() == null) {
                    return;
                }

                String action = data.getStringExtra("action");
                String repoId = data.getStringExtra("repo_id");
                String targetFile = data.getStringExtra("target_file");
                String localFullPath = data.getStringExtra("destination_path");
                boolean isUpdateWhenFileExists = data.getBooleanExtra("is_update", false);

                if (TextUtils.isEmpty(localFullPath)) {
                    return;
                }

                if (isUpdateWhenFileExists) {
                    Toasts.show(R.string.download_finished);
                }

                loadData(RefreshStatusEnum.ONLY_REMOTE, false);

                File destinationFile = new File(localFullPath);
                if (TextUtils.equals(FileReturnActionEnum.EXPORT.name(), action)) {

                    checkMotionPhotoAndExport(destinationFile, FileReturnActionEnum.EXPORT);

                } else if (TextUtils.equals(FileReturnActionEnum.SHARE.name(), action)) {

                    WidgetUtils.shareFileToWeChat(RepoQuickFragment.this, destinationFile);

                } else if (TextUtils.equals(FileReturnActionEnum.DOWNLOAD_VIDEO.name(), action)) {

                } else if (TextUtils.equals(FileReturnActionEnum.OPEN_WITH.name(), action)) {

                    WidgetUtils.openWith(requireContext(), destinationFile);

                } else if (TextUtils.equals(FileReturnActionEnum.OPEN_TEXT_MIME.name(), action)) {

                    MarkdownActivity.start(requireContext(), localFullPath, repoId, targetFile);

                } else if (TextUtils.equals(FileReturnActionEnum.SAVE_AS.name(), action)) {
                    checkMotionPhotoAndExport(destinationFile, FileReturnActionEnum.SAVE_AS);
                }
            }
        });

        cameraPermissionLauncher = registerForActivityResult(new ActivityResultContracts.RequestPermission(), new ActivityResultCallback<Boolean>() {
            @Override
            public void onActivityResult(Boolean result) {
                if (Boolean.FALSE.equals(result)) {
                    Toasts.show(R.string.permission_camera);
                    return;
                }

                if (permission_media_select_type == 0) {
                    uriPair = TakeCameras.buildPhotoUri(requireContext());
                    takePhotoLauncher.launch(uriPair.getFirst());
                } else if (permission_media_select_type == 1) {
                    uriPair = TakeCameras.buildVideoUri(requireContext());
                    takePhotoLauncher.launch(uriPair.getFirst());
                }
            }
        });

        singleFileAndImageChooseLauncher = registerForActivityResult(new ActivityResultContracts.OpenDocument(), new ActivityResultCallback<Uri>() {
            @Override
            public void onActivityResult(Uri o) {
                if (null == o) {
                    return;
                }

                doSelectSingleFile(o);
            }
        });

        multiFileAndImageChooserLauncher = registerForActivityResult(new ActivityResultContracts.OpenMultipleDocuments(), new ActivityResultCallback<List<Uri>>() {
            @Override
            public void onActivityResult(List<Uri> o) {
                if (CollectionUtils.isEmpty(o)) {
                    return;
                }

                for (Uri uri : o) {
                    int takeFlags = Intent.FLAG_GRANT_READ_URI_PERMISSION | Intent.FLAG_GRANT_WRITE_URI_PERMISSION;
                    requireContext().getContentResolver().takePersistableUriPermission(uri, takeFlags);
                }

                if (o.size() == 1) {
                    doSelectSingleFile(o.get(0));
                } else {
                    doSelectedMultiFile(o);
                }
            }
        });

        takePhotoLauncher = registerForActivityResult(new ActivityResultContracts.TakePicture(), new ActivityResultCallback<Boolean>() {
            @Override
            public void onActivityResult(Boolean result) {
                if (Boolean.FALSE.equals(result)) {
                    return;
                }

                SLogs.d("take photo");

                if (uriPair == null) {
                    return;
                }

                Uri uri = uriPair.getFirst();
                File file = uriPair.getSecond();

                RepoModel repoModel = GlobalNavContext.getCurrentNavContext().getRepoModel();

                addUploadTask(repoModel, GlobalNavContext.getCurrentNavContext().getNavPath(), file.getAbsolutePath());
            }
        });

        takeVideoLauncher = registerForActivityResult(new ActivityResultContracts.CaptureVideo(), new ActivityResultCallback<Boolean>() {
            @Override
            public void onActivityResult(Boolean o) {
                if (!o) {
                    return;
                }

                SLogs.d("take video");
            }
        });
    }

    private void doCopyMove() {
        if (copyMoveContext == null) {
            return;
        }

        if (!copyMoveContext.checkCopyMoveToSubfolder()) {
            Toasts.show(copyMoveContext.isCopy()
                    ? R.string.cannot_copy_folder_to_subfolder
                    : R.string.cannot_move_folder_to_subfolder);
            return;
        }

        CopyMoveDialogFragment dialogFragment = CopyMoveDialogFragment.newInstance();
        dialogFragment.initData(copyMoveContext);
        dialogFragment.setRefreshListener(new OnRefreshDataListener() {
            @Override
            public void onActionStatus(boolean isDone) {
                if (isDone) {
                    Toasts.show(copyMoveContext.isCopy() ? R.string.copied_successfully : R.string.moved_successfully);
                }

                loadData(RefreshStatusEnum.ONLY_REMOTE, false);
            }
        });
        dialogFragment.show(getChildFragmentManager(), CopyMoveDialogFragment.class.getSimpleName());
    }

    /**
     * re-upload the local downloaded files
     */
    private void reUploadFile(List<BaseModel> dirents, boolean isReplace) {
        if (CollectionUtils.isEmpty(dirents)) {
            return;
        }

        List<DirentModel> direntModels = dirents.stream().map(m -> (DirentModel) m).collect(Collectors.toList());

        Account account = getCurrentAccount();
        RepoModel targetRepoModel = GlobalNavContext.getCurrentNavContext().getRepoModel();
        String targetDir = GlobalNavContext.getCurrentNavContext().getNavPath();

        List<File> lf = new ArrayList<>();
        for (DirentModel dirent : direntModels) {
            if (dirent.isDir()) {
                continue;
            }

            File localFilePath = getLocalDestinationFile(dirent.repo_id, dirent.repo_name, dirent.full_path);
            if (localFilePath.exists()) {
                lf.add(localFilePath);
            }
        }

        if (!CollectionUtils.isEmpty(lf)) {
            for (File file : lf) {
                mainViewModel.addUploadTask(requireContext(), account, targetRepoModel, file.getAbsolutePath(), targetDir, isReplace);
            }

            Toasts.show(R.string.added_to_upload_tasks);

            //
            BackupThreadExecutor.getInstance().runManualFileUploadTask();
        }

        closeActionMode();

    }


    /**
     * create a new repo
     */
    private void showNewRepoDialog() {
        BottomSheetNewRepoDialogFragment bottomSheetNewRepoDialogFragment = new BottomSheetNewRepoDialogFragment();
        bottomSheetNewRepoDialogFragment.setRefreshListener(new OnRefreshDataListener() {
            @Override
            public void onActionStatus(boolean isDone) {
                if (isDone) {
                    mainViewModel.getOnForceRefreshRepoListLiveData().setValue(true);
                }
            }
        });
        bottomSheetNewRepoDialogFragment.show(getChildFragmentManager(), BottomSheetNewRepoDialogFragment.class.getSimpleName());
    }

    private void checkCurrentPathHasWritePermission(java.util.function.Consumer<Boolean> consumer) {
        BaseModel baseModel = GlobalNavContext.getCurrentNavContext().getTopModel();
        if (null == baseModel) {
            return;
        }

        if (baseModel instanceof RepoModel m) {
            if (!m.isCustomPermission()) {
                consumer.accept(m.hasWritePermission());
            } else {
                mainViewModel.getPermissionFromLocal(m.repo_id, m.getCustomPermissionNum(), entity -> {
                    if (entity == null) {
                        consumer.accept(false);
                        return;
                    }
                    consumer.accept(entity.create);
                });
            }
        } else if (baseModel instanceof DirentModel m) {
            if (!m.isCustomPermission()) {
                consumer.accept(m.hasWritePermission());
            } else {
                mainViewModel.getPermissionFromLocal(m.repo_id, m.getCustomPermissionNum(), entity -> {
                    if (entity == null) {
                        consumer.accept(false);
                        return;
                    }
                    consumer.accept(entity.create);
                });
            }
        }
    }


    //
    private void showNewDirDialog() {
        checkCurrentPathHasWritePermission(new java.util.function.Consumer<Boolean>() {
            @Override
            public void accept(Boolean aBoolean) {
                if (!aBoolean) {
                    Toasts.show(R.string.library_read_only);
                    return;
                }

                String rid = GlobalNavContext.getCurrentNavContext().getRepoModel().repo_id;
                String parentPath = GlobalNavContext.getCurrentNavContext().getNavPath();

                BottomSheetNewDirFileDialogFragment sheetDialog = BottomSheetNewDirFileDialogFragment.newInstance(rid, parentPath, true);
                sheetDialog.setRefreshListener(new OnRefreshDataListener() {
                    @Override
                    public void onActionStatus(boolean isDone) {
                        if (isDone) {
                            mainViewModel.getOnForceRefreshRepoListLiveData().setValue(true);
                        }
                    }
                });
                sheetDialog.show(getChildFragmentManager(), BottomSheetNewDirFileDialogFragment.class.getSimpleName());
            }
        });
    }

    private void showNewFileDialog() {
        checkCurrentPathHasWritePermission(new java.util.function.Consumer<Boolean>() {
            @Override
            public void accept(Boolean aBoolean) {
                if (!aBoolean) {
                    Toasts.show(R.string.library_read_only);
                    return;
                }


                String rid = GlobalNavContext.getCurrentNavContext().getRepoModel().repo_id;
                String parentPath = GlobalNavContext.getCurrentNavContext().getNavPath();

                BottomSheetNewDirFileDialogFragment sheetDialog = BottomSheetNewDirFileDialogFragment.newInstance(rid, parentPath, false);
                sheetDialog.setRefreshListener(new OnRefreshDataListener() {
                    @Override
                    public void onActionStatus(boolean isDone) {
                        if (isDone) {
                            mainViewModel.getOnForceRefreshRepoListLiveData().setValue(true);
                        }
                    }
                });
                sheetDialog.show(getChildFragmentManager(), BottomSheetNewDirFileDialogFragment.class.getSimpleName());
            }
        });
    }

    private void pickFile() {
        checkCurrentPathHasWritePermission(new java.util.function.Consumer<Boolean>() {
            @Override
            public void accept(Boolean aBoolean) {
                if (!aBoolean) {
                    Toasts.show(R.string.library_read_only);
                    return;
                }

                takeFile(false);
            }
        });

    }

    /**
     * 0 camera, 1 video
     * */
    private int permission_media_select_type = -1;

    private void takePhoto() {
        checkCurrentPathHasWritePermission(new java.util.function.Consumer<Boolean>() {
            @Override
            public void accept(Boolean aBoolean) {
                if (!aBoolean) {
                    Toasts.show(R.string.library_read_only);
                    return;
                }

                permission_media_select_type = 0;
                cameraPermissionLauncher.launch(Manifest.permission.CAMERA);
            }
        });

    }

    private void takeVideo() {
        checkCurrentPathHasWritePermission(new java.util.function.Consumer<Boolean>() {
            @Override
            public void accept(Boolean aBoolean) {
                if (!aBoolean) {
                    Toasts.show(R.string.library_read_only);
                    return;
                }

                permission_media_select_type = 1;
                cameraPermissionLauncher.launch(Manifest.permission.CAMERA);
            }
        });
    }

    private void takeFile(boolean isSingleSelect) {
        String[] mimeTypes = new String[]{"*/*"};

        Intent intent = new Intent(Intent.ACTION_OPEN_DOCUMENT);
        intent.addCategory(Intent.CATEGORY_OPENABLE);
        intent.setType("*/*");
        if (WidgetUtils.isIntentAvailable(requireContext(), intent)) {
            if (isSingleSelect) {
                singleFileAndImageChooseLauncher.launch(mimeTypes);
            } else {
                multiFileAndImageChooserLauncher.launch(mimeTypes);
            }
        } else {
            Toasts.show(R.string.activity_not_found);
        }

    }

    private kotlin.Pair<Uri, File> uriPair;

    private void doSelectedMultiFile(List<Uri> uriList) {
        showLoadingDialog();
        Account account = getCurrentAccount();
        RepoModel repoModel = GlobalNavContext.getCurrentNavContext().getRepoModel();

        if (repoModel == null) {
            Toasts.show(R.string.op_unable_to_with_exception);
            return;
        }

        String parent_dir = GlobalNavContext.getCurrentNavContext().getNavPath();
        mainViewModel.multipleCheckRemoteDirent(requireContext(), account, repoModel.repo_id, repoModel.repo_name, parent_dir, uriList, new java.util.function.Consumer<Boolean>() {
            @Override
            public void accept(Boolean aBoolean) {
                dismissLoadingDialog();

                if (!NetworkUtils.isConnected()) {
                    Toasts.show(R.string.network_error);
                    return;
                }

                if (aBoolean == null) {
                    Toasts.show(R.string.network_error);
                    return;
                }

                if (aBoolean) {
                    Toasts.show(R.string.added_to_upload_tasks);

                    BackupThreadExecutor.getInstance().runManualFileUploadTask();
                }
            }
        });
    }

    private void doSelectSingleFile(Uri uri) {
        if (uri == null) {
            return;
        }

        String appCacheUriPrefix = "content://" + requireContext().getPackageName() + ".documents";
        if (uri.toString().startsWith(appCacheUriPrefix)) {
            return;
        }

        RepoModel repoModel = GlobalNavContext.getCurrentNavContext().getRepoModel();
        if (repoModel == null) {
            Toasts.show(R.string.op_unable_to_with_exception);
            return;
        }

        showLoadingDialog();

        mainViewModel.checkRemoteDirent(requireContext(), repoModel.repo_id, uri, new java.util.function.Consumer<Pair<String, DirentFileModel>>() {
            @Override
            public void accept(Pair<String, DirentFileModel> pair) {
                dismissLoadingDialog();
                if (pair == null) {
                    return;
                }

                DirentFileModel direntFileModel = pair.second;
                if (direntFileModel != null) {
                    showFileExistDialog(uri, pair.first);
                } else {
                    String targetDir = GlobalNavContext.getCurrentNavContext().getNavPath();
                    addUploadTask(repoModel, targetDir, uri, pair.first, false);
                }
            }
        });
    }

    private void showFileExistDialog(final Uri uri, String fileName) {

        RepoModel repoModel = GlobalNavContext.getCurrentNavContext().getRepoModel();

        MaterialAlertDialogBuilder builder = new MaterialAlertDialogBuilder(requireContext());
        builder.setTitle(getString(R.string.upload_file_exist));
        builder.setMessage(String.format(getString(R.string.upload_duplicate_found), fileName));

        builder.setPositiveButton(getString(R.string.upload_replace), new DialogInterface.OnClickListener() {
            @Override
            public void onClick(DialogInterface dialog, int which) {
                addUploadTask(repoModel, GlobalNavContext.getCurrentNavContext().getNavPath(), uri, fileName, true);
            }
        });

        builder.setNeutralButton(getString(R.string.cancel), new DialogInterface.OnClickListener() {
            @Override
            public void onClick(DialogInterface dialog, int which) {
                dialog.dismiss();
            }
        });

        builder.setNegativeButton(getString(R.string.upload_keep_both), new DialogInterface.OnClickListener() {
            @Override
            public void onClick(DialogInterface dialog, int which) {
                addUploadTask(repoModel, GlobalNavContext.getCurrentNavContext().getNavPath(), uri, fileName, false);
            }
        });

        builder.show();
    }

    // task
    private void addUploadTask(RepoModel repoModel, String targetDir, String localFile) {

        if (repoModel == null) {
            Toasts.show(R.string.op_unable_to_with_exception);
            return;
        }

        Account account = getCurrentAccount();
        mainViewModel.addUploadTask(requireContext(), account, repoModel, localFile, targetDir, false);

        Toasts.show(R.string.added_to_upload_tasks);
        BackupThreadExecutor.getInstance().runManualFileUploadTask();
    }

    private void addUploadTask(RepoModel repoModel, String targetDir, Uri sourceUri, String fileName, boolean isReplace) {
        //
        Account account = getCurrentAccount();
        mainViewModel.addUploadTask(requireContext(), account, repoModel, sourceUri, targetDir, fileName, isReplace);

        Toasts.show(R.string.added_to_upload_tasks);
        BackupThreadExecutor.getInstance().runManualFileUploadTask();

    }
}
