package com.seafile.seadroid2.ui.base;

import android.app.Dialog;
import android.content.DialogInterface;
import android.os.Bundle;
import android.os.SystemClock;
import android.view.View;
import android.view.ViewGroup;
import android.view.WindowInsets;

import androidx.activity.EdgeToEdge;
import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.appcompat.app.ActionBar;
import androidx.appcompat.app.AlertDialog;
import androidx.appcompat.app.AppCompatActivity;
import androidx.appcompat.widget.Toolbar;
import androidx.core.app.ComponentActivity;
import androidx.core.graphics.Insets;
import androidx.core.view.ViewCompat;
import androidx.core.view.WindowInsetsCompat;
import androidx.lifecycle.DefaultLifecycleObserver;
import androidx.lifecycle.Lifecycle;
import androidx.lifecycle.LifecycleOwner;
import androidx.lifecycle.Observer;
import androidx.webkit.internal.ApiFeature;

import com.google.android.material.dialog.MaterialAlertDialogBuilder;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.framework.datastore.OfflineRootAvailability;
import com.seafile.seadroid2.framework.util.SLogs;
import com.seafile.seadroid2.ui.main.MainActivity;

/**
 * A base activity that handles common functionality in the app. This includes Action Bar tweaks.
 */
public class BaseActivity extends AppCompatActivity {

    private Toolbar mToolbar;

    @Override
    protected void onCreate(Bundle savedInstanceState) {
        // Android 15+ 强制 edge-to-edge，官方 API 统一处理系统栏样式与对比度
        EdgeToEdge.enable(this);

        super.onCreate(savedInstanceState);

        OfflineRootAvailability.start(this);
        OfflineRootAvailability.isUnavailable().observe(this, offlineRootUnavailableObserver);

        // Show the prompt from the lifecycle callback, not from onResume(): the state observed in
        // onResume() is still STARTED, because ON_RESUME is dispatched after the method returns.
        // onResume() is kept for the re-check only.
        getLifecycle().addObserver(new DefaultLifecycleObserver() {
            @Override
            public void onResume(@NonNull LifecycleOwner owner) {
                maybeShowOfflineRootUnavailableDialog();
            }

            @Override
            public void onPause(@NonNull LifecycleOwner owner) {
                // This activity is no longer the one the user looks at, so it must not keep the
                // prompt. Whichever activity is resumed next shows it again if still needed.
                dismissOfflineRootUnavailableDialog();
            }
        });
    }

    @Override
    protected void onResume() {
        super.onResume();

        // Re-evaluate on every foreground transition: the root may have gone away or come back
        // while this activity was not frontmost - a background mount change produces no broadcast
        // this process is alive to receive - and a re-check is what lets the prompt appear or
        // disappear.
        OfflineRootAvailability.refresh(this);
    }

    private AlertDialog offlineRootUnavailableDialog;

    private final Observer<Boolean> offlineRootUnavailableObserver = new Observer<Boolean>() {
        @Override
        public void onChanged(Boolean unavailable) {
            if (Boolean.TRUE.equals(unavailable)) {
                maybeShowOfflineRootUnavailableDialog();
            } else {
                dismissOfflineRootUnavailableDialog();
            }
        }
    };

    /**
     * Shows the "offline root unavailable" prompt on this activity when it is needed and this
     * activity is the one the user is looking at.
     * <p>
     * The prompt follows whichever activity is in front, instead of being tied to
     * {@code MainActivity}: a preview activity opened on its own now owns it too, and the same
     * activity closes it again once the root is usable.
     * <p>
     * Only a {@code RESUMED} activity may host it. Several activities of one task can be
     * {@code STARTED} at the same time - a translucent activity leaves the one below it started -
     * and the prompt must land on the one the user can actually see.
     */
    private void maybeShowOfflineRootUnavailableDialog() {
        if (isFinishing() || isDestroyed()) {
            return;
        }

        if (!getLifecycle().getCurrentState().isAtLeast(Lifecycle.State.RESUMED)) {
            return;
        }

        if (!OfflineRootAvailability.isUnavailableNow()) {
            return;
        }

        if (offlineRootUnavailableDialog != null && offlineRootUnavailableDialog.isShowing()) {
            return;
        }

        offlineRootUnavailableDialog = new MaterialAlertDialogBuilder(this)
                .setTitle(R.string.offline_root_unavailable_title)
                .setMessage(R.string.offline_root_unavailable_message)
                .setCancelable(false)
                .setNegativeButton(R.string.cancel, null)
                .setPositiveButton(R.string.offline_root_unavailable_action,
                        (dialog, which) -> selectOfflineRoot())
                .show();
    }

    private void dismissOfflineRootUnavailableDialog() {
        try {
            if (offlineRootUnavailableDialog != null && offlineRootUnavailableDialog.isShowing()) {
                offlineRootUnavailableDialog.dismiss();
            }
        } catch (Exception e) {
            // The window may already be gone; dismissing is best effort.
        } finally {
            offlineRootUnavailableDialog = null;
        }
    }

    /**
     * Sends the user to the place where a new cache directory can be picked.
     * <p>
     * Activities that host the settings themselves override this; everything else is routed to
     * {@code MainActivity}, which opens its settings tab.
     */
    protected void selectOfflineRoot() {
        MainActivity.startOfflineRootSettings(this);
    }

    public void initToolbar() {
        mToolbar = findViewById(R.id.toolbar_actionbar);
        if (mToolbar == null) {
            throw new RuntimeException("not found toolbar(R.id.toolbar_actionbar), please check your layout.");
        }

        // Depending on which version of Android you are on the Toolbar or the ActionBar may be
        // active so the a11y description is set here.
        mToolbar.setNavigationContentDescription(R.string.navdrawer_description_a11y);
        setSupportActionBar(mToolbar);
    }

    @NonNull
    public Toolbar getActionBarToolbar() {
        if (mToolbar == null) {
            throw new RuntimeException("Toolbar is null, please first call initToolbar() after setContentView().");
        }
        return mToolbar;
    }


    public void applyEdgeToEdge(View view) {
        if (view == null) {
            throw new IllegalArgumentException("view is null");
        }
        setupInsets(view);
    }

    /**
     * 官方推荐：把 insets 直接绑定到具体组件。
     * - 顶部：绑定到 Toolbar（高度同步增加，背景自然延伸进状态栏）；无 Toolbar 的页面兜底给根容器
     * - 底部：有 BottomNavigationView 时绑定到它自身（背景延伸到导航栏）；否则根容器兜底处理导航栏
     */
    public static void setupInsets(View root) {
        View toolbar = root.findViewById(R.id.toolbar_actionbar);
        boolean hasToolbar = toolbar != null;

        View bottomNav = root.findViewById(R.id.nav_bottom_view);
        boolean hasBottomNav = bottomNav != null;

        final int rootPaddingLeft = root.getPaddingLeft();
        final int rootPaddingTop = root.getPaddingTop();
        final int rootPaddingRight = root.getPaddingRight();
        final int rootPaddingBottom = root.getPaddingBottom();

        // 根容器：只处理左右 system bars 和顶部（无 Toolbar 时）；底部在有 BottomNav 时跳过
        ViewCompat.setOnApplyWindowInsetsListener(root, (v, insets) -> {
            Insets systemBars = insets.getInsets(WindowInsetsCompat.Type.systemBars());

            boolean bottomNavVisible = hasBottomNav && bottomNav.getVisibility() == View.VISIBLE;
            int top = hasToolbar ? rootPaddingTop : rootPaddingTop + systemBars.top;
            int bottom = bottomNavVisible
                    ? rootPaddingBottom : rootPaddingBottom + systemBars.bottom;
            v.setPadding(rootPaddingLeft + systemBars.left, top,
                    rootPaddingRight + systemBars.right, bottom);
            return insets;
        });

        if (hasToolbar) {
            final int toolbarPaddingLeft = toolbar.getPaddingLeft();
            final int toolbarPaddingTop = toolbar.getPaddingTop();
            final int toolbarPaddingRight = toolbar.getPaddingRight();
            final int toolbarPaddingBottom = toolbar.getPaddingBottom();
            final int toolbarInitialHeight = toolbar.getLayoutParams() == null
                    ? ViewGroup.LayoutParams.WRAP_CONTENT : toolbar.getLayoutParams().height;
            ViewCompat.setOnApplyWindowInsetsListener(toolbar, (v, insets) -> {
                int top = insets.getInsets(WindowInsetsCompat.Type.statusBars()).top;
                v.setPadding(toolbarPaddingLeft,
                        toolbarPaddingTop + top,
                        toolbarPaddingRight,
                        toolbarPaddingBottom);

                // The status-bar inset is part of the edge-to-edge toolbar area. Keep the
                // original action-bar height and recompute from it on every callback so the
                // action icons are not compressed or cumulatively enlarged.
                if (toolbarInitialHeight > 0) {
                    ViewGroup.LayoutParams layoutParams = v.getLayoutParams();
                    int targetHeight = toolbarInitialHeight + top;
                    if (layoutParams != null && layoutParams.height != targetHeight) {
                        layoutParams.height = targetHeight;
                        v.setLayoutParams(layoutParams);
                    }
                }
                return insets;
            });
        }

        if (hasBottomNav) {
            final int bottomNavPaddingLeft = bottomNav.getPaddingLeft();
            final int bottomNavPaddingTop = bottomNav.getPaddingTop();
            final int bottomNavPaddingRight = bottomNav.getPaddingRight();
            final int bottomNavPaddingBottom = bottomNav.getPaddingBottom();
            // BottomNavigationView 导航栏 inset 绑定到自身，背景延伸到系统导航栏后方
            ViewCompat.setOnApplyWindowInsetsListener(bottomNav, (v, insets) -> {
                int bottom = insets.getInsets(WindowInsetsCompat.Type.navigationBars()).bottom;
                v.setPadding(bottomNavPaddingLeft,
                        bottomNavPaddingTop,
                        bottomNavPaddingRight,
                        bottomNavPaddingBottom + bottom);
                return insets;
            });
        }
    }

    private Dialog loadingDialog;
    private long dialogShowTimestamp = 0L;
    private static final long MIN_DIALOG_SHOW_TIME = 500; // minimum display duration in ms
    private Runnable pendingDismissRunnable;

    @Override
    protected void onDestroy() {
        if (pendingDismissRunnable != null && loadingDialog != null && loadingDialog.getWindow() != null) {
            loadingDialog.getWindow().getDecorView().removeCallbacks(pendingDismissRunnable);
        }
        pendingDismissRunnable = null;

        safeDismiss();
        super.onDestroy();
    }

    private void safeDismiss() {
        try {
            if (loadingDialog != null && loadingDialog.isShowing()) {
                loadingDialog.dismiss();
            }
        } catch (Exception e) {
            // 忽略异常，防止因为 Activity 已经销毁导致的崩溃
        } finally {
            loadingDialog = null;
        }
    }

    private DialogInterface.OnDismissListener listener;

    public void setOnDismissListener(DialogInterface.OnDismissListener listener) {
        this.listener = listener;
    }

    public void showLoadingDialog() {
        showLoadingDialog(true);
    }

    public void showLoadingDialog(boolean cancelable) {
        if (loadingDialog == null) {
            MaterialAlertDialogBuilder builder = new MaterialAlertDialogBuilder(this);
            builder.setCancelable(cancelable);
            builder.setView(R.layout.layout_dialog_progress_bar);
            loadingDialog = builder.create();
            loadingDialog.setOnDismissListener(new DialogInterface.OnDismissListener() {
                @Override
                public void onDismiss(DialogInterface iDialog) {
                    // delay dismiss
                    if (listener != null) {
                        listener.onDismiss(iDialog);
                    }

                    if (pendingDismissRunnable != null && loadingDialog != null && loadingDialog.getWindow() != null) {
                        loadingDialog.getWindow().getDecorView().removeCallbacks(pendingDismissRunnable);
                    }
                }
            });
        }

        if (!loadingDialog.isShowing()) {
            loadingDialog.show();
            dialogShowTimestamp = SystemClock.elapsedRealtime();
        }
    }

    public void dismissLoadingDialog() {
        if (loadingDialog == null || !loadingDialog.isShowing()) {
            return;
        }

        // If the activity has already started to be destroyed, close it directly without delay
        if (isFinishing() || isDestroyed()) {
            safeDismiss();
            return;
        }

        long elapsed = SystemClock.elapsedRealtime() - dialogShowTimestamp;
        if (elapsed >= MIN_DIALOG_SHOW_TIME) {
            safeDismiss();
        } else {
            //deferred destroy
            if (pendingDismissRunnable != null && loadingDialog.getWindow() != null) {
                loadingDialog.getWindow().getDecorView().removeCallbacks(pendingDismissRunnable);
            }

            pendingDismissRunnable = new Runnable() {
                @Override
                public void run() {
                    // check the activity state and dialog status again
                    if (!isFinishing() && !isDestroyed() && loadingDialog != null && loadingDialog.isShowing()) {
                        safeDismiss();
                    }
                    pendingDismissRunnable = null;
                }
            };

            if (loadingDialog != null && loadingDialog.getWindow() != null) {
                long delay = MIN_DIALOG_SHOW_TIME - elapsed;
                loadingDialog.getWindow().getDecorView().postDelayed(pendingDismissRunnable, delay);
            }
        }
    }
}
