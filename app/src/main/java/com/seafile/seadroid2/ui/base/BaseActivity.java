package com.seafile.seadroid2.ui.base;

import android.app.Dialog;
import android.content.DialogInterface;
import android.os.Bundle;
import android.os.SystemClock;
import android.view.View;
import android.view.ViewGroup;

import androidx.activity.EdgeToEdge;
import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.appcompat.app.AppCompatActivity;
import androidx.appcompat.widget.Toolbar;
import androidx.core.graphics.Insets;
import androidx.core.view.ViewCompat;
import androidx.core.view.WindowInsetsAnimationCompat;
import androidx.core.view.WindowInsetsCompat;

import com.google.android.material.dialog.MaterialAlertDialogBuilder;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.framework.util.SLogs;

import java.util.List;
import java.util.function.BooleanSupplier;

/**
 * A base activity that handles common functionality in the app. This includes Action Bar tweaks.
 */
public class BaseActivity extends AppCompatActivity {

    private Toolbar mToolbar;

    @Override
    protected void onCreate(Bundle savedInstanceState) {
        // Android 15+ enforces edge-to-edge; subclasses may override enableEdgeToEdge() to customize system bar styles.
        enableEdgeToEdge();

        super.onCreate(savedInstanceState);
    }

    /**
     * Enables edge-to-edge display with default auto-contrast system bar styles.
     * Subclasses with dark full-screen or custom-colored system bars can override this method.
     */
    protected void enableEdgeToEdge() {
        EdgeToEdge.enable(this);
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

    public void applyEdgeToEdge(View view, @Nullable View topBar) {
        if (view == null) {
            throw new IllegalArgumentException("view is null");
        }
        setupInsets(view, topBar);
    }

    /**
     * Binds system bar and display cutout insets directly to concrete components.
     * - Top: binds to the Toolbar (or custom topBar) so its background extends into the status bar;
     *   pages without a top bar fall back to the root container.
     * - Bottom: binds to BottomNavigationView when visible so its background extends into the
     *   navigation bar; otherwise the root container handles the bottom inset.
     * - Left/Right: handled on the root container using systemBars | displayCutout so landscape
     *   cutouts do not obscure content.
     * - NavigationRailView (if present): handles top status/cutout inset only so left/bottom
     *   insets are not double-applied with the root container.
     */
    public static void setupInsets(View root) {
        setupInsets(root, root.findViewById(R.id.toolbar_actionbar));
    }

    public static void setupInsets(View root, @Nullable View topBar) {
        boolean hasTopBar = topBar != null;

        View bottomNav = root.findViewById(R.id.nav_bottom_view);
        boolean hasBottomNav = bottomNav != null;

        View navRail = root.findViewById(R.id.nav_rail);
        boolean hasNavRail = navRail != null;

        final int rootPaddingLeft = root.getPaddingLeft();
        final int rootPaddingTop = root.getPaddingTop();
        final int rootPaddingRight = root.getPaddingRight();
        final int rootPaddingBottom = root.getPaddingBottom();

        final int safeAreaMask = WindowInsetsCompat.Type.systemBars()
                | WindowInsetsCompat.Type.displayCutout();
        final int topBarMask = WindowInsetsCompat.Type.statusBars()
                | WindowInsetsCompat.Type.displayCutout();

        // Root container handles left/right safe area, top fallback (when there is no top bar),
        // and bottom fallback (when BottomNavigationView is absent or hidden).
        ViewCompat.setOnApplyWindowInsetsListener(root, (v, insets) -> {
            Insets safeArea = insets.getInsets(safeAreaMask);

            boolean bottomNavVisible = hasBottomNav && bottomNav.getVisibility() == View.VISIBLE;
            int top = hasTopBar ? rootPaddingTop : rootPaddingTop + safeArea.top;
            int bottom = bottomNavVisible
                    ? rootPaddingBottom : rootPaddingBottom + safeArea.bottom;
            v.setPadding(rootPaddingLeft + safeArea.left, top,
                    rootPaddingRight + safeArea.right, bottom);
            return insets;
        });

        if (hasTopBar) {
            final int toolbarPaddingLeft = topBar.getPaddingLeft();
            final int toolbarPaddingTop = topBar.getPaddingTop();
            final int toolbarPaddingRight = topBar.getPaddingRight();
            final int toolbarPaddingBottom = topBar.getPaddingBottom();
            final int toolbarInitialHeight = topBar.getLayoutParams() == null
                    ? ViewGroup.LayoutParams.WRAP_CONTENT : topBar.getLayoutParams().height;
            ViewCompat.setOnApplyWindowInsetsListener(topBar, (v, insets) -> {
                int top = insets.getInsets(topBarMask).top;
                v.setPadding(toolbarPaddingLeft,
                        toolbarPaddingTop + top,
                        toolbarPaddingRight,
                        toolbarPaddingBottom);

                // Keep the original fixed bar height and recompute from it on every callback so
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

        if (hasNavRail) {
            final int navRailPaddingLeft = navRail.getPaddingLeft();
            final int navRailPaddingTop = navRail.getPaddingTop();
            final int navRailPaddingRight = navRail.getPaddingRight();
            final int navRailPaddingBottom = navRail.getPaddingBottom();
            // Override Material NavigationRailView's default insets listener so top aligns with
            // the status bar / cutout while left and bottom are handled once by the root container.
            ViewCompat.setOnApplyWindowInsetsListener(navRail, (v, insets) -> {
                int top = insets.getInsets(topBarMask).top;
                v.setPadding(navRailPaddingLeft,
                        navRailPaddingTop + top,
                        navRailPaddingRight,
                        navRailPaddingBottom);
                return insets;
            });
        }

        if (hasBottomNav) {
            final int bottomNavPaddingLeft = bottomNav.getPaddingLeft();
            final int bottomNavPaddingTop = bottomNav.getPaddingTop();
            final int bottomNavPaddingRight = bottomNav.getPaddingRight();
            final int bottomNavPaddingBottom = bottomNav.getPaddingBottom();
            // Bind BottomNavigationView navigation bar inset to itself so its background extends
            // behind the system navigation bar.
            ViewCompat.setOnApplyWindowInsetsListener(bottomNav, (v, insets) -> {
                int bottom = insets.getInsets(WindowInsetsCompat.Type.navigationBars()).bottom;
                v.setPadding(bottomNavPaddingLeft,
                        bottomNavPaddingTop,
                        bottomNavPaddingRight,
                        bottomNavPaddingBottom + bottom);
                return insets;
            });
        }

        if (root.isAttachedToWindow()) {
            ViewCompat.requestApplyInsets(root);
        }
    }

    public static void applyImeBottomInset(@NonNull View target, boolean useHeightInsteadOfMargin) {
        applyImeBottomInset(target, useHeightInsteadOfMargin, null);
    }

    /**
     * Applies keyboard (IME) bottom inset relative to the system bar inset already handled by the
     * root container. Supports both API 28-29 (via OnApplyWindowInsetsListener) and API 30+
     * (smooth per-frame animation via WindowInsetsAnimationCompat plus non-animated fallback).
     *
     * @param target                   The view whose bottom margin or height tracks IME height.
     * @param useHeightInsteadOfMargin If true, sets layoutParams.height; otherwise sets bottomMargin.
     * @param shouldApply              Optional predicate evaluated on each insets update; when it
     *                                 returns false (e.g. a dialog already resized by the framework),
     *                                 the target resets to its initial size/margin without adding IME offset.
     */
    public static void applyImeBottomInset(
            @NonNull View target,
            boolean useHeightInsteadOfMargin,
            @Nullable BooleanSupplier shouldApply) {
        final ViewGroup.LayoutParams initialParams = target.getLayoutParams();
        final int initialSize = useHeightInsteadOfMargin
                ? (initialParams != null ? Math.max(0, initialParams.height) : 0)
                : (initialParams instanceof ViewGroup.MarginLayoutParams
                ? ((ViewGroup.MarginLayoutParams) initialParams).bottomMargin : 0);

        final boolean[] isAnimating = {false};

        final java.util.function.IntConsumer applyOffset = rawImeOffset -> {
            int imeOffset = (shouldApply == null || shouldApply.getAsBoolean()) ? rawImeOffset : 0;
            ViewGroup.LayoutParams lp = target.getLayoutParams();
            if (lp == null) {
                return;
            }
            if (useHeightInsteadOfMargin) {
                int targetHeight = initialSize + imeOffset;
                if (lp.height != targetHeight) {
                    lp.height = targetHeight;
                    target.setLayoutParams(lp);
                }
            } else if (lp instanceof ViewGroup.MarginLayoutParams) {
                ViewGroup.MarginLayoutParams mlp = (ViewGroup.MarginLayoutParams) lp;
                int targetMargin = initialSize + imeOffset;
                if (mlp.bottomMargin != targetMargin) {
                    mlp.bottomMargin = targetMargin;
                    target.setLayoutParams(mlp);
                }
            }
        };

        ViewCompat.setOnApplyWindowInsetsListener(target, (v, insets) -> {
            if (!isAnimating[0]) {
                applyOffset.accept(computeImeBottomOffset(insets));
            }
            return insets;
        });

        ViewCompat.setWindowInsetsAnimationCallback(target,
                new WindowInsetsAnimationCompat.Callback(
                        WindowInsetsAnimationCompat.Callback.DISPATCH_MODE_CONTINUE_ON_SUBTREE) {
                    @Override
                    public void onPrepare(@NonNull WindowInsetsAnimationCompat animation) {
                        if ((animation.getTypeMask() & WindowInsetsCompat.Type.ime()) != 0) {
                            isAnimating[0] = true;
                        }
                    }

                    @NonNull
                    @Override
                    public WindowInsetsCompat onProgress(
                            @NonNull WindowInsetsCompat insets,
                            @NonNull List<WindowInsetsAnimationCompat> runningAnimations) {
                        applyOffset.accept(computeImeBottomOffset(insets));
                        return insets;
                    }

                    @Override
                    public void onEnd(@NonNull WindowInsetsAnimationCompat animation) {
                        if ((animation.getTypeMask() & WindowInsetsCompat.Type.ime()) != 0) {
                            isAnimating[0] = false;
                            WindowInsetsCompat rootInsets = ViewCompat.getRootWindowInsets(target);
                            if (rootInsets != null) {
                                applyOffset.accept(computeImeBottomOffset(rootInsets));
                            }
                        }
                    }
                });

        if (target.isAttachedToWindow()) {
            ViewCompat.requestApplyInsets(target);
        }
    }

    public static int computeImeBottomOffset(@NonNull WindowInsetsCompat insets) {
        Insets imeInsets = insets.getInsets(WindowInsetsCompat.Type.ime());
        Insets systemBars = insets.getInsets(WindowInsetsCompat.Type.systemBars()
                | WindowInsetsCompat.Type.displayCutout());
        return Math.max(0, imeInsets.bottom - systemBars.bottom);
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
            // Ignore the exception to avoid a crash caused by the Activity already being destroyed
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
