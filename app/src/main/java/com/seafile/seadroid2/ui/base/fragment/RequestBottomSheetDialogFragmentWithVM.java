package com.seafile.seadroid2.ui.base.fragment;

import android.app.Dialog;
import android.graphics.Color;
import android.os.Build;
import android.os.Bundle;
import android.text.TextUtils;
import android.view.LayoutInflater;
import android.view.View;
import android.view.ViewGroup;
import android.view.Window;
import android.view.WindowManager;
import android.widget.FrameLayout;
import android.widget.LinearLayout;
import android.widget.ProgressBar;
import android.widget.TextView;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;

import com.blankj.utilcode.util.KeyboardUtils;
import com.google.android.material.bottomsheet.BottomSheetBehavior;
import com.google.android.material.bottomsheet.BottomSheetDialog;
import com.google.android.material.button.MaterialButton;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.baseviewmodel.BaseViewModel;
import com.seafile.seadroid2.ui.base.BaseActivity;
import com.seafile.seadroid2.ui.dialog_fragment.listener.OnRefreshDataListener;

public abstract class RequestBottomSheetDialogFragmentWithVM<VM extends BaseViewModel> extends BaseBottomSheetDialogFragmentWithVM<VM> {
    /**
     * Delay before the IME is shown. The bottom sheet has to finish its enter animation first,
     * otherwise the keyboard slides in on top of a dialog that is still appearing.
     */
    public final long IME_SHOW_DELAY_MS = 200;

    // Use this instance of the interface to deliver action events
    private OnRefreshDataListener mListener;

    public void setRefreshListener(OnRefreshDataListener mListener) {
        this.mListener = mListener;
    }

    public void refreshData() {
        if (mListener != null) {
            mListener.onActionStatus(true);
        }
    }

    public void refreshData(boolean status) {
        if (mListener != null) {
            mListener.onActionStatus(status);
        }
    }

    protected abstract int getLayoutId();

    protected abstract String getTitle();

    protected abstract void onPositiveClick();

    protected void onNegativeClicked() {
        dismissDialogWithIme();
    }

    private View rootView;
    private LinearLayout childContainerView;
    private MaterialButton positiveView;
    private MaterialButton negativeView;
    private ProgressBar loadingBar;

    public View getDialogView() {
        return rootView;
    }

    public TextView getPositiveView() {
        return positiveView;
    }

    public TextView getNegativeView() {
        return negativeView;
    }

    public ProgressBar getLoadingBar() {
        return loadingBar;
    }

    public void showLoading(boolean isShow) {
        if (positiveView != null) {
            positiveView.setVisibility(isShow ? View.GONE : View.VISIBLE);
        }
        if (negativeView != null) {
            negativeView.setVisibility(isShow ? View.GONE : View.VISIBLE);
        }
        if (loadingBar != null) {
            loadingBar.setVisibility(isShow ? View.VISIBLE : View.GONE);
        }
    }

    // first call
    @NonNull
    @Override
    public Dialog onCreateDialog(Bundle savedInstanceState) {
        BottomSheetDialog bottomSheetDialog = new BottomSheetDialog(requireContext());
        bottomSheetDialog.setCancelable(true);
        bottomSheetDialog.setCanceledOnTouchOutside(true);
        bottomSheetDialog.setDismissWithAnimation(true);
        return bottomSheetDialog;
    }


    //second call
    @Nullable
    @Override
    public View onCreateView(@NonNull LayoutInflater inflater, @Nullable ViewGroup container, @Nullable Bundle savedInstanceState) {

        rootView = LayoutInflater.from(requireContext()).inflate(R.layout.dialog_bottom_sheet_container, null);
        childContainerView = rootView.findViewById(R.id.child_container);

        LayoutInflater.from(requireContext()).inflate(getLayoutId(), childContainerView);

        //action bar
        TextView titleView = rootView.findViewById(R.id.title);
        if (titleView != null) {
            if (TextUtils.isEmpty(getTitle())) {
                titleView.setVisibility(View.GONE);
            } else {
                titleView.setText(getTitle());
            }
        }

        positiveView = rootView.findViewById(R.id.text_view_positive);
        negativeView = rootView.findViewById(R.id.text_view_negative);
        loadingBar = rootView.findViewById(R.id.progress_bar);

        if (positiveView != null) {
            positiveView.setOnClickListener(v -> onPositiveClick());
        }

        if (negativeView != null) {
            negativeView.setOnClickListener(new View.OnClickListener() {
                @Override
                public void onClick(View v) {
                    onNegativeClicked();
                }
            });
        }

        initView(childContainerView);
        initViewModel();

        return rootView;
    }


    //third call
    @Override
    public void onViewCreated(@NonNull View view, @Nullable Bundle savedInstanceState) {
        super.onViewCreated(view, savedInstanceState);

        initDialog();
        initRootView();
    }

    private BottomSheetBehavior<FrameLayout> bottomSheetBehavior;

    private void initDialog() {
        BottomSheetDialog bottomSheetDialog = (BottomSheetDialog) getDialog();
        if (bottomSheetDialog != null) {
            bottomSheetBehavior = bottomSheetDialog.getBehavior();
            bottomSheetBehavior.setState(BottomSheetBehavior.STATE_EXPANDED);

            // On API 28/29, WindowInsetsCompat derives IME height from content/visible insets,
            // which SOFT_INPUT_ADJUST_NOTHING suppresses. Switch to ADJUST_RESIZE below API 30
            // so input dialogs reliably avoid the soft keyboard.
            if (Build.VERSION.SDK_INT < Build.VERSION_CODES.R) {
                Window window = bottomSheetDialog.getWindow();
                if (window != null) {
                    window.setSoftInputMode(WindowManager.LayoutParams.SOFT_INPUT_ADJUST_RESIZE);
                }
            }
        }
    }


    public void dismissDialogWithIme() {
        KeyboardUtils.hideSoftInput(getDialog().getWindow());
        dismiss();
    }

    private void initRootView() {
        BaseActivity.applyImeBottomInset(rootView, false, this::shouldApplyManualImeInset);
    }

    private boolean shouldApplyManualImeInset() {
        if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.R) {
            return true;
        }
        Dialog dialog = getDialog();
        if (!(dialog instanceof BottomSheetDialog)) {
            return false;
        }
        // BottomSheetDialog.onAttachedToWindow() sets container.fitsSystemWindows(!drawEdgeToEdge)
        // and WindowCompat.setDecorFitsSystemWindows(window, !drawEdgeToEdge). When the container
        // fits system windows under ADJUST_RESIZE, the framework already shrinks the dialog above
        // the IME, so adding manual bottomMargin would double-offset the sheet.
        View container = dialog.findViewById(com.google.android.material.R.id.container);
        if (container != null) {
            return !container.getFitsSystemWindows();
        }
        Window window = dialog.getWindow();
        return ((BottomSheetDialog) dialog).getEdgeToEdgeEnabled()
                && window != null
                && Color.alpha(window.getNavigationBarColor()) < 255;
    }

    protected void initView(LinearLayout containerView) {
    }

    protected void initViewModel() {
    }
}
