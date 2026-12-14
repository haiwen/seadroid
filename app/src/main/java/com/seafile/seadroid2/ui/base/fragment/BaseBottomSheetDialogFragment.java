package com.seafile.seadroid2.ui.base.fragment;

import android.app.Activity;
import android.widget.FrameLayout;

import androidx.coordinatorlayout.widget.CoordinatorLayout;
import androidx.core.view.ViewCompat;
import androidx.core.view.WindowInsetsCompat;
import androidx.window.layout.WindowMetricsCalculator;

import com.google.android.material.bottomsheet.BottomSheetBehavior;
import com.google.android.material.bottomsheet.BottomSheetDialog;
import com.google.android.material.bottomsheet.BottomSheetDialogFragment;
import com.seafile.seadroid2.R;

public abstract class BaseBottomSheetDialogFragment extends BottomSheetDialogFragment {

    public BottomSheetBehavior<FrameLayout> behavior;

//    @NonNull
//    @Override
//    public Dialog onCreateDialog(Bundle savedInstanceState) {
//        BottomSheetDialog bottomSheetDialog = new BottomSheetDialog(requireContext());
//        bottomSheetDialog.setCancelable(true);
//        bottomSheetDialog.setCanceledOnTouchOutside(true);
//        bottomSheetDialog.setDismissWithAnimation(true);
//        return bottomSheetDialog;
//    }
////
    @Override
    public void onStart() {
        super.onStart();
//        ((View) getLayoutRootView().getParent()).setBackgroundResource(R.color.transparent);

        BottomSheetDialog dialog = (BottomSheetDialog) getDialog();
        if (dialog == null) {
            return;
        }
        FrameLayout bottomSheet = dialog.getDelegate().findViewById(R.id.design_bottom_sheet);

        if (bottomSheet != null) {
            int height = getHeight();
            if (height > 0) {
                CoordinatorLayout.LayoutParams layoutParams = (CoordinatorLayout.LayoutParams) bottomSheet.getLayoutParams();
                layoutParams.height = height;
            }
            behavior = BottomSheetBehavior.from(bottomSheet);
            behavior.setState(BottomSheetBehavior.STATE_HALF_EXPANDED);
        }
        //        View outSide = dialog.getDelegate().findViewById(com.google.android.material.R.id.touch_outside);
//        outSide.setOnClickListener(new View.OnClickListener() {
//            @Override
//            public void onClick(View v) {
//                ToastUtils.showLong("out side");
//            }
//        });
    }
////
//
    /**
     * Get the available window height excluding the bottom navigation bar inset.
     *
     * @return height in pixels, or 0 if not attached to an Activity
     */
    private int getHeight() {
        Activity activity = getActivity();
        if (activity == null) {
            return 0;
        }
        int height = WindowMetricsCalculator.getOrCreate()
                .computeCurrentWindowMetrics(activity)
                .getBounds()
                .height();
        WindowInsetsCompat insets = ViewCompat.getRootWindowInsets(activity.getWindow().getDecorView());
        if (insets != null) {
            height -= insets.getInsets(WindowInsetsCompat.Type.navigationBars()).bottom;
        }
        return Math.max(0, height);
    }

    public BottomSheetBehavior<FrameLayout> getBehavior() {
        return behavior;
    }

//    protected abstract View getLayoutRootView();
}
