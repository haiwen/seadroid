package com.seafile.seadroid2.view.webview.strategy;

import android.view.View;

import androidx.annotation.Nullable;
import androidx.core.view.ViewCompat;
import androidx.core.view.WindowInsetsCompat;

import com.seafile.seadroid2.view.webview.IWebViewActionStrategy;

public class PageStatusHeightGetStrategy implements IWebViewActionStrategy {
    @Nullable
    private final View anchorView;

    public PageStatusHeightGetStrategy(@Nullable View anchorView) {
        this.anchorView = anchorView;
    }

    @Override
    public String route(String paramsStr) {
        //page.status.height.get
        int height = 0;
        if (anchorView != null) {
            WindowInsetsCompat insets = ViewCompat.getRootWindowInsets(anchorView);
            if (insets != null) {
                height = insets.getInsets(WindowInsetsCompat.Type.statusBars()
                        | WindowInsetsCompat.Type.displayCutout()).top;
            }
            if (height == 0) {
                int resId = anchorView.getResources()
                        .getIdentifier("status_bar_height", "dimen", "android");
                if (resId > 0) {
                    height = anchorView.getResources().getDimensionPixelSize(resId);
                }
            }
        }
        return String.valueOf(height);
    }
}
