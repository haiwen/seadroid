package com.seafile.seadroid2.view.photoview;

public interface OnViewActionEndListener {

    void onEnd();

    default void onCancel() {
        onEnd();
    }
}
