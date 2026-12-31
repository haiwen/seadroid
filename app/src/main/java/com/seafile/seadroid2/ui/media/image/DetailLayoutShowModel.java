package com.seafile.seadroid2.ui.media.image;

import com.seafile.seadroid2.view.photoview.ScrollStatus;

final class DetailLayoutShowModel {
    final float toolbarAlpha;
    final ScrollStatus status;

    private DetailLayoutShowModel(float toolbarAlpha, ScrollStatus status) {
        this.toolbarAlpha = toolbarAlpha;
        this.status = status;
    }

    static DetailLayoutShowModel dragging(boolean open, float distance, float threshold) {
        float progress = Math.min(1f, distance / threshold);
        return new DetailLayoutShowModel(open ? progress : 1f - progress, ScrollStatus.SCROLLING);
    }

    static DetailLayoutShowModel settled(boolean open, boolean cancelled) {
        return new DetailLayoutShowModel(open ? 0f : 1f,
                cancelled ? ScrollStatus.CANCELLED : ScrollStatus.FINISHED);
    }
}
