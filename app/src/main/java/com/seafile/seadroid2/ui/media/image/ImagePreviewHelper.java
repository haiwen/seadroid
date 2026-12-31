package com.seafile.seadroid2.ui.media.image;

// Track displacement from the settled position, not the sum of all motion events.
final class ImagePreviewHelper {
    private final float travel;
    private final float threshold;
    private float distance;

    ImagePreviewHelper(float travel, float threshold) {
        this.travel = travel;
        this.threshold = Math.min(threshold, travel);
    }

    boolean drag(boolean open, float dy) {
        float next = Math.max(0f, Math.min(travel, distance + (open ? dy : -dy)));
        if (next == distance) {
            return false;
        }
        distance = next;
        return true;
    }

    float openFraction(boolean open) {
        float progress = distance / travel;
        return open ? 1f - progress : progress;
    }

    DetailLayoutShowModel appearance(boolean open) {
        return DetailLayoutShowModel.dragging(open, distance, threshold);
    }

    boolean shouldToggle() {
        return distance >= threshold;
    }

    void reset() {
        distance = 0f;
    }
}
