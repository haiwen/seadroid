package com.seafile.seadroid2.ui.media.image;

import android.graphics.Matrix;
import android.graphics.RectF;
import android.os.Bundle;

import androidx.annotation.Nullable;

import com.seafile.seadroid2.view.photoview.PhotoView;

final class PhotoViewport {
    private static final String KEY_SCALE = "photo_scale";
    private static final String KEY_CENTER_X = "photo_center_x";
    private static final String KEY_CENTER_Y = "photo_center_y";
    private static final int SCALE_TOLERANCE_ULPS = 4;

    private final float scale;
    private final float centerX;
    private final float centerY;

    private PhotoViewport(float scale, float centerX, float centerY) {
        this.scale = scale;
        this.centerX = centerX;
        this.centerY = centerY;
    }

    @Nullable
    static PhotoViewport read(Bundle state) {
        if (!state.containsKey(KEY_SCALE)) {
            return null;
        }
        float scale = state.getFloat(KEY_SCALE);
        float centerX = state.getFloat(KEY_CENTER_X);
        float centerY = state.getFloat(KEY_CENTER_Y);
        if (!Float.isFinite(scale) || scale <= 0f || !Float.isFinite(centerX) || !Float.isFinite(centerY)) {
            return null;
        }
        return new PhotoViewport(scale, centerX, centerY);
    }

    void save(Bundle state) {
        state.putFloat(KEY_SCALE, scale);
        state.putFloat(KEY_CENTER_X, centerX);
        state.putFloat(KEY_CENTER_Y, centerY);
    }

    @Nullable
    static PhotoViewport capture(PhotoView view, @Nullable PhotoViewport previous) {
        RectF bounds = view.getDisplayRect();
        if (bounds == null || bounds.isEmpty() || view.getWidth() == 0 || view.getHeight() == 0) {
            return previous;
        }
        float scale = Math.min(view.getScale(), view.getMaximumScale());
        if (scale <= view.getMinimumScale()) {
            return null;
        }
        float x = (view.getWidth() / 2f - bounds.left) / bounds.width();
        float y = (view.getHeight() / 2f - bounds.top) / bounds.height();
        if (previous != null && sameScale(scale, previous.scale)) {
            scale = previous.scale;
            x = preserveFocus(x, previous.centerX, bounds.width(), view.getWidth());
            y = preserveFocus(y, previous.centerY, bounds.height(), view.getHeight());
        }
        return new PhotoViewport(scale, x, y);
    }

    static boolean sameScale(float actual, float requested) {
        return Float.isFinite(actual) && Float.isFinite(requested)
                && Math.abs(actual - requested) <= SCALE_TOLERANCE_ULPS * Math.ulp(requested);
    }

    // Rotation can force an axis to center or hit an edge. Keep the requested focus
    // for the return rotation unless the user moved away from that constrained position.
    static float preserveFocus(float actual, float requested, float imageSize, float viewSize) {
        float margin = Math.min(0.5f, viewSize / (2f * imageSize));
        float constrained = Math.max(margin, Math.min(requested, 1f - margin));
        return Math.abs(actual - constrained) * imageSize < 1f ? requested : actual;
    }

    void apply(PhotoView view) {
        if (!Float.isFinite(scale) || scale <= 0f || !Float.isFinite(centerX) || !Float.isFinite(centerY)) {
            return;
        }
        float minScale = view.getMinimumScale();
        float clampedScale = Math.max(minScale, Math.min(scale, view.getMaximumScale()));
        view.setScale(minScale);
        if (clampedScale <= minScale) {
            return;
        }
        RectF bounds = view.getDisplayRect();
        if (bounds == null || bounds.isEmpty()) {
            return;
        }
        Matrix matrix = new Matrix();
        matrix.setScale(clampedScale, clampedScale);
        matrix.postTranslate(translation(view.getWidth(), bounds.left, bounds.width(), centerX, clampedScale),
                translation(view.getHeight(), bounds.top, bounds.height(), centerY, clampedScale));
        view.setSuppMatrix(matrix);
    }

    static float translation(float viewSize, float start, float size, float focus, float scale) {
        return viewSize / 2f - (start + size * focus) * scale;
    }
}
