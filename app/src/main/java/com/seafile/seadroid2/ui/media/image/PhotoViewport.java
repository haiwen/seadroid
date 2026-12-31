package com.seafile.seadroid2.ui.media.image;

import android.graphics.Matrix;
import android.graphics.RectF;
import android.os.Bundle;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;

import com.seafile.seadroid2.view.photoview.PhotoView;

import java.util.Map;

final class PhotoViewport {
    private static final String KEY_STORE_KEYS = "photo_viewport_keys";
    private static final String KEY_STORE_SCALES = "photo_viewport_scales";
    private static final String KEY_STORE_CENTER_XS = "photo_viewport_center_xs";
    private static final String KEY_STORE_CENTER_YS = "photo_viewport_center_ys";
    private static final int SCALE_TOLERANCE_ULPS = 4;

    final float scale;
    final float centerX;
    final float centerY;

    private PhotoViewport(float scale, float centerX, float centerY) {
        this.scale = scale;
        this.centerX = centerX;
        this.centerY = centerY;
    }

    private static boolean isValid(float scale, float centerX, float centerY) {
        return Float.isFinite(scale) && scale > 0f
                && Float.isFinite(centerX) && Float.isFinite(centerY);
    }

    @Nullable
    static PhotoViewport create(float scale, float centerX, float centerY) {
        return isValid(scale, centerX, centerY) ? new PhotoViewport(scale, centerX, centerY) : null;
    }

    static boolean isDefaultScale(float scale, float minScale) {
        return !Float.isFinite(scale) || scale <= minScale || sameScale(scale, minScale);
    }

    @Nullable
    static PhotoViewport capture(PhotoView view, @Nullable PhotoViewport previous) {
        RectF bounds = view.getDisplayRect();
        if (bounds == null || bounds.isEmpty() || view.getWidth() == 0 || view.getHeight() == 0) {
            return previous;
        }
        float scale = Math.min(view.getScale(), view.getMaximumScale());
        if (isDefaultScale(scale, view.getMinimumScale())) {
            return null;
        }
        float x = (view.getWidth() / 2f - bounds.left) / bounds.width();
        float y = (view.getHeight() / 2f - bounds.top) / bounds.height();
        if (previous != null && sameScale(scale, previous.scale)) {
            scale = previous.scale;
            x = preserveFocus(x, previous.centerX, bounds.width(), view.getWidth());
            y = preserveFocus(y, previous.centerY, bounds.height(), view.getHeight());
        }
        return create(scale, x, y);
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
        if (!isValid(scale, centerX, centerY)) {
            return;
        }
        float minScale = view.getMinimumScale();
        float clampedScale = Math.max(minScale, Math.min(scale, view.getMaximumScale()));
        view.setScale(minScale);
        if (isDefaultScale(clampedScale, minScale)) {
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

    static void saveAll(Map<String, PhotoViewport> viewports, @NonNull Bundle outState) {
        if (viewports.isEmpty()) {
            return;
        }
        int count = viewports.size();
        String[] keys = new String[count];
        float[] scales = new float[count];
        float[] centerXs = new float[count];
        float[] centerYs = new float[count];
        int i = 0;
        for (Map.Entry<String, PhotoViewport> entry : viewports.entrySet()) {
            keys[i] = entry.getKey();
            PhotoViewport viewport = entry.getValue();
            scales[i] = viewport.scale;
            centerXs[i] = viewport.centerX;
            centerYs[i] = viewport.centerY;
            i++;
        }
        outState.putStringArray(KEY_STORE_KEYS, keys);
        outState.putFloatArray(KEY_STORE_SCALES, scales);
        outState.putFloatArray(KEY_STORE_CENTER_XS, centerXs);
        outState.putFloatArray(KEY_STORE_CENTER_YS, centerYs);
    }

    static void restoreAll(@Nullable Bundle savedInstanceState, Map<String, PhotoViewport> target) {
        if (savedInstanceState == null) {
            return;
        }
        String[] keys = savedInstanceState.getStringArray(KEY_STORE_KEYS);
        float[] scales = savedInstanceState.getFloatArray(KEY_STORE_SCALES);
        float[] centerXs = savedInstanceState.getFloatArray(KEY_STORE_CENTER_XS);
        float[] centerYs = savedInstanceState.getFloatArray(KEY_STORE_CENTER_YS);
        if (keys == null || scales == null || centerXs == null || centerYs == null) {
            return;
        }
        int count = Math.min(keys.length,
                Math.min(scales.length, Math.min(centerXs.length, centerYs.length)));
        for (int i = 0; i < count; i++) {
            String key = keys[i];
            if (key == null || key.isEmpty()) {
                continue;
            }
            PhotoViewport viewport = create(scales[i], centerXs[i], centerYs[i]);
            if (viewport != null) {
                target.put(key, viewport);
            }
        }
    }
}
