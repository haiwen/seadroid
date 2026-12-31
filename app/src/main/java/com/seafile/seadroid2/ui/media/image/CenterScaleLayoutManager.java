package com.seafile.seadroid2.ui.media.image;

import android.content.Context;
import android.graphics.PointF;
import android.view.View;

import androidx.annotation.NonNull;
import androidx.recyclerview.widget.LinearLayoutManager;
import androidx.recyclerview.widget.LinearSmoothScroller;
import androidx.recyclerview.widget.RecyclerView;

import com.seafile.seadroid2.R;

public class CenterScaleLayoutManager extends LinearLayoutManager {

    private static final float DEFAULT_MAX_SCALE = 1.2f;
    private final int itemWidth;

    private OnCenterItemChangedListener centerItemChangedListener;
    // Layout, snapping and pager-driven scrolling must never select a different photo.
    private boolean userDragging;
    private boolean sawUserDrag;
    private boolean userDraggedHorizontally;
    private int pendingCenter = RecyclerView.NO_POSITION;
    private final Context context;

    public CenterScaleLayoutManager(Context context) {
        super(context, HORIZONTAL, false);
        this.context = context;
        itemWidth = context.getResources().getDimensionPixelSize(R.dimen.carousel_item_width);
    }

    private RecyclerView recyclerView;

    @Override
    public void onAttachedToWindow(RecyclerView view) {
        super.onAttachedToWindow(view);
        this.recyclerView = view;
    }

    @Override
    public void onDetachedFromWindow(RecyclerView view, RecyclerView.Recycler recycler) {
        cancelPendingScroll();
        super.onDetachedFromWindow(view, recycler);
        recyclerView = null;
    }

    public Context getContext() {
        return context;
    }

    public void setOnCenterItemChangedListener(OnCenterItemChangedListener listener) {
        this.centerItemChangedListener = listener;
    }

    @Override
    public void onLayoutChildren(@NonNull RecyclerView.Recycler recycler, @NonNull RecyclerView.State state) {
        if (!state.isPreLayout() && pendingCenter != RecyclerView.NO_POSITION && pendingCenter < state.getItemCount()) {
            int space = getWidth() - getPaddingLeft() - getPaddingRight();
            scrollToPositionWithOffset(pendingCenter, (space - itemWidth) / 2);
            pendingCenter = RecyclerView.NO_POSITION;
        }
        super.onLayoutChildren(recycler, state);
        scaleChildren();
    }

    @Override
    public void onScrollStateChanged(int state) {
        super.onScrollStateChanged(state);
        if (state == RecyclerView.SCROLL_STATE_DRAGGING) {
            cancelPendingScroll();
            userDragging = true;
            sawUserDrag = true;
        } else if (state == RecyclerView.SCROLL_STATE_SETTLING) {
            userDragging = false;
        } else if (state == RecyclerView.SCROLL_STATE_IDLE) {
            userDragging = false;
            if (!sawUserDrag) {
                return;
            }
            boolean dragged = userDraggedHorizontally;
            sawUserDrag = false;
            userDraggedHorizontally = false;
            if (centerItemChangedListener == null) {
                return;
            }
            if (dragged) {
                if (currentCenterPosition != RecyclerView.NO_POSITION) {
                    centerItemChangedListener.onCenterItemChanged(currentCenterPosition);
                }
            } else {
                centerItemChangedListener.onDragInterruptedWithoutScroll();
            }
        }
    }

    private void resetDragTracking() {
        userDragging = false;
        sawUserDrag = false;
        userDraggedHorizontally = false;
    }

    // Horizontal padding centers the first and last items without placeholder rows.
    void resizeStrip(View strip, int page) {
        int edge = Math.max(0, (strip.getWidth() - itemWidth) / 2);
        strip.setPadding(edge, strip.getPaddingTop(), edge, strip.getPaddingBottom());
        centerOnNextLayout(page);
    }

    void centerOnNextLayout(int position) {
        cancelPendingScroll();
        resetDragTracking();
        pendingCenter = position;
        requestLayout();
    }

    @Override
    public int scrollHorizontallyBy(int dx, RecyclerView.Recycler recycler, RecyclerView.State state) {
        int scrolled = super.scrollHorizontallyBy(dx, recycler, state);
        if (userDragging && scrolled != 0) {
            userDraggedHorizontally = true;
        }
        scaleChildren();
        return scrolled;
    }

    private int currentCenterPosition = RecyclerView.NO_POSITION;

    private void scaleChildren() {
        int center = (getWidth() + getPaddingLeft() - getPaddingRight()) / 2;
        int closest = Integer.MAX_VALUE;
        currentCenterPosition = RecyclerView.NO_POSITION;
        float radius = itemWidth * DEFAULT_MAX_SCALE / 2f;
        for (int i = 0; i < getChildCount(); i++) {
            View child = getChildAt(i);
            if (child == null) {
                continue;
            }
            int distance = Math.abs((child.getLeft() + child.getRight()) / 2 - center);
            float scale = 1f + (DEFAULT_MAX_SCALE - 1f) * Math.max(0f, 1f - distance / radius);
            if (child.getScaleX() != scale) {
                child.setScaleX(scale);
                child.setScaleY(scale);
            }
            if (distance < closest && getPosition(child) != RecyclerView.NO_POSITION) {
                closest = distance;
                currentCenterPosition = getPosition(child);
            }
        }
    }

    private int scrollTarget = RecyclerView.NO_POSITION;
    private final Runnable centerTarget = () -> {
        int position = scrollTarget;
        scrollTarget = RecyclerView.NO_POSITION;
        if (recyclerView == null || position < 0 || position >= getItemCount()) {
            return;
        }
        if (findViewByPosition(position) == null) {
            centerOnNextLayout(position);
            return;
        }
        CenterSmoothScroller scroller = new CenterSmoothScroller(this);
        scroller.setTargetPosition(position);
        startSmoothScroll(scroller);
    };

    private void cancelPendingScroll() {
        if (recyclerView != null && scrollTarget != RecyclerView.NO_POSITION) {
            recyclerView.removeCallbacks(centerTarget);
        }
        scrollTarget = RecyclerView.NO_POSITION;
    }

    public void scrollToPositionWithCenter(int position) {
        if (recyclerView == null || position == RecyclerView.NO_POSITION) {
            return;
        }
        resetDragTracking();
        // A fast swipe may publish several selections before the next layout.
        boolean post = scrollTarget == RecyclerView.NO_POSITION;
        scrollTarget = position;
        if (post) {
            recyclerView.post(centerTarget);
        }
    }

    private static class CenterSmoothScroller extends LinearSmoothScroller {

        private final CenterScaleLayoutManager layoutManager;

        CenterSmoothScroller(CenterScaleLayoutManager layoutManager) {
            super(layoutManager.getContext());
            this.layoutManager = layoutManager;
        }

        @Override
        public PointF computeScrollVectorForPosition(int targetPosition) {
            return layoutManager.computeScrollVectorForPosition(targetPosition);
        }

        @Override
        public int calculateDtToFit(int viewStart, int viewEnd, int boxStart, int boxEnd, int snapPreference) {
            int viewCenter = (viewStart + viewEnd) / 2;
            int boxCenter = (boxStart + boxEnd) / 2;
            return boxCenter - viewCenter;
        }

        @Override
        protected int calculateTimeForScrolling(int dx) {
            return Math.min(200, super.calculateTimeForScrolling(dx));
        }
    }

    public interface OnCenterItemChangedListener {
        void onCenterItemChanged(int position);

        default void onDragInterruptedWithoutScroll() {
        }
    }
}



