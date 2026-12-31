package com.seafile.seadroid2.view.photoview;

/**
 * Interface definition for a callback to be invoked when the photo is experiencing a drag event
 */
public interface OnViewDragListener {

    /**
     * Callback for when the photo is experiencing a drag event. This cannot be invoked when the
     * user is scaling.
     *
     * @param dx The change of the coordinates in the x-direction
     * @param dy The change of the coordinates in the y-direction
     */
    void onDrag(ScrollDirection direction, float dx, float dy);

    /**
     * Callback for vertical edge drags that may be taken over by an outer gesture (such as the
     * photo details sheet). Return {@code true} to lock vertical drag delivery until the touch
     * gesture ends or is cancelled.
     */
    default boolean onVerticalDrag(ScrollDirection direction, float dx, float dy) {
        onDrag(direction, dx, dy);
        return false;
    }
}
