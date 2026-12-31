package com.seafile.seadroid2.ui.media.image;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.fragment.app.Fragment;
import androidx.fragment.app.FragmentActivity;
import androidx.fragment.app.FragmentManager;
import androidx.fragment.app.FragmentTransaction;
import androidx.viewpager2.adapter.FragmentStateAdapter;

import java.util.AbstractList;
import java.util.Arrays;
import java.util.List;
import java.util.function.BiFunction;
import java.util.function.Function;

final class PhotoPagerAdapter<T> extends FragmentStateAdapter {
    private final FragmentManager fragmentManager;
    private final Function<T, PhotoFragment> createPhoto;
    private final BiFunction<Integer, T, String> keyForItem;
    private final ImagePreviewViewModel viewModel;
    private final Pages<T> pages;

    PhotoPagerAdapter(FragmentActivity activity, List<T> images, Function<T, PhotoFragment> createPhoto,
                      BiFunction<Integer, T, String> keyForItem, ImagePreviewViewModel viewModel) {
        super(activity);
        fragmentManager = activity.getSupportFragmentManager();
        this.createPhoto = createPhoto;
        this.keyForItem = keyForItem;
        this.viewModel = viewModel;
        pages = new Pages<>(images);
    }

    // The pager saves no adapter state. Remove auto-restored fragments before
    // the new adapter creates views for the selected photo and its neighbors.
    static void removeRestoredPhotos(FragmentManager manager) {
        FragmentTransaction cleanup = manager.beginTransaction();
        for (Fragment fragment : manager.getFragments()) {
            if (fragment instanceof PhotoFragment) {
                cleanup.remove(fragment);
            }
        }
        cleanup.commitNow();
    }

    @NonNull
    @Override
    public PhotoFragment createFragment(int position) {
        T item = pages.get(position);
        String key = keyAt(position);
        PhotoFragment fragment = createPhoto.apply(item);
        fragment.setViewportKey(key);
        PhotoViewport viewport = viewModel.getViewport(key);
        if (viewport != null) {
            fragment.restoreViewport(viewport);
        }
        return fragment;
    }

    private String keyAt(int position) {
        return keyForItem.apply(pages.idAt(position), pages.get(position));
    }

    @Override
    public int getItemCount() {
        return pages.size();
    }

    @Override
    public long getItemId(int position) {
        return pages.idAt(position);
    }

    @Override
    public boolean containsItem(long itemId) {
        return pages.containsId(itemId);
    }

    Pages<T> pages() {
        return pages;
    }

    void removeImage(int position) {
        pages.remove(position);
        notifyItemRemoved(position);
    }

    @Nullable
    PhotoFragment attachedPhoto(int position) {
        if (position < 0 || position >= getItemCount()) {
            return null;
        }
        // Only inspect attached pages. Looking up a page must never instantiate it.
        Fragment fragment = fragmentManager.findFragmentByTag("f" + getItemId(position));
        return fragment instanceof PhotoFragment photo && photo.isAdded() ? photo : null;
    }

    void captureAttachedViewports() {
        for (Fragment fragment : fragmentManager.getFragments()) {
            if (fragment instanceof PhotoFragment photo && photo.isAdded()) {
                String key = photo.getViewportKey();
                if (key != null) {
                    viewModel.saveViewport(key, photo.captureViewport());
                }
            }
        }
    }

    // Each adapter owns one directory snapshot. Original indices are unique within it,
    // including for paths with colliding hashes. Only deletion needs a position map.
    static final class Pages<T> extends AbstractList<T> {
        private final List<T> images;
        private int size;
        private int[] ids;

        Pages(List<T> images) {
            this.images = images;
            size = images.size();
        }

        int idAt(int position) {
            return ids == null ? position : ids[position];
        }

        @Override
        public int size() {
            return size;
        }

        @Override
        public T get(int position) {
            if (position < 0 || position >= size) {
                throw new IndexOutOfBoundsException("Invalid photo index " + position);
            }
            return images.get(idAt(position));
        }

        boolean containsId(long id) {
            return id >= 0 && id < images.size()
                    && (ids == null || Arrays.binarySearch(ids, 0, size, (int) id) >= 0);
        }

        @Override
        public T remove(int position) {
            T removed = get(position);
            if (ids == null) {
                ids = new int[size];
                for (int i = 0; i < size; i++) {
                    ids[i] = i;
                }
            }
            modCount++;
            size--;
            System.arraycopy(ids, position + 1, ids, position, size - position);
            return removed;
        }
    }
}
