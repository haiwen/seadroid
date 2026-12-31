package com.seafile.seadroid2.ui.media.image;

import android.content.Context;
import android.content.Intent;
import android.os.Bundle;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;

import com.blankj.utilcode.util.BarUtils;
import com.blankj.utilcode.util.CollectionUtils;
import com.seafile.seadroid2.databinding.ActivityOnlyImagePreviewBinding;
import com.seafile.seadroid2.ui.base.BaseActivityWithVM;

import java.util.ArrayList;

public class OnlyImagePreviewActivity extends BaseActivityWithVM<ImagePreviewViewModel> {
    private ActivityOnlyImagePreviewBinding binding;
    private PhotoPagerAdapter<String> adapter;
    private static final String KEY_URLS = "image_urls";
    private static final String KEY_POSITION = "position";

    public static void startThis(Context context, String url) {
        startThis(context, CollectionUtils.newArrayList(url), 0);
    }

    public static void startThis(Context context, ArrayList<String> urls, int position) {
        Intent intent = new Intent(context, OnlyImagePreviewActivity.class);
        intent.putStringArrayListExtra(KEY_URLS, urls);
        intent.putExtra(KEY_POSITION, position);
        context.startActivity(intent);
    }

    static String viewportKey(int index, @Nullable String url) {
        return index + ":" + (url == null ? "" : url);
    }

    @Override
    protected void onSaveInstanceState(@NonNull Bundle outState) {
        super.onSaveInstanceState(outState);
        if (adapter != null) {
            adapter.captureAttachedViewports();
            // The original intent already owns the URLs, including after process recreation.
            outState.putInt(KEY_POSITION, binding.pager.getCurrentItem());
        }
        getViewModel().saveViewports(outState);
    }

    @Override
    protected void onCreate(@Nullable Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);
        Intent intent = getIntent();
        ArrayList<String> urls = intent.getStringArrayListExtra(KEY_URLS);
        if (CollectionUtils.isEmpty(urls)) {
            finish();
            return;
        }

        binding = ActivityOnlyImagePreviewBinding.inflate(getLayoutInflater());
        setContentView(binding.getRoot());
        BarUtils.setNavBarVisibility(this, false);
        BarUtils.setStatusBarVisibility(this, false);

        int position = intent.getIntExtra(KEY_POSITION, 0);
        if (savedInstanceState != null) {
            PhotoPagerAdapter.removeRestoredPhotos(getSupportFragmentManager());
            position = savedInstanceState.getInt(KEY_POSITION, position);
            getViewModel().restoreViewports(savedInstanceState);
        }
        int page = Math.max(0, Math.min(position, urls.size() - 1));
        adapter = new PhotoPagerAdapter<>(this, urls, PhotoFragment::newInstance,
                OnlyImagePreviewActivity::viewportKey, getViewModel());
        binding.pager.setSaveEnabled(false);
        binding.pager.setAdapter(adapter);
        binding.pager.setCurrentItem(page, false);
    }
}
