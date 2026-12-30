/*
 * Copyright 2022 The Android Open Source Project
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     https://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package com.seafile.seadroid2.ui.media.image;

import android.text.TextUtils;
import android.view.LayoutInflater;
import android.view.ViewGroup;
import android.widget.ImageView;

import androidx.annotation.NonNull;
import androidx.recyclerview.widget.RecyclerView;

import com.blankj.utilcode.util.EncryptUtils;
import com.bumptech.glide.RequestManager;
import com.bumptech.glide.request.RequestOptions;
import com.bumptech.glide.signature.ObjectKey;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.databinding.ItemThumbnailItemVerticalBinding;
import com.seafile.seadroid2.framework.db.entities.DirentModel;

import java.util.function.Function;
import java.util.function.IntConsumer;

final class ThumbnailAdapter extends RecyclerView.Adapter<ThumbnailAdapter.Holder> {
    private final PhotoPagerAdapter.Pages<DirentModel> pages;
    private final Function<DirentModel, String> thumbnailUrl;
    private final IntConsumer onClick;
    private final RequestManager requests;
    private final RequestOptions options = new RequestOptions()
            .placeholder(R.drawable.shape_solid_grey100_radius_4)
            .error(R.drawable.icon_format_pic);

    ThumbnailAdapter(PhotoPagerAdapter.Pages<DirentModel> pages, RequestManager requests,
                     Function<DirentModel, String> thumbnailUrl, IntConsumer onClick) {
        this.pages = pages;
        this.requests = requests;
        this.thumbnailUrl = thumbnailUrl;
        this.onClick = onClick;
        setHasStableIds(true);
    }

    @Override
    public int getItemCount() {
        return pages.size();
    }

    @Override
    public long getItemId(int position) {
        return pages.idAt(position);
    }

    @NonNull
    @Override
    public Holder onCreateViewHolder(@NonNull ViewGroup parent, int viewType) {
        ItemThumbnailItemVerticalBinding binding = ItemThumbnailItemVerticalBinding.inflate(
                LayoutInflater.from(parent.getContext()), parent, false);
        Holder holder = new Holder(binding);
        holder.itemView.setOnClickListener(v -> {
            int position = holder.getBindingAdapterPosition();
            if (position != RecyclerView.NO_POSITION) {
                onClick.accept(position);
            }
        });
        return holder;
    }

    @Override
    public void onBindViewHolder(@NonNull Holder holder, int position) {
        String url = thumbnailUrl.apply(pages.get(position));
        ImageView image = holder.image;
        if (TextUtils.isEmpty(url)) {
            requests.clear(image);
            image.setImageResource(R.drawable.shape_solid_grey100_radius_4);
            return;
        }

        // Keep the same signature as the file browser so both reuse the disk cache.
        requests
                .load(url)
                .signature(new ObjectKey(EncryptUtils.encryptMD5ToString(url)))
                .apply(options)
                .into(image);
    }

    @Override
    public void onViewRecycled(@NonNull Holder holder) {
        requests.clear(holder.image);
        super.onViewRecycled(holder);
    }

    static final class Holder extends RecyclerView.ViewHolder {
        final ImageView image;

        Holder(ItemThumbnailItemVerticalBinding binding) {
            super(binding.getRoot());
            image = binding.imageView;
        }
    }
}
