package com.seafile.seadroid2.ui.repo.sheetaction;

import android.app.Activity;
import android.content.res.ColorStateList;
import android.view.Gravity;
import android.view.LayoutInflater;
import android.view.MenuItem;
import android.view.View;
import android.view.ViewGroup;
import android.view.ViewParent;
import android.widget.FrameLayout;
import android.widget.ImageView;
import android.widget.LinearLayout;
import android.widget.TextView;

import androidx.annotation.NonNull;
import androidx.core.content.ContextCompat;
import androidx.core.graphics.Insets;
import androidx.core.view.ViewCompat;
import androidx.core.view.WindowInsetsCompat;
import androidx.viewpager.widget.PagerAdapter;
import androidx.viewpager.widget.ViewPager;

import com.blankj.utilcode.util.CollectionUtils;
import com.google.android.flexbox.FlexWrap;
import com.google.android.flexbox.FlexboxLayout;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.config.Constants;
import com.seafile.seadroid2.listener.OnBottomSheetItemClickListener;

import java.util.ArrayList;
import java.util.List;

public class BottomSheetActionViewPager {
    private final Activity context;
    private static final int COLUMN_COUNT_FALLBACK = 5;
    private static final int ROW_COUNT = 2;
    private int columnCount = COLUMN_COUNT_FALLBACK;
    private int itemWidth;
    public int layoutHeight;
    private int currentPage = 0;
    private OnBottomSheetItemClickListener itemClickListener;

    public BottomSheetActionViewPager(Activity context) {
        this.context = context;
    }

    public void setOnItemClickListener(OnBottomSheetItemClickListener listener) {
        this.itemClickListener = listener;
    }

    private ViewPagerAdapter pagerAdapter;
    private PageChangeListener pageChangeListener;
    private View floatingView;
    private ViewPager pager;

    public void show(List<MenuItem> menuItems) {
        if (CollectionUtils.isEmpty(menuItems)) {
            dismiss();
            return;
        }

        if (context.isFinishing() || context.isDestroyed()) {
            return;
        }

        int availableWidth = BottomSheetActionLayoutHelper.getAvailableWidth(context);
        columnCount = BottomSheetActionLayoutHelper.getColumnCount(context, availableWidth);
        itemWidth = BottomSheetActionLayoutHelper.getItemWidth(availableWidth, columnCount);
        layoutHeight = Math.round(itemWidth * 2.5f);

        int perPageItemCount = columnCount * ROW_COUNT;
        int pageCount = Math.max(1,
                (menuItems.size() + perPageItemCount - 1) / perPageItemCount);
        if (currentPage > pageCount - 1) {
            currentPage = pageCount - 1;
        }
        List<View> vs = getViews(menuItems, pageCount);

        if (floatingView != null && pager != null && floatingView.isAttachedToWindow()) {
            ViewGroup.LayoutParams layoutParams = floatingView.getLayoutParams();
            if (layoutParams != null) {
                layoutParams.height = layoutHeight;
                floatingView.setLayoutParams(layoutParams);
            }

            pagerAdapter = new ViewPagerAdapter(vs);
            pager.setAdapter(pagerAdapter);

            pager.setCurrentItem(currentPage);
            updatePageIndicator(currentPage, pageCount);
            return;
        }

        floatingView = LayoutInflater.from(context).inflate(R.layout.layout_bottom_sheet_menu_view_pager, null, false);
        pager = floatingView.findViewById(R.id.bottom_sheet_pager);

        pagerAdapter = new ViewPagerAdapter(vs);
        pager.setAdapter(pagerAdapter);

        if (pageChangeListener == null) {
            pageChangeListener = new PageChangeListener();
        }
        pager.addOnPageChangeListener(pageChangeListener);

        pager.setCurrentItem(currentPage);

        FrameLayout content = context.getWindow().getDecorView()
                .findViewById(android.R.id.content);
        if (content == null) {
            detachFloatingView();
            return;
        }

        FrameLayout.LayoutParams p = new FrameLayout.LayoutParams(
                ViewGroup.LayoutParams.MATCH_PARENT, layoutHeight);
        p.gravity = Gravity.BOTTOM;

        content.addView(floatingView, p);
        applyEdgeToEdge(floatingView);
        ViewCompat.requestApplyInsets(floatingView);

        updatePageIndicator(currentPage, pageCount);
    }

    private List<View> getViews(List<MenuItem> menuItems, int pageCount) {

        int perPageItemCount = columnCount * ROW_COUNT;

        List<View> views = new ArrayList<>();
        for (int i = 0; i < pageCount; i++) {
            int start = i * perPageItemCount;
            int end = (i + 1) * perPageItemCount;

            // Copy the slice: the caller may mutate its list after show() returns.
            List<MenuItem> items = new ArrayList<>(
                    menuItems.subList(start, Math.min(end, menuItems.size())));

            if (CollectionUtils.isEmpty(items)) {
                continue;
            }

            FlexboxLayout flexboxLayout = new FlexboxLayout(context);
            flexboxLayout.setMaxLine(2);
            flexboxLayout.setFlexWrap(FlexWrap.WRAP);
            for (MenuItem menuItem : items) {
                View v = LayoutInflater.from(context).inflate(R.layout.bottom_sheet_item_grid, null, false);


                ImageView icon = v.findViewById(R.id.icon);
                TextView name = v.findViewById(R.id.text);

                icon.setImageDrawable(menuItem.getIcon());
                name.setText(menuItem.getTitle());

                name.setEnabled(menuItem.isEnabled());
                v.setClickable(menuItem.isEnabled());

                int color;
                if (menuItem.isEnabled()) {
                    color = ContextCompat.getColor(context, R.color.bottom_sheet_pop_enable_color);
                } else {
                    color = ContextCompat.getColor(context, R.color.bottom_sheet_pop_disable_color);
                }
                icon.setImageTintList(ColorStateList.valueOf(color));
                name.setTextColor(color);
                if (menuItem.isEnabled()) {
                    v.setOnClickListener(new View.OnClickListener() {
                        @Override
                        public void onClick(View v) {
                            if (itemClickListener != null) {
                                itemClickListener.onItemClick(menuItem);
                            }
                        }
                    });
                }

                flexboxLayout.setEnabled(menuItem.isEnabled());

                FlexboxLayout.LayoutParams fl = new FlexboxLayout.LayoutParams(itemWidth, itemWidth);
                flexboxLayout.addView(v, fl);
            }

            views.add(flexboxLayout);
        }

        return views;
    }

    private class ViewPagerAdapter extends PagerAdapter {
        private final List<View> views;

        ViewPagerAdapter(List<View> views) {
            this.views = views;
        }

        @Override
        public int getCount() {
            // Authoritative count: a page can be skipped when its slice is empty,
            // so the requested page count and the built views can differ.
            return views.size();
        }

        @Override
        public boolean isViewFromObject(@NonNull View view, @NonNull Object object) {
            return view == object;
        }

        @NonNull
        @Override
        public Object instantiateItem(@NonNull ViewGroup container, int position) {
            View view = views.get(position);
            ViewGroup.LayoutParams vl = new ViewGroup.LayoutParams(
                    itemWidth, itemWidth * ROW_COUNT);
            container.addView(view, vl);
            return view;
        }

        @Override
        public void destroyItem(@NonNull ViewGroup container, int position, @NonNull Object object) {
            container.removeView((View) object);
        }
    }

    private class PageChangeListener implements ViewPager.OnPageChangeListener {

        @Override
        public void onPageScrolled(int position, float positionOffset, int positionOffsetPixels) {

        }

        @Override
        public void onPageSelected(int position) {
            currentPage = position;

            // Read the count from the live adapter: the menu can be rebuilt with a
            // different number of pages between shows.
            int pageCount = pagerAdapter == null ? 0 : pagerAdapter.getCount();
            updatePageIndicator(currentPage, pageCount);
        }

        @Override
        public void onPageScrollStateChanged(int state) {

        }
    }

    private void updatePageIndicator(int currentPage, int totalPages) {
        if (floatingView == null) {
            return;
        }

        LinearLayout indicatorLayout = floatingView.findViewById(R.id.page_indicator);
        if (indicatorLayout == null) {
            return;
        }
        indicatorLayout.removeAllViews();

        if (totalPages <= 1) {
            indicatorLayout.setVisibility(View.GONE);
            return;
        }
        indicatorLayout.setVisibility(View.VISIBLE);

        for (int i = 0; i < totalPages; i++) {
            ImageView dot = new ImageView(context);
            if (i == currentPage) {
                dot.setImageResource(R.drawable.indicator_selected);
            } else {
                dot.setImageResource(R.drawable.indicator_unselected);
            }

            int size = Constants.DP.DP_4;
            LinearLayout.LayoutParams params = new LinearLayout.LayoutParams(size, size);
            params.setMargins(size, 0, size, 0);

            indicatorLayout.addView(dot, params);
        }
    }

    public void dismiss() {
        detachFloatingView();
    }

    private void detachFloatingView() {
        if (pager != null && pageChangeListener != null) {
            pager.removeOnPageChangeListener(pageChangeListener);
        }
        pageChangeListener = null;

        if (floatingView != null) {
            ViewParent parent = floatingView.getParent();
            if (parent instanceof ViewGroup) {
                ((ViewGroup) parent).removeView(floatingView);
            }
        }

        if (pager != null) {
            pager.setAdapter(null);
        }

        pagerAdapter = null;
        pager = null;
        floatingView = null;
    }

    private void applyEdgeToEdge(View view) {
        final int padLeft = view.getPaddingLeft();
        final int padTop = view.getPaddingTop();
        final int padRight = view.getPaddingRight();
        final int padBottom = view.getPaddingBottom();
        ViewCompat.setOnApplyWindowInsetsListener(view, (v, insets) -> {
            Insets safeArea = insets.getInsets(WindowInsetsCompat.Type.systemBars()
                    | WindowInsetsCompat.Type.displayCutout());
            v.setPadding(padLeft + safeArea.left,
                    padTop,
                    padRight + safeArea.right,
                    padBottom + safeArea.bottom);
            return insets;
        });
    }
}
