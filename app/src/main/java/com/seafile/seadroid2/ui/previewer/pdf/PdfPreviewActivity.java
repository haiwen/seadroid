package com.seafile.seadroid2.ui.previewer.pdf;

import android.content.Context;
import android.content.Intent;
import android.os.Bundle;
import android.text.TextUtils;
import android.view.Menu;
import android.view.MenuItem;
import android.view.View;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.appcompat.app.ActionBar;

import com.github.barteksc.pdfviewer.scroll.DefaultScrollHandle;
import com.github.barteksc.pdfviewer.util.FitPolicy;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.databinding.ActivityPdfPreviewBinding;
import com.seafile.seadroid2.framework.util.SLogs;
import com.seafile.seadroid2.framework.util.Toasts;
import com.seafile.seadroid2.ui.WidgetUtils;
import com.seafile.seadroid2.ui.base.BaseActivity;
import com.shockwave.pdfium.PdfPasswordException;

import java.io.File;

/**
 * Preview a local PDF file using AndroidPdfViewer.
 */
public class PdfPreviewActivity extends BaseActivity {
    private static final String TAG = "PdfPreviewActivity";
    private static final int PAGE_SPACING_DP = 8;

    public static final String EXTRA_PDF_PATH = "EXTRA_PDF_PATH";
    private static final String EXTRA_PAGE = "EXTRA_PAGE";

    private ActivityPdfPreviewBinding binding;

    private String pdfPath;
    private int currentPage = 0;

    public static void start(Context context, String localFile) {
        Intent intent = new Intent(context, PdfPreviewActivity.class);
        intent.putExtra(EXTRA_PDF_PATH, localFile);
        context.startActivity(intent);
    }

    @Override
    protected void onCreate(@Nullable Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);

        binding = ActivityPdfPreviewBinding.inflate(getLayoutInflater());
        setContentView(binding.getRoot());

        initToolbar();
        applyEdgeToEdge(binding.getRoot());

        if (savedInstanceState != null) {
            pdfPath = savedInstanceState.getString(EXTRA_PDF_PATH);
            currentPage = savedInstanceState.getInt(EXTRA_PAGE, 0);
        } else if (getIntent() != null) {
            pdfPath = getIntent().getStringExtra(EXTRA_PDF_PATH);
        }

        getActionBarToolbar().setNavigationOnClickListener(v -> getOnBackPressedDispatcher().onBackPressed());

        if (TextUtils.isEmpty(pdfPath)) {
            Toasts.show(R.string.pdf_file_unavailable);
            finish();
            return;
        }

        File file = new File(pdfPath);
        if (!file.exists() || !file.isFile() || !file.canRead()) {
            Toasts.show(R.string.pdf_file_unavailable);
            finish();
            return;
        }

        ActionBar actionBar = getSupportActionBar();
        if (actionBar != null) {
            actionBar.setTitle(file.getName());
        }

        loadPdf(file);
    }

    @Override
    public boolean onCreateOptionsMenu(Menu menu) {
        getMenuInflater().inflate(R.menu.pdf_preview_menu, menu);
        return true;
    }

    @Override
    public boolean onOptionsItemSelected(@NonNull MenuItem item) {
        if (item.getItemId() == R.id.open_with && !TextUtils.isEmpty(pdfPath)) {
            File file = new File(pdfPath);
            if (file.exists() && file.isFile()) {
                WidgetUtils.openWith(this, file);
            } else {
                Toasts.show(R.string.pdf_file_unavailable);
            }
            return true;
        }
        return super.onOptionsItemSelected(item);
    }

    @Override
    protected void onSaveInstanceState(@NonNull Bundle outState) {
        super.onSaveInstanceState(outState);
        outState.putString(EXTRA_PDF_PATH, pdfPath);
        outState.putInt(EXTRA_PAGE, currentPage);
    }

    @Override
    protected void onDestroy() {
        if (binding != null) {
            binding.pdfView.recycle();
            binding = null;
        }
        super.onDestroy();
    }

    private boolean isUiActive() {
        return !isFinishing() && !isDestroyed() && binding != null;
    }

    private void loadPdf(File file) {
        binding.progressBar.setVisibility(View.VISIBLE);

        binding.pdfView.fromFile(file)
                .defaultPage(currentPage)
                .pageFitPolicy(FitPolicy.WIDTH)
                .swipeHorizontal(false)
                .spacing(PAGE_SPACING_DP)
                .enableAntialiasing(true)
                .enableAnnotationRendering(true)
                .scrollHandle(new DefaultScrollHandle(this))
                .onLoad(nbPages -> {
                    if (!isUiActive()) {
                        return;
                    }
                    binding.progressBar.setVisibility(View.GONE);
                })
                .onPageChange((page, pageCount) -> {
                    if (!isUiActive()) {
                        return;
                    }
                    currentPage = page;
                })
                .onPageError((page, t) -> {
                    SLogs.e(TAG, "Failed to render PDF page " + page);
                    if (t != null) {
                        SLogs.e(t);
                    }
                })
                .onError(t -> {
                    SLogs.e(TAG, "Failed to load PDF");
                    if (t != null) {
                        SLogs.e(t);
                    }
                    if (!isUiActive()) {
                        return;
                    }
                    binding.progressBar.setVisibility(View.GONE);
                    if (t instanceof PdfPasswordException) {
                        Toasts.show(R.string.pdf_password_protected);
                    } else {
                        Toasts.show(R.string.pdf_load_failed);
                    }
                })
                .load();
    }
}
