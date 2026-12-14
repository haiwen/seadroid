package com.seafile.seadroid2.ui.markdown;

import android.content.ActivityNotFoundException;
import android.content.Context;
import android.content.Intent;
import android.content.pm.PackageManager;
import android.content.res.Configuration;
import android.net.Uri;
import android.os.Bundle;
import android.view.Menu;
import android.view.MenuItem;
import android.webkit.WebResourceRequest;
import android.webkit.WebResourceResponse;
import android.webkit.WebSettings;
import android.webkit.WebView;
import android.webkit.WebViewClient;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.core.content.FileProvider;
import androidx.webkit.WebSettingsCompat;
import androidx.webkit.WebViewFeature;

import com.blankj.utilcode.util.FileUtils;
import com.blankj.utilcode.util.NetworkUtils;
import com.seafile.seadroid2.BuildConfig;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.databinding.ActivityTextPreviewBinding;
import com.seafile.seadroid2.framework.db.entities.PermissionEntity;
import com.seafile.seadroid2.framework.util.MimeUtils;
import com.seafile.seadroid2.framework.util.SafeLogs;
import com.seafile.seadroid2.framework.util.Toasts;
import com.seafile.seadroid2.ui.base.BaseActivityWithVM;
import com.seafile.seadroid2.ui.editor.EditorActivity;
import com.seafile.seadroid2.ui.editor.EditorViewModel;

import java.io.BufferedInputStream;
import java.io.ByteArrayInputStream;
import java.io.File;
import java.io.FileInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.HashMap;
import java.util.Map;
import java.util.Objects;

/**
 * Activity for previewing plain text files with WebView
 */
public class TextPreviewerActivity extends BaseActivityWithVM<EditorViewModel> {
    private static final String TAG = "TextPreviewActivity";
    private static final String PREVIEW_URL = "https://preview.local/text";
    private static final String ASSET_URL_PREFIX = "https://preview.local/assets/";
    private static final String ASSET_DIR = "code_preview/";
    private static final String STATE_WORD_WRAP = "word_wrap";

    private static final String CSP_CODE_PREVIEW =
            "default-src 'none'; script-src https://preview.local; style-src 'unsafe-inline' https://preview.local;";
    private static final String CSP_PLAIN_TEXT =
            "default-src 'none'; style-src 'unsafe-inline';";

    private static final Map<String, String> ALLOWED_ASSETS;

    static {
        Map<String, String> assets = new HashMap<>();
        assets.put("highlight.min.js", "application/javascript");
        assets.put("code_preview.js", "application/javascript");
        assets.put("code_preview.css", "text/css");
        assets.put("github.min.css", "text/css");
        assets.put("github-dark.min.css", "text/css");
        ALLOWED_ASSETS = Collections.unmodifiableMap(assets);
    }

    private ActivityTextPreviewBinding binding;
    private String path, repoId, fullPathInRemote;
    private PermissionEntity repoPermission;
    @Nullable
    private String codeLanguage;
    private boolean isCodeMode = false;
    private boolean isWordWrap = false;

    public static void start(Context context, String localPath, String repoId, String target_file) {
        Intent starter = new Intent(context, TextPreviewerActivity.class);
        starter.putExtra("local_path", localPath);
        starter.putExtra("full_path", target_file);
        starter.putExtra("repo_id", repoId);
        context.startActivity(starter);
    }

    @Override
    protected void onSaveInstanceState(@NonNull Bundle outState) {
        super.onSaveInstanceState(outState);
        outState.putString("local_path", path);
        outState.putString("repo_id", repoId);
        outState.putString("full_path", fullPathInRemote);
        outState.putBoolean(STATE_WORD_WRAP, isWordWrap);
    }

    @Override
    public void onCreate(Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);
        binding = ActivityTextPreviewBinding.inflate(getLayoutInflater());
        setContentView(binding.getRoot());
        initToolbar();

        applyEdgeToEdge(binding.getRoot());

        if (savedInstanceState != null) {
            path = savedInstanceState.getString("local_path");
            repoId = savedInstanceState.getString("repo_id");
            fullPathInRemote = savedInstanceState.getString("full_path");
            isWordWrap = savedInstanceState.getBoolean(STATE_WORD_WRAP, false);
        } else {
            Intent intent = getIntent();
            path = intent.getStringExtra("local_path");
            repoId = intent.getStringExtra("repo_id");
            fullPathInRemote = intent.getStringExtra("full_path");
        }

        if (path == null) {
            finish();
            return;
        }

        codeLanguage = CodeLanguageResolver.resolveLanguage(path);
        updateCodeMode();
        initWebView();

        getActionBarToolbar().setNavigationOnClickListener(v -> getOnBackPressedDispatcher().onBackPressed());
        if (getSupportActionBar() != null) {
            getSupportActionBar().setTitle(FileUtils.getFileName(path));
        }

        if (!NetworkUtils.isConnected()) {
            Toasts.show(R.string.network_unavailable);
        }

        load();
    }

    @Override
    protected void onResume() {
        super.onResume();
        if (path != null) {
            boolean previousCodeMode = isCodeMode;
            updateCodeMode();
            if (binding != null && binding.webView != null) {
                binding.webView.getSettings().setJavaScriptEnabled(isCodeMode);
            }
            if (previousCodeMode != isCodeMode) {
                invalidateOptionsMenu();
            }
            loadTextContent();
        }
    }

    private void updateCodeMode() {
        File file = path != null ? new File(path) : null;
        isCodeMode = file != null
                && file.exists()
                && file.isFile()
                && CodeLanguageResolver.shouldHighlight(path, file.length());
    }

    private void loadTextContent() {
        if (binding != null && binding.webView != null) {
            binding.webView.loadUrl(PREVIEW_URL);
        }
    }

    private void initWebView() {
        WebSettings webSettings = getWebSettings();

        int mode = getResources().getConfiguration().uiMode & Configuration.UI_MODE_NIGHT_MASK;
        boolean isNight = mode == Configuration.UI_MODE_NIGHT_YES;
        if (!isCodeMode && isNight && WebViewFeature.isFeatureSupported(WebViewFeature.FORCE_DARK)) {
            WebSettingsCompat.setForceDark(webSettings, WebSettingsCompat.FORCE_DARK_ON);
        }

        String plainCss = getCss(isNight);

        binding.webView.setWebViewClient(new WebViewClient() {
            @Override
            public WebResourceResponse shouldInterceptRequest(WebView view, WebResourceRequest request) {
                if (request == null || request.getUrl() == null) {
                    return build404Response();
                }

                String url = request.getUrl().toString();
                if (!request.isForMainFrame()) {
                    return interceptCodeAsset(url);
                }

                if (!PREVIEW_URL.equalsIgnoreCase(url)) {
                    return build404Response();
                }

                File file = path != null ? new File(path) : null;
                if (file == null || !file.exists() || !file.isFile()) {
                    view.post(() -> Toasts.show(R.string.file_not_found));
                    return build404Response();
                }

                try {
                    boolean highlightNow = codeLanguage != null
                            && CodeLanguageResolver.shouldHighlight(path, file.length());
                    InputStream source = new BufferedInputStream(new FileInputStream(file));
                    InputStream stream;
                    Map<String, String> headers = new HashMap<>();
                    if (highlightNow) {
                        stream = new EscapedHtmlInputStream(
                                source,
                                buildCodeHeadHtml(codeLanguage, isNight, isWordWrap),
                                buildCodeTailHtml());
                        headers.put("Content-Security-Policy", CSP_CODE_PREVIEW);
                    } else {
                        stream = new EscapedHtmlInputStream(
                                source,
                                buildPlainHeadHtml(plainCss),
                                "</div></body></html>");
                        headers.put("Content-Security-Policy", CSP_PLAIN_TEXT);
                    }
                    return new WebResourceResponse("text/html", "UTF-8", 200, "OK", headers, stream);
                } catch (Exception e) {
                    SafeLogs.e(TAG, "shouldInterceptRequest failed to read file", e.getMessage());
                    view.post(() -> Toasts.show(R.string.file_not_found));
                    return build404Response();
                }
            }
        });
    }

    private WebResourceResponse interceptCodeAsset(String url) {
        if (!isCodeMode || !url.startsWith(ASSET_URL_PREFIX)) {
            return build404Response();
        }
        String assetName = url.substring(ASSET_URL_PREFIX.length());
        String mimeType = ALLOWED_ASSETS.get(assetName);
        if (mimeType == null) {
            return build404Response();
        }
        try {
            InputStream assetStream = getAssets().open(ASSET_DIR + assetName);
            return new WebResourceResponse(mimeType, "UTF-8", 200, "OK", Collections.emptyMap(), assetStream);
        } catch (IOException e) {
            SafeLogs.e(TAG, "Failed to open code preview asset: " + assetName, e.getMessage());
            return build404Response();
        }
    }

    private String buildPlainHeadHtml(String css) {
        return "<!DOCTYPE html><html><head>"
                + "<meta charset=\"utf-8\">"
                + "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0, user-scalable=yes\">"
                + "<style>" + css + "</style></head><body><div class=\"content\">";
    }

    private String buildCodeHeadHtml(String language, boolean isNight, boolean wordWrap) {
        String themeCss = isNight ? "github-dark.min.css" : "github.min.css";
        String bodyClass = (isNight ? "theme-dark" : "theme-light") + (wordWrap ? " wrap" : "");
        return "<!DOCTYPE html><html><head>"
                + "<meta charset=\"utf-8\">"
                + "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0, user-scalable=yes\">"
                + "<link rel=\"stylesheet\" href=\"" + ASSET_URL_PREFIX + themeCss + "\">"
                + "<link rel=\"stylesheet\" href=\"" + ASSET_URL_PREFIX + "code_preview.css\">"
                + "</head><body class=\"" + bodyClass + "\">"
                + "<div id=\"code-container\">"
                + "<pre class=\"code-fallback\"><code id=\"code-source\" data-lang=\"" + language + "\">";
    }

    private String buildCodeTailHtml() {
        return "</code></pre></div>"
                + "<script src=\"" + ASSET_URL_PREFIX + "highlight.min.js\"></script>"
                + "<script src=\"" + ASSET_URL_PREFIX + "code_preview.js\"></script>"
                + "</body></html>";
    }

    @NonNull
    private WebSettings getWebSettings() {
        WebSettings webSettings = binding.webView.getSettings();
        webSettings.setJavaScriptEnabled(isCodeMode);
        webSettings.setAllowFileAccess(false);
        webSettings.setAllowContentAccess(false);
        webSettings.setAllowFileAccessFromFileURLs(false);
        webSettings.setAllowUniversalAccessFromFileURLs(false);
        webSettings.setCacheMode(WebSettings.LOAD_NO_CACHE);

        webSettings.setDefaultTextEncodingName("UTF-8");
        webSettings.setUseWideViewPort(false);
        webSettings.setLoadWithOverviewMode(false);

        webSettings.setTextZoom(100);
        webSettings.setDefaultFontSize(16);
        webSettings.setDefaultFixedFontSize(15);

        webSettings.setSupportZoom(true);
        webSettings.setBuiltInZoomControls(true);
        webSettings.setDisplayZoomControls(false);
        return webSettings;
    }

    private static class EscapedHtmlInputStream extends InputStream {
        private final byte[] head;
        private final byte[] tail;
        private final InputStream source;
        private int headOffset = 0;
        private int tailOffset = 0;
        private boolean sourceEnded = false;
        private byte[] pendingBytes = null;
        private int pendingOffset = 0;
        private final byte[] singleByteBuffer = new byte[1];

        private static final byte[] AMP = "&amp;".getBytes(StandardCharsets.UTF_8);
        private static final byte[] LT = "&lt;".getBytes(StandardCharsets.UTF_8);
        private static final byte[] GT = "&gt;".getBytes(StandardCharsets.UTF_8);

        public EscapedHtmlInputStream(InputStream source, String headHtml, String tailHtml) {
            this.source = source;
            this.head = headHtml.getBytes(StandardCharsets.UTF_8);
            this.tail = tailHtml.getBytes(StandardCharsets.UTF_8);
        }

        @Override
        public int read() throws IOException {
            int n = read(singleByteBuffer, 0, 1);
            return n == 1 ? singleByteBuffer[0] & 0xFF : -1;
        }

        @Override
        public int read(@NonNull byte[] b, int off, int len) throws IOException {
            Objects.requireNonNull(b);
            if (off < 0 || len < 0 || len > b.length - off) {
                throw new IndexOutOfBoundsException();
            } else if (len == 0) {
                return 0;
            }

            int bytesRead = 0;

            // 1. Drain head if still remaining
            if (headOffset < head.length) {
                int toCopy = Math.min(len, head.length - headOffset);
                System.arraycopy(head, headOffset, b, off, toCopy);
                headOffset += toCopy;
                bytesRead += toCopy;
                if (bytesRead == len) {
                    return bytesRead;
                }
            }

            // 2. Drain pending escaped bytes if any
            if (pendingBytes != null) {
                int available = pendingBytes.length - pendingOffset;
                int toCopy = Math.min(len - bytesRead, available);
                System.arraycopy(pendingBytes, pendingOffset, b, off + bytesRead, toCopy);
                pendingOffset += toCopy;
                bytesRead += toCopy;
                if (pendingOffset >= pendingBytes.length) {
                    pendingBytes = null;
                    pendingOffset = 0;
                }
                if (bytesRead == len) {
                    return bytesRead;
                }
            }

            // 3. Read from source stream
            while (!sourceEnded && bytesRead < len) {
                int next = source.read();
                if (next == -1) {
                    sourceEnded = true;
                    break;
                }
                if (next == '&') {
                    pendingBytes = AMP;
                } else if (next == '<') {
                    pendingBytes = LT;
                } else if (next == '>') {
                    pendingBytes = GT;
                } else {
                    b[off + bytesRead++] = (byte) next;
                    continue;
                }

                int toCopy = Math.min(len - bytesRead, pendingBytes.length);
                System.arraycopy(pendingBytes, 0, b, off + bytesRead, toCopy);
                bytesRead += toCopy;
                if (toCopy < pendingBytes.length) {
                    pendingOffset = toCopy;
                } else {
                    pendingBytes = null;
                    pendingOffset = 0;
                }
            }

            // 4. Drain tail if source ended and there are no pending bytes
            if (sourceEnded && pendingBytes == null && bytesRead < len && tailOffset < tail.length) {
                int toCopy = Math.min(len - bytesRead, tail.length - tailOffset);
                System.arraycopy(tail, tailOffset, b, off + bytesRead, toCopy);
                tailOffset += toCopy;
                bytesRead += toCopy;
            }

            return bytesRead > 0 ? bytesRead : -1;
        }

        @Override
        public void close() throws IOException {
            source.close();
        }
    }

    private WebResourceResponse build404Response() {
        return new WebResourceResponse(
                "text/plain",
                "UTF-8",
                404,
                "Not Found",
                Collections.emptyMap(),
                new ByteArrayInputStream("File not found or failed to read.".getBytes(StandardCharsets.UTF_8))
        );
    }

    @NonNull
    private String getCss(boolean isNight) {
        String bgColor = isNight ? "#1c1b1f" : "#ffffff";
        String textColor = isNight ? "#ffffff" : "#212121";
        return "body, pre, .content {"
                + "margin: 0 !important;"
                + "padding: 8px !important;"
                + "font-family: monospace, sans-serif !important;"
                + "font-size: 14px !important;"
                + "line-height: 1.2 !important;"
                + "white-space: pre-wrap !important;"
                + "word-break: break-all !important;"
                + "overflow-wrap: break-word !important;"
                + "box-sizing: border-box !important;"
                + "background-color: " + bgColor + " !important;"
                + "color: " + textColor + " !important;"
                + "}";
    }

    private void load() {
        getViewModel().getRepoModelAndPermissionEntity(repoId, pair -> {
            if (pair == null || pair.first == null) {
                SafeLogs.e(TAG, "RepoModel is null");
                return;
            }

            repoPermission = pair.second;
            invalidateOptionsMenu();
        });
    }

    @Override
    public boolean onCreateOptionsMenu(Menu menu) {
        getMenuInflater().inflate(R.menu.text_preview_menu, menu);
        MenuItem editItem = menu.findItem(R.id.edit_markdown);
        if (editItem != null) {
            editItem.setVisible(repoPermission != null && repoPermission.modify);
        }
        MenuItem wrapItem = menu.findItem(R.id.toggle_word_wrap);
        if (wrapItem != null) {
            wrapItem.setVisible(isCodeMode);
            wrapItem.setChecked(isWordWrap);
        }
        return true;
    }

    @Override
    public boolean onOptionsItemSelected(MenuItem item) {
        int id = item.getItemId();
        if (id == R.id.edit_markdown) {
            edit();
            return true;
        } else if (id == R.id.toggle_word_wrap) {
            isWordWrap = !isWordWrap;
            item.setChecked(isWordWrap);
            if (binding != null && binding.webView != null) {
                binding.webView.evaluateJavascript("window.setCodeWrap(" + isWordWrap + ");", null);
            }
            return true;
        }
        return super.onOptionsItemSelected(item);
    }

    private void edit() {
        if (repoPermission == null || !repoPermission.modify) {
            Toasts.show(R.string.share_link_no_permission);
            return;
        }

        PackageManager pm = getPackageManager();

        Intent editAsText = new Intent(Intent.ACTION_EDIT);
        Uri uri = FileProvider.getUriForFile(this, BuildConfig.FILE_PROVIDER_AUTHORITIES, new File(path));
        editAsText.addFlags(Intent.FLAG_GRANT_READ_URI_PERMISSION | Intent.FLAG_GRANT_WRITE_URI_PERMISSION);

        String mime = MimeUtils.getMimeType(new File(path));
        editAsText.setDataAndType(uri, mime);

        if ("text/plain".equals(mime)) {
            EditorActivity.start(this, path, repoId, fullPathInRemote);
        } else if (!pm.queryIntentActivities(editAsText, 0).isEmpty()) {
            startActivity(editAsText);
        } else {
            Intent fallbackIntent = new Intent(Intent.ACTION_EDIT);
            mime = "text/plain";
            fallbackIntent.setDataAndType(uri, mime);

            try {
                startActivity(fallbackIntent);
            } catch (ActivityNotFoundException e) {
                Toasts.show(R.string.activity_not_found);
            }
        }
    }

    @Override
    public void onDestroy() {
        super.onDestroy();
        if (binding != null && binding.webView != null) {
            binding.webView.loadUrl("about:blank");
            binding.webView.stopLoading();
            binding.webView.destroy();
        }
    }
}

