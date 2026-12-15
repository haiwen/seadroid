package com.seafile.seadroid2.ui.account.sso;

import android.annotation.SuppressLint;
import android.content.Context;
import android.content.Intent;
import android.content.pm.PackageInfo;
import android.content.pm.PackageManager;
import android.content.res.Configuration;
import android.net.Uri;
import android.net.http.SslCertificate;
import android.net.http.SslError;
import android.os.Build;
import android.os.Bundle;
import android.os.Parcel;
import android.text.TextUtils;
import android.util.Pair;
import android.view.View;
import android.view.animation.AnimationUtils;
import android.webkit.CookieManager;
import android.webkit.SslErrorHandler;
import android.webkit.WebBackForwardList;
import android.webkit.WebResourceError;
import android.webkit.WebResourceRequest;
import android.webkit.WebSettings;
import android.webkit.WebView;
import android.webkit.WebViewClient;

import androidx.annotation.NonNull;
import androidx.appcompat.widget.Toolbar;
import androidx.lifecycle.Observer;

import com.blankj.utilcode.util.NetworkUtils;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.SeadroidApplication;
import com.seafile.seadroid2.SeafException;
import com.seafile.seadroid2.account.Account;
import com.seafile.seadroid2.config.Constants;
import com.seafile.seadroid2.databinding.SingleSignOnAuthorizeLayoutBinding;
import com.seafile.seadroid2.framework.util.DeviceIdManager;
import com.seafile.seadroid2.framework.util.SLogs;
import com.seafile.seadroid2.framework.util.Toasts;
import com.seafile.seadroid2.framework.util.Utils;
import com.seafile.seadroid2.ssl.CertsManager;
import com.seafile.seadroid2.ui.account.AccountViewModel;
import com.seafile.seadroid2.ui.account.SeafileAuthenticatorActivity;
import com.seafile.seadroid2.ui.base.BaseActivityWithVM;
import com.seafile.seadroid2.ui.dialog.SslConfirmDialog;

import java.net.MalformedURLException;
import java.security.cert.X509Certificate;

/**
 * Single sign on Authorize page, use cookie to get authorized data
 */
public class SingleSignOnAuthorizeActivity extends BaseActivityWithVM<AccountViewModel>  {
    public final String TAG = "SingleSignOnAuthorizeActivity";

    public static final String SEAHUB_SHIB_COOKIE_NAME = "seahub_auth";
    private static final String STATE_SERVER_URL = "state_server_url";
    private static final String STATE_WEBVIEW = "state_webview";
    private static final String STATE_CURRENT_URL = "state_current_url";
    private static final int MAX_WEBVIEW_STATE_BYTES = 256 * 1024;

    public String serverUrl;
    private SingleSignOnAuthorizeLayoutBinding binding;

    @Override
    protected void onCreate(Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);
        binding = SingleSignOnAuthorizeLayoutBinding.inflate(getLayoutInflater());

        setContentView(binding.getRoot());
        initToolbar();

        applyEdgeToEdge(binding.getRoot());

        //toolbar
        Toolbar toolbar = getActionBarToolbar();
        toolbar.setNavigationOnClickListener(new View.OnClickListener() {
            @Override
            public void onClick(View v) {
                finish();
            }
        });
        if (getSupportActionBar() != null) {
            getSupportActionBar().setTitle(R.string.shib_login_title);
        }

        initWebView();

        //view model
        initViewModel();

        if (savedInstanceState != null) {
            serverUrl = savedInstanceState.getString(STATE_SERVER_URL);
        }
        if (TextUtils.isEmpty(serverUrl) && getIntent() != null) {
            serverUrl = getIntent().getStringExtra(SeafileAuthenticatorActivity.SINGLE_SIGN_ON_SERVER_URL);
        }

        if (savedInstanceState != null) {
            // Preserve SSO session cookies and restore WebView navigation state on recreation
            // (e.g. uiMode change or background process death while switching to a 2FA app).
            Bundle webViewState = savedInstanceState.getBundle(STATE_WEBVIEW);
            WebBackForwardList restored = webViewState != null
                    ? binding.webview.restoreState(webViewState) : null;
            if (restored != null) {
                binding.singleSignOnLoadingLl.setVisibility(View.GONE);
                binding.webview.setVisibility(View.VISIBLE);
            } else {
                String savedUrl = savedInstanceState.getString(STATE_CURRENT_URL);
                if (isRestorableWebUrl(savedUrl)) {
                    binding.webview.loadUrl(savedUrl);
                    showPageLoading(true);
                } else {
                    openAuthorizePage(serverUrl);
                }
            }
        } else {
            CookieManager cookieManager = CookieManager.getInstance();
            cookieManager.removeAllCookies(ignored -> {
                if (isFinishing() || isDestroyed() || binding == null) {
                    return;
                }
                openAuthorizePage(serverUrl);
            });
            cookieManager.flush();
        }
    }

    @Override
    protected void onSaveInstanceState(@NonNull Bundle outState) {
        super.onSaveInstanceState(outState);
        outState.putString(STATE_SERVER_URL, serverUrl);
        if (binding != null) {
            String currentUrl = binding.webview.getUrl();
            if (isRestorableWebUrl(currentUrl)) {
                outState.putString(STATE_CURRENT_URL, currentUrl);
            }
            Bundle webViewState = new Bundle();
            binding.webview.saveState(webViewState);
            if (measureBundleSize(webViewState) <= MAX_WEBVIEW_STATE_BYTES) {
                outState.putBundle(STATE_WEBVIEW, webViewState);
            } else {
                SLogs.w(TAG, "WebView state exceeds " + MAX_WEBVIEW_STATE_BYTES
                        + " bytes; falling back to URL restore");
            }
        }
    }

    private static int measureBundleSize(Bundle bundle) {
        Parcel parcel = Parcel.obtain();
        try {
            parcel.writeBundle(bundle);
            return parcel.dataSize();
        } finally {
            parcel.recycle();
        }
    }

    private static boolean isRestorableWebUrl(String url) {
        if (TextUtils.isEmpty(url)) {
            return false;
        }
        String scheme = Uri.parse(url).getScheme();
        return "https".equalsIgnoreCase(scheme) || "http".equalsIgnoreCase(scheme);
    }

    @Override
    public void onDestroy() {
        if (binding != null) {
            binding.webview.stopLoading();
            binding.webview.setWebViewClient(null);
            binding.webview.destroy();
            binding = null;
        }
        super.onDestroy();
    }

    @SuppressLint("SetJavaScriptEnabled")
    private void initWebView() {
        WebView webView = binding.webview;
        WebSettings webSettings = webView.getSettings();

        // JavaScript and DOM storage are required by external SSO/IdP login pages.
        webSettings.setJavaScriptEnabled(true);
        webSettings.setDomStorageEnabled(true);
        webSettings.setJavaScriptCanOpenWindowsAutomatically(false);
        webSettings.setSupportMultipleWindows(false);

        // Viewport and zoom
        webSettings.setUseWideViewPort(true);
        webSettings.setLoadWithOverviewMode(true);
        webSettings.setSupportZoom(false);

        // Restrict local file and content URI access; keep passive mixed-content compatibility
        // for self-hosted IdP branding assets while blocking active mixed-content scripts.
        webSettings.setAllowFileAccess(false);
        webSettings.setAllowContentAccess(false);
        webSettings.setMixedContentMode(WebSettings.MIXED_CONTENT_COMPATIBILITY_MODE);

        // Enable cookies before loading so cross-domain IdP redirects retain session state.
        CookieManager cookieManager = CookieManager.getInstance();
        cookieManager.setAcceptCookie(true);
        cookieManager.setAcceptThirdPartyCookies(webView, true);

        webView.setWebViewClient(new CustomWebviewClient());
    }

    private void openAuthorizePage(String url) {
        SLogs.d(TAG, "server url is " + url);
        if (TextUtils.isEmpty(url)) {
            Toasts.show(R.string.err_server_andress_empty);
            return;
        }

        serverUrl = url;

        if (!NetworkUtils.isConnected()) {
            Toasts.show(R.string.network_down);
            return;
        }

        String appVersion = "";
        Context context = SeadroidApplication.getAppContext();
        try {
            PackageInfo pInfo = context.getPackageManager().getPackageInfo(context.getPackageName(), 0);
            appVersion = pInfo.versionName;
        } catch (PackageManager.NameNotFoundException e) {
            // ignore
        }

        url = Utils.pathJoin(url, "shib-login");

        //local device id
        String deviceId = DeviceIdManager.getInstance().getOrSet();

        url += String.format("?shib_platform_version=%s&shib_device_name=%s&shib_platform=%s&shib_device_id=%s&shib_client_version=%s",
                Uri.encode(Build.VERSION.RELEASE),
                Uri.encode(Build.MODEL),
                "android",
                deviceId,
                appVersion);

        SLogs.d(TAG, "url " + url);

        binding.webview.loadUrl(url);

        showPageLoading(true);
    }

    private void initViewModel() {
        getViewModel().getRequestAccountResultData().observe(this, new Observer<Pair<Account, SeafException>>() {
            @Override
            public void onChanged(Pair<Account, SeafException> pair) {
                if (pair.second == SeafException.SUCCESS) {
                    onLoggedIn(pair.first);
                } else {
                    onLoginException(pair.first, pair.second);
                }
            }
        });
    }

    private void onLoginException(Account account, SeafException err) {
        if (err == SeafException.NETWORK_SSL_EXCEPTION) {
            SslConfirmDialog dialog = new SslConfirmDialog(account,
                    new SslConfirmDialog.Listener() {
                        @Override
                        public void onAccepted(boolean rememberChoice) {
                            CertsManager.instance().saveCertForAccount(account, rememberChoice);
                            getViewModel().syncAccountAndServerInfo(account);
                        }

                        @Override
                        public void onRejected() {

                        }
                    });
            dialog.show(getSupportFragmentManager(), SslConfirmDialog.FRAGMENT_TAG);
        }
    }

    private void onLoggedIn(Account account) {
        Intent retData = new Intent();
        retData.putExtras(getIntent());
        retData.putExtra(android.accounts.AccountManager.KEY_ACCOUNT_NAME, account.getSignature());
        retData.putExtra(android.accounts.AccountManager.KEY_AUTHTOKEN, account.getToken());
        retData.putExtra(android.accounts.AccountManager.KEY_ACCOUNT_TYPE, getIntent().getStringExtra(Constants.AccountKeys.ARG_ACCOUNT_TYPE));

        retData.putExtra(Constants.AccountKeys.ARG_EMAIL, account.getEmail());
        retData.putExtra(Constants.AccountKeys.ARG_CONTACT_EMAIL, account.getContactEmail());
        retData.putExtra(Constants.AccountKeys.ARG_NAME, account.getName());
        retData.putExtra(Constants.AccountKeys.ARG_SERVER_URI, account.getServer());
        retData.putExtra(Constants.AccountKeys.ARG_AVATAR_URL, account.getAvatarUrl());
        retData.putExtra(Constants.AccountKeys.ARG_SPACE_TOTAL, account.getTotalSpace());
        retData.putExtra(Constants.AccountKeys.ARG_SPACE_USAGE, account.getUsageSpace());
        retData.putExtra(Constants.AccountKeys.ARG_SHIB, true);

        setResult(RESULT_OK, retData);
        finish();
    }

    private void showPageLoading(boolean pageLoading) {
        if (isFinishing() || isDestroyed() || binding == null) {
            return;
        }

        if (!pageLoading) {
            binding.singleSignOnLoadingLl.startAnimation(AnimationUtils.loadAnimation(
                    this, android.R.anim.fade_out));
            binding.webview.startAnimation(AnimationUtils.loadAnimation(
                    this, android.R.anim.fade_in));
            binding.singleSignOnLoadingLl.setVisibility(View.GONE);
            binding.webview.setVisibility(View.VISIBLE);
        } else {
            binding.singleSignOnLoadingLl.startAnimation(AnimationUtils.loadAnimation(
                    this, android.R.anim.fade_in));
            binding.webview.startAnimation(AnimationUtils.loadAnimation(
                    this, android.R.anim.fade_out));

            binding.singleSignOnLoadingLl.setVisibility(View.VISIBLE);
            binding.webview.setVisibility(View.INVISIBLE);
        }
    }

    private void displaySSLError() {
        showPageLoading(false);
        Toasts.show(R.string.ssl_error);
    }

    class CustomWebviewClient extends WebViewClient {
        @Override
        public void onReceivedSslError(WebView view, final SslErrorHandler handler, SslError error) {
            SLogs.d(TAG, "onReceivedSslError " + error.getCertificate().toString());

            final Account account = new Account(serverUrl, null, null, null, null, false);
            SslCertificate sslCert = error.getCertificate();

            X509Certificate savedCert = CertsManager.instance().getCertificate(account);
            if (Utils.isSameCert(sslCert, savedCert)) {
                SLogs.d(TAG, "trust this cert");
                handler.proceed();
            } else {
                SLogs.d(TAG, "cert is not trusted");
                SslConfirmDialog dialog = new SslConfirmDialog(account,
                        Utils.getX509CertFromSslCertHack(sslCert),
                        new SslConfirmDialog.Listener() {
                            @Override
                            public void onAccepted(boolean rememberChoice) {
                                CertsManager.instance().saveCertForAccount(account, rememberChoice);
                                // Ignore SSL certificate validate
                                handler.proceed();
                            }

                            @Override
                            public void onRejected() {
                                displaySSLError();
                                handler.cancel();
                            }
                        });
                dialog.show(getSupportFragmentManager(), SslConfirmDialog.FRAGMENT_TAG);
            }
        }

        @Override
        public void onReceivedError(WebView view, WebResourceRequest request, WebResourceError error) {
            super.onReceivedError(view, request, error);
            SLogs.e(TAG, "onReceivedError " + request.getUrl(), error.getDescription().toString());

            // Display error messages
            String errStr = getString(R.string.shib_load_page_error);
            Toasts.show(errStr + error.getDescription());

            showPageLoading(false);
        }

        @Override
        public void onPageFinished(WebView webView, String url) {
            SLogs.d(TAG, "onPageFinished " + serverUrl);
            showPageLoading(false);

            String cookie = getCookie(serverUrl, SEAHUB_SHIB_COOKIE_NAME);
            if (cookie == null)
                return;

            Account account;
            try {
                account = parseAccount(Utils.cleanServerURL(serverUrl), cookie);
                if (account == null) {
                    return;
                }

                getViewModel().syncAccountAndServerInfo(account);
            } catch (MalformedURLException e) {
                SLogs.e(e);
            }
        }
    }

    /**
     * The cookie value is like seahub_shib="foo@test.com@bd8cc1138", where
     * foo@test.com is username and bd8cc1138 is api token"
     */
    private Account parseAccount(String url, String cookie) {
        if (url == null || cookie.isEmpty())
            return null;

        if (cookie.startsWith("\"")) {
            cookie = cookie.substring(1, cookie.length() - 1);
        }

        String email = cookie.substring(0, cookie.lastIndexOf("@"));
        String token = cookie.substring(cookie.lastIndexOf("@") + 1);

        if (email.isEmpty() || token.isEmpty())
            return null;
        SLogs.d(TAG, "email: " + email);
        SLogs.d(TAG, "token: *********");

        return new Account(url, email, "", null, token, true);
    }

    public String getCookie(String url, String key) {
        String CookieValue = "";

        CookieManager.getInstance().setAcceptCookie(true);
        CookieManager cookieManager = CookieManager.getInstance();

        String cookies = cookieManager.getCookie(url);
        if (cookies == null)
            return null;

        SLogs.d(TAG, "find all the cookies");

        String[] allCookies = cookies.split(";");

        for (String cookie : allCookies) {
            if (cookie.contains(key)) {
                String[] pair = cookie.split("=");
                CookieValue = pair[1];
            }
        }
        return CookieValue;
    }

}
