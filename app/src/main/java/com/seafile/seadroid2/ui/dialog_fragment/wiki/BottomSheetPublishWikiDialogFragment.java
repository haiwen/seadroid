package com.seafile.seadroid2.ui.dialog_fragment.wiki;

import android.os.Bundle;
import android.text.TextUtils;
import android.view.View;
import android.widget.LinearLayout;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.lifecycle.Observer;

import com.blankj.utilcode.util.KeyboardUtils;
import com.blankj.utilcode.util.NetworkUtils;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.SeafException;
import com.seafile.seadroid2.account.Account;
import com.seafile.seadroid2.account.SupportAccountManager;
import com.seafile.seadroid2.framework.util.Toasts;
import com.seafile.seadroid2.framework.util.Utils;
import com.seafile.seadroid2.ui.base.fragment.RequestBottomSheetDialogFragmentWithVM;
import com.seafile.seadroid2.ui.wiki.WikiViewModel;
import com.seafile.seadroid2.view.PrefixEditText;

public class BottomSheetPublishWikiDialogFragment extends RequestBottomSheetDialogFragmentWithVM<WikiViewModel> {
    /**
     * Length limits of the custom url part, they must match {@link R.string#tip_publish_wiki_desc}.
     */
    private static final int MIN_CUSTOM_URL_LENGTH = 5;
    private static final int MAX_CUSTOM_URL_LENGTH = 30;

    private String wikiId;
    private String urlPrefix;

    private PrefixEditText editText;

    public static BottomSheetPublishWikiDialogFragment newInstance(String wikiId) {
        BottomSheetPublishWikiDialogFragment fragment = new BottomSheetPublishWikiDialogFragment();
        Bundle bundle = new Bundle();
        bundle.putString("wikiId", wikiId);
        fragment.setArguments(bundle);
        return fragment;
    }


    @Override
    public void onCreate(@Nullable Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);

        Bundle bundle = getArguments();
        if (bundle == null) {
            throw new IllegalArgumentException("this dialogFragment need a bundle param");
        }

        wikiId = bundle.getString("wikiId");
        if (TextUtils.isEmpty(wikiId)) {
            throw new IllegalArgumentException("this dialogFragment need a wikiId param");
        }

        Account account = SupportAccountManager.getInstance().getCurrentAccount();
        if (account != null) {
            // The published url is {server}/wiki/publish/{custom url}, only the last part is editable.
            urlPrefix = Utils.pathJoin(account.getServer(), "wiki", "publish") + "/";
        }
    }


    @Override
    protected int getLayoutId() {
        return R.layout.dialog_wiki_publish;
    }

    @Override
    protected String getTitle() {
        return getString(R.string.publish_wiki);
    }

    @Override
    protected void onPositiveClick() {
        if (!NetworkUtils.isConnected()) {
            Toasts.show(R.string.network_error);
            return;
        }

        // Only the custom part is sent, the server prepends the fixed prefix to build the url.
        String customUrl = getCustomUrl();
        if (!isCustomUrlValid(customUrl)) {
            Toasts.show(getString(R.string.tip_publish_wiki_desc));
            return;
        }

        getViewModel().publishWiki(wikiId, customUrl);
    }

    @Override
    protected void initView(LinearLayout containerView) {
        super.initView(containerView);

        editText = containerView.findViewById(R.id.edit_publish_url);

        if (TextUtils.isEmpty(urlPrefix)) {
            // Without an account there is no fixed prefix to show, so there is nothing to publish.
            Toasts.show(R.string.no_account);
            containerView.post(new Runnable() {
                @Override
                public void run() {
                    dismissDialogWithIme();
                }
            });
            return;
        }

        // The leading url part is rendered inside the text but can never be edited.
        editText.setFixedPrefix(urlPrefix);
    }

    @Override
    public void onViewCreated(@NonNull View view, @Nullable Bundle savedInstanceState) {
        super.onViewCreated(view, savedInstanceState);

        // Hold the view in a local variable, the field is cleared in onDestroyView while the
        // callback below may still be pending.
        final PrefixEditText target = editText;
        if (target == null || TextUtils.isEmpty(urlPrefix)) {
            return;
        }
        target.postDelayed(new Runnable() {
            @Override
            public void run() {
                if (!target.isAttachedToWindow()) {
                    // The dialog was dismissed before the delay expired.
                    return;
                }
                target.requestFocus();
                KeyboardUtils.showSoftInput(target);
            }
        }, IME_SHOW_DELAY_MS);
    }

    @Override
    public void onDestroyView() {
        // The view hierarchy is released by the super call, do not keep references to it.
        editText = null;

        super.onDestroyView();
    }

    @Override
    protected void initViewModel() {
        super.initViewModel();

        getViewModel().getSeafExceptionLiveData().observe(this, new Observer<SeafException>() {
            @Override
            public void onChanged(SeafException e) {
                if (SeafException.SUCCESS == e) {
                    Toasts.show(R.string.success);

                    refreshData();

                    dismissDialogWithIme();
                } else if (e != null) {
                    Toasts.show(e.getMessage());
                }
            }
        });

        getViewModel().getRefreshLiveData().observe(this, new Observer<Boolean>() {
            @Override
            public void onChanged(Boolean aBoolean) {
                boolean loading = Boolean.TRUE.equals(aBoolean);
                if (editText != null) {
                    editText.setEnabled(!loading);
                }
                showLoading(loading);
            }
        });
    }

    /**
     * @return the custom part of the url typed by the user, without the fixed prefix
     */
    private String getCustomUrl() {
        if (editText == null) {
            return "";
        }
        return editText.getInput();
    }

    private boolean isCustomUrlValid(String customUrl) {
        return !TextUtils.isEmpty(customUrl)
                && customUrl.length() >= MIN_CUSTOM_URL_LENGTH
                && customUrl.length() <= MAX_CUSTOM_URL_LENGTH;
    }
}
