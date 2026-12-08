package com.seafile.seadroid2.ui.dialog_fragment.wiki;

import android.os.Bundle;
import android.text.Editable;
import android.text.TextUtils;
import android.view.View;
import android.widget.EditText;
import android.widget.LinearLayout;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.lifecycle.Observer;

import com.blankj.utilcode.util.KeyboardUtils;
import com.blankj.utilcode.util.NetworkUtils;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.SeafException;
import com.seafile.seadroid2.framework.util.StringUtils;
import com.seafile.seadroid2.framework.util.Toasts;
import com.seafile.seadroid2.ui.base.fragment.RequestBottomSheetDialogFragmentWithVM;
import com.seafile.seadroid2.ui.wiki.WikiViewModel;
import com.seafile.seadroid2.view.PrefixEditText;

public class BottomSheetRenameWikiDialogFragment extends RequestBottomSheetDialogFragmentWithVM<WikiViewModel> {
    private String wikiId, wikiName;
    private EditText editText;

    public static BottomSheetRenameWikiDialogFragment newInstance(String wikiId, String wikiName) {
        BottomSheetRenameWikiDialogFragment fragment = new BottomSheetRenameWikiDialogFragment();
        Bundle bundle = new Bundle();
        bundle.putString("wikiId", wikiId);
        bundle.putString("wikiName", wikiName);
        fragment.setArguments(bundle);
        return fragment;
    }


    @Override
    public void onCreate(@Nullable Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);

        Bundle bundle = getArguments();

        if (bundle == null) {
            throw new RuntimeException("need a bundle");
        }

        wikiId = bundle.getString("wikiId");
        wikiName = bundle.getString("wikiName");

        if (TextUtils.isEmpty(wikiId)) {
            throw new IllegalArgumentException("this dialogFragment need a wikiId param");
        }
    }


    @Override
    protected int getLayoutId() {
        return R.layout.dialog_new_dir_file;
    }

    @Override
    protected String getTitle() {
        return getString(R.string.rename_wiki);
    }

    @Override
    protected void onPositiveClick() {
        if (!NetworkUtils.isConnected()) {
            Toasts.show(R.string.network_error);
            return;
        }

        if (!checkData()) {
            return;
        }

        EditText editText = getDialogView().findViewById(R.id.edit_name);
        String newName = editText.getText().toString();
        newName = StringUtils.trimEnd(newName, " ");

        getViewModel().renameWiki(wikiId, newName);
    }

    @Override
    protected void initView(LinearLayout containerView) {
        super.initView(containerView);

        editText = containerView.findViewById(R.id.edit_publish_url);

        if (!TextUtils.isEmpty(wikiName)) {
            editText.setText(wikiName);
            editText.setSelection(wikiName.length());
        }
    }


    @Override
    public void onViewCreated(@NonNull View view, @Nullable Bundle savedInstanceState) {
        super.onViewCreated(view, savedInstanceState);

        // Hold the view in a local variable, the field is cleared in onDestroyView while the
        // callback below may still be pending.

        final EditText target = editText;
        if (target == null) {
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
    protected void initViewModel() {
        super.initViewModel();

        getViewModel().getSeafExceptionLiveData().observe(this, new Observer<SeafException>() {
            @Override
            public void onChanged(SeafException e) {
                if (SeafException.SUCCESS == e) {
                    Toasts.show(R.string.rename_successful);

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


    private boolean checkData() {
        if (editText == null) {
            return false;
        }
        Editable editable = editText.getText();
        if (editable == null || TextUtils.isEmpty(editable.toString())) {
            return false;
        }

        String newName = editable.toString();
        newName = StringUtils.trim(newName, " ");
        return !TextUtils.equals(wikiName, newName);
    }
}
