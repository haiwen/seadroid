package com.seafile.seadroid2.ui.selector.versatile;

import android.os.Bundle;
import android.text.TextUtils;
import android.util.Pair;
import android.view.LayoutInflater;
import android.view.View;
import android.view.ViewGroup;
import android.view.WindowManager;
import android.view.inputmethod.EditorInfo;
import android.widget.EditText;
import android.widget.FrameLayout;
import android.widget.TextView;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.appcompat.app.AlertDialog;
import androidx.lifecycle.Observer;

import com.blankj.utilcode.util.CollectionUtils;
import com.chad.library.adapter4.QuickAdapterHelper;
import com.google.android.material.dialog.MaterialAlertDialogBuilder;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.account.Account;
import com.seafile.seadroid2.account.SupportAccountManager;
import com.seafile.seadroid2.context.NavContext;
import com.seafile.seadroid2.databinding.FragmentVersatileSelectorBinding;
import com.seafile.seadroid2.enums.FileViewType;
import com.seafile.seadroid2.enums.ObjSelectType;
import com.seafile.seadroid2.enums.RepoDecryptResult;
import com.seafile.seadroid2.framework.db.AppDatabase;
import com.seafile.seadroid2.framework.db.entities.DirentModel;
import com.seafile.seadroid2.framework.db.entities.RepoModel;
import com.seafile.seadroid2.framework.http.HttpIO;
import com.seafile.seadroid2.framework.http.HttpManager;
import com.seafile.seadroid2.framework.model.BaseModel;
import com.seafile.seadroid2.framework.model.repo.RepoWrapperModel;
import com.seafile.seadroid2.framework.model.search.SearchFileModel;
import com.seafile.seadroid2.framework.model.search.SearchFileWrapperModel;
import com.seafile.seadroid2.framework.util.Toasts;
import com.seafile.seadroid2.ui.base.fragment.BaseFragmentWithVM;
import com.seafile.seadroid2.ui.dialog_fragment.BottomSheetPasswordDialogFragment;
import com.seafile.seadroid2.ui.dialog_fragment.listener.OnResultListener;
import com.seafile.seadroid2.ui.repo.RepoQuickAdapter;
import com.seafile.seadroid2.ui.repo.RepoService;
import com.seafile.seadroid2.ui.search.SearchService;
import com.seafile.seadroid2.ui.selector.obj.ObjSelectorViewModel;
import com.seafile.seadroid2.view.TipsViews;

import org.apache.commons.lang3.StringUtils;

import java.text.Normalizer;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Set;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.function.BiConsumer;
import java.util.function.Supplier;

public class VersatileRepoSelectorFragment extends BaseFragmentWithVM<ObjSelectorViewModel> {
    private FragmentVersatileSelectorBinding binding;
    private RepoQuickAdapter adapter;
    private String startRepoId;
    private String startPath;
    private String accountSignature;
    private RepoModel startRepoModel;

    // temp context
    private final NavContext localNavContext = new NavContext();
    private Account mAccount;

    public static VersatileRepoSelectorFragment newInstance(String accountSignature) {
        return newInstance(accountSignature, null, null);
    }

    public static VersatileRepoSelectorFragment newInstance(String accountSignature, String startRepoId, String startPath) {
        VersatileRepoSelectorFragment fragment = new VersatileRepoSelectorFragment();
        Bundle bundle = new Bundle();
        bundle.putString("accountSignature", accountSignature);
        bundle.putString("startRepoId", startRepoId);
        bundle.putString("startPath", startPath);
        fragment.setArguments(bundle);
        return fragment;
    }

    @Override
    public void onCreate(@Nullable Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);

        if (getArguments() != null) {
            accountSignature = getArguments().getString("accountSignature", "");
            startRepoId = getArguments().getString("startRepoId", "");
            startPath = getArguments().getString("startPath", "");
        }


        if (StringUtils.isEmpty(accountSignature)) {
            throw new IllegalArgumentException("accountSignature is null");
        }

        mAccount = SupportAccountManager.getInstance().getSpecialAccount(accountSignature);
        if (mAccount == null) {
            throw new IllegalArgumentException("account is null");
        }
    }


    @Override
    public View onCreateView(@NonNull LayoutInflater inflater, ViewGroup container, Bundle savedInstanceState) {
        binding = FragmentVersatileSelectorBinding.inflate(getLayoutInflater(), container, false);
        return binding.getRoot();
    }

    @Override
    public void onViewCreated(@NonNull View view, @Nullable Bundle savedInstanceState) {
        super.onViewCreated(view, savedInstanceState);


        initView();

        initViewModel();

        initRv();

        initLoad();
    }

    public void initLoad() {

        if (!TextUtils.isEmpty(startRepoId)) {
            CompletableFuture.supplyAsync(new Supplier<List<RepoModel>>() {
                        @Override
                        public List<RepoModel> get() {
                            return AppDatabase.getInstance().repoDao().getRepoByIdSync(startRepoId);
                        }
                    })
                    .whenComplete(new BiConsumer<List<RepoModel>, Throwable>() {
                        @Override
                        public void accept(List<RepoModel> repoModels, Throwable throwable) {

                            requireActivity().runOnUiThread(new Runnable() {
                                @Override
                                public void run() {

                                    if (!CollectionUtils.isEmpty(repoModels)) {
                                        startRepoModel = repoModels.get(0);
                                        localNavContext.switchToPath(startRepoModel, startPath);
                                    }

                                    setReturnStyle();

                                    loadData();

                                }
                            });
                        }
                    });

        } else {
            setReturnStyle();

            loadData();
        }
    }

    private void initView() {
        binding.returnTo.setOnClickListener(new View.OnClickListener() {
            @Override
            public void onClick(View v) {
                returnTo();
            }
        });
        binding.swipeRefreshLayout.setOnRefreshListener(this::loadData);
    }

    private void initViewModel() {
        getViewModel().getRefreshLiveData().observe(getViewLifecycleOwner(), new Observer<Boolean>() {
            @Override
            public void onChanged(Boolean aBoolean) {
                binding.swipeRefreshLayout.setRefreshing(aBoolean);
            }
        });

        getViewModel().getObjsListLiveData().observe(getViewLifecycleOwner(), new Observer<List<BaseModel>>() {
            @Override
            public void onChanged(List<BaseModel> baseModels) {
                notifyDataChanged(baseModels);
            }
        });
    }

    private void initRv() {
        adapter = new RepoQuickAdapter();
        adapter.setServerUrl(mAccount.getServer());
        adapter.setSelectType(ObjSelectType.DIR);
        adapter.setFileViewType(FileViewType.LIST);

        TextView tipView = TipsViews.getTipTextView(requireContext());
        tipView.setText(R.string.empty_folder);

        adapter.setStateView(tipView);
        adapter.setStateViewEnable(false);

        adapter.setOnItemClickListener((baseQuickAdapter, view, i) -> {
            BaseModel baseModel = adapter.getItems().get(i);
            onItemClicked(baseModel, i);
        });

        QuickAdapterHelper helper = new QuickAdapterHelper.Builder(adapter).build();
        binding.rv.setAdapter(helper.getAdapter());
    }

    private void notifyDataChanged(List<BaseModel> models) {
        if (CollectionUtils.isEmpty(models)) {
            adapter.setStateViewEnable(true);
            adapter.submitList(null);
        } else {
            adapter.notifyDataChanged(models);
        }
    }

    private void onItemClicked(BaseModel model, int position) {
        //It cannot be backed up to an encrypted repo, so there is no need to verify the password
//        adapter.selectItemByMode(position);

        if (model instanceof RepoModel repoModel) {
            if (repoModel.encrypted) {
                decryptRepo(repoModel, new androidx.core.util.Consumer<Boolean>() {
                    @Override
                    public void accept(Boolean result) {
                        if (result) {
                            setReturnStyle(true);
                            localNavContext.push(repoModel);
                            loadData();
                        }
                    }
                });
            } else {
                setReturnStyle(true);
                localNavContext.push(repoModel);
                loadData();
            }
        } else if (model instanceof DirentModel direntModel) {
            if (direntModel.isDir()) {
                setReturnStyle(true);
                localNavContext.push(direntModel);
                loadData();
            } else {

            }
        }
    }

    private void decryptRepo(RepoModel repoModel, androidx.core.util.Consumer<Boolean> consumer) {
        getViewModel().decryptRepo(repoModel, new io.reactivex.functions.Consumer<RepoDecryptResult>() {
            @Override
            public void accept(RepoDecryptResult repoDecryptResult) {
                if (RepoDecryptResult.SUCCESS == repoDecryptResult) {
                    if (consumer != null) {
                        consumer.accept(true);
                    }

                } else if (RepoDecryptResult.NEED_PASSWORD == repoDecryptResult || RepoDecryptResult.PASSWORD_EXPIRED == repoDecryptResult) {
                    showPasswordDialog(repoModel, new OnResultListener<RepoModel>() {
                        @Override
                        public void onResultData(RepoModel repoModel) {
                            if (consumer != null) {
                                consumer.accept(repoModel != null);
                            }
                        }
                    });
                } else { //failed
                    if (consumer != null) {
                        consumer.accept(false);
                    }
                }
            }
        });
    }

    private void showPasswordDialog(RepoModel repoModel, OnResultListener<RepoModel> onResultListener) {
        BottomSheetPasswordDialogFragment passwordDialogFragment = BottomSheetPasswordDialogFragment.newInstance(mAccount, repoModel.repo_id, repoModel.repo_name);
        passwordDialogFragment.setResultListener(new OnResultListener<RepoModel>() {
            @Override
            public void onResultData(RepoModel repoModel) {
                if (onResultListener != null) {
                    onResultListener.onResultData(repoModel);
                }
            }
        });
        passwordDialogFragment.show(getChildFragmentManager(), BottomSheetPasswordDialogFragment.class.getSimpleName());
    }

    private void returnTo() {
        localNavContext.pop();

        setReturnStyle();

        loadData();
    }

    private void loadData() {
        if (localNavContext.inRepo()) {
            getViewModel().loadDirentsFromNet(mAccount, localNavContext);
        } else {
            boolean isFilterUnavailable = true;
            boolean isFilterEncryptRepo = false;
            boolean isAddStarredGroup = false;
            getViewModel().loadReposFromNet(mAccount, isFilterUnavailable, isFilterEncryptRepo, isAddStarredGroup);
        }

        binding.currentPath.setText(localNavContext.getFullNavName());
    }

    private void setReturnStyle() {
        if (!TextUtils.isEmpty(startRepoId)) {
            if (localNavContext.inRoot()) {
                setReturnStyle(false);
            } else {
                setReturnStyle(true);
            }
        } else if (!localNavContext.inRepo()) {
            setReturnStyle(false);
        } else {
            setReturnStyle(true);
        }
    }

    private void setReturnStyle(boolean isEnable) {
        binding.returnTo.setEnabled(isEnable);
        if (isEnable) {
            binding.returnTo.setVisibility(View.VISIBLE);
            binding.returnTo.animate()
                    .alpha(1f)
                    .setDuration(400)
                    .start();
        } else {
            binding.returnTo.animate()
                    .alpha(0f)
                    .setDuration(400)
                    .withEndAction(new Runnable() {
                        @Override
                        public void run() {
                            binding.returnTo.setVisibility(View.GONE);
                        }
                    })
                    .start();
        }
    }

    public Pair<Account, NavContext> getBackupInfo() {
        return new Pair<>(mAccount, localNavContext);
    }

    /**
     * Search folders by name and jump to the chosen one. Inside a library only that library is
     * searched, otherwise all writable, unencrypted libraries (library names match too).
     */
    public void showFolderSearch() {
        if (!isAdded()) {
            return;
        }

        EditText input = new EditText(requireContext());
        input.setSingleLine(true);
        input.setHint(R.string.folder_search_hint);
        input.setImeOptions(EditorInfo.IME_ACTION_SEARCH);
        int pad = (int) (20 * getResources().getDisplayMetrics().density);
        FrameLayout box = new FrameLayout(requireContext());
        box.setPadding(pad, pad / 2, pad, 0);
        box.addView(input);

        RepoModel scope = localNavContext.inRepo() ? localNavContext.getRepoModel() : null;
        String title = scope == null
                ? getString(R.string.folder_search_all)
                : getString(R.string.folder_search_in, scope.repo_name);

        AlertDialog dialog = new MaterialAlertDialogBuilder(requireContext())
                .setTitle(title)
                .setView(box)
                .setPositiveButton(R.string.search_menu_item, (d, w) -> runFolderSearch(input.getText().toString(), scope))
                .setNegativeButton(R.string.cancel, null)
                .create();
        input.setOnEditorActionListener((v, actionId, event) -> {
            if (actionId == EditorInfo.IME_ACTION_SEARCH) {
                dialog.dismiss();
                runFolderSearch(input.getText().toString(), scope);
                return true;
            }
            return false;
        });
        dialog.setOnShowListener(d -> {
            input.requestFocus();
            if (dialog.getWindow() != null) {
                dialog.getWindow().setSoftInputMode(WindowManager.LayoutParams.SOFT_INPUT_STATE_ALWAYS_VISIBLE);
            }
        });
        dialog.show();
    }

    private static final int MAX_FOLDER_HITS = 200;

    private static class FolderHit {
        final RepoModel repo;
        final String path;

        FolderHit(RepoModel repo, String path) {
            this.repo = repo;
            this.path = path;
        }
    }

    private void runFolderSearch(String query, @Nullable RepoModel scope) {
        String q = query == null ? "" : query.trim();
        if (q.isEmpty()) {
            Toasts.show(R.string.search_txt_empty);
            return;
        }

        binding.swipeRefreshLayout.setRefreshing(true);
        String qNorm = norm(q);

        CompletableFuture.supplyAsync(() -> {
            HttpIO io = HttpManager.getHttpWithAccount(mAccount);
            List<RepoModel> repos = new ArrayList<>();
            if (scope != null) {
                repos.add(scope);
            } else {
                RepoWrapperModel wrapper = io.execute(RepoService.class).getReposAsync().blockingGet();
                Set<String> seen = new HashSet<>();
                if (wrapper != null && wrapper.repos != null) {
                    for (RepoModel r : wrapper.repos) {
                        // the same library can be listed as mine, shared and group
                        if (r.encrypted || !r.hasWritePermission() || !seen.add(r.repo_id)) {
                            continue;
                        }
                        r.related_account = mAccount.getSignature();
                        repos.add(r);
                    }
                }
            }

            ExecutorService pool = Executors.newFixedThreadPool(4);
            try {
                List<Future<List<FolderHit>>> futures = new ArrayList<>();
                for (RepoModel repo : repos) {
                    futures.add(pool.submit(() -> {
                        List<FolderHit> hits = new ArrayList<>();
                        if (scope == null && norm(repo.repo_name).contains(qNorm)) {
                            hits.add(new FolderHit(repo, "/"));
                        }
                        SearchFileWrapperModel res = io.execute(SearchService.class).searchFile(repo.repo_id, q).blockingGet();
                        if (res != null && res.data != null) {
                            for (SearchFileModel m : res.data) {
                                if (!"folder".equals(m.type) || m.path == null) {
                                    continue;
                                }
                                String p = m.path.endsWith("/") && m.path.length() > 1
                                        ? m.path.substring(0, m.path.length() - 1) : m.path;
                                hits.add(new FolderHit(repo, p));
                            }
                        }
                        return hits;
                    }));
                }
                List<FolderHit> all = new ArrayList<>();
                for (Future<List<FolderHit>> f : futures) {
                    try {
                        all.addAll(f.get(60, TimeUnit.SECONDS));
                    } catch (Exception ignored) {
                        // one library failing must not hide results from the others
                    }
                }
                // shallow folders first, they are usually what people look for
                all.sort(Comparator.comparingInt((FolderHit h) -> h.path.split("/").length)
                        .thenComparing(h -> norm(h.repo.repo_name + h.path)));
                return all;
            } finally {
                pool.shutdownNow();
            }
        }).whenComplete((hits, throwable) -> {
            if (!isAdded()) {
                return;
            }
            requireActivity().runOnUiThread(() -> {
                binding.swipeRefreshLayout.setRefreshing(false);
                if (throwable != null) {
                    Toasts.show(R.string.network_unavailable);
                    return;
                }
                showFolderHits(q, hits, scope == null);
            });
        });
    }

    private void showFolderHits(String q, List<FolderHit> hits, boolean showRepo) {
        if (CollectionUtils.isEmpty(hits)) {
            Toasts.show(R.string.search_content_empty);
            return;
        }

        int max = Math.min(hits.size(), MAX_FOLDER_HITS);
        String[] names = new String[max];
        String[] where = new String[max];
        for (int i = 0; i < max; i++) {
            FolderHit h = hits.get(i);
            String full = "/".equals(h.path) ? "" : h.path;
            if (showRepo) {
                full = h.repo.repo_name + full;
            } else {
                full = full.isEmpty() ? "/" : full.substring(1);
            }
            int cut = full.lastIndexOf('/');
            names[i] = cut < 0 ? full : full.substring(cut + 1);
            where[i] = cut < 0 ? "" : full.substring(0, cut);
        }

        // two lines per hit: folder name, then where it lives, so long paths stay readable
        android.widget.ArrayAdapter<String> adapter = new android.widget.ArrayAdapter<String>(
                requireContext(), android.R.layout.simple_list_item_2, android.R.id.text1, names) {
            @NonNull
            @Override
            public View getView(int position, @Nullable View convertView, @NonNull ViewGroup parent) {
                View v = super.getView(position, convertView, parent);
                TextView t1 = v.findViewById(android.R.id.text1);
                TextView t2 = v.findViewById(android.R.id.text2);
                t1.setTypeface(t1.getTypeface(), android.graphics.Typeface.BOLD);
                t2.setText(where[position]);
                t2.setVisibility(where[position].isEmpty() ? View.GONE : View.VISIBLE);
                int pad = (int) (8 * getResources().getDisplayMetrics().density);
                v.setPadding(v.getPaddingLeft(), pad, v.getPaddingRight(), pad);
                return v;
            }
        };

        String title = getString(R.string.folder_search_results, q, hits.size());
        if (hits.size() > MAX_FOLDER_HITS) {
            title = title + " " + getString(R.string.folder_search_too_many, MAX_FOLDER_HITS);
        }
        MaterialAlertDialogBuilder b = new MaterialAlertDialogBuilder(requireContext())
                .setTitle(title)
                .setAdapter(adapter, (d, which) -> openFolder(hits.get(which)))
                .setNegativeButton(R.string.cancel, null);
        AlertDialog dialog = b.create();
        dialog.setOnShowListener(d -> {
            android.widget.ListView lv = dialog.getListView();
            if (lv != null) {
                android.util.TypedValue tv = new android.util.TypedValue();
                requireContext().getTheme().resolveAttribute(android.R.attr.listDivider, tv, true);
                lv.setDivider(androidx.core.content.ContextCompat.getDrawable(requireContext(), tv.resourceId));
                lv.setDividerHeight(Math.max(1, (int) getResources().getDisplayMetrics().density));
            }
        });
        dialog.show();
    }

    private void openFolder(FolderHit hit) {
        localNavContext.switchToPath(hit.repo, hit.path);
        setReturnStyle(true);
        loadData();
    }

    private static String norm(String s) {
        return Normalizer.normalize(s == null ? "" : s, Normalizer.Form.NFC).toLowerCase(Locale.ROOT);
    }
}

