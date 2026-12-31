package com.seafile.seadroid2.ui.media.image;

import android.os.Bundle;
import android.text.TextUtils;
import android.util.Pair;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.lifecycle.MutableLiveData;

import com.blankj.utilcode.util.CollectionUtils;
import com.seafile.seadroid2.SeafException;
import com.seafile.seadroid2.baseviewmodel.BaseViewModel;
import com.seafile.seadroid2.framework.db.AppDatabase;
import com.seafile.seadroid2.framework.db.entities.DirentModel;
import com.seafile.seadroid2.framework.db.entities.RepoModel;
import com.seafile.seadroid2.framework.http.HttpIO;
import com.seafile.seadroid2.framework.http.HttpManager;
import com.seafile.seadroid2.framework.model.ResultModel;
import com.seafile.seadroid2.framework.model.repo.Dirent2Model;
import com.seafile.seadroid2.framework.util.ExceptionUtils;
import com.seafile.seadroid2.framework.util.Toasts;
import com.seafile.seadroid2.framework.util.Utils;
import com.seafile.seadroid2.ui.file.FileService;
import com.seafile.seadroid2.ui.star.StarredService;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import java.util.stream.Collectors;

import io.reactivex.Single;
import io.reactivex.SingleSource;
import io.reactivex.functions.BiFunction;
import io.reactivex.functions.Consumer;
import io.reactivex.functions.Function;
import okhttp3.RequestBody;

public class ImagePreviewViewModel extends BaseViewModel {
    private static final int MAX_STORED_VIEWPORTS = 32;
    private final MutableLiveData<Boolean> toolbarVisible = new MutableLiveData<>(true);
    private final MutableLiveData<Pair<RepoModel, List<DirentModel>>> _repoAndListLiveData = new MutableLiveData<>();
    private final MutableLiveData<StarResult> starredLiveData = new MutableLiveData<>();
    private final Map<String, Boolean> starredStates = new HashMap<>();
    private final Set<String> deletedUids = new HashSet<>();
    private final Map<String, PhotoViewport> viewports =
            new LinkedHashMap<String, PhotoViewport>(16, 0.75f, true) {
                @Override
                protected boolean removeEldestEntry(Map.Entry<String, PhotoViewport> eldest) {
                    return size() > MAX_STORED_VIEWPORTS;
                }
            };

    MutableLiveData<Boolean> getToolbarVisible() {
        return toolbarVisible;
    }

    void toggleToolbar() {
        toolbarVisible.setValue(!Boolean.TRUE.equals(toolbarVisible.getValue()));
    }

    @Nullable
    PhotoViewport getViewport(@Nullable String key) {
        return key == null || key.isEmpty() ? null : viewports.get(key);
    }

    void saveViewport(@Nullable String key, @Nullable PhotoViewport viewport) {
        if (key == null || key.isEmpty()) {
            return;
        }
        if (viewport == null) {
            viewports.remove(key);
        } else {
            viewports.put(key, viewport);
        }
    }

    void removeViewport(@Nullable String key) {
        if (key != null && !key.isEmpty()) {
            viewports.remove(key);
        }
    }

    void saveViewports(@NonNull Bundle outState) {
        PhotoViewport.saveAll(viewports, outState);
    }

    void restoreViewports(@Nullable Bundle savedInstanceState) {
        if (viewports.isEmpty()) {
            PhotoViewport.restoreAll(savedInstanceState, viewports);
        }
    }

    void markDeleted(String uid) {
        if (uid != null && !uid.isEmpty()) {
            deletedUids.add(uid);
        }
    }

    boolean isDeleted(DirentModel image) {
        return image != null && deletedUids.contains(image.uid);
    }

    ArrayList<String> getDeletedUids() {
        return new ArrayList<>(deletedUids);
    }

    void restoreDeletedUids(@Nullable List<String> uids) {
        if (uids == null || uids.isEmpty()) {
            return;
        }
        for (String uid : uids) {
            markDeleted(uid);
        }
    }

    private static String starKey(String repoId, String path) {
        return repoId + ":" + path;
    }

    void recordStarred(String repoId, String path, boolean starred) {
        if (repoId == null || path == null) {
            return;
        }
        starredStates.put(starKey(repoId, path), starred);
    }

    void applyStarredStates(List<DirentModel> images) {
        if (starredStates.isEmpty()) {
            return;
        }
        for (DirentModel image : images) {
            if (image.repo_id == null || image.full_path == null) {
                continue;
            }
            Boolean starred = starredStates.get(starKey(image.repo_id, image.full_path));
            if (starred != null) {
                image.starred = starred;
            }
        }
    }

    static final class StarResult {
        final String repoId;
        final String path;
        final boolean starred;

        StarResult(String repoId, String path, boolean starred) {
            this.repoId = repoId;
            this.path = path;
            this.starred = starred;
        }

        void applyTo(List<DirentModel> images) {
            for (DirentModel image : images) {
                if (repoId.equals(image.repo_id) && path.equals(image.full_path)) {
                    image.starred = starred;
                    return;
                }
            }
        }
    }

    private final MutableLiveData<DetailLayoutShowModel> _scrolling = new MutableLiveData<>();

    public MutableLiveData<DetailLayoutShowModel> getScrolling() {
        return _scrolling;
    }

    public MutableLiveData<Pair<RepoModel, List<DirentModel>>> getRepoAndListLiveData() {
        return _repoAndListLiveData;
    }

    MutableLiveData<StarResult> getStarredLiveData() {
        return starredLiveData;
    }

    public void load(String repoId, String repoName, String parentPath, String name, boolean isLoadOtherImagesInSameDirectory) {
        if (TextUtils.isEmpty(repoId) || TextUtils.isEmpty(parentPath) || TextUtils.isEmpty(name)) {
            return;
        }

        HttpIO http = HttpManager.getCurrentLoggedHttp();
        if (http == null) {
            getRefreshLiveData().setValue(false);
            getSeafExceptionLiveData().setValue(SeafException.NETWORK_EXCEPTION);
            return;
        }
        String currentAccount = http.getAccount().getSignature();

        getRefreshLiveData().setValue(true);

        String fullPath = Utils.pathJoin(parentPath, name);

        Single<List<RepoModel>> repoSingle = AppDatabase.getInstance().repoDao()
                .getRepoById(currentAccount, repoId)
                .flatMap(repos -> CollectionUtils.isEmpty(repos)
                        ? AppDatabase.getInstance().repoDao().getRepoById(repoId)
                        : Single.just(repos));

        Single<List<DirentModel>> direntSingle;
        if (isLoadOtherImagesInSameDirectory) {
            direntSingle = AppDatabase.getInstance().direntDao()
                    .getFileListByParentPathForAccount(repoId, parentPath, currentAccount);
        } else {
            direntSingle = AppDatabase.getInstance().direntDao()
                    .getListByFullPathForAccountAsync(repoId, fullPath, currentAccount);
        }

        Single<Pair<RepoModel, List<DirentModel>>> single = Single.zip(repoSingle, direntSingle, new BiFunction<List<RepoModel>, List<DirentModel>, Pair<RepoModel, List<DirentModel>>>() {
            @Override
            public Pair<RepoModel, List<DirentModel>> apply(List<RepoModel> repoModels, List<DirentModel> direntModels) throws Exception {
                if (CollectionUtils.isEmpty(repoModels)) {
                    throw SeafException.NOT_FOUND_EXCEPTION;
                }
                RepoModel repoModel = repoModels.get(0);
                if (CollectionUtils.isEmpty(direntModels)) {
                    return new Pair<>(repoModel, null);
                }
                List<DirentModel> dirents = direntModels.stream()
                        .filter(f -> f != null && currentAccount.equals(f.related_account)
                                && f.name != null && Utils.isViewableImage(f.name))
                        .collect(Collectors.toList());
                return new Pair<>(repoModel, dirents);
            }
        }).flatMap(new Function<Pair<RepoModel, List<DirentModel>>, SingleSource<Pair<RepoModel, List<DirentModel>>>>() {
            @Override
            public SingleSource<Pair<RepoModel, List<DirentModel>>> apply(Pair<RepoModel, List<DirentModel>> pair) throws Exception {
                if (!CollectionUtils.isEmpty(pair.second)) {
                    return Single.just(pair);
                }
                String resolvedRepoName = !TextUtils.isEmpty(repoName) ? repoName : pair.first.repo_name;
                return http.execute(FileService.class)
                        .getFileDetail(repoId, fullPath)
                        .onErrorResumeNext(throwable -> Single.error(ExceptionUtils.parseByThrowable(throwable)))
                        .flatMap(direntFileModel -> {
                            if (!TextUtils.isEmpty(direntFileModel.error_msg)) {
                                return Single.error(new SeafException(0, direntFileModel.error_msg));
                            }
                            DirentModel direntModel = DirentModel.convertDetailModelToThis(
                                    direntFileModel, fullPath, repoId, resolvedRepoName);
                            direntModel.related_account = currentAccount;
                            List<DirentModel> dirents = CollectionUtils.newArrayList(direntModel);
                            // Only the server fallback is missing from Room. Rewriting a cached
                            // directory on every preview would replace every image row.
                            return AppDatabase.getInstance().direntDao().insertAll(dirents)
                                    .andThen(Single.just(new Pair<>(pair.first, dirents)));
                        });
            }
        });

        addSingleDisposable(single, new Consumer<Pair<RepoModel, List<DirentModel>>>() {
            @Override
            public void accept(Pair<RepoModel, List<DirentModel>> repoModelListPair) throws Exception {
                getRefreshLiveData().setValue(false);
                getRepoAndListLiveData().setValue(repoModelListPair);
            }
        }, new Consumer<Throwable>() {
            @Override
            public void accept(Throwable throwable) throws Exception {
                getRefreshLiveData().setValue(false);
                SeafException seafException = getSeafExceptionByThrowable(throwable);
                getSeafExceptionLiveData().setValue(seafException);
                Toasts.show(seafException.getMessage());
            }
        });
    }

    //star
    public void star(String repoId, String path) {
        HttpIO http = HttpManager.getCurrentLoggedHttp();
        if (http == null) {
            Toasts.show(SeafException.NETWORK_EXCEPTION.getMessage());
            return;
        }
        String accountSignature = http.getAccount().getSignature();
        getRefreshLiveData().setValue(true);

        Map<String, String> requestDataMap = new HashMap<>();
        requestDataMap.put("repo_id", repoId);
        requestDataMap.put("path", path);
        Map<String, RequestBody> bodyMap = genRequestBody(requestDataMap);

        Single<Dirent2Model> single = http.execute(StarredService.class)
                .star(bodyMap)
                .flatMap(result -> AppDatabase.getInstance().direntDao()
                        .updateStarredByPath(accountSignature, repoId, path, true)
                        .andThen(Single.just(result)))
                .delay(200, TimeUnit.MILLISECONDS);
        addSingleDisposable(single, new Consumer<Dirent2Model>() {
            @Override
            public void accept(Dirent2Model resultModel) throws Exception {
                getRefreshLiveData().setValue(false);

                recordStarred(repoId, path, true);
                starredLiveData.setValue(new StarResult(repoId, path, true));
            }
        }, new Consumer<Throwable>() {
            @Override
            public void accept(Throwable throwable) throws Exception {
                getRefreshLiveData().setValue(false);

                String errMsg = getErrorMsgByThrowable(throwable);
                Toasts.show(errMsg);
            }
        });
    }

    public void unStar(String repoId, String path) {
        HttpIO http = HttpManager.getCurrentLoggedHttp();
        if (http == null) {
            Toasts.show(SeafException.NETWORK_EXCEPTION.getMessage());
            return;
        }
        String accountSignature = http.getAccount().getSignature();
        getRefreshLiveData().setValue(true);

        Single<ResultModel> single = http.execute(StarredService.class)
                .unStar(repoId, path)
                .flatMap(result -> AppDatabase.getInstance().direntDao()
                        .updateStarredByPath(accountSignature, repoId, path, false)
                        .andThen(Single.just(result)))
                .delay(200, TimeUnit.MILLISECONDS);
        addSingleDisposable(single, new Consumer<ResultModel>() {
            @Override
            public void accept(ResultModel resultModel) throws Exception {
                getRefreshLiveData().setValue(false);

                recordStarred(repoId, path, false);
                starredLiveData.setValue(new StarResult(repoId, path, false));
            }
        }, new Consumer<Throwable>() {
            @Override
            public void accept(Throwable throwable) throws Exception {
                getRefreshLiveData().setValue(false);

                String errMsg = getErrorMsgByThrowable(throwable);
                Toasts.show(errMsg);
            }
        });
    }
}
