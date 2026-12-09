package com.seafile.seadroid2.ui.settings;

import android.content.Context;
import android.text.TextUtils;

import androidx.lifecycle.MutableLiveData;

import com.seafile.seadroid2.R;
import com.seafile.seadroid2.account.Account;
import com.seafile.seadroid2.account.AccountInfo;
import com.seafile.seadroid2.account.SupportAccountManager;
import com.seafile.seadroid2.bus.BusHelper;
import com.seafile.seadroid2.framework.datastore.sp.AppDataManager;
import com.seafile.seadroid2.framework.db.AppDatabase;
import com.seafile.seadroid2.framework.http.HttpManager;
import com.seafile.seadroid2.framework.model.ServerInfo;
import com.seafile.seadroid2.framework.model.server.ServerInfoModel;
import com.seafile.seadroid2.framework.datastore.OfflineRootAvailability;
import com.seafile.seadroid2.framework.datastore.StorageManager;
import com.seafile.seadroid2.framework.http.HttpIO;
import com.seafile.seadroid2.framework.service.BackupThreadExecutor;
import com.seafile.seadroid2.framework.util.SafeLogs;
import com.seafile.seadroid2.framework.util.Toasts;
import com.seafile.seadroid2.preferences.Settings;
import com.seafile.seadroid2.ui.account.AccountService;
import com.seafile.seadroid2.baseviewmodel.BaseViewModel;
import com.seafile.seadroid2.ui.main.MainService;

import org.apache.commons.io.FileUtils;

import java.io.File;

import io.reactivex.Single;
import io.reactivex.SingleEmitter;
import io.reactivex.SingleOnSubscribe;
import io.reactivex.functions.BiFunction;
import io.reactivex.functions.Consumer;

public class SettingsFragmentViewModel extends BaseViewModel {
    public void getAccountInfo() {
        getRefreshLiveData().setValue(true);

        Single<ServerInfoModel> serverInfoSingle = HttpManager.getCurrentHttp().execute(MainService.class).getServerInfo();
        Single<AccountInfo> accountInfoSingle = HttpManager.getCurrentHttp().execute(AccountService.class).getAccountInfo();

        Single<AccountInfo> single = Single.zip(serverInfoSingle, accountInfoSingle, new BiFunction<ServerInfoModel, AccountInfo, AccountInfo>() {
            @Override
            public AccountInfo apply(ServerInfoModel serverInfoModel, AccountInfo accountInfo) throws Exception {

                Account account = SupportAccountManager.getInstance().getCurrentAccount();
                if (account == null) {
                    return accountInfo;
                }

                accountInfo.setServer(HttpManager.getCurrentHttp().getCurrentServer());

                ServerInfo serverInfo1 = new ServerInfo(account.server, serverInfoModel.version, serverInfoModel.getFeaturesString(), serverInfoModel.encrypted_library_version);
                SupportAccountManager.getInstance().setServerInfo(account, serverInfo1);

                return accountInfo;
            }
        });

        addSingleDisposable(single, new Consumer<AccountInfo>() {
            @Override
            public void accept(AccountInfo accountInfo) throws Exception {
                getRefreshLiveData().setValue(false);

                // fixme ?
                Settings.USER_INFO.putValue("");
                Settings.SPACE_INFO.putValue("");
                Settings.USER_SERVER_INFO.putValue("");
                Settings.USER_INFO.putValue(accountInfo.getName());
                Settings.USER_SERVER_INFO.putValue(accountInfo.getServer());
                Settings.SPACE_INFO.putValue(accountInfo.getSpaceUsed());
            }
        });
    }

    public void calculateCacheSize() {
        Single<String> single = Single.create(new SingleOnSubscribe<String>() {
            @Override
            public void subscribe(SingleEmitter<String> emitter) throws Exception {
                if (emitter == null || emitter.isDisposed()) {
                    return;
                }

                long l = StorageManager.getInstance().getUsedSpace();

                String total = FileUtils.byteCountToDisplaySize(l);
                emitter.onSuccess(total);
            }
        });
        addSingleDisposable(single, new Consumer<String>() {
            @Override
            public void accept(String s) throws Exception {
                Settings.CACHE_SIZE.putValue("");
                Settings.CACHE_SIZE.putValue(s);
            }
        });
    }

    private final MutableLiveData<Boolean> modifyStorageLocationLiveData = new MutableLiveData<>();

    public MutableLiveData<Boolean> getModifyStorageLocationLiveData() {
        return modifyStorageLocationLiveData;
    }

    /**
     * Changes the cache directory.
     * <p>
     * The app-owned cache root is always {@code <userSelectedDir>/Seafile}. The directory picked by
     * the user is only ever used as a container: it is created if needed, but never deleted,
     * emptied or moved.
     * <p>
     * Switching is refused when the new base overlaps the directory about to be cleaned, because
     * {@code clearMedia()} would otherwise delete the directory the user just selected.
     */
    public void modifyStorageLocation(Context context, String newStoragePath) {
        if (TextUtils.isEmpty(newStoragePath)) {
            return;
        }

        File newStorageFolder = new File(newStoragePath);
        if (!newStorageFolder.exists() || !newStorageFolder.isDirectory()) {
            Toasts.show(R.string.offline_root_dir_unavailable);
            return;
        }

        if (!newStorageFolder.canWrite()) {
            Toasts.show(R.string.offline_root_not_writable);
            return;
        }

        String currentBase = AppDataManager.getCustomStorageDir();
        String newBasePath = newStorageFolder.getAbsolutePath();

        // The picked directory is only a container; the cache root is always its "Seafile"
        // child, created on demand or reused when it already exists.
        File currentRoot = StorageManager.getInstance().getConfiguredMediaRoot();
        File newRoot = StorageManager.getCustomMediaRoot(newBasePath);

        // Same container picked again, ignoring a trailing separator or a parent shortcut.
        if (!TextUtils.isEmpty(currentBase)
                && TextUtils.equals(new File(currentBase).getAbsolutePath(), newBasePath)) {
            Toasts.show(R.string.offline_root_same_dir);
            return;
        }

        // Neither the new container nor the new cache root may contain, or sit inside, what is
        // about to be cleaned; otherwise clearMedia() would delete the directory just selected.
        if (currentRoot != null
                && (StorageManager.isSameOrNested(newRoot, currentRoot)
                || StorageManager.isSameOrNested(newStorageFolder, currentRoot))) {
            Toasts.show(R.string.offline_root_overlaps_old);
            return;
        }

        // Fail before stopping transfers and the file monitor when the cache root can never be
        // created, e.g. a regular file named "Seafile" already occupies that name. The writable
        // container checks above cannot detect this. The same check is repeated inside the switch
        // critical section, which is what actually protects the old cache.
        if (!StorageManager.prepareAppMediaRoot(newRoot)) {
            SafeLogs.e("new cache root is not a usable directory: " + newRoot);
            Toasts.show(R.string.offline_root_new_root_unusable);
            return;
        }

        getSecondRefreshLiveData().setValue(true);

        // Stop all transfers
        BackupThreadExecutor.getInstance().stopAll();
        // Stop file monitoring
        BusHelper.getCommonObserver().post(BusHelper.ACTION_OFFLINE_ROOT_SWITCH_START);

        Single<Boolean> single = Single.create(new SingleOnSubscribe<Boolean>() {
            @Override
            public void subscribe(SingleEmitter<Boolean> emitter) {
                if (emitter == null || emitter.isDisposed()) {
                    return;
                }

                try {
                    final StorageManager.CleanupResult[] cleanupResult = new StorageManager.CleanupResult[1];
                    final boolean[] rootPrepared = new boolean[1];

                    // Files, records and the new root are swapped as one critical section, so a
                    // transfer that already owns the old root cannot commit a stale record later.
                    StorageManager.SwitchGuard.getInstance().runSwitch(() -> {
                        // Never destroy the current cache before the new root is proven usable.
                        // The container checks above only prove the container is writable; they
                        // cannot rule out a file squatting on the "Seafile" name.
                        rootPrepared[0] = StorageManager.prepareAppMediaRoot(newRoot);
                        if (!rootPrepared[0]) {
                            return;
                        }

                        cleanupResult[0] = StorageManager.getInstance().clearMedia();

                        AppDatabase.getInstance().fileCacheStatusDAO().deleteAll();

                        // Persist the container directory exactly as picked; the cache root is
                        // always its "Seafile" child, resolved by getCustomMediaRoot().
                        AppDataManager.writeCustomStorageDir(newBasePath);
                        StorageManager.resetInstance();
                    });

                    // The new root is in use now: re-evaluate so the "unavailable" prompt is
                    // dropped and an outage of the new directory is reported again from scratch.
                    OfflineRootAvailability.refresh(context);

                    if (!rootPrepared[0]) {
                        // The old root, its records and the setting were left untouched.
                        SafeLogs.e("switch aborted, new cache root is not a usable directory: " + newRoot);
                        emitter.onError(new IllegalStateException("new cache root is not a usable directory: " + newRoot));
                        return;
                    }

                    if (cleanupResult[0] == StorageManager.CleanupResult.UNAVAILABLE) {
                        SafeLogs.d("old cache root is unreachable, it will be cleaned next time it is mounted");
                    } else if (cleanupResult[0] == StorageManager.CleanupResult.FAILED) {
                        SafeLogs.e("old cache root could not be fully deleted: " + currentRoot);
                    }

                    emitter.onSuccess(cleanupResult[0] != StorageManager.CleanupResult.FAILED);
                } catch (Exception e) {
                    SafeLogs.e("modify storage location failed: " + e.getMessage());
                    emitter.onError(e);
                }
            }
        });

        addSingleDisposable(single, new Consumer<Boolean>() {
            @Override
            public void accept(Boolean aBoolean) {
                getSecondRefreshLiveData().setValue(false);
                BusHelper.getCommonObserver().post(BusHelper.ACTION_OFFLINE_ROOT_SWITCH_COMPLETE);

                if (Boolean.TRUE.equals(aBoolean)) {
                    Toasts.show(R.string.offline_root_switch_success);
                } else {
                    // The new root is active, but the old one is still on disk. Say so instead of
                    // reporting a clean switch.
                    Toasts.show(R.string.offline_root_switch_partial);
                }
                getModifyStorageLocationLiveData().setValue(true);
            }
        }, new Consumer<Throwable>() {
            @Override
            public void accept(Throwable throwable) {
                getSecondRefreshLiveData().setValue(false);
                BusHelper.getCommonObserver().post(BusHelper.ACTION_OFFLINE_ROOT_SWITCH_COMPLETE);
                Toasts.show(R.string.offline_root_switch_failed);
                SafeLogs.e(throwable.getMessage());
            }
        });
    }
}
