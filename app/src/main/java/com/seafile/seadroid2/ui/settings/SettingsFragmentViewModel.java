package com.seafile.seadroid2.ui.settings;

import android.content.Context;

import androidx.annotation.NonNull;
import androidx.lifecycle.MutableLiveData;

import com.seafile.seadroid2.R;
import com.seafile.seadroid2.account.Account;
import com.seafile.seadroid2.account.AccountInfo;
import com.seafile.seadroid2.account.SupportAccountManager;
import com.seafile.seadroid2.framework.datastore.OfflineRootSwitcher;
import com.seafile.seadroid2.framework.datastore.StorageManager;
import com.seafile.seadroid2.framework.http.HttpManager;
import com.seafile.seadroid2.framework.model.ServerInfo;
import com.seafile.seadroid2.framework.model.server.ServerInfoModel;
import com.seafile.seadroid2.framework.util.Toasts;
import com.seafile.seadroid2.preferences.Settings;
import com.seafile.seadroid2.ui.account.AccountService;
import com.seafile.seadroid2.baseviewmodel.BaseViewModel;
import com.seafile.seadroid2.ui.main.MainService;

import org.apache.commons.io.FileUtils;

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
        // One implementation for both entry points: the settings screen and the recovery prompt
        // opened from any activity. It validates, then swaps files, records and configuration.
        boolean started = OfflineRootSwitcher.switchTo(context, newStoragePath, new OfflineRootSwitcher.Callback() {
            @Override
            public void onStarted() {
                getSecondRefreshLiveData().setValue(true);
            }

            @Override
            public void onFinished(@NonNull OfflineRootSwitcher.Result result) {
                getSecondRefreshLiveData().setValue(false);

                if (result == OfflineRootSwitcher.Result.SWITCHED) {
                    Toasts.show(R.string.offline_root_switch_success);
                } else if (result == OfflineRootSwitcher.Result.SWITCHED_PARTIALLY) {
                    // The new root is active, but the old one is still on disk. Say so instead of
                    // reporting a clean switch.
                    Toasts.show(R.string.offline_root_switch_partial);
                } else {
                    Toasts.show(R.string.offline_root_switch_failed);
                }

                getModifyStorageLocationLiveData().setValue(true);
            }
        });

        if (!started) {
            // Rejected before anything was touched: the rejection was already reported.
            getSecondRefreshLiveData().setValue(false);
        }
    }
}
