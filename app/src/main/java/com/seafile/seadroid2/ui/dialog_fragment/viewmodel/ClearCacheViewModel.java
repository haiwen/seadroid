package com.seafile.seadroid2.ui.dialog_fragment.viewmodel;

import com.seafile.seadroid2.framework.glide.GlideApp;
import com.seafile.seadroid2.SeadroidApplication;
import com.seafile.seadroid2.baseviewmodel.BaseViewModel;
import com.seafile.seadroid2.framework.datastore.StorageManager;

import io.reactivex.Single;
import io.reactivex.SingleEmitter;
import io.reactivex.SingleOnSubscribe;
import io.reactivex.functions.Consumer;

public class ClearCacheViewModel extends BaseViewModel {

    public void clear(Consumer<Boolean> consumer) {
        Single<Boolean> s = Single.create(new SingleOnSubscribe<Boolean>() {
            @Override
            public void subscribe(SingleEmitter<Boolean> emitter) throws Exception {
                if (emitter == null || emitter.isDisposed()) {
                    return;
                }

                StorageManager storageManager = StorageManager.getInstance();
                // Only the app-owned "Seafile" directory is removed; the user's own files in the
                // directory they picked are never touched.
                StorageManager.CleanupResult result = storageManager.clearAllCache();

//                // clear cached data from database
//                DatabaseHelper dbHelper = DatabaseHelper.getDatabaseHelper();
//                dbHelper.delCaches();

                //clear Glide cache
                GlideApp.get(SeadroidApplication.getAppContext()).clearDiskCache();

                emitter.onSuccess(result == StorageManager.CleanupResult.CLEANED
                        || result == StorageManager.CleanupResult.NOT_PRESENT);
            }
        });
        addSingleDisposable(s, new Consumer<Boolean>() {
            @Override
            public void accept(Boolean o) throws Exception {
                if (consumer != null) {
                    consumer.accept(o);
                }
            }
        }, new Consumer<Throwable>() {
            @Override
            public void accept(Throwable throwable) throws Exception {
                if (consumer != null) {
                    consumer.accept(false);
                }
            }
        });
    }
}
