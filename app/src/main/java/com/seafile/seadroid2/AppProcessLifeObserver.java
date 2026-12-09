package com.seafile.seadroid2;

import androidx.annotation.NonNull;
import androidx.lifecycle.DefaultLifecycleObserver;
import androidx.lifecycle.LifecycleOwner;

import com.seafile.seadroid2.framework.datastore.OfflineRootAvailability;
import com.seafile.seadroid2.framework.datastore.sp_livedata.AlbumBackupSharePreferenceHelper;
import com.seafile.seadroid2.framework.datastore.sp_livedata.FolderBackupSharePreferenceHelper;
import com.seafile.seadroid2.framework.util.AppLockManager;
import com.seafile.seadroid2.framework.util.SLogs;
import com.seafile.seadroid2.framework.util.Toasts;
import com.seafile.seadroid2.framework.worker.BackgroundJobManagerImpl;

public class AppProcessLifeObserver implements DefaultLifecycleObserver {
    @Override
    public void onCreate(@NonNull LifecycleOwner owner) {
        DefaultLifecycleObserver.super.onCreate(owner);
        SLogs.eDebug("App create");
    }

    @Override
    public void onStart(@NonNull LifecycleOwner owner) {
        DefaultLifecycleObserver.super.onStart(owner);
        SLogs.eDebug("App start");

        // Re-lock the app if the configured timeout has elapsed
        AppLockManager.onAppForegrounded();

        // A volume may have come back or gone away while the app was in the background, and a
        // storage permission may have been granted from the system settings in the meantime.
        // Neither case produces a media broadcast this process is still around to receive.
        OfflineRootAvailability.refresh(SeadroidApplication.getAppContext());
    }

    @Override
    public void onPause(@NonNull LifecycleOwner owner) {
        DefaultLifecycleObserver.super.onPause(owner);
        SLogs.eDebug("App pause");
    }

    @Override
    public void onResume(@NonNull LifecycleOwner owner) {
        DefaultLifecycleObserver.super.onResume(owner);
        SLogs.eDebug("App resume");
    }

    @Override
    public void onStop(@NonNull LifecycleOwner owner) {
        DefaultLifecycleObserver.super.onStop(owner);
        SLogs.eDebug("App stop");

        // Record background timestamp for lock timeout calculation
        AppLockManager.onAppBackgrounded();
    }

    @Override
    public void onDestroy(@NonNull LifecycleOwner owner) {
        DefaultLifecycleObserver.super.onDestroy(owner);
        SLogs.eDebug("App destroy");
    }
}
