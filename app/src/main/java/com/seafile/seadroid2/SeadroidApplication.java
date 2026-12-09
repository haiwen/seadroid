package com.seafile.seadroid2;


import android.app.Application;
import android.content.Context;
import android.util.Log;

import androidx.annotation.BoolRes;
import androidx.annotation.IntegerRes;
import androidx.annotation.StringRes;
import androidx.appcompat.app.AppCompatDelegate;
import androidx.lifecycle.ProcessLifecycleOwner;
import androidx.work.Configuration;
import androidx.work.WorkManager;

import com.jeremyliao.liveeventbus.LiveEventBus;
import com.seafile.seadroid2.framework.datastore.OfflineRootAvailability;
import com.seafile.seadroid2.framework.monitor.ActivityMonitor;
import com.seafile.seadroid2.framework.notification.base.NotificationUtils;
import com.seafile.seadroid2.framework.util.AppLockManager;
import com.seafile.seadroid2.framework.util.CrashHandler;
import com.seafile.seadroid2.framework.util.IconFontUtils;
import com.seafile.seadroid2.framework.util.SLogs;
import com.seafile.seadroid2.framework.util.SafeLogs;
import com.seafile.seadroid2.preferences.Settings;
import com.seafile.seadroid2.provider.DocumentCache;
import com.seafile.seadroid2.ui.camera_upload.AlbumBackupAdapterBridge;

import io.reactivex.exceptions.UndeliverableException;
import io.reactivex.functions.Consumer;
import io.reactivex.plugins.RxJavaPlugins;


public class SeadroidApplication extends Application {
    private static Context context = null;

    @Override
    public void onCreate() {
        super.onCreate();

        ProcessLifecycleOwner.get()
                .getLifecycle()
                .addObserver(new AppProcessLifeObserver());

        context = this;

        //init xlog in com.seafile.seadroid2.provider.SeafileProvider#onCreate()
//        SLogs.init();

        //print current app env info
        SLogs.printAppEnvInfo();

        //
        Settings.initUserSettings();

        // init night mode
        if (Settings.NIGHT_MODE != null) {
            String nm = Settings.NIGHT_MODE.queryValue();
            AppCompatDelegate.setDefaultNightMode(Integer.parseInt(nm));
        }

        // init iconfont
        IconFontUtils.initIconFont();

        // Lock the app on cold start if biometric lock is enabled
        AppLockManager.lockIfEnabled();

        LiveEventBus.config()
                .autoClear(true)
                .enableLogger(BuildConfig.DEBUG)
                .setContext(this)
                .lifecycleObserverAlwaysActive(true);

        //
        com.seafile.seadroid2.framework.notification.TransferNotifications.get().init(this);

        CrashHandler crashHandler = CrashHandler.getInstance();
        crashHandler.init(this);

        //register album backup sync receiver
        AlbumBackupAdapterBridge.registerSyncReceiver(getAppContext());

        //This feature can be extended
        registerActivityLifecycleCallbacks(new ActivityMonitor());

        // One process-wide media mount receiver: the offline root can go away while any activity
        // is in front, including a preview activity with no MainActivity in the task.
        OfflineRootAvailability.start(this);

        RxJavaPlugins.setErrorHandler(new Consumer<Throwable>() {
            @Override
            public void accept(Throwable throwable) throws Exception {
                if (throwable instanceof UndeliverableException e) {
                    SafeLogs.e(e);
                }
            }
        });
    }

    @Override
    protected void attachBaseContext(Context base) {
        super.attachBaseContext(base);
        context = this;
    }

    public static Context getAppContext() {
        return context;
    }

    public static String getAppString(@StringRes int resId) {
        return getAppContext().getResources().getString(resId);
    }

    public static String getAppString(@StringRes int resId, Object... formatArgs) {
        return getAppContext().getResources().getString(resId, formatArgs);
    }

    public static Boolean getAppBoolean(@BoolRes int resId) {
        return getAppContext().getResources().getBoolean(resId);
    }

    public static Integer getAppInteger(@IntegerRes int resId) {
        return getAppContext().getResources().getInteger(resId);
    }

    private final DocumentCache mCache = new DocumentCache();

    public static DocumentCache getDocumentCache() {
        return getApplication().mCache;
    }

    private static SeadroidApplication getApplication() {
        return (SeadroidApplication) getAppContext();
    }
}