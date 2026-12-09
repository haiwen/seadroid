package com.seafile.seadroid2.framework.file_monitor;

import android.app.Service;
import android.content.Intent;
import android.os.Binder;
import android.os.Handler;
import android.os.IBinder;
import android.os.Looper;
import android.text.TextUtils;

import androidx.annotation.Nullable;
import androidx.lifecycle.Observer;

import com.blankj.utilcode.util.CollectionUtils;
import com.blankj.utilcode.util.EncryptUtils;
import com.blankj.utilcode.util.FileUtils;
import com.seafile.seadroid2.account.Account;
import com.seafile.seadroid2.account.SupportAccountManager;
import com.seafile.seadroid2.bus.BusHelper;
import com.seafile.seadroid2.enums.FeatureDataSource;
import com.seafile.seadroid2.framework.datastore.DataManager;
import com.seafile.seadroid2.framework.datastore.StorageManager;
import com.seafile.seadroid2.framework.datastore.sp_livedata.AlbumBackupSharePreferenceHelper;
import com.seafile.seadroid2.framework.datastore.sp_livedata.FolderBackupSharePreferenceHelper;
import com.seafile.seadroid2.framework.db.AppDatabase;
import com.seafile.seadroid2.framework.db.entities.FileCacheStatusEntity;
import com.seafile.seadroid2.framework.service.BackupThreadExecutor;
import com.seafile.seadroid2.framework.util.SLogs;
import com.seafile.seadroid2.framework.util.Utils;
import com.seafile.seadroid2.framework.worker.GlobalTransferCacheList;
import com.seafile.seadroid2.framework.worker.queue.TransferModel;
import com.seafile.seadroid2.ui.camera_upload.CameraUploadManager;

import org.apache.commons.io.monitor.FileAlterationListener;
import org.apache.commons.io.monitor.FileAlterationObserver;

import java.io.File;
import java.io.FileFilter;
import java.lang.ref.WeakReference;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.Executor;

/**
 * daemon service
 */
public class FileSyncService extends Service {
    private final String TAG = "FileSyncService";
    private MediaContentObserver mediaContentObserver;
    private SupportFileAlterationMonitor fileMonitor;

    /**
     * Paths that must never be treated as user content.
     * <p>
     * Index {@code 0} is always the app-owned cache root ({@code .../Seafile}). The remaining
     * entries are its ancestors, which only exist for the default location
     * ({@code /storage/emulated/0/Android/media/<pkg>/Seafile}); for a location picked by the user
     * the ancestors are ordinary user directories and must not be ignored.
     */
    private final List<String> IGNORE_PATHS = new ArrayList<>();

    /**
     * Resolved lazily: reading the cache root during field initialization would happen before the
     * storage configuration is ready and is not safe to do in a Service constructor.
     */
    private String TEMP_FILE_DIR;

    private final Handler mainThreadHandler = new Handler(Looper.getMainLooper());

    /**
     * Set between the start and the completion of a cache-root switch.
     * <p>
     * While a switch is in progress the old root is being deleted and the new one is not configured
     * yet, so every restart entry point must stay quiet. Without this flag an asynchronous start-up
     * scan could recreate a monitor on the old path after the switch had already stopped monitoring.
     */
    private volatile boolean offlineRootSwitching = false;

    /**
     * Stops file monitoring before the cache path is switched, and re-initializes
     * monitoring for the new path after the switch completes.
     */
    private final Observer<String> offlineRootObserver = new Observer<String>() {
        @Override
        public void onChanged(String action) {
            if (BusHelper.ACTION_OFFLINE_ROOT_SWITCH_START.equals(action)) {
                offlineRootSwitching = true;
                stopFolderMonitor();
            } else if (BusHelper.ACTION_OFFLINE_ROOT_SWITCH_COMPLETE.equals(action)) {
                IGNORE_PATHS.clear();
                initIgnorePath();
                TEMP_FILE_DIR = StorageManager.getInstance().getTempDir().getAbsolutePath();
                offlineRootSwitching = false;
                restartFolderMonitor();
            }
        }
    };

    /**
     * Rebuilds the ignore list for the current cache root.
     * <p>
     * Index {@code 0} is always the app-owned cache root and is what {@link #doBackup(String, File)}
     * and {@link #initFolderMonitorPath()} rely on. The ancestors are only appended while the root
     * still lives under the app's own {@code /Android/media/<pkg>} directory; a user picked location
     * is arbitrary, so its ancestors must never be skipped.
     */
    public void initIgnorePath() {
        if (!CollectionUtils.isEmpty(IGNORE_PATHS)) {
            return;
        }

        // 0: the app-owned cache root, e.g. .../Android/media/<pkg>/Seafile or <userDir>/Seafile
        String root = StorageManager.getInstance().getConfiguredMediaRoot().getAbsolutePath();
        IGNORE_PATHS.add(root);

        String parent = Utils.getParentPath(root);
        if (!isAppOwnedAncestor(parent)) {
            return;
        }

        // 1:/storage/emulated/0/Android/media/com.seafile.seadroid2(.debug)
        IGNORE_PATHS.add(parent);

        // 2:/storage/emulated/0/Android/media
        String mediaCacheDir = Utils.getParentPath(parent);
        IGNORE_PATHS.add(mediaCacheDir);

        // 3:/storage/emulated/0/Android
        String androidCacheDir = Utils.getParentPath(mediaCacheDir);
        IGNORE_PATHS.add(androidCacheDir);
    }

    /**
     * Whether {@code path} is the app's own directory under {@code /Android/media/<pkg>}.
     * <p>
     * Only such ancestors are safe to skip; ignoring ancestors of a user picked directory would
     * silently drop that directory from both the file monitor and the folder backup scan, even
     * though every offline file now lives in {@code <picked directory>/Seafile}.
     */
    private boolean isAppOwnedAncestor(String path) {
        File[] mediaDirs = getExternalMediaDirs();
        if (mediaDirs == null) {
            return false;
        }

        for (File dir : mediaDirs) {
            if (dir != null && path.equals(dir.getAbsolutePath())) {
                return true;
            }
        }
        return false;
    }

    @Override
    public void onCreate() {
        super.onCreate();

        initIgnorePath();

        // Part of IGNORE_PATHS init: the temp dir filter is used by every observer below.
        TEMP_FILE_DIR = StorageManager.getInstance().getTempDir().getAbsolutePath();

        BusHelper.getCommonObserver().observeForever(offlineRootObserver);

        registerMediaContentObserver();

        startWorks();

        compareFirstAndStartMonitor();
    }

    @Override
    public int onStartCommand(Intent intent, int flags, int startId) {
        return START_STICKY;
    }

    @Nullable
    @Override
    public IBinder onBind(Intent intent) {
        return mBinder;
    }

    private final IBinder mBinder = new FileSyncService.FileSyncBinder(this);;

    public static class FileSyncBinder extends Binder {
        private final WeakReference<FileSyncService> serviceRef;

        public FileSyncBinder(FileSyncService service) {
            this.serviceRef = new WeakReference<>(service);
        }

        public FileSyncService getService() {
            return serviceRef.get();
        }
    }



    /**
     * main thread executor
     */
    private final Executor mainThreadExecutor = new Executor() {
        private final Handler handler = new Handler(Looper.getMainLooper());

        @Override
        public void execute(Runnable command) {
            handler.post(command);
        }
    };

    private void compareFirstAndStartMonitor() {
        CompletableFuture.runAsync(() -> {
            Account account = SupportAccountManager.getInstance().getCurrentAccount();
            if (account == null) {
                SLogs.d(TAG, "scanLocalCacheFile", "account is null");
                return;
            }

            List<FileCacheStatusEntity> cacheList = AppDatabase.getInstance().fileCacheStatusDAO().getByAccountSync(account.getSignature());

            if (CollectionUtils.isEmpty(cacheList)) {
                return;
            }

            SLogs.d(TAG, "scanLocalCacheFile: cacheList size is " + cacheList.size());

            for (FileCacheStatusEntity entity : cacheList) {
                File file = new File(entity.target_path);
                if (!file.exists()) {
                    SLogs.d(TAG, "scanLocalCacheFile", "local file not exists, path: " + entity.target_path);
                    continue;
                }

                if (entity.file_md5 == null) {
                    SLogs.d(TAG, "scanLocalCacheFile", "file_md5 is null, path: " + entity.target_path);
                    continue;
                }

                String localMD5 = FileUtils.getFileMD5ToString(file).toLowerCase();
                if (TextUtils.equals(entity.file_md5, localMD5)) {
                    SLogs.d(TAG, "scanLocalCacheFile", "skip: local file md5 is same, path: " + entity.full_path);
                    continue;
                }

                SLogs.d(TAG, "scanLocalCacheFile", "file md5 is different, path: " + entity.full_path);

                onAppCacheFileChanged(file);
            }

            //When the Sync service is first launched, we can start another foreground service directly because the app is being visible to the user
            BackupThreadExecutor.getInstance().runLocalFileUpdateTask();
        }).thenRunAsync(new Runnable() {
            @Override
            public void run() {
                //start local path and app cache path listener
                // A scan that started before a switch may finish after it: restartFolderMonitor()
                // is the single gate that keeps that late callback from resurrecting the old path.
                restartFolderMonitor();
            }
        }, mainThreadExecutor);
    }

    private void registerMediaContentObserver() {
        mediaContentObserver = new MediaContentObserver(getBaseContext(), mainThreadHandler);
        mediaContentObserver.setOnMediaContentObserverListener(new MediaContentObserver.OnMediaContentObserverListener() {
            @Override
            public void onMediaContentObserver(boolean isFullScan) {
                SLogs.d(TAG, "onMediaContentObserver", "isFullScan: " + isFullScan);
                CameraUploadManager.getInstance().performSync(isFullScan);
            }
        });
        mediaContentObserver.register();
    }

    private void startWorks() {
        if (AlbumBackupSharePreferenceHelper.isAlbumBackupEnable()) {
            CameraUploadManager.getInstance().performSync();
        }

        if (FolderBackupSharePreferenceHelper.isFolderBackupEnable()) {
            BackupThreadExecutor.getInstance().runFolderBackupFuture(true);
        }
    }

    @Override
    public void onTaskRemoved(Intent rootIntent) {
        super.onTaskRemoved(rootIntent);
        destroy();
    }

    private final FileFilter FILE_FILTER = file -> {
        if (StorageManager.isPathInside(file.getAbsolutePath(), new File(TEMP_FILE_DIR))) {
            return false;
        }

        final String fileName = file.getName();

        if (FolderBackupSharePreferenceHelper.isFolderBackupSkipHiddenFiles()) {
            return !fileName.startsWith(".");
        }

        return true;
    };


    public void restartFolderMonitor() {
        if (offlineRootSwitching) {
            // The switch itself restarts monitoring once the new root is configured; restarting
            // now would bind the observer to a directory that is being deleted.
            SLogs.d(TAG, "restartFolderMonitor()", "skipped, the cache root is being switched");
            return;
        }

        startFolderMonitor();
    }

    private void stopFolderMonitor() {
        if (fileMonitor != null) {
            try {
                fileMonitor.stop();
            } catch (Exception e) {
                SLogs.d(TAG, e.getMessage());
                SLogs.e(e);
            } finally {
                fileMonitor = null;
            }
        }
    }

    private List<String> initFolderMonitorPath() {

        boolean isFolderBackupEnable = FolderBackupSharePreferenceHelper.readBackupSwitch();
        List<String> backupPathList = FolderBackupSharePreferenceHelper.readBackupPathsAsList();

        List<String> monitorPathList = new ArrayList<>();
        if (!isFolderBackupEnable || CollectionUtils.isEmpty(backupPathList)) {
            monitorPathList.add(IGNORE_PATHS.get(0));// local package dir
        } else {
            // if not found ignore path in the path list, add the first ignore path to the path list
            boolean isFound = backupPathList.stream().anyMatch(IGNORE_PATHS::contains);
            if (!isFound) {
                backupPathList.add(IGNORE_PATHS.get(0));
            }
            monitorPathList.addAll(backupPathList);
        }
        return monitorPathList;
    }

    private void startFolderMonitor() {
        List<String> pathList = initFolderMonitorPath();

        if (CollectionUtils.isEmpty(pathList)) {
            return;
        }

        try {
            List<FileAlterationObserver> observerList = new ArrayList<>();
            for (String path : pathList) {
                boolean isExists = FileUtils.isFileExists(path);
                if (!isExists) {
                    SLogs.d(TAG, "startFolderMonitor()", "backup path not exists: " + path);
                    continue;
                }

                SLogs.d(TAG, "startFolderMonitor()", "backup path: " + path);
                FileAlterationObserver observer = new FileAlterationObserver(path, FILE_FILTER);

                observer.addListener(new FileSyncService.FolderStateChangedListener());
                observerList.add(observer);
            }

            //stopIfRunning
            if (fileMonitor != null) {
                fileMonitor.stopIfRunning();
            }

            fileMonitor = new SupportFileAlterationMonitor(5000L, observerList);
            fileMonitor.start();

        } catch (Exception e) {
            SLogs.w(e);
        }
    }



    /**
     * it doesn't the 'change' event happen when download a large file
     *
     * @see #FILE_FILTER
     * @see DataManager#createTempFile()
     */
    private void doBackup(String action, File file) {
        // The file has changed inside the app-owned cache root, e.g.
        // /storage/emulated/0/Android/media/com.seafile.seadroid2/Seafile or <userDir>/Seafile.
        // Compare whole path segments: with a user picked location the root is no longer nested
        // inside /Android/, so a plain startsWith() also matches sibling directories.
        if (StorageManager.isPathInside(file.getAbsolutePath(), new File(IGNORE_PATHS.get(0)))) {
            if ("change".equals(action)) {
                onAppCacheFileChanged(file);

                mainThreadHandler.post(new Runnable() {
                    @Override
                    public void run() {
                        SLogs.d(TAG, "onLocalFileChanged", file.getAbsolutePath());
                        BackupThreadExecutor.getInstance().runLocalFileUpdateTask();
                    }
                });

            }
        } else {

            mainThreadHandler.post(new Runnable() {
                @Override
                public void run() {
                    SLogs.d(TAG, "onBackupFileChanged", file.getAbsolutePath());
                    BackupThreadExecutor.getInstance().runFolderBackupFuture(true);
                }
            });

        }
    }

    private void onAppCacheFileChanged(File file) {
        TransferModel transferModel = new TransferModel();
        transferModel.file_name = file.getName();
        transferModel.file_size = file.length();
        transferModel.full_path = file.getAbsolutePath();
        transferModel.data_source = FeatureDataSource.AUTO_UPDATE_LOCAL_FILE;

        //repo data will be set in worker
//        transferModel.related_account = fileCacheStatusEntity.related_account;
//        transferModel.repo_id = fileCacheStatusEntity.repo_id;
//        transferModel.repo_name = fileCacheStatusEntity.repo_name;

        String id = EncryptUtils.encryptMD5ToString(file.getAbsolutePath());
        transferModel.setId(id);
        GlobalTransferCacheList.LOCAL_FILE_MONITOR_QUEUE.put(transferModel);
    }

    private class FolderStateChangedListener implements FileAlterationListener {

        public FolderStateChangedListener() {

        }

        @Override
        public void onStart(FileAlterationObserver observer) {
            SLogs.d(TAG, "onStart()", observer.getDirectory().getPath());
        }

        @Override
        public void onDirectoryCreate(File directory) {
            SLogs.d(TAG, "onDirectoryCreate()", directory.getAbsolutePath());
//            doBackup("create", directory);
        }

        @Override
        public void onDirectoryChange(File directory) {
            SLogs.d(TAG, "onDirectoryChange()", directory.getAbsolutePath());
//            doBackup("change", directory);
        }

        @Override
        public void onDirectoryDelete(File directory) {
            SLogs.d(TAG, "onDirectoryDelete()", directory.getAbsolutePath());
//            doBackup("delete", directory);
        }

        @Override
        public void onFileCreate(File file) {
            SLogs.d(TAG, "onFileCreate()", file.getAbsolutePath());
            doBackup("create", file);
        }

        @Override
        public void onFileChange(File file) {
            SLogs.d(TAG, "onFileChange()", file.getAbsolutePath());
            doBackup("change", file);
        }

        @Override
        public void onFileDelete(File file) {
            SLogs.d(TAG, "onFileDelete()", file.getAbsolutePath());
//            doBackup("delete", file);
        }

        @Override
        public void onStop(FileAlterationObserver observer) {
            SLogs.d(TAG, "onStop()");
        }
    }

    @Override
    public void onDestroy() {

        destroy();

        super.onDestroy();
    }

    private void destroy() {
        SLogs.e(TAG, "onDestroy()", "file monitor service destroy");
        stopFolderMonitor();
        BusHelper.getCommonObserver().removeObserver(offlineRootObserver);

        //
        if (mediaContentObserver != null) {
            mediaContentObserver.unregister();
            mediaContentObserver = null;
        }
    }
}
