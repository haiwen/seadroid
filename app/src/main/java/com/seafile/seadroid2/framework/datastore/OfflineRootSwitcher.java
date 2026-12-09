package com.seafile.seadroid2.framework.datastore;

import android.content.Context;
import android.os.Handler;
import android.os.Looper;
import android.text.TextUtils;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;

import com.seafile.seadroid2.R;
import com.seafile.seadroid2.bus.BusHelper;
import com.seafile.seadroid2.framework.datastore.sp.AppDataManager;
import com.seafile.seadroid2.framework.db.AppDatabase;
import com.seafile.seadroid2.framework.service.BackupThreadExecutor;
import com.seafile.seadroid2.framework.util.SafeLogs;
import com.seafile.seadroid2.framework.util.Toasts;

import java.io.File;

/**
 * Switches the offline cache root, from wherever the user asked for it.
 * <p>
 * Both the settings screen and the "the current location is gone" prompt need the same steps:
 * refuse the obviously bad choices before touching anything, prove the new root usable, then swap
 * files, records and configuration as one critical section. Keeping that in one place means the
 * recovery path cannot drift from the settings path.
 */
public final class OfflineRootSwitcher {

    private static final String TAG = "OfflineRootSwitcher";

    /**
     * How a switch ended.
     */
    public enum Result {
        /** The new root is active and the old one is gone. */
        SWITCHED,
        /** The new root is active, but the old directory could not be fully deleted. */
        SWITCHED_PARTIALLY,
        /** The new root is not active; the old files, records and setting are untouched. */
        FAILED
    }

    public interface Callback {
        /** Called on the calling thread once the validations passed and work has started. */
        void onStarted();

        /** Called on the main thread when the switch ended. */
        void onFinished(@NonNull Result result);
    }

    private OfflineRootSwitcher() {
    }

    /**
     * Validates {@code newBasePath} and, when it is acceptable, starts the switch in the background.
     * <p>
     * All rejections happen before any destructive step and are reported to the user here, so a
     * caller only has to cope with "started" and "finished".
     *
     * @return {@code true} when the switch was started; {@code false} when the choice was rejected
     * and nothing was changed.
     */
    public static boolean switchTo(@Nullable Context context, @Nullable String newBasePath, @Nullable Callback callback) {
        if (TextUtils.isEmpty(newBasePath)) {
            return false;
        }

        File newStorageFolder = new File(newBasePath);
        if (!newStorageFolder.exists() || !newStorageFolder.isDirectory()) {
            Toasts.show(R.string.offline_root_dir_unavailable);
            return false;
        }

        if (!newStorageFolder.canWrite()) {
            Toasts.show(R.string.offline_root_not_writable);
            return false;
        }

        String currentBase = AppDataManager.getCustomStorageDir();
        String resolvedBasePath = newStorageFolder.getAbsolutePath();

        // The picked directory is only a container; the cache root is always its "Seafile"
        // child, created on demand or reused when it already exists.
        File currentRoot = StorageManager.getInstance().getConfiguredMediaRoot();
        File newRoot = StorageManager.getCustomMediaRoot(resolvedBasePath);

        // Same container picked again, ignoring a trailing separator or a parent shortcut.
        if (!TextUtils.isEmpty(currentBase)
                && TextUtils.equals(new File(currentBase).getAbsolutePath(), resolvedBasePath)) {
            Toasts.show(R.string.offline_root_same_dir);
            return false;
        }

        // Neither the new container nor the new cache root may contain, or sit inside, what is
        // about to be cleaned; otherwise clearMedia() would delete the directory just selected.
        if (currentRoot != null
                && (StorageManager.isSameOrNested(newRoot, currentRoot)
                || StorageManager.isSameOrNested(newStorageFolder, currentRoot))) {
            Toasts.show(R.string.offline_root_overlaps_old);
            return false;
        }

        // Fail before stopping transfers and the file monitor when the cache root can never be
        // created, or when it is an existing directory the app cannot prove it owns. The writable
        // container checks above cannot detect either case. The same check is repeated inside the
        // switch critical section, which is what actually protects the old cache.
        if (!StorageManager.prepareAppMediaRoot(newRoot)) {
            SafeLogs.e(TAG, "new cache root is not a usable directory: " + newRoot);
            Toasts.show(R.string.offline_root_new_root_unusable);
            return false;
        }

        if (callback != null) {
            callback.onStarted();
        }

        new Thread(() -> runSwitch(context, resolvedBasePath, newRoot, currentRoot, callback),
                "offline-root-switch").start();

        return true;
    }

    private static void runSwitch(@Nullable Context context,
                                  String newBasePath,
                                  File newRoot,
                                  @Nullable File currentRoot,
                                  @Nullable Callback callback) {
        final StorageManager.CleanupResult[] cleanupResult = new StorageManager.CleanupResult[1];
        final boolean[] rootPrepared = new boolean[1];
        final boolean[] transfersStopped = new boolean[1];

        try {
            // Files, records and the new root are swapped as one critical section, so a
            // transfer that already owns the old root cannot commit a stale record later.
            StorageManager.SwitchGuard.getInstance().runSwitch(() -> {
                // Never destroy the current cache before the new root is proven usable.
                rootPrepared[0] = StorageManager.prepareAppMediaRoot(newRoot);
                if (!rootPrepared[0]) {
                    return;
                }

                // Only now that the switch is certain to happen. Clearing the queues and
                // cancelling transfers is itself destructive - a rejected switch used to cancel
                // them and then report failure, leaving the user's transfers gone for nothing.
                transfersStopped[0] = true;
                BackupThreadExecutor.getInstance().stopAll();
                BusHelper.getCommonObserver().post(BusHelper.ACTION_OFFLINE_ROOT_SWITCH_START);

                cleanupResult[0] = StorageManager.getInstance().clearMedia();

                AppDatabase.getInstance().fileCacheStatusDAO().deleteAll();

                // Persist the container directory exactly as picked; the cache root is
                // always its "Seafile" child, resolved by getCustomMediaRoot().
                AppDataManager.writeCustomStorageDir(newBasePath);
                StorageManager.resetInstance();
            });
        } catch (Exception e) {
            SafeLogs.e(TAG, "modify storage location failed: " + e.getMessage());
            finishSwitch(transfersStopped[0], context, Result.FAILED, callback);
            return;
        }

        if (!rootPrepared[0]) {
            // The old root, its records and the setting were left untouched, and no transfer was
            // cancelled, because the queues were only cleared after this point.
            SafeLogs.e(TAG, "switch aborted, new cache root is not a usable directory: " + newRoot);
            finishSwitch(false, context, Result.FAILED, callback);
            return;
        }

        // The new root is in use now: re-evaluate so the "unavailable" prompt is dropped and an
        // outage of the new directory is reported again from scratch.
        OfflineRootAvailability.refresh(context);

        if (cleanupResult[0] == StorageManager.CleanupResult.UNAVAILABLE) {
            SafeLogs.d(TAG, "old cache root is unreachable, it was not cleaned: " + currentRoot);
        } else if (cleanupResult[0] == StorageManager.CleanupResult.FAILED) {
            SafeLogs.e(TAG, "old cache root could not be fully deleted: " + currentRoot);
        }

        finishSwitch(true, context, cleanupResult[0] == StorageManager.CleanupResult.FAILED
                ? Result.SWITCHED_PARTIALLY
                : Result.SWITCHED, callback);
    }

    /**
     * Closes out a switch, telling the file monitor to start again only when it was actually
     * stopped for this attempt.
     */
    private static void finishSwitch(boolean transfersStopped, @Nullable Context context,
                                     @NonNull Result result, @Nullable Callback callback) {
        if (!transfersStopped) {
            // Nothing was stopped, so nothing has to be restarted; the availability still needs a
            // refresh in case the attempt changed the configuration before it bailed out.
            OfflineRootAvailability.refresh(context);
            postFinish(result, callback);
            return;
        }

        postFinish(result, callback);
    }

    private static void postFinish(@NonNull Result result, @Nullable Callback callback) {
        // Monitoring is restarted and the UI updated on the main thread, whichever thread the
        // switch ran on.
        Handler handler = new Handler(Looper.getMainLooper());
        handler.post(() -> {
            BusHelper.getCommonObserver().post(BusHelper.ACTION_OFFLINE_ROOT_SWITCH_COMPLETE);
            if (callback != null) {
                callback.onFinished(result);
                return;
            }

            switch (result) {
                case SWITCHED:
                    Toasts.show(R.string.offline_root_switch_success);
                    break;
                case SWITCHED_PARTIALLY:
                    Toasts.show(R.string.offline_root_switch_partial);
                    break;
                default:
                    Toasts.show(R.string.offline_root_switch_failed);
                    break;
            }
        });
    }
}
