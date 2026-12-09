package com.seafile.seadroid2.framework.datastore;

import android.content.Context;
import android.content.Intent;
import android.content.IntentFilter;
import android.net.Uri;
import android.os.Handler;
import android.os.Looper;
import android.text.TextUtils;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.lifecycle.LiveData;
import androidx.lifecycle.MutableLiveData;

import com.seafile.seadroid2.bus.BusHelper;
import com.seafile.seadroid2.framework.datastore.sp.AppDataManager;
import com.seafile.seadroid2.framework.util.PermissionUtil;
import com.seafile.seadroid2.framework.util.SLogs;

import java.util.concurrent.atomic.AtomicLong;

/**
 * Application-wide state of the offline cache root.
 * <p>
 * The availability of the offline root used to be owned by {@code MainActivity}: it registered
 * the media mount receiver, decided whether the root was usable and hosted the dismissal-safe
 * dialog. Any other activity in front of {@code MainActivity} - the file preview activities in
 * particular - therefore got no prompt at all, and a cold start straight into a preview activity
 * had no detection whatsoever.
 * <p>
 * This class is the single source of truth instead:
 * <ul>
 *     <li>{@link #start(Context)} registers one process-wide media mount receiver; every activity
 *     may call it, the receiver is only registered once;</li>
 *     <li>{@link #isOfflineRootAvailable(Context)} is the only place that decides whether the
 *     configured root can be used;</li>
 *     <li>{@link #isUnavailable()} is observed by every {@code BaseActivity}, so whichever activity
 *     is in front owns the prompt and can also close it again.</li>
 * </ul>
 * Mount events are still forwarded to {@link BusHelper#getMediaMountObserver()}, so existing
 * subscribers keep working unchanged.
 */
public final class OfflineRootAvailability {

    private static final String TAG = "OfflineRootAvailability";

    private static final MutableLiveData<Boolean> UNAVAILABLE = new MutableLiveData<>(false);

    /**
     * Ticket of the most recent refresh. A result that no longer matches it is stale and must not
     * be published, no matter which thread computed it.
     */
    private static final AtomicLong REFRESH_SEQUENCE = new AtomicLong();

    private static final Handler MAIN_HANDLER = new Handler(Looper.getMainLooper());

    private static boolean receiverRegistered = false;

    private static final android.content.BroadcastReceiver MEDIA_RECEIVER = new android.content.BroadcastReceiver() {
        @Override
        public void onReceive(Context context, Intent intent) {
            String action = intent.getAction();
            if (action == null) {
                return;
            }

            Uri data = intent.getData();
            if (data == null) {
                return;
            }

            String path = data.getPath();
            SLogs.d(TAG, "media " + action + ": " + path);

            // Keep the existing per-event subscribers working.
            BusHelper.getMediaMountObserver().post(action + "-" + path);

            // A volume came back or went away: the prompt has to appear or disappear with it.
            refresh(context);
        }
    };

    private OfflineRootAvailability() {
    }

    /**
     * Registers the process-wide media mount receiver. Safe to call from every activity.
     */
    public static void start(@NonNull Context context) {
        if (receiverRegistered) {
            return;
        }

        Context appContext = context.getApplicationContext();
        try {
            IntentFilter filter = new IntentFilter();
            filter.addAction(Intent.ACTION_MEDIA_MOUNTED);
            filter.addAction(Intent.ACTION_MEDIA_REMOVED);
            filter.addAction(Intent.ACTION_MEDIA_UNMOUNTED);
            filter.addDataScheme("file");
            appContext.registerReceiver(MEDIA_RECEIVER, filter);

            receiverRegistered = true;
        } catch (Exception e) {
            // Never let a manifest or OEM restriction on media broadcasts break app startup.
            SLogs.e(TAG, "cannot register the media mount receiver: " + e.getMessage());
        }
    }

    /**
     * Re-evaluates the root and publishes the result.
     * <p>
     * Call it when the availability may have changed without a mount broadcast: the app returning
     * to the foreground, a storage permission being granted, or the cache directory being switched.
     */
    public static void refresh(@Nullable Context context) {
        // Every refresh takes a ticket before it evaluates anything. Publishing only when the
        // ticket is still the newest one keeps a slow, queued evaluation from overwriting a newer
        // result: otherwise a "available" computed on a worker thread could arrive after the main
        // thread already handled an unmount, and would silently close the prompt.
        final long ticket = REFRESH_SEQUENCE.incrementAndGet();
        boolean unavailable = !isOfflineRootAvailable(context);

        publish(ticket, unavailable);
    }

    private static void publish(long ticket, boolean unavailable) {
        Runnable publish = () -> {
            if (ticket != REFRESH_SEQUENCE.get()) {
                // A newer refresh already decided; this result is stale.
                return;
            }

            if (Boolean.valueOf(unavailable).equals(UNAVAILABLE.getValue())) {
                return;
            }

            UNAVAILABLE.setValue(unavailable);
        };

        // Activities consult the value synchronously while resuming, so publish it right away when
        // we are already on the main thread.
        if (Looper.myLooper() == Looper.getMainLooper()) {
            publish.run();
        } else {
            MAIN_HANDLER.post(publish);
        }
    }

    /**
     * Whether the offline cache root is available right now.
     * <p>
     * A configured custom directory additionally requires the storage permission: without it the
     * app cannot tell whether the directory is still there, and every offline read would fail.
     */
    public static boolean isOfflineRootAvailable(@Nullable Context context) {
        String customDir = AppDataManager.getCustomStorageDir();
        if (!TextUtils.isEmpty(customDir)
                && context != null
                && !PermissionUtil.hasStoragePermission(context)) {
            return false;
        }

        return StorageManager.getInstance().isConfiguredMediaRootAvailable();
    }

    /**
     * Observable "the root is unavailable" state. Never null.
     */
    public static LiveData<Boolean> isUnavailable() {
        return UNAVAILABLE;
    }

    /**
     * Whether the root is unavailable right now.
     * <p>
     * Deliberately stateless beyond the published value: whether the prompt is on screen is decided
     * by each activity from its own dialog and lifecycle state. A process-wide "already asked" flag
     * cannot work here, because a transient activity - the splash screen - is {@code RESUMED} for a
     * moment before the real screen appears and would consume the one and only prompt.
     */
    public static boolean isUnavailableNow() {
        return Boolean.TRUE.equals(UNAVAILABLE.getValue());
    }

}
