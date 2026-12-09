package com.seafile.seadroid2.framework.datastore;

import android.content.Context;
import android.media.MediaScannerConnection;
import android.net.Uri;
import android.os.Build;
import android.os.Environment;
import android.os.storage.StorageVolume;
import android.text.TextUtils;
import android.text.format.Formatter;
import android.util.Log;
import android.util.Pair;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;
import androidx.core.os.EnvironmentCompat;

import com.seafile.seadroid2.R;
import com.seafile.seadroid2.SeadroidApplication;
import com.seafile.seadroid2.account.Account;
import com.seafile.seadroid2.account.SupportAccountManager;
import com.seafile.seadroid2.framework.datastore.sp.AppDataManager;
import com.seafile.seadroid2.framework.util.SLogs;
import com.seafile.seadroid2.framework.util.Toasts;

import org.apache.commons.io.FileUtils;

import java.io.File;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.concurrent.locks.ReentrantLock;
import java.util.function.Supplier;

/**
 * This class decides where to store Seadroid's data in the file system.
 * <p>
 * Up till API 18, there was not much choice. Only CLASSIC_LOCATION did make any sense
 * to use. Starting with KitKat new options have appeared. API 19+ offers an API to get a list
 * of possible storage locations, which will include things like SD cards or USB connected flash
 * drives.
 * <p>
 * This StorageManager allows the user to make the choice where to store its data. It remembers
 * this choice in the SettingsManager.
 * <p>
 * This StorageManager also does an auto-selection of the best storage on first use of Seadroid.
 * <p>
 * The following data falls into the scope of this StorageManager:
 * <p>
 * - Downloaded repository files
 * -> Indexed by Gallery
 * -> synced server content, might be deleted locally
 * -> persistent, as deletion would cause user inconvenience
 * <p>
 * - Temp files (e.g. pending for upload, download in progress)
 * -> NOT indexed by Gallery
 * -> important content, not to be deleted prematurely
 * -> only temporary
 * -> might be moved to "Downloaded repository files", so should be same mount point
 * <p>
 * - Image thumbnails
 * -> NOT indexed by Gallery
 * -> long term storage
 * -> not important content, can be deleted if necessary
 * <p>
 * - JSON Cache files
 * -> NOT indexed by Gallery
 * -> long term storage
 * -> not important content, can be deleted if necessary
 * <p>
 * This class offers a set of methods to retrieve the base dir for specific types of data.
 * <p>
 * Useful links:
 * - https://developer.android.com/guide/topics/data/data-storage.html
 */
public abstract class StorageManager implements MediaScannerConnection.OnScanCompletedListener {

    protected static final String DEBUG_TAG = "StorageManager";

    private static StorageManager instance = null;

    private final Location CLASSIC_LOCATION;

    public StorageManager() {
        CLASSIC_LOCATION = buildClassicLocation();
    }

    public static StorageManager getInstance() {
        if (instance == null) {
            instance = new StorageManagerLollipop();
        }
        return instance;
    }

    public static void resetInstance() {
        instance = new StorageManagerLollipop();
    }

    private Location buildClassicLocation() {
        Location classic = new Location();
        classic.id = -1; // Android IDs start at 0. so "-1" is safe for us

        File[] externalMediaDirs = getDefaultMediaCacheDirs();
        String rootPath;

        if (externalMediaDirs != null && externalMediaDirs.length > 0 && externalMediaDirs[0] != null) {
            rootPath = externalMediaDirs[0].getAbsolutePath();
        } else {
            // 降级处理：使用内部存储路径
            rootPath = getContext().getFilesDir().getAbsolutePath();
        }

        // /storage/emulated/0/Android/media/package/Seafile/
        // Same shape as the custom location: <base>/<app-owned dir>.
        classic.mediaPath = getCustomMediaRoot(rootPath);

        // /storage/emulated/0/Android/data/package/cache
        File[] externalCacheDirs = getDefaultAppCacheDir();
        File cacheFile;
        if (externalCacheDirs != null && externalCacheDirs.length > 0 && externalCacheDirs[0] != null) {
            cacheFile = externalCacheDirs[0];
        } else {
            cacheFile = getContext().getCacheDir();
        }
        classic.cachePath = cacheFile;

        fillLocationInfo(classic);
        return classic;
    }

    /**
     * fill description info
     */
    private void fillLocationInfo(Location loc) {
        loc.available = loc.mediaPath != null && EnvironmentCompat.getStorageState(loc.mediaPath).equals(Environment.MEDIA_MOUNTED);

        //
        if (loc.mediaPath != null) {
            Pair<String, String> prettyVolumeName = getPrettyVolumeName(loc.mediaPath.getAbsolutePath());
            if (prettyVolumeName != null) {
                loc.volume = prettyVolumeName.first;
                loc.label = prettyVolumeName.second;
            }
        }

        String storageName;
        // labels "primary/secondary" are as defined by https://possiblemobile.com/2014/03/android-external-storage/
        if (loc.id <= 0) {
            storageName = loc.label + " (" + getContext().getString(R.string.storage_manager_primary_storage) + ")";
        } else {
            if (loc.available) {
                storageName = loc.label + " (" + getContext().getString(R.string.storage_manager_secondary_storage) + ")";
            } else {
                storageName = getContext().getString(R.string.storage_manager_secondary_storage);
            }
        }

        if (loc.available) {
            loc.description = getContext().getString(R.string.storage_manager_storage_description,
                    storageName,
                    Formatter.formatFileSize(getContext(), getStorageFreeSpace(loc.mediaPath)),
                    Formatter.formatFileSize(getContext(), getStorageSize(loc.mediaPath)));
        } else {
            loc.description = getContext().getString(R.string.storage_manager_storage_description_not_available, storageName);
        }
    }

    /**
     * Find the best matching cache directory for a given media directory index.
     * When getExternalMediaDirs() and getExternalCacheDirs() return arrays of different lengths,
     * this method finds the closest matching cache directory by searching from the target index backwards.
     *
     * @param cacheDir Array of cache directories
     * @param targetIndex The target index from mediaDirs array
     * @return The best matching cache directory, or null if none found
     */
    private File findBestMatchCacheDir(File[] cacheDir, int targetIndex) {
        if (cacheDir == null || cacheDir.length == 0) {
            return null;
        }

        // Try exact match first
        if (targetIndex < cacheDir.length && cacheDir[targetIndex] != null) {
            return cacheDir[targetIndex];
        }

        // Search from targetIndex backwards to find the closest available cache directory
        for (int i = Math.min(targetIndex, cacheDir.length - 1); i >= 0; i--) {
            if (cacheDir[i] != null) {
                return cacheDir[i];
            }
        }

        // Fallback: return the first available cache directory
        return cacheDir[0];
    }

    public Pair<String, String> getPrettyVolumeName(String volumePath) {
        android.os.storage.StorageManager storageManager = (android.os.storage.StorageManager) getContext().getSystemService(Context.STORAGE_SERVICE);
        if (storageManager == null) {
            return null;
        }

        List<StorageVolume> volumes = storageManager.getStorageVolumes();
        for (StorageVolume volume : volumes) {
            try {
                File dir;

                if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.R) {
                    dir = volume.getDirectory();
                } else {
                    // Before API 30 way to get a volume path
                    Method getPathMethod = StorageVolume.class.getDeclaredMethod("getPathFile");
                    dir = (File) getPathMethod.invoke(volume);
                }

                if (dir == null) {
                    continue;
                }

                if (!volumePath.startsWith(dir.getAbsolutePath())) {
                    continue;
                }

                String label = volume.getDescription(getContext());
                String name = dir.getAbsolutePath();
                return new Pair<>(name, label); // e.g. "Internal storage" or "SD card"
            } catch (Exception e) {
                // Will fallback to volumePath
            }
        }

        return null;
    }

    /**
     * Get the media directories offered by Android.
     *
     * @return
     */
    protected abstract File[] getDefaultMediaCacheDirs();

    /**
     * Get the cache directories offered by Android.
     *
     * @return
     */
    protected abstract File[] getDefaultAppCacheDir();

    /**
     * Get partition size of the mount point containing dir
     *
     * @param dir
     * @return
     */
    protected abstract long getStorageSize(File dir);

    /**
     * Get free size of the mount point containing dir
     *
     * @param dir
     * @return
     */
    protected abstract long getStorageFreeSpace(File dir);

    /**
     * Allows this device multiple storage locations?
     *
     * @return
     */
    public abstract boolean supportsMultipleStorageLocations();

    /**
     * Callback when a file has been added/removed by us in the Android Media Store
     *
     * @param path
     * @param uri
     */
    public void onScanCompleted(String path, Uri uri) {
    }

    public final ArrayList<Location> getStorageLocations() {
        ArrayList<Location> retList = new ArrayList<>();
        retList.add(CLASSIC_LOCATION);

        File[] mediaDirs = getDefaultMediaCacheDirs();
        File[] cacheDir = getDefaultAppCacheDir();
        for (int i = 0; i < mediaDirs.length; i++) {
            // omit the mount point where CLASSIC_LOCATION lies (would be duplicate)
            if (i == 0)
                continue;

            Location location = new Location();
            location.id = i;
            location.mediaPath = mediaDirs[i];
            // Fix: find the closest matching cache directory when array lengths differ
            // getExternalMediaDirs() and getExternalCacheDirs() may return different length arrays
            location.cachePath = findBestMatchCacheDir(cacheDir, i);
            retList.add(location);
        }

        int selectedDirId = AppDataManager.readStorageDirId();
        // add current selection at the end, even if the storage is currently unavailable
        if (selectedDirId != CLASSIC_LOCATION.id && selectedDirId >= mediaDirs.length) {
            Location location = new Location();
            location.id = selectedDirId;
            location.mediaPath = null;
            location.cachePath = null;
            retList.add(location);
        }

        for (Location loc : retList) {
            loc.selected = (loc.id == selectedDirId);
            fillLocationInfo(loc); // fill in size & description info
        }

        return retList;
    }

    /**
     * Set the new storage directory.
     * <p>
     * This will change the settings and move files from the old to the new location.
     * Therefore, this method might take a while to finish.
     *
     * @param id the ID of the new storage location
     */
    public final void setStorageDir(int id) {
        int oldID = AppDataManager.readStorageDirId();
        if (oldID == id)
            return;

        Location oldLocation = lookupStorageLocation(oldID);
        Location newLocation = lookupStorageLocation(id);

        if (newLocation == null) {
            Toasts.show(R.string.not_available);
            SLogs.d(DEBUG_TAG, "Selected storage dir is not available! " + id);
            return;
        }

        // Keep the same shape as the custom location: every base holds one app-owned directory.
        File newMediaDir = ensureAppMediaDir(newLocation.mediaPath);
        if (newMediaDir == null || !EnvironmentCompat.getStorageState(newMediaDir).equals(Environment.MEDIA_MOUNTED)) {
            Toasts.show(R.string.not_available);
            SLogs.d(DEBUG_TAG, "Selected storage dir is unavailable! ", id + "");
            return;
        }

        if (!newLocation.available) {
            Toasts.show(R.string.not_available);
            SLogs.d(DEBUG_TAG, "Selected storage dir is unavailable! ", newMediaDir.getAbsolutePath());
            return;
        }

        if (oldLocation != null) {
            // Both volumes can resolve to the same app-owned root; copying and then clearing
            // would then delete the very files this method is supposed to keep.
            if (isSameOrNested(newMediaDir, getConfiguredMediaRoot())) {
                SLogs.d(DEBUG_TAG, "old and new cache root are the same, nothing to move");
                AppDataManager.writeStorageDirId(id);
                return;
            }

            try {
                // move cached files from old location to new location (might take a while)
                List<Account> list = SupportAccountManager.getInstance().getAccountList();
                for (Account account : list) {
                    //default account media dir
                    String accDir = DataManager.getAccountMediaDir(account);
                    if (TextUtils.isEmpty(accDir)) {
                        continue;
                    }

                    File oldAccountDir = new File(accDir);

                    // Never copy anything located outside the app-owned cache root.
                    if (!isPathInside(accDir, getConfiguredMediaRoot())) {
                        SLogs.d(DEBUG_TAG, "skip account dir outside the app media root: " + accDir);
                        continue;
                    }

                    if (oldAccountDir.isDirectory()) {
                        FileUtils.copyDirectoryToDirectory(oldAccountDir, newMediaDir);
                    }
                }

                // The directory is created on demand, so it may not exist yet and listFiles()
                // would throw. A failure here must never abort the switch.
                if (newMediaDir.exists()) {
                    notifyAndroidGalleryDirectoryChange(FileUtils.listFiles(newMediaDir, null, true));
                }

            } catch (Exception e) {
                SLogs.e(DEBUG_TAG, "Could not move cache to new location", e.getMessage());
                return;
            }

            // remove everything in the old cache directories (thumbnails, etc).
            clearAllCache();
        }

        SLogs.d(DEBUG_TAG, "Setting storage directory to " + newMediaDir);
        AppDataManager.writeStorageDirId(id);
    }

    /**
     * Decide, which storage to use. This will be called only once,
     * on first start of Seadroid. After that, it's read from the Settings.
     * <p>
     * -> API 19+
     * It selects the media with the most free space in it.
     * <p>
     * -> API 1-18
     * On pre-KitKat, only CLASSIC_LOCATION is available. So there is no choice.
     * <p>
     * This method does not change the Settings. It just evaluates what the best storage location
     * might be.
     *
     * @return storage ID with the most free space
     */
    private Location getPreferredStorage() {

        /* Backwards compatibility on upgrade:
         * If there is already CLASSIC_LOCATION present on the system, prefer it
         */
        if (CLASSIC_LOCATION.mediaPath.exists() && CLASSIC_LOCATION.mediaPath.isDirectory()) {
            return CLASSIC_LOCATION;
        } else {

            // auto-select the location with the most free space available

            Location best = null;
            for (Location location : getStorageLocations()) {
                if (!location.available)
                    continue;

                if (best == null || getStorageFreeSpace(best.mediaPath) < getStorageFreeSpace(location.mediaPath))
                    best = location;
            }

            if (best == null)
                return CLASSIC_LOCATION;

            return best;
        }
    }

    /**
     * The single app-owned directory name.
     * <p>
     * RULE: the offline cache root itself must always be a directory named {@code Seafile}, no
     * matter which directory the user picked. Everything Seafile writes (offline files, temp
     * files, thumbnails) lives inside that directory, and every destructive operation is limited
     * to that directory. Nothing outside it may ever be deleted, emptied or moved.
     * <p>
     * The directory the user picked is only a container owned by the user; it is created when
     * needed but otherwise left completely untouched.
     */
    public static final String APP_MEDIA_DIR_NAME = "Seafile";

    /**
     * Ownership marker written into the app-owned cache root.
     * <p>
     * A directory called {@code Seafile} is not proof that the app created it: the user may have
     * made one, with their own files, in the directory they picked. Recording ownership in a file
     * the app writes itself is what makes "this root is safe to wipe" checkable instead of guessed.
     * The marker lives inside the root, so every existing cleanup path removes it along with the
     * root and a fresh root always gets a fresh marker.
     */
    public static final String APP_MEDIA_MARKER_NAME = ".seafile-cache-root";

    /**
     * Also serves as a format version: bump it if the root layout ever changes.
     */
    private static final String APP_MEDIA_MARKER_CONTENT = "seafile-offline-cache-root-v1";

    /**
     * Outcome of a cache cleanup, so callers can report what really happened instead of
     * always claiming success.
     */
    public enum CleanupResult {
        /** The app-owned cache root was deleted. */
        CLEANED,
        /** There was nothing to delete. */
        NOT_PRESENT,
        /** The volume holding the cache root is not reachable right now. */
        UNAVAILABLE,
        /** The cache root is reachable but could not be deleted. */
        FAILED
    }

    /**
     * Resolves the cache root for a directory picked by the user.
     * <p>
     * The picked directory is ALWAYS treated as a container, never as the cache root itself:
     * the cache root is {@code <pickedDir>/Seafile}, created on demand and reused when it
     * already exists. This holds even when the picked directory is itself called
     * {@code Seafile} (that yields {@code Seafile/Seafile}), so the rule stays unconditional and
     * no user file can ever end up directly in the cache root by accident.
     *
     * @return the cache root, or {@code null} when no directory was given.
     */
    public static File getCustomMediaRoot(String userSelectedDir) {
        if (userSelectedDir == null || userSelectedDir.isEmpty()) {
            return null;
        }
        return new File(new File(userSelectedDir), APP_MEDIA_DIR_NAME);
    }

    /**
     * Normalises an <em>internal</em> path that may already point at the cache root, so internal
     * code paths never end up with a nested {@code Seafile/Seafile}.
     * <p>
     * Use {@link #getCustomMediaRoot(String)} for directories picked by the user; this method is
     * only for paths that already carry the app directory, such as a storage location's
     * {@code mediaPath}.
     */
    public static File ensureAppMediaDir(File baseDir) {
        if (baseDir == null) {
            return null;
        }
        if (APP_MEDIA_DIR_NAME.equals(baseDir.getName())) {
            return baseDir;
        }
        return new File(baseDir, APP_MEDIA_DIR_NAME);
    }

    /**
     * Whether the given directory can be used as a base for the app-owned cache root.
     */
    public static boolean isBaseDirUsable(File baseDir) {
        return baseDir != null && baseDir.exists() && baseDir.isDirectory() && baseDir.canWrite();
    }

    /**
     * Return the base directory for media storage to be used in Seadroid.
     * <p>
     * It guaranties to always return a valid directory.
     * However, this directory might change at runtime, So it should never be cached.
     * <p>
     * The returned directory is always the app-owned {@code Seafile} directory, never the
     * directory chosen by the user.
     *
     * @return the base directory for media storage to be used in Seadroid.
     */
    public final File getMediaDir() {
        File root = getConfiguredMediaRoot();
        if (root == null) {
            return null;
        }

        if (!root.exists()) {
            //noinspection ResultOfMethodCallIgnored
            root.mkdirs();
        }

        // Creating the root and stamping its ownership marker belong together: a root created
        // without the marker is one every cleanup path would later refuse to delete.
        if (root.isDirectory() && !isOwnedAppMediaRoot(root)) {
            prepareAppMediaRoot(root);
        }

        return root;
    }

    /**
     * Same as {@link #getMediaDir()} but never creates anything on disk.
     */
    public final File getConfiguredMediaRoot() {
        String customDir = AppDataManager.getCustomStorageDir();
        if (!TextUtils.isEmpty(customDir)) {
            File root = getCustomMediaRoot(customDir);
            if (root != null) {
                return root;
            }
        }
        return ensureAppMediaDir(getSelectedStorageLocation().mediaPath);
    }

    /**
     * Whether the offline cache root can be used right now. Does not create any directory.
     */
    public final boolean isConfiguredMediaRootAvailable() {
        String customDir = AppDataManager.getCustomStorageDir();
        if (!TextUtils.isEmpty(customDir)) {
            if (!isBaseDirUsable(new File(customDir))) {
                return false;
            }
            File root = getCustomMediaRoot(customDir);
            return root != null && (!root.exists() || (root.isDirectory() && root.canWrite()));
        }

        Location location = lookupStorageLocation(AppDataManager.readStorageDirId());
        if (location == null || location.mediaPath == null) {
            return true;
        }
        File parent = location.mediaPath.getParentFile();
        return parent != null && parent.exists() && parent.canWrite();
    }

    /**
     * Whether {@code path} lives inside (or equals) {@code root}, comparing whole path segments
     * so that {@code /a/bc} is not considered to be inside {@code /a/b}.
     */
    public static boolean isPathInside(String path, File root) {
        if (path == null || path.isEmpty() || root == null) {
            return false;
        }

        String canonicalPath = canonicalPath(new File(path));
        String canonicalRoot = canonicalPath(root);
        if (canonicalPath == null || canonicalRoot == null) {
            return false;
        }

        if (canonicalPath.equals(canonicalRoot)) {
            return true;
        }

        String prefix = canonicalRoot.endsWith(File.separator) ? canonicalRoot : canonicalRoot + File.separator;
        return canonicalPath.startsWith(prefix);
    }

    /**
     * Whether the two directories are the same directory, or one is nested inside the other.
     */
    public static boolean isSameOrNested(File first, File second) {
        if (first == null || second == null) {
            return false;
        }

        return isPathInside(first.getAbsolutePath(), second)
                || isPathInside(second.getAbsolutePath(), first);
    }

    private static String canonicalPath(File file) {
        if (file == null) {
            return null;
        }
        try {
            return file.getCanonicalPath();
        } catch (Exception e) {
            return file.getAbsolutePath();
        }
    }

    public Location lookupStorageLocation(int id) {
        for (Location location : getStorageLocations()) {
            if (location.id == id)
                return location;
        }
        return null;
    }

    /**
     * Return the storage location to be used in Seadroid.
     * <p>
     * It guaranties to always return a valid one.
     *
     * @return Location info
     */
    public Location getSelectedStorageLocation() {

        int storageDirID = AppDataManager.readStorageDirId();
        Location storageLocation = lookupStorageLocation(storageDirID);

        // if there is one configured but unavailable, use fallback
        if (storageDirID >= 0 && storageLocation != null && !storageLocation.available) {
            Log.e(DEBUG_TAG, "Configured storage location " + storageDirID + " has become unavailable, falling back.");

            String storageName = getContext().getString(R.string.storage_manager_secondary_storage);
            String t = getContext().getString(R.string.storage_manager_storage_description_not_available, storageName);
            SLogs.d(DEBUG_TAG, t);


            AppDataManager.writeStorageDirId(CLASSIC_LOCATION.id);
            return CLASSIC_LOCATION;
        }

        if (storageLocation == null || !storageLocation.available) {
            Log.e(DEBUG_TAG, "Storage location " + storageDirID + " has become unavailable, falling back.");

            String storageName = getContext().getString(R.string.storage_manager_secondary_storage);
            String t = getContext().getString(R.string.storage_manager_storage_description_not_available, storageName);
            SLogs.d(DEBUG_TAG, t);

            AppDataManager.writeStorageDirId(CLASSIC_LOCATION.id);
            return CLASSIC_LOCATION;
        }

        // on first start of Seadroid, no location is configured yet
        if (storageDirID == Integer.MIN_VALUE) {
            storageLocation = getPreferredStorage();

            Log.e(DEBUG_TAG, "First start of Seadroid, auto-setting storage directory to " + storageLocation.id);
            AppDataManager.writeStorageDirId(storageLocation.id);
        }

        // an explicit path is configured
        return storageLocation;
    }

    private File getDirectoryCreateIfNeeded(File dir) {
        if (dir.exists()) {
            return dir;
        } else {
            dir.mkdirs();
        }
        return dir;
    }

    protected final Context getContext() {
        return SeadroidApplication.getAppContext();
    }

    /**
     * Store temp files in a subdirectory below the media directory.
     * <p>
     * This should be a subdirectory of getMediaDir() so that temp files
     * can be efficiently moved into the media storage.
     *
     * @return base of where to store temp files
     */
    public final File getTempDir() {
        File base = getSelectedStorageLocation().cachePath;
        File tmpDir = new File(base, ".temp");
        return getDirectoryCreateIfNeeded(tmpDir);
    }

    public final File getGlideCacheDir() {
        File base = getSelectedStorageLocation().cachePath;
        File f = new File(base, "glide");
        return getDirectoryCreateIfNeeded(f);
    }

    public final File getTakeCameraDir() {
        File base = getSelectedStorageLocation().cachePath;
        File f = new File(base, "camera");
        return getDirectoryCreateIfNeeded(f);
    }

    /**
     * Store JSON cache files in private internal cache.
     * <p>
     * This cache directory will contain json files listing the repositories and directory listings.
     * this can be pretty private (especially the repository listing). So these should not be readable
     * by other apps. Therefore we save them in internal storage, where only Seadroid has access to.
     *
     * @return base of where to store JSON cache files
     */
    public final File getJsonCacheDir() {
        File base = getContext().getCacheDir();
        return getDirectoryCreateIfNeeded(base);
    }

    /**
     * A file was added, changed or removed. Notify the gallery.
     *
     * @param file
     */
    public final void notifyAndroidGalleryFileChange(File file) {
        MediaScannerConnection.scanFile(getContext(),
                new String[]{file.toString()},
                null,
                this);
    }

    /**
     * A directory was added, changed or removed. Notify the gallery.
     *
     * @param fileList
     */
    private void notifyAndroidGalleryDirectoryChange(Collection<File> fileList) {
        if (fileList == null || fileList.isEmpty()) {
            return;
        }

        int count = 0;
        String[] list = new String[fileList.size()];
        for (File f : fileList) {
            list[count++] = f.getAbsolutePath();
        }

        MediaScannerConnection.scanFile(getContext(), list, null, this);
    }

    /**
     * Deletes the app-owned offline cache directory.
     * remember to clear cache from database after called this method
     * <p>
     * Only {@code <base>/Seafile} is ever deleted. The directory picked by the user is treated as
     * a container owned by the user and is left untouched.
     */
    public final CleanupResult clearMedia() {
        return deleteAppMediaRoot();
    }

    /**
     * Deletes full cache
     * remember to clear cache from database after called this method
     */
    public final CleanupResult clearAllCache() {
        CleanupResult result = deleteAppMediaRoot();

        FileUtils.deleteQuietly(getTakeCameraDir());
        FileUtils.deleteQuietly(getGlideCacheDir());
        FileUtils.deleteQuietly(getJsonCacheDir());
        FileUtils.deleteQuietly(getTempDir());

        return result;
    }

    /**
     * Deletes the app-owned cache root returned by {@link #getConfiguredMediaRoot()} and nothing
     * else. Refuses to recurse into a directory that is not provably the app-owned one, so a
     * misconfigured base directory - or an unrelated user directory that happens to be called
     * {@code Seafile} - can never be wiped.
     */
    private CleanupResult deleteAppMediaRoot() {
        File mediaDir = getConfiguredMediaRoot();
        if (mediaDir == null) {
            return CleanupResult.FAILED;
        }

        if (!isAppMediaRoot(mediaDir)) {
            SLogs.e(DEBUG_TAG, "refuse to clean a directory that is not the app media root: " + mediaDir.getAbsolutePath());
            return CleanupResult.FAILED;
        }

        // Reachability has to be decided on its own, before anything else: checking ownership
        // first would report a plain failure for a root sitting on an unmounted volume, which is
        // exactly the case callers need to distinguish from "reachable but not deletable".
        File container = mediaDir.getParentFile();
        if (container == null || !container.exists() || !container.isDirectory()) {
            return CleanupResult.UNAVAILABLE;
        }

        if (!mediaDir.exists()) {
            return CleanupResult.NOT_PRESENT;
        }

        if (!mediaDir.isDirectory()) {
            return CleanupResult.FAILED;
        }

        // Ownership is re-verified right before the destructive call, not only where the root was
        // prepared: the directory may have been replaced in between.
        if (!isOwnedAppMediaRoot(mediaDir)) {
            SLogs.e(DEBUG_TAG, "refuse to clean a directory the app cannot prove it owns: " + mediaDir.getAbsolutePath());
            return CleanupResult.FAILED;
        }

        Collection<File> fileList = null;
        try {
            fileList = FileUtils.listFiles(mediaDir, null, true);
        } catch (Exception e) {
            Log.e(DEBUG_TAG, "clean media dir listFiles failed: " + e.getMessage());
            return CleanupResult.FAILED;
        }

        boolean deleted = FileUtils.deleteQuietly(mediaDir);

        if (fileList != null) {
            notifyAndroidGalleryDirectoryChange(fileList);
        }

        if (deleted && !mediaDir.exists()) {
            return CleanupResult.CLEANED;
        }

        // Partially deleted or blocked by the file system.
        return mediaDir.exists() ? CleanupResult.FAILED : CleanupResult.CLEANED;
    }

    /**
     * Structural check for every destructive operation.
     * <p>
     * The target must be a directory named {@link #APP_MEDIA_DIR_NAME} whose parent exists, so a
     * missing volume (or a bogus path) can never be treated as a cache root that is safe to wipe.
     * A path without a parent - such as a bare {@code Seafile} relative directory - is refused.
     * <p>
     * The shape alone does not prove ownership; use {@link #isOwnedAppMediaRoot(File)} before
     * deleting anything.
     */
    public static boolean isAppMediaRoot(File dir) {
        if (dir == null) {
            return false;
        }

        if (!APP_MEDIA_DIR_NAME.equals(dir.getName())) {
            return false;
        }

        File parent = dir.getParentFile();
        return parent != null && parent.exists();
    }

    /**
     * Whether the app can prove it created {@code dir}.
     * <p>
     * Only a directory carrying the {@link #APP_MEDIA_MARKER_NAME} marker qualifies. A directory
     * that merely happens to be called {@code Seafile} - one the user made themselves, with their
     * own files inside - does not, and must never be adopted or wiped.
     */
    public static boolean isOwnedAppMediaRoot(File dir) {
        if (dir == null || !dir.isDirectory()) {
            return false;
        }

        if (hasAppMediaMarker(dir)) {
            return true;
        }

        // A root inside a directory only this app can write to needs no marker: the path itself is
        // the proof. This also keeps caches created by earlier versions cleanable, since those
        // roots predate the marker.
        return isUnderAppPrivateBase(dir);
    }

    private static boolean hasAppMediaMarker(File dir) {
        File marker = new File(dir, APP_MEDIA_MARKER_NAME);
        if (!marker.isFile()) {
            return false;
        }

        try {
            String content = FileUtils.readFileToString(marker, StandardCharsets.UTF_8);
            return APP_MEDIA_MARKER_CONTENT.equals(content == null ? null : content.trim());
        } catch (Exception e) {
            SLogs.e(DEBUG_TAG, "cannot read the cache root marker of " + dir.getAbsolutePath() + ": " + e.getMessage());
            return false;
        }
    }

    /**
     * Whether {@code dir} lives under a directory that belongs to this app alone, such as
     * {@code /Android/media/<pkg>} or {@code /Android/data/<pkg>}. A directory the user picked can
     * never be one of those, so this cannot be used to adopt user data.
     */
    @SuppressWarnings("deprecation")
    public static boolean isUnderAppPrivateBase(File dir) {
        Context context = SeadroidApplication.getAppContext();
        if (context == null || dir == null) {
            return false;
        }

        List<File> bases = new ArrayList<>();
        addNonNull(bases, context.getExternalMediaDirs());
        addNonNull(bases, context.getExternalFilesDirs(null));
        addNonNull(bases, context.getExternalCacheDirs());
        bases.add(context.getFilesDir());
        bases.add(context.getCacheDir());

        for (File base : bases) {
            if (base != null && isPathInside(dir.getAbsolutePath(), base)) {
                return true;
            }
        }
        return false;
    }

    private static void addNonNull(List<File> target, File[] candidates) {
        if (candidates == null) {
            return;
        }
        for (File candidate : candidates) {
            if (candidate != null) {
                target.add(candidate);
            }
        }
    }

    /**
     * Stamps the ownership marker into the root. Never creates the root itself.
     *
     * @return {@code true} when the marker is in place afterwards.
     */
    private static boolean writeAppMediaMarker(File mediaRoot) {
        try {
            FileUtils.writeStringToFile(new File(mediaRoot, APP_MEDIA_MARKER_NAME),
                    APP_MEDIA_MARKER_CONTENT, StandardCharsets.UTF_8, false);
            return true;
        } catch (Exception e) {
            SLogs.e(DEBUG_TAG, "cannot stamp the cache root marker in " + mediaRoot.getAbsolutePath()
                    + ": " + e.getMessage());
            return false;
        }
    }

    private static boolean isEmptyDirectory(File dir) {
        File[] children = dir.listFiles();
        return children != null && children.length == 0;
    }

    /**
     * Creates the app-owned cache root when it is missing, stamps its ownership marker and
     * confirms that it really is a usable directory afterwards.
     * <p>
     * Verifying only the container is not enough: a regular file named
     * {@link #APP_MEDIA_DIR_NAME} inside a perfectly writable container passes such a check, and
     * the cache root can then never be created. Callers that wipe the old cache before using the
     * new root must call this first, so a failure leaves the old files and records untouched.
     * <p>
     * An existing directory is only adopted when the app already owns it (the marker is present)
     * or when it is still empty. A directory that already holds something is refused, because
     * there is no way to tell the app's own cache from the user's files, and the next cleanup
     * would delete them. This is what keeps a user-made {@code <picked dir>/Seafile} intact.
     * <p>
     * Only the app-owned directory and its marker are created; nothing is deleted or moved.
     *
     * @return {@code true} only when the cache root is an app-owned, writable directory afterwards.
     */
    public static boolean prepareAppMediaRoot(File mediaRoot) {
        if (!isAppMediaRoot(mediaRoot)) {
            return false;
        }

        // isAppMediaRoot() only requires the parent to exist, but it must also be a writable
        // directory before anything can be created inside it.
        if (!isBaseDirUsable(mediaRoot.getParentFile())) {
            return false;
        }

        if (mediaRoot.exists()) {
            // Whatever occupies the name is only usable when it really is a writable directory.
            if (!mediaRoot.isDirectory() || !mediaRoot.canWrite()) {
                return false;
            }

            if (isOwnedAppMediaRoot(mediaRoot)) {
                return true;
            }

            // Not ours yet: an empty directory can be adopted safely, anything else may hold user
            // data and must be left alone.
            if (!isEmptyDirectory(mediaRoot)) {
                SLogs.e(DEBUG_TAG, "refuse to adopt a non-empty directory the app does not own: "
                        + mediaRoot.getAbsolutePath());
                return false;
            }

            return writeAppMediaMarker(mediaRoot);
        }

        if (!mediaRoot.mkdirs() && !mediaRoot.isDirectory()) {
            return false;
        }

        // A root created without a marker is one the cleanup paths would refuse to delete later,
        // so the marker is part of creating it, not an optional extra.
        return writeAppMediaMarker(mediaRoot) && mediaRoot.canWrite();
    }

    /**
     * Deletes cache directory under a specific account<br>
     * remember to clear cache from database after called this method
     */
    public final void clearAccount(Account account) {
        String accDir = DataManager.getAccountMediaDir(account);
        File accountDir = new File(accDir);
        if (accountDir.exists() && accountDir.isDirectory()) {
            Collection<File> fileList = null;
            try {
                fileList = FileUtils.listFiles(accountDir, null, true);
            } catch (Exception e) {
                Log.e(DEBUG_TAG, "clearAccount listFiles failed: " + e.getMessage());
            }

            FileUtils.deleteQuietly(accountDir);

            if (fileList != null) {
                notifyAndroidGalleryDirectoryChange(fileList);
            }
        }
    }

    /**
     * Return space used by Seadroid
     *
     * @return
     */
    public final long getUsedSpace() {
        // Use the non-creating accessor: a size query must not create directories on disk, and
        // must not resurrect an app-owned root the user just cleared.
        File mediaDir = getConfiguredMediaRoot();

        if (mediaDir == null || !mediaDir.exists() || !mediaDir.isDirectory()) return 0L;

        try {
            return FileUtils.sizeOfDirectory(mediaDir);
        } catch (Exception e) {
            return 0L;
        }
    }

    /**
     * Serialises "switch the offline cache root" against "commit an offline cache record".
     * <p>
     * A plain "is the path still the current one?" check cannot close the race: a download may
     * pass the check and then be preempted before its database insert, while the switch clears the
     * table and stores the new root. Both sides therefore share this lock and a generation counter:
     * <ul>
     *     <li>a transfer captures a generation when it starts downloading;</li>
     *     <li>committing a cache record holds the lock and is rejected once the generation moved on;
     *     </li>
     *     <li>the switch holds the same lock for "clear files, clear table, store the new root", so
     *     no record can slip in between those steps.</li>
     * </ul>
     * The lock is never held across network IO, so it cannot deadlock with a transfer.
     */
    public static final class SwitchGuard {

        private final ReentrantLock lock = new ReentrantLock();

        private volatile long generation = 0L;

        private SwitchGuard() {
        }

        public static SwitchGuard getInstance() {
            return Holder.INSTANCE;
        }

        private static final class Holder {
            private static final SwitchGuard INSTANCE = new SwitchGuard();
        }

        /**
         * The generation a transfer should capture when it starts.
         */
        public long currentGeneration() {
            return generation;
        }

        /**
         * Runs a root switch as one critical section and invalidates every in-flight transfer.
         * <p>
         * The body must not perform network IO. Any exception thrown by the body propagates, but the
         * generation is still bumped so that no stale record can be committed afterwards.
         */
        public void runSwitch(@NonNull Runnable body) {
            lock.lock();
            try {
                // Invalidate transfers that are already past their own start point first, so that
                // they see the new generation as soon as they try to commit.
                generation++;

                body.run();
            } finally {
                lock.unlock();
            }
        }

        /**
         * Runs {@code commit} only when the cache root did not change since {@code generation} was
         * captured. The check and the commit are atomic with respect to
         * {@link #runSwitch(Runnable)}.
         *
         * @return {@code true} when the commit ran.
         */
        public boolean commitIfCurrent(long generation, @NonNull Runnable commit) {
            lock.lock();
            try {
                if (this.generation != generation) {
                    // Logging stays in the caller: this guard must stay free of Android APIs so the
                    // contract can be verified with a plain JVM test.
                    return false;
                }

                commit.run();
                return true;
            } finally {
                lock.unlock();
            }
        }

        /**
         * Like {@link #commitIfCurrent(long, Runnable)}, but only while the root the record belongs
         * to is still the active one.
         * <p>
         * The generation alone already survives a switch, yet it says nothing about a record that
         * was produced outside the app-owned root - a download into a path that a stale queue entry
         * computed, for instance. Checking the path inside the same critical section is what makes
         * "belongs to the current cache" an invariant of the commit instead of a hopeful assumption.
         *
         * @param root   the cache root the record must live under, or {@code null} to skip that
         *               check.
         * @param target the path being committed.
         * @return {@code true} when the commit ran.
         */
        public boolean commitIfCurrent(long generation, @Nullable File root, @Nullable String target, @NonNull Runnable commit) {
            lock.lock();
            try {
                if (this.generation != generation) {
                    return false;
                }

                if (root != null && !isPathInside(target, root)) {
                    return false;
                }

                commit.run();
                return true;
            } finally {
                lock.unlock();
            }
        }

        /**
         * Runs {@code work} while holding the switch lock when {@code generation} is still current,
         * and returns its result; otherwise returns {@code null} without running it.
         * <p>
         * Used to resolve a destination and create or place its files as one step, so a switch can
         * never interleave between "this is the cache root" and "write into it".
         */
        @Nullable
        public <T> T callIfCurrent(long generation, @NonNull Supplier<T> work) {
            lock.lock();
            try {
                if (this.generation != generation) {
                    return null;
                }
                return work.get();
            } finally {
                lock.unlock();
            }
        }

        /**
         * Convenience wrapper that tolerates a {@code null} guard, so call sites stay short.
         */
        public static boolean commit(@Nullable SwitchGuard guard, long generation, @NonNull Runnable commit) {
            if (guard == null) {
                commit.run();
                return true;
            }
            return guard.commitIfCurrent(generation, commit);
        }
    }

    public static class Location {
        /**
         * Our internal ID of this storage.
         */
        public int id;

        public String label;

        public String volume;

        /**
         * Base media directory
         */
        public File mediaPath;

        /**
         * Base cache directory
         */
        public File cachePath;

        /**
         * Store photos taken by the camera
         */
        public File externalImagePath;

        /**
         * Store videos taken by the camera
         */
        public File externalVideoPath;

        /**
         * Text description
         */
        public String description;

        /**
         * Is this location available (mounted)?
         */
        public boolean available;

        /**
         * Is this the currently selected location?
         */
        public boolean selected;
    }
}
