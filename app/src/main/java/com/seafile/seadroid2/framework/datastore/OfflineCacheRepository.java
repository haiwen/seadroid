package com.seafile.seadroid2.framework.datastore;

import androidx.annotation.NonNull;
import androidx.annotation.Nullable;

import com.seafile.seadroid2.account.Account;
import com.seafile.seadroid2.framework.datastore.StorageManager.SwitchGuard;
import com.seafile.seadroid2.framework.db.AppDatabase;
import com.seafile.seadroid2.framework.db.entities.FileCacheStatusEntity;
import com.seafile.seadroid2.framework.util.SLogs;

import java.io.File;

/**
 * The single place where the offline cache is written to.
 * <p>
 * Every operation that creates or moves a cached file, or that records one in the database, used
 * to reason about cache-root switches on its own. That is where the races came from: stopping
 * transfers does not wait for them to exit, so a task could resolve a destination or insert a
 * record after a switch had already wiped the old root and cleared the table.
 * <p>
 * Sharing one protocol removes the need for every call site to get the ordering right:
 * <ul>
 *     <li>a transfer captures {@link #currentGeneration()} when it starts;</li>
 *     <li>resolving a destination and creating its directories happens inside the barrier
 *     ({@link #prepareLocalCachePath}), so a switch cannot land between "this is the root" and
 *     "write into it";</li>
 *     <li>placing the finished file and recording it happen inside the barrier as well
 *     ({@link #commitFile} and {@link #commitRecord}), and are refused once the generation moved
 *     on or the path no longer belongs to the current root.</li>
 * </ul>
 * The barrier is never held across network IO: only the short local steps are bracketed.
 */
public final class OfflineCacheRepository {

    private static final String TAG = "OfflineCacheRepository";

    private static volatile OfflineCacheRepository instance;

    private final SwitchGuard guard = SwitchGuard.getInstance();

    private OfflineCacheRepository() {
    }

    public static OfflineCacheRepository getInstance() {
        if (instance == null) {
            synchronized (OfflineCacheRepository.class) {
                if (instance == null) {
                    instance = new OfflineCacheRepository();
                }
            }
        }
        return instance;
    }

    /**
     * The cache-root generation to capture when an operation starts.
     */
    public long currentGeneration() {
        return guard.currentGeneration();
    }

    /**
     * Resolves (and creates) the local cache file for {@code path} inside the barrier.
     *
     * @return the destination file, or {@code null} when the cache root already switched, in which
     * case the caller must abandon the operation instead of writing anything.
     */
    @Nullable
    public File prepareLocalCachePath(long generation, Account account, String repoId, String repoName, String path) {
        return guard.callIfCurrent(generation, () -> {
            File destination = DataManager.getLocalFileCachePath(account, repoId, repoName, path);
            if (!StorageManager.isPathInside(destination.getAbsolutePath(), StorageManager.getInstance().getConfiguredMediaRoot())) {
                SLogs.e(TAG, "resolved cache path outside the current root: " + destination);
                return null;
            }
            return destination;
        });
    }

    /**
     * Resolves the local cache file for {@code path} without creating anything.
     *
     * @return the destination file, or {@code null} when the cache root already switched.
     */
    @Nullable
    public File resolveLocalCachePath(long generation, Account account, String repoId, String repoName, String path) {
        return guard.callIfCurrent(generation, () ->
                DataManager.resolveLocalFileCachePath(account, repoId, repoName, path));
    }

    /**
     * Moves {@code source} onto {@code destination} inside the barrier.
     * <p>
     * Both the move and the check that {@code destination} still lives in the active cache root are
     * one step, so no switch can interleave between them.
     *
     * @return {@code true} when the file ended up at its destination.
     */
    public boolean commitFile(long generation, @NonNull File source, @Nullable File destination) {
        if (destination == null) {
            return false;
        }

        Boolean moved = guard.callIfCurrent(generation, () -> {
            if (!StorageManager.isPathInside(destination.getAbsolutePath(), StorageManager.getInstance().getConfiguredMediaRoot())) {
                SLogs.d(TAG, "skip moving the file, its destination is outside the current cache root: " + destination);
                return Boolean.FALSE;
            }

            try {
                File parent = destination.getParentFile();
                if (parent != null && !parent.exists()) {
                    //noinspection ResultOfMethodCallIgnored
                    parent.mkdirs();
                }

                if (destination.exists()) {
                    //noinspection ResultOfMethodCallIgnored
                    destination.delete();
                }

                return java.nio.file.Files.move(source.toPath(), destination.toPath(),
                        java.nio.file.StandardCopyOption.REPLACE_EXISTING).toFile().exists();
            } catch (Exception e) {
                SLogs.e(TAG, "cannot move the file into the cache: " + e.getMessage());
                return Boolean.FALSE;
            }
        });

        return Boolean.TRUE.equals(moved);
    }

    /**
     * Inserts one offline cache record, but only while the record still belongs to the active cache
     * root.
     *
     * @return {@code true} when the record was inserted.
     */
    public boolean commitRecord(@Nullable FileCacheStatusEntity entity, long generation) {
        if (entity == null || entity.target_path == null) {
            return false;
        }

        boolean committed = guard.commitIfCurrent(generation,
                StorageManager.getInstance().getConfiguredMediaRoot(),
                entity.target_path,
                () -> AppDatabase.getInstance().fileCacheStatusDAO().insert(entity));

        if (!committed) {
            SLogs.d(TAG, "skip the cache record, the cache root changed or no longer owns "
                    + entity.target_path);
        }
        return committed;
    }

    /**
     * Inserts an offline cache record and points the matching directory entry at the new file id,
     * as one commit.
     *
     * @return {@code true} when the record was inserted.
     */
    public boolean commitUploadedRecord(@Nullable FileCacheStatusEntity entity, long generation, @Nullable String fileId) {
        if (entity == null || entity.target_path == null) {
            return false;
        }

        boolean committed = guard.commitIfCurrent(generation,
                StorageManager.getInstance().getConfiguredMediaRoot(),
                entity.target_path,
                () -> {
                    AppDatabase.getInstance().fileCacheStatusDAO().insert(entity);
                    if (fileId != null) {
                        AppDatabase.getInstance().direntDao()
                                .updateFileIdByPath(entity.repo_id, entity.full_path, fileId);
                    }
                });

        if (!committed) {
            SLogs.d(TAG, "skip the upload cache record, the cache root changed or no longer owns "
                    + entity.target_path);
        }
        return committed;
    }

    /**
     * Runs {@code work} inside the barrier when {@code generation} is still current.
     * <p>
     * For callers that have to update several records at once - moving or renaming a cached tree -
     * so the whole group lands or none of it does.
     *
     * @return {@code true} when {@code work} ran.
     */
    public boolean runInBarrier(long generation, @NonNull Runnable work) {
        boolean ran = guard.commitIfCurrent(generation, work);
        if (!ran) {
            SLogs.d(TAG, "skip the cache update, the cache root changed");
        }
        return ran;
    }
}
