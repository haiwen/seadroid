package com.seafile.seadroid2.provider;

import android.os.CancellationSignal;
import android.text.TextUtils;
import android.webkit.MimeTypeMap;

import androidx.annotation.Nullable;

import com.blankj.utilcode.util.FileUtils;
import com.seafile.seadroid2.account.Account;
import com.seafile.seadroid2.framework.datastore.OfflineCacheRepository;
import com.seafile.seadroid2.framework.db.entities.FileCacheStatusEntity;
import com.seafile.seadroid2.framework.http.HttpIO;
import com.seafile.seadroid2.framework.http.HttpManager;
import com.seafile.seadroid2.framework.util.SLogs;
import com.seafile.seadroid2.framework.util.Utils;
import com.seafile.seadroid2.ui.file.FileService;

import java.io.File;
import java.io.FileNotFoundException;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.util.function.Consumer;

import okhttp3.Call;
import okhttp3.Request;
import okhttp3.Response;

/**
 * Load a file from the Seafile server.
 * <p>
 * We implement the data channel via "createPipe()" to make it an asynchronous transfer mode,
 * where data is written to the pipeline in real time when data is downloaded via OkHttp
 */
public class OpenDocumentReader {
    private static final String TAG = "OpenDocumentReader";

    public interface ProgressListener {
        void onComplete();

        void onError(Exception e);
    }

    public static void streamDownloadToPipe(
            Account account,
            String repoId,
            String repoName,
            String remoteFullPath,
            String fileId,
            OutputStream teeOut,
            File destinationFile,
            @Nullable CancellationSignal signal,
            @Nullable ProgressListener listener
    ) throws FileNotFoundException {
        // Captured before anything is written: a cache-root switch from here on must invalidate the
        // record this download is about to produce.
        long generation = OfflineCacheRepository.getInstance().currentGeneration();

        try {
            downloadFile(account, repoId, repoName, remoteFullPath, teeOut, signal);

            saveIntoLocalDb(generation, repoId, repoName, account.getSignature(), remoteFullPath, destinationFile, fileId);

            listenerIfNotNull(listener, ProgressListener::onComplete);

        } catch (Exception e) {
            listenerIfNotNull(listener, l -> l.onError(e));
        }
    }

    private static void downloadFile(
            Account account,
            String repoId,
            String repoName,
            String path,
            OutputStream teeOut,
            @Nullable CancellationSignal signal
    ) throws FileNotFoundException {

        String url = requestDownloadUrl(account, repoId, path);
        SLogs.d(TAG, "download url: " + url);

        HttpIO httpIo = HttpManager.getHttpWithAccount(account);
        if (httpIo == null) {
            throw new FileNotFoundException();
        }

        Request request = new Request.Builder().url(url).get().build();
        Call call = httpIo.getSafeClient().getOkClient().newCall(request);

        if (signal != null) {
            signal.setOnCancelListener(new CancellationSignal.OnCancelListener() {
                @Override
                public void onCancel() {
                    if (!call.isCanceled()) {
                        SLogs.d(TAG, "Download cancelled");
                        call.cancel();
                    }
                }
            });
        }

        try (Response response = call.execute(); InputStream in = response.body().byteStream()) {
            if (!response.isSuccessful()) {
                throw new IOException("Download failed: " + response.code());
            }

            byte[] buffer = new byte[8192];
            int read;
            long total = 0;

            while ((read = in.read(buffer)) != -1) {
                teeOut.write(buffer, 0, read);
                total += read;
            }

            SLogs.d(TAG, "Total bytes downloaded: " + Utils.readableFileSize(total));
            teeOut.flush();
        } catch (IOException e) {
            SLogs.d(TAG, "Download failed: " + e.getMessage());
            SLogs.e(e);
            throw new FileNotFoundException("Download failed: " + e.getMessage());
        }
    }

    private static void listenerIfNotNull(ProgressListener listener, Consumer<ProgressListener> call) {
        if (listener != null) {
            call.accept(listener);
        }
    }

    private static String requestDownloadUrl(Account account, String repoId, String path) throws FileNotFoundException {

        try {
            HttpIO httpIo = HttpManager.getHttpWithAccount(account);
            if (httpIo == null) {
                throw new FileNotFoundException();
            }

            retrofit2.Call<String> urlCall = httpIo.execute(FileService.class)
                    .getFileDownloadLinkSync(repoId, path, 1);

            retrofit2.Response<String> downloadUrlResp = urlCall.execute();
            if (!downloadUrlResp.isSuccessful()) {
                throw new FileNotFoundException("request download url failed, request is not successful");
            }

            String downloadUrl = downloadUrlResp.body();
            if (TextUtils.isEmpty(downloadUrl)) {
                throw new FileNotFoundException("request download url failed, download url is empty");
            }

            return downloadUrl;
        } catch (IOException e) {
            SLogs.d(TAG, "request download url failed, " + e.getMessage());
            SLogs.e(e);
            throw new FileNotFoundException("request download url failed, " + e.getMessage());
        }
    }

    private static void saveIntoLocalDb(long generation, String repoId, String repoName, String relatedAccount, String remoteFullPath, File destinationFile, String fileId) {

        FileCacheStatusEntity entity = new FileCacheStatusEntity();
        entity.v = 2;//new version
        entity.repo_id = repoId;
        entity.repo_name = repoName;
        entity.related_account = relatedAccount;
        entity.file_name = destinationFile.getName();
        entity.file_id = fileId;

        entity.target_path = destinationFile.getAbsolutePath();
        entity.full_path = remoteFullPath;
        entity.setParent_path(Utils.getParentPath(remoteFullPath));

        entity.file_size = destinationFile.length();
        entity.file_format = FileUtils.getFileExtension(entity.full_path);
        entity.file_md5 = FileUtils.getFileMD5ToString(entity.target_path).toLowerCase();
        entity.mime_type = MimeTypeMap.getSingleton().getMimeTypeFromExtension(entity.file_format);
        entity.created_at = System.currentTimeMillis();
        entity.modified_at = entity.created_at;

        entity.uid = entity.genUID();

        // The digest above was computed while the cache root could still switch, so the record is
        // committed through the shared barrier instead of a bare insert.
        if (OfflineCacheRepository.getInstance().commitRecord(entity, generation)) {
            SLogs.d(TAG, "save into local db success", "fileId: " + fileId, "md5: " + entity.file_md5, "fullPath: " + entity.full_path);
        }
    }
}
