package com.seafile.seadroid2.framework.service;

import android.content.Context;
import android.text.TextUtils;

import androidx.annotation.NonNull;

import com.blankj.utilcode.util.CloneUtils;
import com.seafile.seadroid2.SeafException;
import com.seafile.seadroid2.account.Account;
import com.seafile.seadroid2.config.Constants;
import com.seafile.seadroid2.enums.FeatureDataSource;
import com.seafile.seadroid2.enums.SaveTo;
import com.seafile.seadroid2.enums.TransferResult;
import com.seafile.seadroid2.enums.TransferStatus;
import com.seafile.seadroid2.framework.datastore.DataManager;
import com.seafile.seadroid2.framework.datastore.StorageManager;
import com.seafile.seadroid2.framework.db.AppDatabase;
import com.seafile.seadroid2.framework.db.entities.FileCacheStatusEntity;
import com.seafile.seadroid2.framework.http.HttpManager;
import com.seafile.seadroid2.framework.util.ExceptionUtils;
import com.seafile.seadroid2.framework.util.SafeLogs;
import com.seafile.seadroid2.framework.worker.GlobalTransferCacheList;
import com.seafile.seadroid2.framework.worker.queue.TransferModel;
import com.seafile.seadroid2.listener.FileTransferProgressListener;
import com.seafile.seadroid2.ui.file.FileService;

import org.apache.commons.lang3.StringUtils;

import java.io.File;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Path;

import okhttp3.Call;
import okhttp3.OkHttpClient;
import okhttp3.Protocol;
import okhttp3.Request;
import okhttp3.Response;
import okhttp3.ResponseBody;

public abstract class ParentEventDownloader extends ParentEventTransfer {
    private final String TAG = "ParentEventDownloader";

    public ParentEventDownloader(Context context, ITransferNotification n) {
        super(context, n);
    }

    public abstract FeatureDataSource getFeatureDataSource();

    private FileTransferProgressListener transferProgressListener = new FileTransferProgressListener((transferModel, percent, transferredSize, totalSize) -> {
        SafeLogs.d(TAG, "onProgressNotify()", transferModel.file_name + " -> progress：" + percent);
        transferModel.transferred_size = transferredSize;
        GlobalTransferCacheList.updateTransferModel(transferModel);

        notifyProgress(transferModel.file_name, percent);

        //
        sendProgressEvent(getFeatureDataSource(), transferModel);
    });

    private void notifyProgress(String fileName, int percent) {
    }


    private final int retryMaxCount = 1;
    private TransferModel currentTransferModel;
    private volatile Call newCall;
    private OkHttpClient primaryHttpClient;
    private OkHttpClient fallbackHttpClient;

    public OkHttpClient getPrimaryHttpClient(Account account) {
        if (primaryHttpClient == null) {
            primaryHttpClient = HttpManager.getHttpWithAccount(account).getSafeClient().getOkClient();
        }
        return primaryHttpClient;
    }

    public OkHttpClient getFallbackHttpClient(Account account) {
        if (fallbackHttpClient == null) {
            fallbackHttpClient = HttpManager.getHttpWithAccount(account).getSafeClient().getOkClient(true);
        }
        return fallbackHttpClient;
    }

    public TransferModel getCurrentTransferringModel() {
        return currentTransferModel;
    }

    private volatile boolean isStop = false;

    private final StorageManager.SwitchGuard offlineRootGuard = StorageManager.SwitchGuard.getInstance();

    /**
     * Cache-root generation captured when the current model started downloading. A cached record
     * is only committed while the root it was downloaded into is still the active one.
     */
    private volatile long offlineRootGeneration = offlineRootGuard.currentGeneration();

    /**
     * Stop downloading the model
     * <p>
     * the model is in the downloading, it will be stopped.
     */
    public void stopThis() {
        SafeLogs.d(TAG, "stop()", "stop download");
        isStop = true;

        // Only the owned request may be cancelled; clients can be shared across businesses.
        if (newCall != null) {
            newCall.cancel();
        }
    }

    public void transfer(Account account, TransferModel transferModel) throws SeafException {
        final String fileId = transferModel.getId();
        beginNotificationFile(getFeatureDataSource(), transferModel);
        final java.util.concurrent.atomic.AtomicLong sequence = new java.util.concurrent.atomic.AtomicLong();
        transferProgressListener = new FileTransferProgressListener((model, percent, transferred, total) -> {
            notificationProgress(getFeatureDataSource(), sequence.incrementAndGet(), total > 0 ? percent : -1);
            model.transferred_size = transferred;
            GlobalTransferCacheList.updateTransferModel(model);
            sendProgressEvent(getFeatureDataSource(), model);
        });
        try {

            if (isStop) {
                isStop = false;
            }

            // Capture the root we are about to write into, so a switch that happens later can
            // invalidate this model's cache record instead of it landing in the new root.
            offlineRootGeneration = offlineRootGuard.currentGeneration();

            currentTransferModel = CloneUtils.deepClone(transferModel, TransferModel.class);
            SafeLogs.d(TAG, "transfer start, model:");
            SafeLogs.d(TAG, currentTransferModel.toString());

            transferFile(account);

            sendProgressCompleteEvent(getFeatureDataSource(), currentTransferModel);

            SafeLogs.d(TAG, "transferFile()", "download complete：" + currentTransferModel.full_path);
        } catch (Exception e) {
            SafeLogs.d(TAG, "transferFile()", "download file failed -> " + currentTransferModel.full_path);
            SeafException seafException = e instanceof SeafException
                    ? (SeafException) e
                    : ExceptionUtils.parseByThrowable(e);
            SafeLogs.e(TAG, seafException.getMessage());
            try {
                checkInterrupt(account, seafException);
            } finally {
                sendProgressCompleteEvent(getFeatureDataSource(), currentTransferModel);
            }
        } finally {
            finishNotificationFile(getFeatureDataSource(), fileId, currentTransferModel != null && currentTransferModel.transfer_status == TransferStatus.SUCCEEDED, isStop);
        }
    }

    private void checkInterrupt(Account account, SeafException seafException) throws SeafException {
        SeafException finalException = seafException;
        if (currentTransferModel.retry_times < retryMaxCount) {
            SeafException retryError = retryAfterPasswordRefresh(
                    account,
                    currentTransferModel.repo_id,
                    seafException,
                    () -> {
                        currentTransferModel.retry_times = currentTransferModel.retry_times + 1;
                        transferFile(account);
                    }
            );
            if (retryError == null) {
                SafeLogs.d(TAG, "transferFile()", "download complete after retry：" + currentTransferModel.full_path);
                return;
            }
            finalException = retryError;
        }

        updateToFailed(finalException.getMessage());
        if (isInterrupt(finalException)) {
            throw finalException;
        }
    }

    private void transferFile(Account account) throws SeafException {
        String dlink = getDownloadLink(false);
        download(account, dlink);
    }

    @NonNull
    private String getDownloadLink(boolean isReUsed) throws SeafException {
        retrofit2.Response<String> res;
        try {
            res = ExecutionCancellation.execute(HttpManager.getCurrentHttp()
                    .execute(FileService.class)
                    .getFileDownloadLinkSync(currentTransferModel.repo_id, currentTransferModel.full_path, isReUsed ? 1 : 0));

        } catch (IOException e) {
            SafeLogs.e(TAG, e.getMessage());
            throw SeafException.NETWORK_EXCEPTION;
        }

        if (!res.isSuccessful()) {
            SafeLogs.e(TAG, "getFileUploadUrl()", "response is not successful");
            try (ResponseBody errBody = res.errorBody()) {
                if (errBody != null) {
                    String msg = errBody.string();
                    throw ExceptionUtils.parseHttpException(res.code(), msg);
                }
            } catch (IOException e) {
                throw ExceptionUtils.parseHttpException(res.code(), null);
            }
        }


        String fileId = res.headers().get("oid");
        String dlink = res.body();
        if (TextUtils.isEmpty(dlink)) {
            throw SeafException.NETWORK_EXCEPTION;
        }

        if (StringUtils.isNotEmpty(fileId)) {
            currentTransferModel.file_id = fileId;
        }

        dlink = StringUtils.replace(dlink, "\"", "");

        // should return "\"http://gonggeng.org:8082/...\"" or "\"https://gonggeng.org:8082/...\"
        if (dlink.startsWith("http")) {
            return dlink;
        } else {
            throw SeafException.NETWORK_EXCEPTION;
        }
    }

    private void download(Account account, String dlink) throws SeafException {
        markDownloadStarted();

        SafeLogs.d(TAG, "download()", "download start：" + currentTransferModel.full_path);

        Request request = buildDownloadRequest(dlink);
        cancelCurrentCallIfExecuted("download()");

        newCall = getPrimaryHttpClient(account).newCall(request);
        if (isExecutionCancelled() || isStop) {
            newCall.cancel();
            throw SeafException.USER_CANCELLED_EXCEPTION;
        }

        boolean canFallback = false;
        try (Response response = newCall.execute()) {
            Protocol protocol = response.protocol();
            SafeLogs.d(TAG, "onRes()", "response code: " + response.code() + ", protocol: " + protocol);
            canFallback = checkProtocol(protocol);

            onRes(account, response);
        } catch (IOException e) {
            SafeLogs.e(TAG, e.getMessage());
            SafeLogs.e(e);

            if (isStop) {
                throw SeafException.USER_CANCELLED_EXCEPTION;
            }

            if (canFallback) {
                onFallback(account, request);
            } else {
                throw SeafException.NETWORK_EXCEPTION;
            }
        }
    }

    private void markDownloadStarted() {
        transferProgressListener.setCurrentTransferModel(currentTransferModel);
        sendProgressEvent(getFeatureDataSource(), currentTransferModel);
        notifyProgress(currentTransferModel.file_name, 0);
        currentTransferModel.transferred_size = 0;
        currentTransferModel.transfer_status = TransferStatus.IN_PROGRESS;
        GlobalTransferCacheList.updateTransferModel(currentTransferModel);
    }

    @NonNull
    private Request buildDownloadRequest(@NonNull String dlink) {
        return new Request.Builder()
                .url(dlink)
                .addHeader("Connection", "keep-alive")
                .addHeader("Accept", "*/*")
                .addHeader("User-Agent", Constants.UA.SEAFILE_ANDROID_UA)
                .get()
                .build();
    }

    private void cancelCurrentCallIfExecuted(@NonNull String from) {
        if (newCall != null && newCall.isExecuted()) {
            SafeLogs.d(TAG, from, "newCall has executed(), cancel it");
            newCall.cancel();
        }
    }

    private boolean checkProtocol(Protocol protocol) {
        if (protocol == null) {
            return false;
        }

        SafeLogs.d(TAG, "checkProtocol()", "protocol: " + protocol);

        if (Protocol.HTTP_2 == protocol) {
            return true;
        } else if (Protocol.QUIC == protocol) {
            return true;
        } else if (Protocol.H2_PRIOR_KNOWLEDGE == protocol) {
            return true;
        }
        return false;
    }

    private void onFallback(Account account, Request request) throws SeafException {
        cancelCurrentCallIfExecuted("onFallbackDownload()");

        SafeLogs.d(TAG, "onFallbackDownload()", "use fallback client to download file");

        newCall = getFallbackHttpClient(account).newCall(request);
        if (isExecutionCancelled() || isStop) {
            newCall.cancel();
            throw SeafException.USER_CANCELLED_EXCEPTION;
        }
        try (Response response = newCall.execute()) {
            onRes(account, response);
        } catch (IOException e) {
            SafeLogs.e(TAG, e.getMessage());
            SafeLogs.e(e);

            if (isStop) {
                throw SeafException.USER_CANCELLED_EXCEPTION;
            }

            throw SeafException.NETWORK_EXCEPTION;
        }
    }

    private void onRes(Account account, Response response) throws IOException, SeafException {
        if (!response.isSuccessful()) {
            int code = response.code();
            String b = response.body() != null ? response.body().string() : null;
            SafeLogs.d(TAG, "download()", "download failed：" + code + ", resBody is : " + b);

            //
            newCall.cancel();

            throw ExceptionUtils.parseHttpException(code, b);
        }

        try (ResponseBody responseBody = response.body()) {
            if (responseBody == null) {
                int code = response.code();
                SafeLogs.d(TAG, "download()", "download failed：" + code + ", resBody is null ", currentTransferModel.target_path);

                throw SeafException.NETWORK_EXCEPTION;
            }

            File localFile = DataManager.getLocalFileCachePath(account, currentTransferModel.repo_id,
                    currentTransferModel.repo_name, currentTransferModel.full_path);
            long fileSize = resolveDownloadSize(responseBody, localFile);

            File tempFile = DataManager.createTempFile();
            writeResponseToTempFile(responseBody, tempFile, fileSize);
            moveTempFileAndMarkSuccess(tempFile, localFile);
        }
    }

    private long resolveDownloadSize(@NonNull ResponseBody responseBody, @NonNull File localFile) {
        long fileSize = responseBody.contentLength();
        if (fileSize == -1) {
            SafeLogs.d(TAG, "download()", "download failed：contentLength is -1", localFile.getAbsolutePath());
            fileSize = currentTransferModel.file_size;
        }
        return fileSize;
    }

    private void writeResponseToTempFile(@NonNull ResponseBody responseBody, @NonNull File tempFile, long fileSize) throws IOException, SeafException {
        try (InputStream inputStream = responseBody.byteStream();
             FileOutputStream fileOutputStream = new FileOutputStream(tempFile)) {

            long totalBytesRead = 0;
            int bytesRead;
            byte[] buffer = new byte[SEGMENT_SIZE];
            while ((bytesRead = inputStream.read(buffer, 0, buffer.length)) != -1) {
                if (isStop) {
                    SafeLogs.d(TAG, "download()", "download is stopped by user");
                    break;
                }

                fileOutputStream.write(buffer, 0, bytesRead);
                totalBytesRead += bytesRead;
                transferProgressListener.onProgressNotify(totalBytesRead, fileSize);
            }

            if (!isStop) {
                transferProgressListener.onProgressNotify(fileSize, fileSize);
            }
        }

        if (isStop) {
            java.nio.file.Files.deleteIfExists(tempFile.toPath());
            throw SeafException.USER_CANCELLED_EXCEPTION;
        }
    }

    private void moveTempFileAndMarkSuccess(@NonNull File tempFile, @NonNull File localFile) throws IOException {
        if (isStop) {
            java.nio.file.Files.deleteIfExists(tempFile.toPath());
            return;
        }
        Path path = java.nio.file.Files.move(tempFile.toPath(), localFile.toPath(), java.nio.file.StandardCopyOption.REPLACE_EXISTING);
        boolean isSuccess = path.toFile().exists();
        if (isSuccess && !isStop) {
            java.nio.file.Files.deleteIfExists(tempFile.toPath());
            updateToSuccess();
        } else if (isStop) {
            java.nio.file.Files.deleteIfExists(localFile.toPath());
            java.nio.file.Files.deleteIfExists(tempFile.toPath());
        }
    }

    public boolean isInterrupt(SeafException result) {
        return result.equals(SeafException.INVALID_PASSWORD) ||
                result.equals(SeafException.NETWORK_SSL_EXCEPTION) ||
                result.equals(SeafException.UNAUTHORIZED_EXCEPTION) ||
                result.equals(SeafException.NOT_FOUND_USER_EXCEPTION) ||
                result.equals(SeafException.NOT_FOUND_DIR_EXCEPTION) ||
                result.equals(SeafException.SERVER_INTERNAL_ERROR) ||
                result.equals(SeafException.USER_CANCELLED_EXCEPTION);
    }

    private void updateToFailed(String transferResult) {
        currentTransferModel.transferred_size = 0L;
        currentTransferModel.transfer_status = TransferStatus.FAILED;
        currentTransferModel.err_msg = transferResult;
        GlobalTransferCacheList.updateTransferModel(currentTransferModel);
    }

    private void updateToSuccess() {
        if (isStop) {
            return;
        }
        currentTransferModel.transferred_size = currentTransferModel.file_size;
        currentTransferModel.transfer_status = TransferStatus.SUCCEEDED;
        currentTransferModel.err_msg = TransferResult.TRANSMITTED.name();
        GlobalTransferCacheList.updateTransferModel(currentTransferModel);

        if (currentTransferModel.save_to != SaveTo.DB) {
            return;
        }

        FileCacheStatusEntity transferEntity = FileCacheStatusEntity.convertFromDownload(currentTransferModel);
        if (transferEntity == null || transferEntity.target_path == null) {
            return;
        }

        // Committing must be atomic with respect to a cache-directory switch, otherwise this
        // record can be inserted after the switch already cleared the table and the files.
        if (offlineRootGeneration != offlineRootGuard.currentGeneration()) {
            SafeLogs.d(TAG, "updateToSuccess", "Skipping DB insert because the cache root changed while downloading: "
                    + transferEntity.target_path);
            return;
        }

        StorageManager.SwitchGuard.commit(offlineRootGuard, offlineRootGeneration, () -> {
            String currentMediaDir = StorageManager.getInstance().getConfiguredMediaRoot().getAbsolutePath();
            if (!StorageManager.isPathInside(transferEntity.target_path, StorageManager.getInstance().getConfiguredMediaRoot())) {
                SafeLogs.d(TAG, "updateToSuccess", "Skipping DB insert because target_path does not belong to current media root: "
                        + transferEntity.target_path + ", current: " + currentMediaDir);
                return;
            }

            AppDatabase.getInstance().fileCacheStatusDAO().insert(transferEntity);
        });
    }


    public void notifyError(SeafException seafException) {
        // Errors remain in the download business notification, not a second notification.
    }

}
