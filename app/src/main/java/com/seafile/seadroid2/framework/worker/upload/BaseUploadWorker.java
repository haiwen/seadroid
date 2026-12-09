package com.seafile.seadroid2.framework.worker.upload;

import android.content.Context;
import android.net.Uri;
import android.text.TextUtils;

import androidx.annotation.NonNull;
import androidx.work.ForegroundInfo;
import androidx.work.WorkerParameters;

import com.blankj.utilcode.util.CloneUtils;
import com.seafile.seadroid2.R;
import com.seafile.seadroid2.SeafException;
import com.seafile.seadroid2.account.Account;
import com.seafile.seadroid2.config.Constants;
import com.seafile.seadroid2.enums.FeatureDataSource;
import com.seafile.seadroid2.enums.SaveTo;
import com.seafile.seadroid2.enums.TransferResult;
import com.seafile.seadroid2.enums.TransferStatus;
import com.seafile.seadroid2.framework.datastore.OfflineCacheRepository;
import com.seafile.seadroid2.framework.db.AppDatabase;
import com.seafile.seadroid2.framework.db.entities.FileBackupStatusEntity;
import com.seafile.seadroid2.framework.db.entities.FileCacheStatusEntity;
import com.seafile.seadroid2.framework.http.HttpManager;
import com.seafile.seadroid2.framework.notification.base.BaseTransferNotificationHelper;
import com.seafile.seadroid2.framework.service.FileUploadUtils;
import com.seafile.seadroid2.framework.util.ExceptionUtils;
import com.seafile.seadroid2.framework.util.FileUtils;
import com.seafile.seadroid2.framework.util.SLogs;
import com.seafile.seadroid2.framework.util.SafeLogs;
import com.seafile.seadroid2.framework.util.Times;
import com.seafile.seadroid2.framework.worker.ExistingFileStrategy;
import com.seafile.seadroid2.framework.worker.GlobalTransferCacheList;
import com.seafile.seadroid2.framework.worker.TransferWorker;
import com.seafile.seadroid2.framework.worker.body.FileStreamRequestBody;
import com.seafile.seadroid2.framework.worker.body.UriStreamRequestBody;
import com.seafile.seadroid2.framework.worker.queue.TransferModel;
import com.seafile.seadroid2.listener.FileTransferProgressListener;
import com.seafile.seadroid2.ui.file.FileService;

import org.apache.commons.lang3.StringUtils;

import java.io.File;
import java.io.IOException;

import okhttp3.Call;
import okhttp3.Headers;
import okhttp3.MultipartBody;
import okhttp3.OkHttpClient;
import okhttp3.Protocol;
import okhttp3.Request;
import okhttp3.RequestBody;
import okhttp3.Response;
import okhttp3.ResponseBody;

@Deprecated
public abstract class BaseUploadWorker extends TransferWorker {
    private final String TAG = "Background-Thread-Uploader";//BaseUploadWorker

    public abstract BaseTransferNotificationHelper getNotification();

    public BaseUploadWorker(@NonNull Context context, @NonNull WorkerParameters workerParams) {
        super(context, workerParams);

        _fileTransferProgressListener.setProgressListener(progressListener);
    }

    private final FileTransferProgressListener _fileTransferProgressListener = new FileTransferProgressListener();

    /**
     * listener
     */
    private final FileTransferProgressListener.TransferProgressListener progressListener = new FileTransferProgressListener.TransferProgressListener() {
        @Override
        public void onProgressNotify(TransferModel transferModel, int percent, long transferredSize, long totalSize) {
            SLogs.d(TAG, "onProgressNotify()", "UPLOAD: " + transferModel.file_name + " -> progress：" + percent);

            transferModel.transferred_size = transferredSize;
            GlobalTransferCacheList.updateTransferModel(transferModel);

            notifyProgress(transferModel.file_name, percent);

            sendProgressEvent(getFeatureDataSource(), transferModel);
        }
    };

    public abstract FeatureDataSource getFeatureDataSource();

    private volatile Call newCall;

    private UriStreamRequestBody uriRequestBody;
    private FileStreamRequestBody fileRequestBody;

    private boolean isStop = false;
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


    @Override
    protected void cancelOwnedIO() {

        SLogs.d(TAG, "onStopped()");


        if (uriRequestBody != null) {
            uriRequestBody.setStop(true);
        }

        if (fileRequestBody != null) {
            fileRequestBody.setStop(true);
        }

        // HTTP clients are shared with UI transfers: cancel this Worker's Call only.
        if (newCall != null) {
            newCall.cancel();
        }

        if (currentTransferModel != null) {
            currentTransferModel.transfer_status = TransferStatus.CANCELLED;
            currentTransferModel.err_msg = SeafException.USER_CANCELLED_EXCEPTION.getMessage();
            GlobalTransferCacheList.updateTransferModel(currentTransferModel);
        }

        if (_fileTransferProgressListener != null) {
            _fileTransferProgressListener.setProgressListener(null);
        }

        // The execution thread owns this model until its finally/return path.
        // Clearing it here races with response/error handling.

//        if (okHttpClient != null) {
//            okHttpClient.dispatcher().executorService().shutdownNow();
//            okHttpClient.connectionPool().evictAll();
//        }
    }

    @Override
    protected void retainInterruptedAttempt() {
        GlobalTransferCacheList.retryInterrupted(currentTransferModel);
    }

    private TransferModel currentTransferModel;
    private Object noticeAttempt;
    private long noticeSequence;

    /**
     * Cache-root generation captured when this upload starts. Only the auto-upload of a modified
     * cached file produces an offline cache record, and that record must not outlive the root it
     * was produced in.
     */
    private long offlineRootGeneration = OfflineCacheRepository.getInstance().currentGeneration();

    public void transfer(Account account, TransferModel transferModel) throws SeafException {
        noticeAttempt = noticeFile(transferModel);
        noticeSequence = 0;
        boolean success = false;
        try {
            offlineRootGeneration = OfflineCacheRepository.getInstance().currentGeneration();
            currentTransferModel = CloneUtils.deepClone(transferModel, TransferModel.class);
            SafeLogs.d(TAG, "transfer start, model:");
            SafeLogs.d(TAG, currentTransferModel.toString());

            transferFile(account);
            success = true;

            sendProgressCompleteEvent(getFeatureDataSource(), currentTransferModel);

        } catch (SeafException seafException) {
            // update db
            updateToFailed(seafException.getMessage());

            //send an event, update transfer entity first.
            sendProgressCompleteEvent(getFeatureDataSource(), currentTransferModel);
            throw seafException;
        } finally {
            noticeFileFinished(noticeAttempt, success);
            noticeAttempt = null;
        }
    }

    private void transferFile(Account account) throws SeafException {
        if (account == null) {
            SLogs.d(TAG, "transferFile()", "account is null, can not upload file");
            throw SeafException.NOT_FOUND_USER_EXCEPTION;
        }

        if (TextUtils.isEmpty(account.token)) {
            SLogs.d(TAG, "transferFile()", "account is not logged in : " + account);
            throw SeafException.UNAUTHORIZED_EXCEPTION;
        }

        if (isTransferStopped()) {
            throw SeafException.USER_CANCELLED_EXCEPTION;
        }

        SLogs.d(TAG, "transferFile()", "start transfer, local file path: " + currentTransferModel.full_path);

        //net
        MultipartBody.Builder builder = new MultipartBody.Builder();
        builder.setType(MultipartBody.FORM);

        if (currentTransferModel.transfer_strategy == ExistingFileStrategy.REPLACE) {
            builder.addFormDataPart("target_file", currentTransferModel.target_path);
        } else {
            //parent_dir: / is repo root
            builder.addFormDataPart("parent_dir", "/");

//            parent_dir is the root directory.
//            when select the root of the repo, relative_path is null.
            String dir = currentTransferModel.getParentPath();
            dir = StringUtils.removeStart(dir, "/");
//
            builder.addFormDataPart("relative_path", dir);
        }

        //
        _fileTransferProgressListener.setCurrentTransferModel(currentTransferModel);

        //notify first
        sendProgressEvent(getFeatureDataSource(), currentTransferModel);

        notifyProgress(currentTransferModel.file_name, 0);
        SLogs.d(TAG, "transferFile()", "start transfer, remote path: " + currentTransferModel.target_path);

        //update
        currentTransferModel.transferred_size = 0;
        currentTransferModel.transfer_status = TransferStatus.IN_PROGRESS;
        GlobalTransferCacheList.updateTransferModel(currentTransferModel);

        long createdTime = -1;
        //uri: content://
        if (currentTransferModel.full_path.startsWith("content://")) {
            Uri uri = Uri.parse(currentTransferModel.full_path);
            boolean isHasPermission = FileUtils.isUriHasPermission(getApplicationContext(), uri);
            if (!isHasPermission) {
                throw SeafException.PERMISSION_EXCEPTION;
            }

            currentTransferModel.file_size = FileUploadUtils.resolveSize(getApplicationContext(), Uri.parse(currentTransferModel.full_path));

            uriRequestBody = new UriStreamRequestBody(getApplicationContext(), Uri.parse(currentTransferModel.full_path), currentTransferModel.file_size, _fileTransferProgressListener);
            builder.addFormDataPart("file", currentTransferModel.file_name, uriRequestBody);

            createdTime = FileUtils.getCreatedTimeFromUri(getApplicationContext(), uri);
        } else {
            File file = new File(currentTransferModel.full_path);
            if (!file.exists()) {
                throw SeafException.NOT_FOUND_EXCEPTION;
            }

            // The size was captured when the file was scanned. If the file has
            // changed since then (e.g. a just-taken photo that was still being
            // written), uploading the stale scan-time length would truncate it.
            // Defer such files to the next scan instead.
            if (currentTransferModel.file_size > 0) {
                SLogs.d(TAG, "transferFile()", "check size before upload: scan=" + currentTransferModel.file_size + ", current=" + file.length() + ", path: " + currentTransferModel.full_path);
                if (file.length() != currentTransferModel.file_size) {
                    SLogs.e(TAG, "transferFile()", "file size changed since scan, defer upload: scan=" + currentTransferModel.file_size + ", current=" + file.length() + ", path: " + file.getAbsolutePath());
                    throw new SeafException(SeafException.READ_FILE_EXCEPTION.getCode(),
                            "File size changed since scan, upload deferred: " + file.getAbsolutePath());
                }
            } else {
                SLogs.d(TAG, "transferFile()", "no scan-time size baseline, skip size check: file_size=" + currentTransferModel.file_size + ", path: " + currentTransferModel.full_path);
            }

            fileRequestBody = new FileStreamRequestBody(file, _fileTransferProgressListener);
            builder.addFormDataPart("file", currentTransferModel.file_name, fileRequestBody);
            createdTime = FileUtils.getCreatedTimeFromPath(getApplicationContext(), file);
        }


        if (createdTime != -1) {
            String cTime = Times.convertLong2Time(createdTime);
            SafeLogs.d(TAG, "file create timestamp : " + cTime);
            builder.addFormDataPart("last_modify", cTime);
        }

        RequestBody requestBody = builder.build();
        //get upload link
        String uploadUrl = getFileUploadUrl(account, currentTransferModel.repo_id, currentTransferModel.getParentPath(), currentTransferModel.transfer_strategy == ExistingFileStrategy.REPLACE);


        Request request = new Request.Builder()
                .url(uploadUrl)
                .post(requestBody)
                .addHeader("Connection", "keep-alive")
                .addHeader("User-Agent", Constants.UA.SEAFILE_ANDROID_UA)
                .build();

        // log Content-Type
        SafeLogs.d(TAG, "upload content-Type: " + requestBody.contentType());
        SafeLogs.d(TAG, "start upload, url: " + uploadUrl);

        Call call = getPrimaryHttpClient(account).newCall(request);
        newCall = call;
        if (isTransferStopped()) {
            call.cancel();
            throw SeafException.USER_CANCELLED_EXCEPTION;
        }

        try (Response response = call.execute()) {
            Protocol protocol = response.protocol();
            SafeLogs.d(TAG, "onRes()", "response code: " + response.code() + ", protocol: " + protocol);

            onRes(response);
        } catch (IOException e) {
            SafeLogs.e(TAG, "upload file failed.");
            SafeLogs.e(e);

            throw SeafException.NETWORK_EXCEPTION;
        } finally {
            //
            call.cancel();
            if (newCall == call) newCall = null;
        }
    }

    private void onRes(Response response) throws SeafException, IOException {
        //req headers log
        Headers reqHeaders = response.request().headers();
        for (int i = 0; i < reqHeaders.size(); i++) {
            SafeLogs.d(TAG, "req-header: " + reqHeaders.name(i) + ": " + reqHeaders.value(i));
        }

        //res headers log
        Headers resHeaders = response.headers();
        for (int i = 0; i < resHeaders.size(); i++) {
            SafeLogs.d(TAG, "res-header: " + resHeaders.name(i) + ": " + resHeaders.value(i));
        }

        int code = response.code();
        SafeLogs.d(TAG, "onRes() response code: " + code);

        try (ResponseBody body = response.body()) {
            if (body == null) {
                SafeLogs.d(TAG, "transferFile()", "body is null");

                if (response.isSuccessful()) {
                    // if the returned data is abnormal due to some reason,
                    // it is set to null and uploaded when the next scan arrives
                    updateToSuccess(null);
                } else {
                    throw ExceptionUtils.parseHttpException(code, null);
                }

                return;
            }

            String bodyStr = body.string();
            if (response.isSuccessful()) {
                if (TextUtils.isEmpty(bodyStr)) {
                    // if the returned data is abnormal due to some reason,
                    // it is set to null and uploaded when the next scan arrives
                    updateToSuccess(null);
                } else {
                    String fileId = bodyStr.replace("\"", "");

                    SafeLogs.d(TAG, "transferFile()", "result，file ID：" + bodyStr);
                    updateToSuccess(fileId);
                }
            } else {
                throw ExceptionUtils.parseHttpException(code, bodyStr);
            }
        }
    }

    @NonNull
    private String getFileUploadUrl(Account account, String repoId, String target_dir, boolean isUpdate) throws SeafException {
        retrofit2.Response<String> res;
        try {
            if (isUpdate) {
                res = com.seafile.seadroid2.framework.service.ExecutionCancellation.execute(HttpManager.getHttpWithAccount(account)
                        .execute(FileService.class).getFileUpdateLink(repoId));
            } else {
                res = com.seafile.seadroid2.framework.service.ExecutionCancellation.execute(HttpManager.getHttpWithAccount(account)
                        .execute(FileService.class).getFileUploadLink(repoId, "/"));
            }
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

        String urlStr = res.body();
        urlStr = StringUtils.replace(urlStr, "\"", "");

        if (TextUtils.isEmpty(urlStr)) {
            throw SeafException.NETWORK_EXCEPTION;
        }
        return urlStr;
    }

    public void updateToFailed(String transferResult) {
        currentTransferModel.transferred_size = 0L;
        currentTransferModel.transfer_status = TransferStatus.FAILED;
        currentTransferModel.err_msg = transferResult;
        GlobalTransferCacheList.updateTransferModel(currentTransferModel);
    }

    private void updateToSuccess(String fileId) {
        currentTransferModel.transferred_size = currentTransferModel.file_size;
        currentTransferModel.transfer_status = TransferStatus.SUCCEEDED;
        currentTransferModel.err_msg = TransferResult.TRANSMITTED.name();
        GlobalTransferCacheList.updateTransferModel(currentTransferModel);

        if (currentTransferModel.save_to == SaveTo.DB) {
            if (currentTransferModel.data_source == FeatureDataSource.AUTO_UPDATE_LOCAL_FILE) {
                FileCacheStatusEntity transferEntity = FileCacheStatusEntity.convertFromUpload(currentTransferModel, fileId);

                // Shares the cache-root barrier with the event-based uploader and the downloaders,
                // so a switch that already cleared the table cannot be followed by this record.
                OfflineCacheRepository.getInstance()
                        .commitUploadedRecord(transferEntity, offlineRootGeneration, fileId);
            } else {
                FileBackupStatusEntity transferEntity = FileBackupStatusEntity.convertTransferModel2This(currentTransferModel, fileId);
                AppDatabase.getInstance().fileTransferDAO().insert(transferEntity);
            }
        }
    }


    public boolean isInterrupt(SeafException result) {
        if (result.equals(SeafException.OUT_OF_QUOTA) ||
                result.equals(SeafException.INVALID_PASSWORD) ||
                result.equals(SeafException.NETWORK_SSL_EXCEPTION) ||
                result.equals(SeafException.UNAUTHORIZED_EXCEPTION) ||
                result.equals(SeafException.NOT_FOUND_USER_EXCEPTION) ||
                result.equals(SeafException.USER_CANCELLED_EXCEPTION)) {
            return true;
        }
        return false;
    }

    private void notifyProgress(String fileName, int percent) {
        noticeProgress(noticeAttempt, ++noticeSequence, percent);
    }

    public void notifyError(SeafException seafException) {
        // File outcomes are reported to the single business session, never General/A/B notices.
    }
}
