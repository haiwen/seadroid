package com.seafile.seadroid2.ui.media.image;

import android.text.TextUtils;
import android.webkit.MimeTypeMap;

import androidx.annotation.Nullable;
import androidx.exifinterface.media.ExifInterface;
import androidx.lifecycle.MutableLiveData;

import com.blankj.utilcode.util.FileUtils;
import com.seafile.seadroid2.SeafException;
import com.seafile.seadroid2.baseviewmodel.BaseViewModel;
import com.seafile.seadroid2.framework.datastore.DataManager;
import com.seafile.seadroid2.framework.db.AppDatabase;
import com.seafile.seadroid2.framework.db.entities.DirentModel;
import com.seafile.seadroid2.framework.db.entities.FileCacheStatusEntity;
import com.seafile.seadroid2.framework.db.entities.RepoModel;
import com.seafile.seadroid2.framework.http.HttpIO;
import com.seafile.seadroid2.framework.http.HttpManager;
import com.seafile.seadroid2.framework.model.sdoc.FileProfileConfigModel;
import com.seafile.seadroid2.framework.motionphoto.MotionPhotoDescriptor;
import com.seafile.seadroid2.framework.motionphoto.MotionPhotoDetector;
import com.seafile.seadroid2.framework.util.ExceptionUtils;
import com.seafile.seadroid2.framework.util.Objs;
import com.seafile.seadroid2.framework.util.SLogs;
import com.seafile.seadroid2.framework.util.Utils;
import com.seafile.seadroid2.jni.HeicNative;
import com.seafile.seadroid2.ui.file.FileService;

import java.io.File;
import java.io.IOException;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.concurrent.atomic.AtomicBoolean;

import io.reactivex.Single;
import io.reactivex.schedulers.Schedulers;
import okhttp3.Call;
import okhttp3.Request;
import okhttp3.Response;
import okhttp3.ResponseBody;

public class PhotoViewModel extends BaseViewModel {

    private final MutableLiveData<String> _downloadedUrlLiveData = new MutableLiveData<>();
    private final MutableLiveData<SeafException> _fileDetailExceptionLiveData = new MutableLiveData<>();
    private boolean loadingPhoto;


    public MutableLiveData<String> getDownloadedPathLiveData() {
        return _downloadedUrlLiveData;
    }

    public MutableLiveData<SeafException> getFileDetailExceptionLiveData() {
        return _fileDetailExceptionLiveData;
    }

    private final MutableLiveData<MotionPhotoParseResult> _motionPhotoParseLiveData = new MutableLiveData<>();
    private final MutableLiveData<MotionPhotoRequest> motionPhotoVideo = new MutableLiveData<>();
    private MotionPhotoRequest pendingVideo;
    private MotionPhotoClip cachedClip;
    private String motionPhotoParsePath;

    public MutableLiveData<MotionPhotoParseResult> getMotionPhotoParseLiveData() {
        return _motionPhotoParseLiveData;
    }

    MutableLiveData<MotionPhotoRequest> getMotionPhotoVideoLiveData() {
        return motionPhotoVideo;
    }

    void extractMotionPhotoVideo(File imageFile, int type) {
        if (pendingVideo != null) {
            return;
        }
        MotionPhotoRequest request = new MotionPhotoRequest(imageFile.getAbsolutePath());
        pendingVideo = request;
        MotionPhotoClip previous = cachedClip;
        Single<MotionPhotoRequest> extraction = Single.fromCallable(() -> {
            if (request.isCancelled()) {
                return request;
            }
            if (previous != null && previous.matches(imageFile, type)) {
                request.markReused();
            } else if (imageFile.isFile() && !HeicNative.isNativeUnavailable()) {
                long size = imageFile.length();
                long modified = imageFile.lastModified();
                File video = extractMotionPhotoToFile(imageFile, type);
                if (video != null) {
                    request.complete(new MotionPhotoClip(imageFile, type, size, modified, video));
                }
            }
            return request;
        });
        addSingleDisposable(extraction, this::publishVideo, throwable -> {
            SLogs.e(PhotoFragment.TAG, "extractMotionPhotoVideo", throwable.getMessage());
            publishVideo(request);
        });
    }

    private void publishVideo(MotionPhotoRequest request) {
        if (request == pendingVideo) {
            motionPhotoVideo.setValue(request);
        }
    }

    // The player borrows the file only while the page is resumed. A replay
    // never transfers ownership of the cached file to a cancellable request.
    @Nullable
    File videoForPlayback(MotionPhotoRequest request) {
        if (request != pendingVideo) {
            return null;
        }
        if (!request.isReused()) {
            discardClip();
            cachedClip = request.takeVideo();
        }
        return cachedClip == null ? null : cachedClip.video;
    }

    void releaseMotionPhotoVideo() {
        cancelMotionPhotoVideo();
        discardClip();
    }

    private void discardClip() {
        if (cachedClip != null) {
            Schedulers.io().scheduleDirect(cachedClip::discard);
            cachedClip = null;
        }
    }

    void cancelMotionPhotoVideo() {
        if (pendingVideo != null) {
            pendingVideo.cancel();
            pendingVideo = null;
            motionPhotoVideo.setValue(null);
        }
    }

    @Override
    protected void onCleared() {
        releaseMotionPhotoVideo();
        super.onCleared();
    }

    private File extractMotionPhotoToFile(File imageFile, int type) {
        File tempFile = null;
        try {
            tempFile = DataManager.createTempFile("live-photo-", ".mp4");
            boolean extracted = type == HeicNative.MOTION_PHOTO_TYPE_HEIC
                    ? HeicNative.extractHeicVideoToFile(imageFile.getAbsolutePath(), tempFile.getAbsolutePath())
                    : HeicNative.extractJpegVideoToFile(imageFile.getAbsolutePath(), tempFile.getAbsolutePath());
            if (!extracted || !tempFile.exists() || tempFile.length() <= 0) {
                FileUtils.delete(tempFile);
                return null;
            }
            return tempFile;
        } catch (Exception e) {
            FileUtils.delete(tempFile);
            throw new IllegalStateException("Failed to extract Motion Photo video", e);
        }
    }

    void parseMotionPhoto(String localPath) {
        if (!Utils.isJpeg(localPath) && !Utils.isHeic(localPath)) {
            return;
        }
        // A page represents one image. LiveData retains the only result it needs.
        MotionPhotoParseResult result = _motionPhotoParseLiveData.getValue();
        if (result != null && localPath.equals(result.localPath)) {
            _motionPhotoParseLiveData.setValue(result);
            return;
        }
        if (localPath.equals(motionPhotoParsePath)) {
            return;
        }
        motionPhotoParsePath = localPath;
        addSingleDisposable(Single.fromCallable(() -> parseMotionPhotoFile(localPath)), parsed -> {
            if (localPath.equals(motionPhotoParsePath)) {
                motionPhotoParsePath = null;
                _motionPhotoParseLiveData.setValue(parsed);
            }
        }, error -> {
            if (localPath.equals(motionPhotoParsePath)) {
                motionPhotoParsePath = null;
            }
            SLogs.e(PhotoFragment.TAG, "parseMotionPhoto", error.getClass().getSimpleName());
        });
    }

    private MotionPhotoParseResult parseMotionPhotoFile(String localPath) {
        int type = HeicNative.MOTION_PHOTO_TYPE_NONE;
        try {
            if (Utils.isJpeg(localPath)) {
                MotionPhotoDescriptor descriptor = MotionPhotoDetector.extractJpegXmp(new File(localPath));
                if (descriptor.isMotionPhoto()) {
                    type = HeicNative.MOTION_PHOTO_TYPE_JPEG;
                }
            } else if (Utils.isHeic(localPath)) {
                MotionPhotoDescriptor descriptor = MotionPhotoDetector.extractHeicXmp(new File(localPath));
                if (descriptor.isMotionPhoto()) {
                    type = HeicNative.MOTION_PHOTO_TYPE_HEIC;
                }
            }
        } catch (Exception e) {
            SLogs.e(PhotoFragment.TAG, "parseMotionPhotoFile", e.getMessage());
        }
        return new MotionPhotoParseResult(localPath, type);
    }

    private final MutableLiveData<HashMap<String, String>> exif = new MutableLiveData<>();
    private boolean loadingExif;

    MutableLiveData<HashMap<String, String>> getExif() {
        return exif;
    }

    void requestExif(String localPath) {
        if (loadingExif || exif.getValue() != null) {
            return;
        }
        loadingExif = true;
        addSingleDisposable(Single.fromCallable(() -> loadExifMeta(localPath)), data -> {
            loadingExif = false;
            exif.setValue(data);
        }, error -> {
            loadingExif = false;
            SLogs.e(PhotoFragment.TAG, "Failed to read photo metadata", error.getClass().getSimpleName());
        });
    }

    private HashMap<String, String> loadExifMeta(String localPath) throws IOException {
        HashMap<String, String> exifMap = new HashMap<>();
        ExifInterface exifInterface = new ExifInterface(localPath);
        if (!exifInterface.hasAttribute(ExifInterface.TAG_MODEL)) {
            return exifMap;
        }

        String cameraModel = exifInterface.getAttribute(ExifInterface.TAG_MODEL);
        if (!TextUtils.isEmpty(cameraModel)) exifMap.put("_model", cameraModel);

        String dateTime = exifInterface.getAttribute(ExifInterface.TAG_DATETIME);
        if (TextUtils.isEmpty(dateTime)) dateTime = exifInterface.getAttribute(ExifInterface.TAG_DATETIME_ORIGINAL);
        if (!TextUtils.isEmpty(dateTime)) exifMap.put("_datetime", dateTime);

        int width = exifInterface.getAttributeInt(ExifInterface.TAG_IMAGE_WIDTH, 0);
        int height = exifInterface.getAttributeInt(ExifInterface.TAG_IMAGE_LENGTH, 0);
        exifMap.put("_width_height", width + "x" + height);

        String colorSpace = exifInterface.getAttribute(ExifInterface.TAG_COLOR_SPACE);
        if (!TextUtils.isEmpty(colorSpace)) exifMap.put("_color_space", colorSpace);

        String focalLength = exifInterface.getAttribute(ExifInterface.TAG_FOCAL_LENGTH);
        if (!TextUtils.isEmpty(focalLength)) exifMap.put("_focal_length", focalLength);

        String apertureValue = exifInterface.getAttribute(ExifInterface.TAG_APERTURE_VALUE);
        if (!TextUtils.isEmpty(apertureValue)) exifMap.put("_aperture_value", apertureValue);

        String fNumber = exifInterface.getAttribute(ExifInterface.TAG_F_NUMBER);
        if (!TextUtils.isEmpty(fNumber)) {
            try {
                exifMap.put("_f_nubmer", String.format(Locale.getDefault(), "%.2f", Double.parseDouble(fNumber)));
            } catch (NumberFormatException ignored) {
            }
        }

        String exposureTime = exifInterface.getAttribute(ExifInterface.TAG_EXPOSURE_TIME);
        if (!TextUtils.isEmpty(exposureTime)) {
            try {
                double exposureValue = Double.parseDouble(exposureTime);
                String formatted = exposureValue < 1.0
                        ? "1/" + Math.round(1.0 / exposureValue)
                        : String.format(Locale.getDefault(), "%.2f sec", exposureValue);
                exifMap.put("_exposure_time", formatted);
            } catch (NumberFormatException ignored) {
            }
        }
        return exifMap;
    }

    public static class MotionPhotoParseResult {
        public final String localPath;
        public final int type;

        MotionPhotoParseResult(String localPath, int type) {
            this.localPath = localPath;
            this.type = type;
        }
    }

    static final class MotionPhotoClip {
        final File video;
        private final File image;
        private final int type;
        private final long imageSize;
        private final long modified;
        private final long videoSize;

        MotionPhotoClip(File image, int type, long imageSize, long modified, File video) {
            this.image = image;
            this.type = type;
            this.imageSize = imageSize;
            this.modified = modified;
            this.video = video;
            videoSize = video.length();
        }

        boolean matches(File source, int sourceType) {
            return type == sourceType && image.equals(source) && imageSize > 0
                    && source.length() == imageSize && source.lastModified() == modified
                    && videoSize > 0 && video.length() == videoSize;
        }

        void discard() {
            if (!video.delete() && video.exists()) {
                SLogs.e(PhotoFragment.TAG, "Unable to remove motion photo video");
            }
        }
    }

    // Native extraction may finish after the touch ends or Rx disposes the subscription.
    static final class MotionPhotoRequest {
        final String imagePath;
        private boolean cancelled;
        private boolean reused;
        private MotionPhotoClip clip;

        MotionPhotoRequest(String imagePath) {
            this.imagePath = imagePath;
        }

        synchronized boolean isCancelled() {
            return cancelled;
        }

        synchronized boolean isReused() {
            return reused;
        }

        synchronized void markReused() {
            if (!cancelled) {
                reused = true;
            }
        }

        synchronized void complete(MotionPhotoClip extracted) {
            if (cancelled) {
                extracted.discard();
            } else {
                clip = extracted;
            }
        }

        @Nullable
        synchronized MotionPhotoClip takeVideo() {
            MotionPhotoClip result = clip;
            clip = null;
            return result;
        }

        synchronized void cancel() {
            cancelled = true;
            if (clip != null) {
                clip.discard();
                clip = null;
            }
        }
    }

    private final MutableLiveData<FileProfileConfigModel> _fileProfileConfigLiveData = new MutableLiveData<>();

    public MutableLiveData<FileProfileConfigModel> getFileDetailLiveData() {
        return _fileProfileConfigLiveData;
    }

    private boolean loadingDetail;

    void getFileDetail(String repoId, String path) {
        if (loadingDetail || _fileProfileConfigLiveData.getValue() != null) {
            return;
        }
        loadingDetail = true;
        _fileDetailExceptionLiveData.setValue(null);
        addSingleDisposable(Objs.getLoadFileDetailSingle(repoId, path), model -> {
            loadingDetail = false;
            _fileProfileConfigLiveData.setValue(model);
        }, error -> {
            loadingDetail = false;
            _fileDetailExceptionLiveData.setValue(ExceptionUtils.parseByThrowable(error));
        });
    }

    // Each fragment owns one immutable photo. Recreated views observe the same result.
    void loadPhoto(String repoId, @Nullable String repoName, String fullPath, boolean retry) {
        if (loadingPhoto || (!retry && _downloadedUrlLiveData.getValue() != null)) {
            return;
        }
        loadingPhoto = true;
        getSeafExceptionLiveData().setValue(null);
        if (retry) {
            _downloadedUrlLiveData.setValue(null);
        }
        HttpIO http = HttpManager.getCurrentLoggedHttp();
        if (http == null) {
            loadingPhoto = false;
            getSeafExceptionLiveData().setValue(SeafException.NETWORK_EXCEPTION);
            return;
        }
        String account = http.getAccount().getSignature();
        Single<DirentModel> resolvedDirent = AppDatabase.getInstance().direntDao()
                .getListByFullPathForAccountAsync(repoId, fullPath, account)
                .flatMap(items -> {
                    DirentModel cached = items == null ? null : items.stream()
                            .filter(entry -> entry != null && account.equals(entry.related_account))
                            .findFirst()
                            .orElse(null);
                    if (cached != null) {
                        if (TextUtils.isEmpty(cached.repo_name) && !TextUtils.isEmpty(repoName)) {
                            cached.repo_name = repoName;
                        }
                        return Single.just(cached);
                    }
                    return http.execute(FileService.class)
                            .getFileDetail(repoId, fullPath)
                            .flatMap(detail -> {
                                if (!TextUtils.isEmpty(detail.error_msg)) {
                                    return Single.error(new SeafException(0, detail.error_msg));
                                }
                                Single<String> repoNameSingle = !TextUtils.isEmpty(repoName)
                                        ? Single.just(repoName)
                                        : resolveRepoName(account, repoId);
                                return repoNameSingle.flatMap(resolvedRepoName -> {
                                    DirentModel dirent = DirentModel.convertDetailModelToThis(
                                            detail, fullPath, repoId, resolvedRepoName);
                                    dirent.related_account = account;
                                    return AppDatabase.getInstance().direntDao()
                                            .insertAll(Collections.singletonList(dirent))
                                            .andThen(Single.just(dirent));
                                });
                            });
                });

        Single<File> photo = resolvedDirent.flatMap(item -> {
            File destination = DataManager.getLocalFileCachePath(http.getAccount(), repoId, item.repo_name, fullPath);
            if (!retry && destination.isFile()) {
                List<FileCacheStatusEntity> records = AppDatabase.getInstance().fileCacheStatusDAO()
                        .getByTargetPathSync(account, destination.getAbsolutePath());
                if (!records.isEmpty() && isCached(item, records.get(0), destination)) {
                    return Single.just(destination);
                }
            }
            return http.execute(FileService.class).getFileDownloadLinkAsync(repoId, fullPath, 1)
                    .flatMap(link -> download(http, item, destination, link.replace("\"", "")));
        });

        addSingleDisposable(photo, file -> {
            loadingPhoto = false;
            _downloadedUrlLiveData.setValue(file.getAbsolutePath());
        }, error -> {
            loadingPhoto = false;
            getSeafExceptionLiveData().setValue(getSeafExceptionByThrowable(error));
        });
    }

    private Single<String> resolveRepoName(String account, String repoId) {
        return AppDatabase.getInstance().repoDao().getRepoById(account, repoId)
                .flatMap(repos -> repos.isEmpty()
                        ? AppDatabase.getInstance().repoDao().getRepoById(repoId)
                        : Single.just(repos))
                .map(repos -> {
                    for (RepoModel repo : repos) {
                        if (repo != null && !TextUtils.isEmpty(repo.repo_name)) {
                            return repo.repo_name;
                        }
                    }
                    throw SeafException.NOT_FOUND_EXCEPTION;
                });
    }

    static boolean isCached(DirentModel item, FileCacheStatusEntity record, File destination) {
        long size = destination.length();
        return item.related_account != null && item.related_account.equals(record.related_account)
                && item.id != null && !item.id.isEmpty() && item.id.equals(record.file_id)
                && size > 0
                && (record.file_size <= 0 || size == record.file_size);
    }

    private Single<File> download(HttpIO http, DirentModel item, File destination, String link) {
        return Single.create(emitter -> {
            if (emitter.isDisposed()) {
                return;
            }
            Object commitLock = new Object();
            AtomicBoolean cancelled = new AtomicBoolean();
            Request request = new Request.Builder().url(link).build();
            Call call = http.getSafeClient().getOkClient().newCall(request);
            Runnable cancel = () -> {
                synchronized (commitLock) {
                    cancelled.set(true);
                }
                call.cancel();
            };
            emitter.setCancellable(cancel::run);
            if (emitter.isDisposed()) {
                cancel.run();
                return;
            }
            try (Response response = call.execute()) {
                ResponseBody body = response.body();
                if (!response.isSuccessful() || body == null) {
                    emitter.tryOnError(SeafException.NETWORK_EXCEPTION);
                    return;
                }
                long expected = expectedDownloadSize(body.contentLength());
                PhotoDownload.save(body.byteStream(), expected, destination, commitLock, cancelled::get,
                        checksum -> AppDatabase.getInstance().fileCacheStatusDAO()
                                .insert(getSaveEntity(item, destination, checksum)));
                emitter.onSuccess(destination);
            } catch (IOException e) {
                emitter.tryOnError(e);
            }
        });
    }

    // Only validate against an explicit response Content-Length; unknown lengths must not
    // reject a complete stream using a potentially stale cached directory item size.
    static long expectedDownloadSize(long contentLength) {
        return contentLength >= 0 ? contentLength : -1L;
    }

    private FileCacheStatusEntity getSaveEntity(DirentModel direntModel, File destinationFile, String checksum) {
        FileCacheStatusEntity entity = new FileCacheStatusEntity();
        entity.v = 2;//new version
        entity.repo_id = direntModel.repo_id;
        entity.repo_name = direntModel.repo_name;
        entity.related_account = direntModel.related_account;
        entity.file_id = direntModel.id;
        entity.full_path = direntModel.full_path;
        entity.target_path = destinationFile.getAbsolutePath();
        entity.setParent_path(Utils.getParentPath(entity.full_path));

        entity.file_name = direntModel.name;
        entity.file_size = destinationFile.length();
        entity.file_format = FileUtils.getFileExtension(entity.full_path);
        entity.file_md5 = checksum;
        entity.mime_type = MimeTypeMap.getSingleton().getMimeTypeFromExtension(entity.file_format);
        entity.created_at = System.currentTimeMillis();
        entity.modified_at = entity.created_at;

        entity.uid = entity.genUID();
        return entity;
    }

}
