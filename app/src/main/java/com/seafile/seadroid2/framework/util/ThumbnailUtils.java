package com.seafile.seadroid2.framework.util;

import android.net.Uri;
import android.text.TextUtils;

import androidx.annotation.Nullable;

import com.seafile.seadroid2.account.SupportAccountManager;
import com.seafile.seadroid2.framework.db.entities.DirentModel;
import com.seafile.seadroid2.framework.model.ServerInfo;

import java.util.function.Function;

public class ThumbnailUtils {
    private static final int DEFAULT_THUMBNAIL_SIZE = 256;
    private static final String NEW_THUMBNAIL_API_VERSION = "14.0.0";

    public static String convertThumbnailUrl(String serverUrl, DirentModel model) {
        if (model == null) {
            return null;
        }
        return convertThumbnailUrl(serverUrl, model.repo_id, model.getFullName());
    }

    /**
     * <p> < 14.0 : api2/repos/{repo_id}/thumbnail/ </p>
     * <p> >=14.0 : thumbnail/{repo_id}/{size}/{full_path} </p>
     */
    public static String convertThumbnailUrl(String serverUrl, String repoId, String fullPathName) {
        if (TextUtils.isEmpty(serverUrl) || TextUtils.isEmpty(repoId) || TextUtils.isEmpty(fullPathName)) {
            return null;
        }

        ServerInfo info = SupportAccountManager.getInstance().getCurrentServerInfo();
        return buildUrl(serverUrl, repoId, fullPathName, supportsNewThumbnailApi(info));
    }

    // Resolve the account's API version once for a single directory preview.
    public static Function<DirentModel, String> forPreview(String serverUrl, @Nullable ServerInfo info) {
        boolean modern = supportsNewThumbnailApi(info);
        return model -> {
            String path = model.getFullName();
            if (TextUtils.isEmpty(serverUrl) || TextUtils.isEmpty(model.repo_id) || TextUtils.isEmpty(path)) {
                return null;
            }
            return buildUrl(serverUrl, model.repo_id, path, modern);
        };
    }

    private static String buildUrl(String serverUrl, String repoId, String fullPathName, boolean modern) {
        if (!serverUrl.endsWith("/")) {
            serverUrl = serverUrl + "/";
        }

        String encodedPath = Uri.encode(fullPathName);
        return modern
                ? getNewThumbnailUrl(serverUrl, repoId, encodedPath)
                : getOldThumbnailUrl(serverUrl, repoId, encodedPath);
    }

    private static boolean supportsNewThumbnailApi(@Nullable ServerInfo serverInfo) {
        return serverInfo != null && Utils.compareVersion(serverInfo.getVersion(), NEW_THUMBNAIL_API_VERSION) >= 0;
    }

    private static String getOldThumbnailUrl(String serverUrl, String repoId, String encodedName) {
        return serverUrl + "api2/repos/" + repoId + "/thumbnail/?p=" + encodedName + "&size=" + ThumbnailUtils.DEFAULT_THUMBNAIL_SIZE;
    }

    private static String getNewThumbnailUrl(String serverUrl, String repoId, String encodedPath) {
        return serverUrl + "thumbnail/" + repoId + "/" + ThumbnailUtils.DEFAULT_THUMBNAIL_SIZE + "/" + encodedPath;
    }
}
