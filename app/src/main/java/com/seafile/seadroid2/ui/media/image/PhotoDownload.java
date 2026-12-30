package com.seafile.seadroid2.ui.media.image;

import java.io.File;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.InterruptedIOException;
import java.nio.file.Files;
import java.nio.file.StandardCopyOption;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.function.BooleanSupplier;

import okio.ByteString;

final class PhotoDownload {
    private static final int BUFFER_SIZE = 8192;

    private PhotoDownload() {
    }

    // The caller owns the response stream. Only publish a complete file to the cache.
    static String save(InputStream input, long expectedSize, File temp, File destination,
                       BooleanSupplier cancelled) throws IOException {
        try {
            MessageDigest digest = MessageDigest.getInstance("MD5");
            long size = 0;
            try (FileOutputStream output = new FileOutputStream(temp)) {
                byte[] buffer = new byte[BUFFER_SIZE];
                while (!cancelled.getAsBoolean()) {
                    int count = input.read(buffer);
                    if (count == -1) {
                        break;
                    }
                    output.write(buffer, 0, count);
                    digest.update(buffer, 0, count);
                    size += count;
                }
            }
            if (cancelled.getAsBoolean()) {
                throw new InterruptedIOException("Photo download cancelled");
            }
            if (size == 0 || (expectedSize >= 0 && size != expectedSize)) {
                throw new IOException("Incomplete photo download");
            }
            Files.move(temp.toPath(), destination.toPath(), StandardCopyOption.REPLACE_EXISTING);
            return ByteString.of(digest.digest()).hex();
        } catch (NoSuchAlgorithmException e) {
            throw new IOException("Cache checksum unavailable", e);
        } finally {
            Files.deleteIfExists(temp.toPath());
        }
    }
}
