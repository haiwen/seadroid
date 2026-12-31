package com.seafile.seadroid2.ui.media.image;

import androidx.annotation.Nullable;

import java.io.File;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.InterruptedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.function.BooleanSupplier;
import java.util.function.Consumer;

import okio.ByteString;

final class PhotoDownload {
    private static final int BUFFER_SIZE = 8192;

    private PhotoDownload() {
    }

    // The caller owns the response stream. Stage into a unique hidden file in destination's own
    // directory and publish atomically under commitLock so an existing cache file is never lost
    // on failure or replaced after cancellation.
    static String save(InputStream input, long expectedSize, File destination,
                       Object commitLock, BooleanSupplier cancelled,
                       @Nullable Consumer<String> onCommitted) throws IOException {
        File parentDir = destination.getParentFile();
        if (parentDir == null) {
            throw new IOException("Destination has no parent directory");
        }
        Files.createDirectories(parentDir.toPath());
        Path temp = Files.createTempFile(parentDir.toPath(), ".photo-", ".tmp");
        try {
            MessageDigest digest = MessageDigest.getInstance("MD5");
            long size = 0;
            try (FileOutputStream output = new FileOutputStream(temp.toFile())) {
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
            String checksum = ByteString.of(digest.digest()).hex();
            synchronized (commitLock) {
                if (cancelled.getAsBoolean()) {
                    throw new InterruptedIOException("Photo download cancelled");
                }
                Files.move(temp, destination.toPath(),
                        StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING);
                if (onCommitted != null) {
                    onCommitted.accept(checksum);
                }
            }
            return checksum;
        } catch (NoSuchAlgorithmException e) {
            throw new IOException("Cache checksum unavailable", e);
        } finally {
            Files.deleteIfExists(temp);
        }
    }
}
