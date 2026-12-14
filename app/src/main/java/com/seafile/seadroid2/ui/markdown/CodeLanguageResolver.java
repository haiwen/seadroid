package com.seafile.seadroid2.ui.markdown;

import androidx.annotation.Nullable;

import java.util.Collections;
import java.util.HashMap;
import java.util.Locale;
import java.util.Map;

/**
 * Maps source code file names/extensions to highlight.js language identifiers
 * included in the offline common bundle, and enforces the highlight size limit.
 */
public final class CodeLanguageResolver {

    /**
     * Source files larger than 512 KB fall back to streaming plain-text preview
     * to keep WebView rendering fast and memory usage bounded.
     */
    public static final long MAX_HIGHLIGHT_BYTES = 512L * 1024L;

    private static final Map<String, String> EXTENSION_TO_LANGUAGE;
    private static final Map<String, String> FILENAME_TO_LANGUAGE;

    static {
        Map<String, String> ext = new HashMap<>();
        // JVM
        ext.put("java", "java");
        ext.put("kt", "kotlin");
        ext.put("kts", "kotlin");
        ext.put("groovy", "java");
        ext.put("gradle", "java");

        // C / C++ / Objective-C / C#
        ext.put("c", "c");
        ext.put("h", "cpp");
        ext.put("hh", "cpp");
        ext.put("hpp", "cpp");
        ext.put("hxx", "cpp");
        ext.put("cc", "cpp");
        ext.put("cpp", "cpp");
        ext.put("cxx", "cpp");
        ext.put("m", "objectivec");
        ext.put("mm", "objectivec");
        ext.put("cs", "csharp");

        // Web
        ext.put("htm", "xml");
        ext.put("html", "xml");
        ext.put("xhtml", "xml");
        ext.put("xml", "xml");
        ext.put("xsd", "xml");
        ext.put("xsl", "xml");
        ext.put("xslt", "xml");
        ext.put("dtd", "xml");
        ext.put("svg", "xml");
        ext.put("vue", "xml");
        ext.put("svelte", "xml");
        ext.put("css", "css");
        ext.put("scss", "scss");
        ext.put("sass", "scss");
        ext.put("less", "less");
        ext.put("js", "javascript");
        ext.put("mjs", "javascript");
        ext.put("cjs", "javascript");
        ext.put("jsx", "javascript");
        ext.put("ts", "typescript");
        ext.put("tsx", "typescript");
        ext.put("json", "json");
        ext.put("json5", "json");
        ext.put("jsonc", "json");
        ext.put("graphql", "graphql");
        ext.put("gql", "graphql");

        // Scripting & systems
        ext.put("py", "python");
        ext.put("rb", "ruby");
        ext.put("php", "php");
        ext.put("pl", "perl");
        ext.put("pm", "perl");
        ext.put("lua", "lua");
        ext.put("r", "r");
        ext.put("sh", "bash");
        ext.put("bash", "bash");
        ext.put("zsh", "bash");
        ext.put("ksh", "bash");
        ext.put("go", "go");
        ext.put("rs", "rust");
        ext.put("swift", "swift");
        ext.put("vb", "vbnet");
        ext.put("wat", "wasm");
        ext.put("wast", "wasm");

        // Data / config / build / diff
        ext.put("sql", "sql");
        ext.put("plsql", "sql");
        ext.put("yml", "yaml");
        ext.put("yaml", "yaml");
        ext.put("ini", "ini");
        ext.put("cfg", "ini");
        ext.put("conf", "ini");
        ext.put("config", "ini");
        ext.put("properties", "ini");
        ext.put("toml", "ini");
        ext.put("env", "ini");
        ext.put("diff", "diff");
        ext.put("patch", "diff");
        ext.put("rej", "diff");
        ext.put("make", "makefile");
        ext.put("mk", "makefile");

        EXTENSION_TO_LANGUAGE = Collections.unmodifiableMap(ext);

        Map<String, String> names = new HashMap<>();
        names.put("makefile", "makefile");
        names.put("gnumakefile", "makefile");
        names.put("gemfile", "ruby");
        names.put("rakefile", "ruby");
        names.put("vagrantfile", "ruby");
        names.put("brewfile", "ruby");
        names.put("jenkinsfile", "java");
        names.put(".bashrc", "bash");
        names.put(".zshrc", "bash");
        names.put(".bash_profile", "bash");
        names.put(".profile", "bash");
        names.put(".editorconfig", "ini");
        names.put(".gitattributes", "ini");
        names.put(".gitmodules", "ini");
        FILENAME_TO_LANGUAGE = Collections.unmodifiableMap(names);
    }

    private CodeLanguageResolver() {
    }

    /**
     * Resolves a highlight.js language ID for the given file path or name,
     * or returns {@code null} when the file should be rendered as plain text.
     */
    @Nullable
    public static String resolveLanguage(@Nullable String fileNameOrPath) {
        if (fileNameOrPath == null) {
            return null;
        }
        String trimmed = fileNameOrPath.trim();
        if (trimmed.isEmpty()) {
            return null;
        }

        int slash = Math.max(trimmed.lastIndexOf('/'), trimmed.lastIndexOf('\\'));
        String fileName = (slash >= 0 ? trimmed.substring(slash + 1) : trimmed)
                .toLowerCase(Locale.ROOT);
        if (fileName.isEmpty()) {
            return null;
        }

        if (fileName.equals(".env") || fileName.startsWith(".env.")) {
            return "ini";
        }

        String byName = FILENAME_TO_LANGUAGE.get(fileName);
        if (byName != null) {
            return byName;
        }

        int dot = fileName.lastIndexOf('.');
        if (dot <= 0 || dot == fileName.length() - 1) {
            return null;
        }
        String ext = fileName.substring(dot + 1);
        return EXTENSION_TO_LANGUAGE.get(ext);
    }

    /**
     * Returns whether syntax-highlighted code preview should be used for a file
     * of the given name and byte size.
     */
    public static boolean shouldHighlight(@Nullable String fileNameOrPath, long fileSizeBytes) {
        if (fileSizeBytes < 0 || fileSizeBytes > MAX_HIGHLIGHT_BYTES) {
            return false;
        }
        return resolveLanguage(fileNameOrPath) != null;
    }
}
