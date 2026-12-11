package org.jdownloader.controlling.filter;

import java.io.DataInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.List;
import java.util.Locale;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.appwork.utils.ByteArrayUtils;
import org.appwork.utils.StringUtils;
import org.jdownloader.controlling.filter.FiletypeFilter.TypeMatchType;
import org.jdownloader.gui.IconKey;
import org.jdownloader.gui.translate._GUI;

import jd.plugins.LinkInfo;

public class CompiledFiletypeFilter {
    public static enum FILETYPE {
        AUDIO(CompiledFiletypeFilter.AudioExtensions.FLAC),
        ARCHIVE(CompiledFiletypeFilter.ArchiveExtensions.ZIP),
        VIDEO(CompiledFiletypeFilter.VideoExtensions.MP4),
        DOCUMENT(CompiledFiletypeFilter.DocumentExtensions.TXT),
        EXECUTABLE(CompiledFiletypeFilter.ExecutableExtensions.EXE),
        SUBTITLE(CompiledFiletypeFilter.SubtitleExtensions.SRT),
        HASH(CompiledFiletypeFilter.HashExtensions.MD5),
        IMAGE(CompiledFiletypeFilter.ImageExtensions.JPG),
        UNKNOWN(null);

        public final CompiledFiletypeExtension extension;

        private FILETYPE(CompiledFiletypeExtension extension) {
            this.extension = extension;
        }
    }

    private final Pattern[]                   list;
    private final ExtensionsFilterInterface[] filterInterfaces;
    private final TypeMatchType               matchType;

    public TypeMatchType getMatchType() {
        return matchType;
    }

    public static interface CompiledFiletypeExtension extends ExtensionsFilterInterface {
        public int matchesMimeType(final String mimeType);

        public String getExtensionFromMimeType(final String mimeType);

        public boolean isValidExtension(String extension);

        public String name();

        public boolean matchesMagic(final InputStream inputStream) throws IOException;
    }

    // https://www.htmlstrip.com/mime-file-type-checker
    public static interface ExtensionsFilterInterface {
        public Pattern compiledAllPattern();

        public String getDesc();

        public String getIconID();

        public Pattern getPattern();

        public String name();

        public boolean isSameExtensionGroup(ExtensionsFilterInterface extension);

        public FILETYPE getFILETYPE();

        public ExtensionsFilterInterface[] listSameGroup();

        public ExtensionsFilterInterface getSource();
    }

    private static List<CompiledFiletypeExtension> EXTENSIONSFILTERINTERFACES = init();

    private static List<CompiledFiletypeExtension> init() {
        final List<CompiledFiletypeExtension> ret = new ArrayList<CompiledFiletypeExtension>();
        ret.addAll(Arrays.asList(VideoExtensions.values()));
        ret.addAll(Arrays.asList(AudioExtensions.values()));
        ret.addAll(Arrays.asList(ExecutableExtensions.values()));
        ret.addAll(Arrays.asList(HashExtensions.values()));
        ret.addAll(Arrays.asList(DocumentExtensions.values()));
        ret.addAll(Arrays.asList(ImageExtensions.values()));
        ret.addAll(Arrays.asList(SubtitleExtensions.values()));
        ret.addAll(Arrays.asList(ArchiveExtensions.values()));
        return ret;
    }

    public static CompiledFiletypeExtension getExtensionsFilterInterface(String fileExtension) {
        if (fileExtension == null) {
            return null;
        }
        /* Correct given file-extension if it starts with dot. */
        if (fileExtension.startsWith(".")) {
            fileExtension = fileExtension.substring(1);
        }
        for (final CompiledFiletypeExtension extension : EXTENSIONSFILTERINTERFACES) {
            final Pattern pattern = extension.getPattern();
            if (pattern != null && pattern.matcher(fileExtension).matches()) {
                return extension;
            }
        }
        return null;
    }

    public static List<CompiledFiletypeExtension> getByMimeType(final String mimeType) {
        if (mimeType == null) {
            return null;
        }
        final List<CompiledFiletypeExtension> retMatches = new ArrayList<CompiledFiletypeExtension>();
        final List<CompiledFiletypeExtension> retContains = new ArrayList<CompiledFiletypeExtension>();
        for (final CompiledFiletypeExtension extension : EXTENSIONSFILTERINTERFACES) {
            final int matches = extension.matchesMimeType(mimeType);
            if (matches > 0) {
                retMatches.add(extension);
            } else if (matches < 0) {
                retContains.add(extension);
            }
        }
        final List<CompiledFiletypeExtension> ret;
        if (retMatches.size() > 0) {
            ret = retMatches;
        } else {
            ret = retContains;
        }
        Collections.sort(ret, new Comparator<CompiledFiletypeExtension>() {
            private int compare(int x, int y) {
                return (x < y) ? -1 : ((x == y) ? 0 : 1);
            }

            @Override
            public int compare(CompiledFiletypeExtension o1, CompiledFiletypeExtension o2) {
                return compare(Math.abs(o1.matchesMimeType(mimeType)), Math.abs(o2.matchesMimeType(mimeType)));
            }
        });
        return ret;
    }

    public static enum HashExtensions implements CompiledFiletypeExtension {
        SFV,
        MD5,
        SHA,
        SHA256,
        SHA512,
        PAR2("(vol\\d+\\.par2|vol\\d+\\+\\d+\\.par2|par2)"),
        PAR("(p\\d+|par)");

        private final Pattern  pattern;
        private static Pattern allPattern;

        public Pattern getPattern() {
            return pattern;
        }

        public ExtensionsFilterInterface getSource() {
            return this;
        }

        private HashExtensions() {
            pattern = Pattern.compile(name(), Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        private HashExtensions(String id) {
            this.pattern = Pattern.compile(id, Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        public String getDesc() {
            return _GUI.T.FilterRuleDialog_createTypeFilter_mime_checksums();
        }

        public String getIconID() {
            return IconKey.ICON_HASHSUM;
        }

        public boolean isValidExtension(String extension) {
            return CompiledFiletypeFilter.isValidExtension(extension, this);
        }

        public Pattern compiledAllPattern() {
            if (allPattern == null) {
                allPattern = compileAllPattern(HashExtensions.values());
            }
            return allPattern;
        }

        @Override
        public boolean isSameExtensionGroup(ExtensionsFilterInterface extension) {
            return extension != null && extension instanceof HashExtensions;
        }

        @Override
        public ExtensionsFilterInterface[] listSameGroup() {
            return values();
        }

        @Override
        public int matchesMimeType(String mimeType) {
            return 0;
        }

        @Override
        public String getExtensionFromMimeType(String mimeType) {
            return CompiledFiletypeFilter.getExtensionFromMimeType(mimeType, this);
        }

        @Override
        public boolean matchesMagic(InputStream inputStream) throws IOException {
            return false;
        }

        @Override
        public FILETYPE getFILETYPE() {
            return FILETYPE.HASH;
        }
    }

    public static enum ExecutableExtensions implements CompiledFiletypeExtension {
        BAT,
        EXE,
        MSI,
        JAR,
        VBS,
        APK,
        APP,
        BIN,
        RUN,
        PS1,
        CMD;

        private final Pattern  pattern;
        private static Pattern allPattern;

        public Pattern getPattern() {
            return pattern;
        }

        public ExtensionsFilterInterface getSource() {
            return this;
        }

        private ExecutableExtensions() {
            pattern = Pattern.compile(name(), Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        private ExecutableExtensions(String id) {
            this.pattern = Pattern.compile(id, Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        public String getDesc() {
            return _GUI.T.FilterRuleDialog_createTypeFilter_mime_executable();
        }

        public String getIconID() {
            return IconKey.ICON_DESKTOP;
        }

        public Pattern compiledAllPattern() {
            if (allPattern == null) {
                allPattern = compileAllPattern(ExecutableExtensions.values());
            }
            return allPattern;
        }

        @Override
        public boolean isSameExtensionGroup(ExtensionsFilterInterface extension) {
            return extension != null && extension instanceof ExecutableExtensions;
        }

        public boolean isValidExtension(String extension) {
            return CompiledFiletypeFilter.isValidExtension(extension, this);
        }

        @Override
        public ExtensionsFilterInterface[] listSameGroup() {
            return values();
        }

        @Override
        public int matchesMimeType(String mimeType) {
            return 0;
        }

        @Override
        public String getExtensionFromMimeType(String mimeType) {
            return CompiledFiletypeFilter.getExtensionFromMimeType(mimeType, this);
        }

        @Override
        public boolean matchesMagic(InputStream inputStream) throws IOException {
            return false;
        }

        @Override
        public FILETYPE getFILETYPE() {
            return FILETYPE.EXECUTABLE;
        }
    }

    public static enum SubtitleExtensions implements CompiledFiletypeExtension {
        SRT, // SubRip
        SSF, // Structured Subtitle Format
        SSA, // SubStation Alpha
        ASS, // SubStation Alpha
        IDX, // VobSub
        TTXT, // MPEG-4 Timed Text
        TTML, // Timed Text Markup Language
        SMI, // SAMI
        VTT {
            private final Pattern pattern = Pattern.compile("(?i)text/vtt");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        }, // WebVTT
        SUB;// VobSub

        private final Pattern  pattern;
        private static Pattern allPattern;

        public Pattern getPattern() {
            return pattern;
        }

        public ExtensionsFilterInterface getSource() {
            return this;
        }

        private SubtitleExtensions() {
            pattern = Pattern.compile(name(), Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        private SubtitleExtensions(String id) {
            this.pattern = Pattern.compile(id, Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        public String getDesc() {
            return _GUI.T.FilterRuleDialog_createTypeFilter_mime_subtitle();
        }

        public String getIconID() {
            return IconKey.ICON_LANGUAGE;
        }

        public Pattern compiledAllPattern() {
            if (allPattern == null) {
                allPattern = compileAllPattern(SubtitleExtensions.values());
            }
            return allPattern;
        }

        public boolean isValidExtension(String extension) {
            return CompiledFiletypeFilter.isValidExtension(extension, this);
        }

        @Override
        public boolean isSameExtensionGroup(ExtensionsFilterInterface extension) {
            return extension != null && extension instanceof SubtitleExtensions;
        }

        @Override
        public ExtensionsFilterInterface[] listSameGroup() {
            return values();
        }

        @Override
        public int matchesMimeType(String mimeType) {
            return 0;
        }

        @Override
        public String getExtensionFromMimeType(String mimeType) {
            return CompiledFiletypeFilter.getExtensionFromMimeType(mimeType, this);
        }

        @Override
        public boolean matchesMagic(InputStream inputStream) throws IOException {
            return false;
        }

        @Override
        public FILETYPE getFILETYPE() {
            return FILETYPE.SUBTITLE;
        }
    }

    public static enum DocumentExtensions implements CompiledFiletypeExtension {
        CSS {
            private final Pattern pattern = Pattern.compile("(?i)text/css");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        TXT {
            private final Pattern pattern = Pattern.compile("(?i)text/plain");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        LOG,
        HTML("(html?)") {
            private final Pattern pattern = Pattern.compile("(?i)text/html");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        PHP,
        JSP,
        JAVA,
        JS {
            private final Pattern pattern = Pattern.compile("(?i)text/javascript");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        JSON {
            private final Pattern pattern = Pattern.compile("(?i)application/json");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        DIZ,
        DOC {
            private final Pattern pattern = Pattern.compile("(?i)application/msword");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        DOCX {
            private final Pattern pattern = Pattern.compile("(?i)application/vnd.openxmlformats-officedocument.wordprocessingml.document");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        DOCM {
            private final Pattern pattern = Pattern.compile("(?i)application/vnd.ms-word.document.macroEnabled.12");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }

            public boolean isValidExtension(String extension) {
                return super.isValidExtension(extension) || CompiledFiletypeFilter.isValidExtension(extension, DOC);
            }
        },
        DOT {
            private final Pattern pattern = Pattern.compile("(?i)application/msword");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        DOTX {
            private final Pattern pattern = Pattern.compile("(?i)application/vnd.openxmlformats-officedocument.wordprocessingml.template");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }

            public boolean isValidExtension(String extension) {
                return super.isValidExtension(extension) || CompiledFiletypeFilter.isValidExtension(extension, DOC);
            }
        },
        DOCT {
            private final Pattern pattern = Pattern.compile("(?i)application/vnd.ms-word.template.macroEnabled.12");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        EPUB {
            private final Pattern pattern = Pattern.compile("(?i)application/epub+zip");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        PDB,
        README,
        MOBI("mobi|prc"),
        XML {
            private final Pattern pattern = Pattern.compile("(?i)(text/xml|application/xml)");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        XLSX {
            private final Pattern pattern = Pattern.compile("(?i)application/vnd.openxmlformats-officedocument.spreadsheetml.sheet");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        XLTX {
            private final Pattern pattern = Pattern.compile("(?i)application/vnd.openxmlformats-officedocument.spreadsheetml.template");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        XLS {
            private final Pattern pattern = Pattern.compile("(?i)application/vnd.ms-excel");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        XLSM {
            private final Pattern pattern = Pattern.compile("(?i)application/vnd.ms-excel.sheet.macroEnabled.12");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        XLT {
            private final Pattern pattern = Pattern.compile("(?i)application/vnd.ms-excel");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        XLTM {
            private final Pattern pattern = Pattern.compile("(?i)application/vnd.ms-excel.template.macroEnabled.12");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        XLA {
            private final Pattern pattern = Pattern.compile("(?i)application/vnd.ms-excel");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        XLAM {
            private final Pattern pattern = Pattern.compile("(?i)application/vnd.ms-excel.addin.macroEnabled.12");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        XLSB {
            private final Pattern pattern = Pattern.compile("(?i)application/vnd.ms-excel.sheet.binary.macroEnabled.12");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        CHM,
        CSV,
        RTF,
        PDF {
            private final Pattern pattern = Pattern.compile("(?i)application/pdf");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        NFO,
        USF;

        private final Pattern  pattern;
        private static Pattern allPattern;

        public Pattern getPattern() {
            return pattern;
        }

        public ExtensionsFilterInterface getSource() {
            return this;
        }

        private DocumentExtensions() {
            pattern = Pattern.compile(name(), Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        private DocumentExtensions(String id) {
            this.pattern = Pattern.compile(id, Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        public String getDesc() {
            return _GUI.T.FilterRuleDialog_createTypeFilter_mime_document();
        }

        public String getIconID() {
            return IconKey.ICON_TEXT;
        }

        public boolean isValidExtension(String extension) {
            return CompiledFiletypeFilter.isValidExtension(extension, this);
        }

        public Pattern compiledAllPattern() {
            if (allPattern == null) {
                allPattern = compileAllPattern(DocumentExtensions.values());
            }
            return allPattern;
        }

        @Override
        public boolean isSameExtensionGroup(ExtensionsFilterInterface extension) {
            return extension != null && extension instanceof DocumentExtensions;
        }

        @Override
        public ExtensionsFilterInterface[] listSameGroup() {
            return values();
        }

        @Override
        public int matchesMimeType(String mimeType) {
            return 0;
        }

        @Override
        public String getExtensionFromMimeType(String mimeType) {
            return CompiledFiletypeFilter.getExtensionFromMimeType(mimeType, this);
        }

        @Override
        public boolean matchesMagic(InputStream inputStream) throws IOException {
            return false;
        }

        @Override
        public FILETYPE getFILETYPE() {
            return FILETYPE.DOCUMENT;
        }
    }

    private static String getExtensionFromMimeType(String mimeType, CompiledFiletypeExtension fileTypeExtension) {
        return fileTypeExtension.matchesMimeType(mimeType) > 0 ? fileTypeExtension.name().toLowerCase(Locale.ENGLISH) : null;
    }

    private static Boolean isValidExtension(String extension, CompiledFiletypeExtension fileTypeExtension) {
        if (extension != null) {
            return fileTypeExtension.getPattern().matcher(extension).matches();
        } else {
            return null;
        }
    }

    public static enum AudioExtensions implements CompiledFiletypeExtension {
        DTSHD {
            private final Pattern pattern = Pattern.compile("(?i)audio/vnd\\.dts\\.hd");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        DTS {
            private final Pattern pattern = Pattern.compile("(?i)audio/vnd\\.dts");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        AC3,
        MP3 {
            private final Pattern pattern = Pattern.compile("(?i)audio/(mpeg|mp3)");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        MO3, // proprietary format developed by "Un4seen Developments": https://www.un4seen.com/mo3.html
        WMA {
            private final Pattern pattern = Pattern.compile("(?i)audio/x-ms-wma");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        AAC {
            private final Pattern pattern = Pattern.compile("(?i)audio/(x-)?aac");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        WAV {
            private final Pattern pattern = Pattern.compile("(?i)audio/wav");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        FLAC {
            private final Pattern pattern = Pattern.compile("(?i)audio/(x-)?flac");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        MID,
        MOD,
        OGG {
            private final Pattern pattern = Pattern.compile("(?i)audio/ogg");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }

            public boolean isValidExtension(String extension) {
                return super.isValidExtension(extension) || CompiledFiletypeFilter.isValidExtension(extension, OGA);
            }
        },
        OGA {
            // ogg audio media
            private final Pattern pattern = Pattern.compile("(?i)audio/ogg");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }

            public boolean isValidExtension(String extension) {
                return super.isValidExtension(extension) || CompiledFiletypeFilter.isValidExtension(extension, OGG);
            }
        },
        OPUS {
            private final Pattern pattern = Pattern.compile("(?i)audio/opus");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        S3M,
        FourMP("4MP"),
        AIF,
        AIFF,
        AU,
        M3U,
        M4a {
            // mpeg 4 audio, eg aac
            private final Pattern pattern = Pattern.compile("(?i)audio/(mp4|x-m4a)");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        M4b, // mpeg 4 audiobook
        M4s, // MPEG-DASH segment
        M4P,
        MKA,
        MP1,
        MP2,
        MPA,
        MIDI("midi?"),
        MMP("mmpz?"), // https://docs.lmms.io/user-manual/getting-started/settings#misc
        OMG,
        OMF,
        SND,
        SPX, // Speex
        NSF;// NES Sound Format, https://wiki.nesdev.com/w/index.php/NSF

        private final Pattern  pattern;
        private static Pattern allPattern;

        public Pattern getPattern() {
            return pattern;
        }

        public ExtensionsFilterInterface getSource() {
            return this;
        }

        private AudioExtensions() {
            pattern = Pattern.compile(name(), Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        private AudioExtensions(String id) {
            this.pattern = Pattern.compile(id, Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        public String getDesc() {
            return _GUI.T.FilterRuleDialog_createTypeFilter_mime_audio();
        }

        public String getIconID() {
            return IconKey.ICON_AUDIO;
        }

        public boolean isValidExtension(String extension) {
            return CompiledFiletypeFilter.isValidExtension(extension, this);
        }

        public Pattern compiledAllPattern() {
            if (allPattern == null) {
                allPattern = compileAllPattern(AudioExtensions.values());
            }
            return allPattern;
        }

        @Override
        public boolean isSameExtensionGroup(ExtensionsFilterInterface extension) {
            return extension != null && extension instanceof AudioExtensions;
        }

        @Override
        public ExtensionsFilterInterface[] listSameGroup() {
            return values();
        }

        @Override
        public int matchesMimeType(String mimeType) {
            return 0;
        }

        @Override
        public String getExtensionFromMimeType(String mimeType) {
            return CompiledFiletypeFilter.getExtensionFromMimeType(mimeType, this);
        }

        @Override
        public boolean matchesMagic(InputStream inputStream) throws IOException {
            return false;
        }

        @Override
        public FILETYPE getFILETYPE() {
            return FILETYPE.AUDIO;
        }
    }

    public static enum VideoExtensions implements CompiledFiletypeExtension {
        ThreeGP("3GP") {
            private final Pattern pattern = Pattern.compile("(?i)(video|audio)/3gpp");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }

            @Override
            public String getExtensionFromMimeType(String mimeType) {
                return matchesMimeType(mimeType) > 0 ? "3gp" : null;
            }
        },
        ASF,
        AVI,
        DIVX,
        XVID,
        FLV,
        MP4 {
            private final Pattern pattern = Pattern.compile("(?i)video/mp4");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        H264,
        H265,
        M2TS("m2ts|m2t|mts"),
        MP2T("tsv|tsa|ts"),
        M4U,
        M4V,
        MOV,
        MKV,
        MPEG,
        MPEG4,
        MPG,
        OGM,
        OGV,
        VOB,
        WMV {
            private final Pattern pattern = Pattern.compile("(?i)video/x-ms-wmv");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        GP3,
        WEBM {
            private final Pattern pattern = Pattern.compile("(?i)video/webm");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        APNG {
            private final Pattern pattern = Pattern.compile("(?i)image/apng");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        };

        private final Pattern  pattern;
        private static Pattern allPattern;

        private VideoExtensions() {
            pattern = Pattern.compile(name(), Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        public Pattern getPattern() {
            return pattern;
        }

        public ExtensionsFilterInterface getSource() {
            return this;
        }

        @Override
        public boolean isSameExtensionGroup(ExtensionsFilterInterface extension) {
            return extension != null && extension instanceof VideoExtensions;
        }

        public boolean isValidExtension(String extension) {
            return CompiledFiletypeFilter.isValidExtension(extension, this);
        }

        private VideoExtensions(String id) {
            this.pattern = Pattern.compile(id, Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        public String getDesc() {
            return _GUI.T.FilterRuleDialog_createTypeFilter_mime_video();
        }

        public Pattern compiledAllPattern() {
            if (allPattern == null) {
                allPattern = compileAllPattern(VideoExtensions.values());
            }
            return allPattern;
        }

        public String getIconID() {
            return IconKey.ICON_VIDEO;
        }

        @Override
        public ExtensionsFilterInterface[] listSameGroup() {
            return values();
        }

        @Override
        public int matchesMimeType(String mimeType) {
            return 0;
        }

        @Override
        public String getExtensionFromMimeType(String mimeType) {
            return CompiledFiletypeFilter.getExtensionFromMimeType(mimeType, this);
        }

        @Override
        public boolean matchesMagic(InputStream inputStream) throws IOException {
            return false;
        }

        @Override
        public FILETYPE getFILETYPE() {
            return FILETYPE.VIDEO;
        }
    }

    private static Pattern compileAllPattern(ExtensionsFilterInterface[] filters) {
        final StringBuilder sb = new StringBuilder();
        sb.append("(");
        boolean or = false;
        for (ExtensionsFilterInterface value : filters) {
            if (or) {
                sb.append("|");
            }
            final Pattern pattern = value.getPattern();
            if (pattern != null) {
                sb.append(pattern);
            }
            or = true;
        }
        sb.append(")");
        return Pattern.compile(sb.toString(), Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
    }

    public static enum ArchiveExtensions implements CompiledFiletypeExtension {
        REV,
        RAR {
            private final Pattern pattern = Pattern.compile("(?i)application/x-rar-compressed");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }

            @Override
            public String getExtensionFromMimeType(String mimeType) {
                return matchesMimeType(mimeType) > 0 ? "rar" : null;
            }
        },
        ZIP {
            private final Pattern pattern = Pattern.compile("(?i)application/zip");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        R_NUM("[r-z]\\d{2}"),
        MultiZip("z\\d{1,4}"),
        ACE("(ace|c\\d{2,4})") {
            private final Pattern pattern = Pattern.compile("(?i)application/x-ace-compressed");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }

            @Override
            public String getExtensionFromMimeType(String mimeType) {
                return matchesMimeType(mimeType) > 0 ? "ace" : null;
            }
        },
        TAR {
            private final Pattern pattern = Pattern.compile("(?i)application/x-tar");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        GZ {
            private final Pattern pattern = Pattern.compile("(?i)application/gzip");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        AR,
        BZ {
            private final Pattern pattern = Pattern.compile("(?i)application/x-bzip");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        BZ2 {
            private final Pattern pattern = Pattern.compile("(?i)application/x-bzip2");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        ARJ,
        CPIO,
        SevenZ("(7z|7zip)") {
            private final Pattern pattern = Pattern.compile("(?i)application/x-7z-compressed");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }

            @Override
            public String getExtensionFromMimeType(String mimeType) {
                return matchesMimeType(mimeType) > 0 ? "7z" : null;
            }
        },
        S7Z,
        DMG,
        SFX,
        XZ {
            private final Pattern pattern = Pattern.compile("(?i)application/x-xz");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        TXZ, // tar.xz
        TGZ, // tar.gz
        LZH,
        LHA,
        AA("[a-z]{2}");

        private final Pattern  pattern;
        private static Pattern allPattern;

        public Pattern getPattern() {
            return pattern;
        }

        public ExtensionsFilterInterface getSource() {
            return this;
        }

        private ArchiveExtensions() {
            pattern = Pattern.compile(name(), Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        private ArchiveExtensions(String id) {
            this.pattern = Pattern.compile(id, Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        public boolean isValidExtension(String extension) {
            return CompiledFiletypeFilter.isValidExtension(extension, this);
        }

        public String getDesc() {
            return _GUI.T.FilterRuleDialog_createTypeFilter_mime_archives();
        }

        public Pattern compiledAllPattern() {
            if (allPattern == null) {
                allPattern = compileAllPattern(ArchiveExtensions.values());
            }
            return allPattern;
        }

        @Override
        public ExtensionsFilterInterface[] listSameGroup() {
            return values();
        }

        @Override
        public boolean isSameExtensionGroup(ExtensionsFilterInterface extension) {
            return extension != null && extension instanceof ArchiveExtensions;
        }

        public String getIconID() {
            return IconKey.ICON_EXTRACT;
        }

        @Override
        public int matchesMimeType(String mimeType) {
            return 0;
        }

        @Override
        public String getExtensionFromMimeType(String mimeType) {
            return CompiledFiletypeFilter.getExtensionFromMimeType(mimeType, this);
        }

        @Override
        public boolean matchesMagic(InputStream inputStream) throws IOException {
            return false;
        }

        @Override
        public FILETYPE getFILETYPE() {
            return FILETYPE.ARCHIVE;
        }
    }

    public static enum ImageExtensions implements CompiledFiletypeExtension {
        JXL {
            private final Pattern pattern = Pattern.compile("(?i)image/jxl");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        JPG("(jpe|jpe?g|jfif)") {
            public boolean matchesMagic(InputStream inputStream) throws IOException {
                final byte[] read = new byte[3];
                new DataInputStream(inputStream).readFully(read);
                return ByteArrayUtils.contains(read, new byte[] { (byte) 0xff, (byte) 0xd8, (byte) 0xff });
            }

            private final Pattern pattern = Pattern.compile("(?i)image/jpe?g");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        JP2("(jp2|j2k|jpf|jpg2|jpx|jpm|mj2|mjp2)"),
        AVIF {
            private final Pattern pattern = Pattern.compile("(?i)image/avif");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        GIF {
            public boolean matchesMagic(InputStream inputStream) throws IOException {
                final byte[] read = new byte[6];
                new DataInputStream(inputStream).readFully(read);
                return ByteArrayUtils.contains(read, new byte[] { 0x47, 0x49, 0x46, 0x38, 0x37, 0x61 }) || ByteArrayUtils.contains(read, new byte[] { 0x47, 0x49, 0x46, 0x38, 0x39, 0x61 });
            }

            private final Pattern pattern = Pattern.compile("(?i)image/gif");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        DNG {
            private final Pattern pattern = Pattern.compile("(?i)image/(dng|(?:x-)?raw-adobe|(?:x-)?adobe-dng)");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        GPR,
        EPS {
            private final Pattern pattern = Pattern.compile("(?i)application/postscript");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        PNG {
            @Override
            public boolean matchesMagic(InputStream inputStream) throws IOException {
                final byte[] read = new byte[4];
                new DataInputStream(inputStream).readFully(read);
                return ByteArrayUtils.contains(read, new byte[] { (byte) 0x89, 0x50, 0x4e, 0x47 });
            }

            private final Pattern pattern = Pattern.compile("(?i)image/png");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        BMP {
            private final Pattern pattern = Pattern.compile("(?i)image/(bmp|x-bmp)");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        TIFF("tiff?") {
            private final Pattern pattern = Pattern.compile("(?i)image/tiff");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        RAW,
        SVG {
            @Override
            public boolean matchesMagic(InputStream inputStream) throws IOException {
                final byte[] read = new byte[4];
                new DataInputStream(inputStream).readFully(read);
                return ByteArrayUtils.contains(read, new byte[] { 0x3c, 0x73, 0x76, 0x67 });
            }

            private final Pattern pattern = Pattern.compile("(?i)image/svg\\+xml");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        ICO {
            public boolean matchesMagic(InputStream inputStream) throws IOException {
                final byte[] read = new byte[4];
                new DataInputStream(inputStream).readFully(read);
                return ByteArrayUtils.contains(read, new byte[] { 0x00, 0x00, 0x01, 0x00 });
            }

            private final Pattern pattern = Pattern.compile("(?i)image/x-icon");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        CUR,
        CR2 {
            private final Pattern pattern = Pattern.compile("(?i)image/((?:x-)?canon-cr2|cr2)");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        CR3 {
            private final Pattern pattern = Pattern.compile("(?i)image/((?:x-)?canon-cr3|cr3)");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        WEBP {
            private final Pattern pattern = Pattern.compile("(?i)image/webp");

            @Override
            public int matchesMimeType(String mimeType) {
                return CompiledFiletypeFilter.matchesMimeType(pattern, mimeType);
            }
        },
        MVIEW;

        private final Pattern  pattern;
        private static Pattern allPattern;

        public Pattern getPattern() {
            return pattern;
        }

        private ImageExtensions() {
            pattern = Pattern.compile(name(), Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        private ImageExtensions(String id) {
            this.pattern = Pattern.compile(id, Pattern.DOTALL | Pattern.CASE_INSENSITIVE);
        }

        public String getDesc() {
            return _GUI.T.FilterRuleDialog_createTypeFilter_mime_images();
        }

        public ExtensionsFilterInterface getSource() {
            return this;
        }

        public boolean isValidExtension(String extension) {
            return CompiledFiletypeFilter.isValidExtension(extension, this);
        }

        public Pattern compiledAllPattern() {
            if (allPattern == null) {
                allPattern = compileAllPattern(ImageExtensions.values());
            }
            return allPattern;
        }

        @Override
        public ExtensionsFilterInterface[] listSameGroup() {
            return values();
        }

        @Override
        public boolean isSameExtensionGroup(ExtensionsFilterInterface extension) {
            return extension != null && extension instanceof ImageExtensions;
        }

        public String getIconID() {
            return IconKey.ICON_IMAGE;
        }

        @Override
        public int matchesMimeType(String mimeType) {
            return 0;
        }

        @Override
        public String getExtensionFromMimeType(String mimeType) {
            return CompiledFiletypeFilter.getExtensionFromMimeType(mimeType, this);
        }

        @Override
        public boolean matchesMagic(InputStream inputStream) throws IOException {
            return false;
        }

        @Override
        public FILETYPE getFILETYPE() {
            return FILETYPE.IMAGE;
        }
    }

    protected static int matchesMimeType(Pattern pattern, String mimeType) {
        final Matcher matcher = pattern.matcher(mimeType);
        if (!matcher.find()) {
            final Matcher contains = Pattern.compile(Pattern.quote(mimeType), Pattern.CASE_INSENSITIVE).matcher(pattern.pattern());
            if (!contains.find()) {
                return 0;
            } else {
                return -(contains.end() - contains.start());
            }
        } else {
            return matcher.end() - matcher.start();
        }
    }

    public CompiledFiletypeFilter(FiletypeFilter filetypeFilter) {
        final List<Pattern> list = new ArrayList<Pattern>();
        final List<ExtensionsFilterInterface> filterInterfaces = new ArrayList<ExtensionsFilterInterface>();
        if (filetypeFilter.isArchivesEnabled()) {
            filterInterfaces.add(ArchiveExtensions.ACE);
        }
        if (filetypeFilter.isHashEnabled()) {
            filterInterfaces.add(HashExtensions.MD5);
        }
        if (filetypeFilter.isAudioFilesEnabled()) {
            filterInterfaces.add(AudioExtensions.AAC);
        }
        if (filetypeFilter.isImagesEnabled()) {
            filterInterfaces.add(ImageExtensions.BMP);
        }
        if (filetypeFilter.isVideoFilesEnabled()) {
            filterInterfaces.add(VideoExtensions.ASF);
        }
        if (filetypeFilter.isDocFilesEnabled()) {
            filterInterfaces.add(DocumentExtensions.TXT);
        }
        if (filetypeFilter.isSubFilesEnabled()) {
            filterInterfaces.add(SubtitleExtensions.SRT);
        }
        if (filetypeFilter.isExeFilesEnabled()) {
            filterInterfaces.add(ExecutableExtensions.EXE);
        }
        matchType = filetypeFilter.getMatchType();
        try {
            if (filetypeFilter.getCustoms() != null) {
                if (filetypeFilter.isUseRegex()) {
                    list.add(Pattern.compile(filetypeFilter.getCustoms(), Pattern.DOTALL | Pattern.CASE_INSENSITIVE));
                } else {
                    for (String s : filetypeFilter.getCustoms().split("\\,")) {
                        list.add(LinkgrabberFilterRuleWrapper.createPattern(s, false, RuleWrapper.AUTO_PATTERN_MODE.MATCHES));
                    }
                }
            }
        } catch (final Throwable e) {
            /* custom regex may contain errors */
            org.appwork.utils.logging2.extmanager.LoggerFactory.getDefaultLogger().log(e);
        }
        this.list = list.toArray(new Pattern[list.size()]);
        this.filterInterfaces = filterInterfaces.toArray(new ExtensionsFilterInterface[filterInterfaces.size()]);
    }

    public boolean matches(final String extension, final LinkInfo linkInfo) {
        final ExtensionsFilterInterface linkExtension = linkInfo.getExtension();
        final String ext = StringUtils.isNotEmpty(extension) ? extension : linkExtension.name();
        boolean matches = false;
        search: {
            for (final ExtensionsFilterInterface enabledGroup : this.filterInterfaces) {
                if (linkExtension.isSameExtensionGroup(enabledGroup)) {
                    /* fast path: linkInfo already resolved its extension to this enabled group */
                    matches = true;
                    break search;
                }
                /* fallback: match the raw extension string against every pattern of the enabled group */
                for (final ExtensionsFilterInterface groupMember : enabledGroup.listSameGroup()) {
                    final Pattern pattern = groupMember.getPattern();
                    if (pattern == null) {
                        continue;
                    }
                    try {
                        if (pattern.matcher(ext).matches()) {
                            matches = true;
                            break search;
                        }
                    } catch (Throwable e) {
                        e.printStackTrace();
                    }
                }
            }
            /* none of the enabled groups matched -> check for the custom/regex patterns */
            for (final Pattern pattern : this.list) {
                if (pattern == null) {
                    continue;
                }
                try {
                    if (pattern.matcher(ext).matches()) {
                        matches = true;
                        break search;
                    }
                } catch (Throwable e) {
                    e.printStackTrace();
                }
            }
        }
        /* Evaluate result based on selected condition */
        switch (matchType) {
        case IS:
            return matches;
        case IS_NOT:
            return !matches;
        default:
            return false;
        }
    }

    public Pattern[] getList() {
        final List<Pattern> ret = new ArrayList<Pattern>();
        ret.addAll(Arrays.asList(this.list));
        for (final ExtensionsFilterInterface filterInterfaces : this.filterInterfaces) {
            for (final ExtensionsFilterInterface filterInterface : filterInterfaces.listSameGroup()) {
                final Pattern pattern = filterInterface.getPattern();
                if (pattern != null) {
                    ret.add(pattern);
                }
            }
        }
        return ret.toArray(new Pattern[ret.size()]);
    }
}
