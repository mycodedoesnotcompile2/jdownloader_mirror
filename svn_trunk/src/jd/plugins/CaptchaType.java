package jd.plugins;

import java.util.Arrays;
import java.util.EnumSet;
import java.util.List;
import java.util.Set;

import javax.swing.Icon;

import org.appwork.utils.WeakObjectCache;
import org.jdownloader.DomainInfo;
import org.jdownloader.captcha.v2.Challenge;
import org.jdownloader.captcha.v2.challenge.altcha.AltchaChallenge;
import org.jdownloader.captcha.v2.challenge.cloudflareturnstile.CloudflareTurnstileChallenge;
import org.jdownloader.captcha.v2.challenge.cutcaptcha.CutCaptchaChallenge;
import org.jdownloader.captcha.v2.challenge.hcaptcha.HCaptchaChallenge;
import org.jdownloader.captcha.v2.challenge.multiclickcaptcha.MultiClickCaptchaChallenge;
import org.jdownloader.captcha.v2.challenge.powcaptcha.PowCaptchaChallenge;
import org.jdownloader.captcha.v2.challenge.recaptcha.v2.RecaptchaV2Challenge;
import org.jdownloader.captcha.v2.challenge.stringcaptcha.ImageCaptchaChallenge;
import org.jdownloader.gui.IconKey;
import org.jdownloader.images.NewTheme;

public class CaptchaType {
    public static enum CAPTCHA_TYPE {
        ALTCHA {
            @Override
            public boolean canHandle(Challenge<?> c) {
                return c instanceof AltchaChallenge;
            }

            @Override
            public String getDisplayName() {
                return "ALTCHA";
            }

            @Override
            public String getDemoUrl() {
                return "https://altcha.org/";
            }

            @Override
            public String getDescription() {
                return "Open source proof-of-work captcha which usually requires no user interaction but a calculation. 'The privacy-friendly CAPTCHA that stops bots and spam.'";
            }

            @Override
            public String getDomain() {
                return "altcha.org";
            }

            @Override
            public boolean hasTestChallenges() {
                return true;
            }
        },
        CLOUDFLARE_TURNSTILE {
            @Override
            public boolean canHandle(Challenge<?> c) {
                return c instanceof CloudflareTurnstileChallenge;
            }

            @Override
            public String getDisplayName() {
                return "Cloudflare Turnstile";
            }

            @Override
            public String getDemoUrl() {
                return "https://2captcha.com/demo/cloudflare-turnstile";
            }

            @Override
            public String getDescription() {
                return "Cloudflare's Turnstile captcha alternative with improved performance";
            }

            @Override
            public String getDomain() {
                return "cloudflare.com";
            }

            @Override
            public boolean hasTestChallenges() {
                return true;
            }
        },
        CUTCAPTCHA_V1 {
            @Override
            public boolean canHandle(Challenge<?> c) {
                return c instanceof CutCaptchaChallenge && !((CutCaptchaChallenge) c).isV2();
            }

            @Override
            public String getDisplayName() {
                return "Cutcaptcha V1";
            }

            @Override
            public String getDemoUrl() {
                return "https://www.cutcaptcha.com/";
            }

            @Override
            public String getDescription() {
                return "Interactive puzzle-based captcha service (old version, needs siteKey/miseryKey and apiKey).";
            }

            @Override
            public String getDomain() {
                return "cutcaptcha.com";
            }

            @Override
            public Icon getIcon() {
                /* Use the favicon of filecrypt, the main user of this captcha. */
                return DomainInfo.getInstance("filecrypt.cc").getFavIcon();
            }
        },
        CUTCAPTCHA_V2 {
            @Override
            public boolean canHandle(Challenge<?> c) {
                return c instanceof CutCaptchaChallenge && ((CutCaptchaChallenge) c).isV2();
            }

            @Override
            public String getDisplayName() {
                return "Cutcaptcha V2";
            }

            @Override
            public String getDemoUrl() {
                return "https://www.cutcaptcha.com/";
            }

            @Override
            public String getDescription() {
                return "Interactive puzzle-based captcha service (new version, only needs siteKey 'cc_...'). Mostly used for provider 'Filecrypt'.";
            }

            @Override
            public String getDomain() {
                return "cutcaptcha.net";
            }

            @Override
            public boolean hasTestChallenges() {
                return true;
            }

            @Override
            public Icon getIcon() {
                /* Use the favicon of filecrypt, the main user of this captcha. */
                return DomainInfo.getInstance("filecrypt.cc").getFavIcon();
            }
        },
        FRIENDLY_CAPTCHA {
            @Override
            public boolean canHandle(Challenge<?> c) {
                return false;
            }

            @Override
            public String getDisplayName() {
                return "Friendly Captcha";
            }

            @Override
            public String getDemoUrl() {
                return "https://friendlycaptcha.com/#demo";
            }

            @Override
            public String getDescription() {
                return "Friendly Captcha 'Truly Invisible CAPTCHA, Privacy-First, Bot Protection'";
            }

            @Override
            public String getDomain() {
                return "friendlycaptcha.com";
            }

            @Override
            public boolean isJDownloaderSupported() {
                return false;
            }
        },
        GEETEST_V1 {
            @Override
            public boolean canHandle(Challenge<?> c) {
                return false;
            }

            @Override
            public String getDisplayName() {
                return "Geetest v1";
            }

            @Override
            public String getDemoUrl() {
                return "https://www.geetest.com/en/adaptive-captcha-demo";
            }

            @Override
            public String getDescription() {
                return "Geetest v1 captcha (not currently supported)";
            }

            @Override
            public String getDomain() {
                return "geetest.com";
            }

            @Override
            public boolean isJDownloaderSupported() {
                return false;
            }
        },
        GEETEST_V4 {
            @Override
            public boolean canHandle(Challenge<?> c) {
                return false;
            }

            @Override
            public String getDisplayName() {
                return "Geetest v4";
            }

            @Override
            public String getDemoUrl() {
                return "https://www.geetest.com/en/adaptive-captcha-demo";
            }

            @Override
            public String getDescription() {
                return "Geetest v4 captcha (not currently supported)";
            }

            @Override
            public String getDomain() {
                return "geetest.com";
            }

            @Override
            public boolean isJDownloaderSupported() {
                return false;
            }
        },
        HCAPTCHA {
            @Override
            public boolean canHandle(Challenge<?> c) {
                return c instanceof HCaptchaChallenge;
            }

            @Override
            public String getDisplayName() {
                return "hCaptcha";
            }

            @Override
            public String getDemoUrl() {
                return "https://hcaptcha.com/?tab=demo";
            }

            @Override
            public String getDescription() {
                return "Privacy-focused alternative to reCAPTCHA with image-based challenges";
            }

            @Override
            public String getDomain() {
                return "hcaptcha.com";
            }

            @Override
            public boolean hasTestChallenges() {
                return true;
            }
        },
        IMAGE {
            @Override
            public boolean canHandle(Challenge<?> c) {
                /* Click captchas are ImageCaptchaChallenges too but have their own captcha types (see below). */
                return c instanceof ImageCaptchaChallenge && !(c instanceof MultiClickCaptchaChallenge);
            }

            @Override
            public String getDisplayName() {
                return "Image Captcha";
            }

            @Override
            public String getDemoUrl() {
                return null;
            }

            @Override
            public String getDescription() {
                return "Simple image-based captcha where you need to solve a visual challenge";
            }

            @Override
            public String getDomain() {
                return null;
            }

            @Override
            public boolean hasTestChallenges() {
                return true;
            }
        },
        MT_CAPTCHA {
            @Override
            public boolean canHandle(Challenge<?> c) {
                return false;
            }

            @Override
            public String getDisplayName() {
                return "mTCaptcha";
            }

            @Override
            public String getDemoUrl() {
                return "https://www.mtcaptcha.com/";
            }

            @Override
            public String getDescription() {
                return "mTCaptcha service (not currently supported)";
            }

            @Override
            public String getDomain() {
                return "mtcaptcha.com";
            }

            @Override
            public boolean isJDownloaderSupported() {
                return false;
            }
        },
        IMAGE_MULTI_CLICK_CAPTCHA {
            @Override
            public boolean canHandle(Challenge<?> c) {
                return c instanceof MultiClickCaptchaChallenge && !((MultiClickCaptchaChallenge) c).isSingleClick();
            }

            @Override
            public String getDisplayName() {
                return "Multi Click image Captcha";
            }

            @Override
            public String getDemoUrl() {
                return null;
            }

            @Override
            public String getDescription() {
                return "Advanced click-based captcha requiring multiple clicks on specific elements";
            }

            @Override
            public boolean hasTestChallenges() {
                return true;
            }

            @Override
            public String getDomain() {
                return null;
            }
        },
        POW_CAPTCHA {
            @Override
            public boolean canHandle(Challenge<?> c) {
                return c instanceof PowCaptchaChallenge;
            }

            @Override
            public String getDisplayName() {
                return "powCAPTCHA";
            }

            @Override
            public String getDemoUrl() {
                return "https://powcaptcha.com/";
            }

            @Override
            public String getDescription() {
                return "Proof-of-work captcha which requires no user interaction but a calculation.";
            }

            @Override
            public String getDomain() {
                return "powcaptcha.com";
            }
        },
        RECAPTCHA_V2 {
            @Override
            public boolean canHandle(Challenge<?> c) {
                return c instanceof RecaptchaV2Challenge;
            }

            @Override
            public int getMatchPriority() {
                return 3;
            }

            @Override
            public String getDisplayName() {
                return "reCAPTCHA v2";
            }

            @Override
            public String getDemoUrl() {
                return "https://www.google.com/recaptcha/api2/demo";
            }

            @Override
            public String getDescription() {
                return "Google's reCAPTCHA v2 with checkbox verification";
            }

            @Override
            public String getDomain() {
                return "google.com";
            }

            @Override
            public boolean hasTestChallenges() {
                return true;
            }
        },
        RECAPTCHA_V2_ENTERPRISE {
            @Override
            public boolean canHandle(Challenge<?> c) {
                if (!(c instanceof RecaptchaV2Challenge)) {
                    return false;
                }
                final RecaptchaV2Challenge cl = (RecaptchaV2Challenge) c;
                return cl.isEnterprise();
            }

            @Override
            public int getMatchPriority() {
                return 2;
            }

            @Override
            public String getDisplayName() {
                return "reCAPTCHA v2 Enterprise";
            }

            @Override
            public String getDemoUrl() {
                return "https://recaptcha-demo.appspot.com/recaptcha-v2-invisible.php";
            }

            @Override
            public String getDescription() {
                return "Google's enterprise reCAPTCHA v2 with advanced security features";
            }

            @Override
            public String getDomain() {
                return "google.com";
            }

            @Override
            public boolean hasTestChallenges() {
                return true;
            }
        },
        RECAPTCHA_V2_INVISIBLE {
            @Override
            public boolean canHandle(Challenge<?> c) {
                if (!(c instanceof RecaptchaV2Challenge)) {
                    return false;
                }
                final RecaptchaV2Challenge cl = (RecaptchaV2Challenge) c;
                if (cl.isInvisible()) {
                    return true;
                } else {
                    return false;
                }
            }

            @Override
            public int getMatchPriority() {
                return 1;
            }

            @Override
            public String getDisplayName() {
                return "reCAPTCHA v2 Invisible";
            }

            @Override
            public String getDemoUrl() {
                return "https://www.google.com/recaptcha/api2/demo";
            }

            @Override
            public String getDescription() {
                return "Google's invisible reCAPTCHA v2 that runs in the background without user interaction";
            }

            @Override
            public String getDomain() {
                return "google.com";
            }

            @Override
            public boolean hasTestChallenges() {
                return true;
            }
        },
        RECAPTCHA_V3 {
            @Override
            public boolean canHandle(Challenge<?> c) {
                if (!(c instanceof RecaptchaV2Challenge)) {
                    return false;
                }
                final RecaptchaV2Challenge cl = (RecaptchaV2Challenge) c;
                return cl.isV3() && !cl.isEnterprise();
            }

            @Override
            public String getDisplayName() {
                return "reCAPTCHA v3";
            }

            @Override
            public String getDemoUrl() {
                return "https://www.google.com/recaptcha/api2/demo";
            }

            @Override
            public String getDescription() {
                return "Google's reCAPTCHA v3 that runs in the background without user interaction";
            }

            @Override
            public String getDomain() {
                return "google.com";
            }

            @Override
            public boolean hasTestChallenges() {
                return true;
            }
        },
        RECAPTCHA_V3_ENTERPRISE {
            @Override
            public boolean canHandle(Challenge<?> c) {
                if (!(c instanceof RecaptchaV2Challenge)) {
                    return false;
                }
                final RecaptchaV2Challenge cl = (RecaptchaV2Challenge) c;
                return cl.isV3() && cl.isEnterprise();
            }

            @Override
            public String getDisplayName() {
                return "reCAPTCHA v3 Enterprise";
            }

            @Override
            public String getDemoUrl() {
                return "https://www.google.com/recaptcha/api2/demo";
            }

            @Override
            public String getDescription() {
                return "Google's reCAPTCHA v3 Enterprise that runs in the background without user interaction";
            }

            @Override
            public String getDomain() {
                return "google.com";
            }

            @Override
            public boolean hasTestChallenges() {
                return true;
            }
        },
        IMAGE_SINGLE_CLICK_CAPTCHA {
            @Override
            public boolean canHandle(Challenge<?> c) {
                /* A single click captcha is a click captcha that expects exactly one click. */
                return c instanceof MultiClickCaptchaChallenge && ((MultiClickCaptchaChallenge) c).isSingleClick();
            }

            @Override
            public String getDisplayName() {
                return "Single Click image Captcha";
            }

            @Override
            public String getDemoUrl() {
                return null;
            }

            @Override
            public String getDescription() {
                return "Simple click-based captcha where you click on a single element";
            }

            @Override
            public boolean hasTestChallenges() {
                return true;
            }

            @Override
            public String getDomain() {
                return null;
            }
        };

        /**
         * Checks if this captcha type can handle the given challenge.
         *
         * @param c
         *            The challenge to check
         * @return true if this captcha type can handle the challenge, false otherwise
         */
        public abstract boolean canHandle(Challenge<?> c);

        /**
         * Returns the display name of this captcha type.
         *
         * @return Display name as String
         */
        public abstract String getDisplayName();

        /**
         * Returns the demo URL for this captcha type.
         *
         * @return Demo URL as String, or null if not applicable
         */
        public abstract String getDemoUrl();

        /**
         * Returns a description of this captcha type.
         *
         * @return Description as String
         */
        public abstract String getDescription();

        /**
         * Returns the domain of the captcha provider.
         *
         * @return Domain as String (e.g. "google.com"), or null if not applicable
         */
        public abstract String getDomain();

        /**
         * True if this captcha type has test data available, i.e.
         * {@link org.jdownloader.captcha.v2.tester.CaptchaTestChallengeFactory#getDefaults(CAPTCHA_TYPE)} returns pre-filled values and
         * {@link org.jdownloader.captcha.v2.tester.CaptchaTestChallengeFactory} can build a test challenge for it. Used by the IDE-only
         * "Test &amp; Debug" tab in the captcha settings to decide which types can be selected for testing.
         */
        public boolean hasTestChallenges() {
            return false;
        }

        /**
         * Checks if this captcha type is supported by JDownloader. This method can be used to collect captchas available in captcha solving
         * services, including those that JDownloader itself does not yet support.
         *
         * @return true if this captcha type is supported by JDownloader, false otherwise. Defaults to true for all types unless overridden.
         */
        public boolean isJDownloaderSupported() {
            return true;
        }

        /**
         * Returns icon for service. <br>
         * Can return null!!
         */
        public Icon getIcon() {
            if (this.getDomain() != null) {
                return DomainInfo.getInstance(this.getDomain()).getFavIcon();
            } else {
                /* Fallback icon */
                return NewTheme.I().getIcon(IconKey.ICON_IMAGE, 16);
            }
        }

        /**
         * Priority when matching a challenge (see {@link #getCaptchaTypeForChallenge(Challenge)}): the type with the lowest value wins if
         * several types can handle the same challenge. Only needed for generic types which are a fallback for more specific ones. A new
         * type does not need to override this, it is always considered.
         */
        public int getMatchPriority() {
            return 0;
        }

        /**
         * Retrieves the captcha type that can handle the given challenge.
         *
         * @param c
         *            The challenge to check
         * @return The appropriate CAPTCHA_TYPE, or null if no type can handle it
         */
        public static CAPTCHA_TYPE getCaptchaTypeForChallenge(Challenge<?> c) {
            if (c == null) {
                return null;
            }
            CAPTCHA_TYPE ret = null;
            for (final CAPTCHA_TYPE type : CAPTCHA_TYPE.values()) {
                if (type.canHandle(c) && (ret == null || type.getMatchPriority() < ret.getMatchPriority())) {
                    ret = type;
                }
            }
            return ret;
        }

        private static final WeakObjectCache<EnumSet<CAPTCHA_TYPE>> CACHE = new WeakObjectCache<EnumSet<CAPTCHA_TYPE>>(8) {
            @Override
            protected int hashCodeObject(EnumSet<CAPTCHA_TYPE> a) {
                return a.hashCode();
            }

            @Override
            protected boolean equalsObject(EnumSet<CAPTCHA_TYPE> a, EnumSet<CAPTCHA_TYPE> b) {
                return a.equals(b);
            }
        };

        public static EnumSet<CAPTCHA_TYPE> of(CAPTCHA_TYPE... enumValue) {
            if (enumValue == null) {
                return null;
            }
            synchronized (CACHE) {
                switch (enumValue.length) {
                case 0:
                    return CACHE.getOrPut(EnumSet.noneOf(CAPTCHA_TYPE.class));
                case 1:
                    return CACHE.getOrPut(EnumSet.of(enumValue[0]));
                case 2:
                    return CACHE.getOrPut(EnumSet.of(enumValue[0], enumValue[1]));
                case 3:
                    return CACHE.getOrPut(EnumSet.of(enumValue[0], enumValue[1], enumValue[2]));
                case 4:
                    return CACHE.getOrPut(EnumSet.of(enumValue[0], enumValue[1], enumValue[2], enumValue[3]));
                case 5:
                    return CACHE.getOrPut(EnumSet.of(enumValue[0], enumValue[1], enumValue[2], enumValue[3], enumValue[4]));
                case 6:
                    return CACHE.getOrPut(EnumSet.of(enumValue[0], enumValue[1], enumValue[2], enumValue[3], enumValue[4], enumValue[5]));
                default:
                    return of(Arrays.asList(enumValue));
                }
            }
        }

        public static EnumSet<CAPTCHA_TYPE> of(List<CAPTCHA_TYPE> enumValues) {
            if (enumValues == null) {
                return null;
            }
            synchronized (CACHE) {
                switch (enumValues.size()) {
                case 0:
                    return CACHE.getOrPut(EnumSet.noneOf(CAPTCHA_TYPE.class));
                case 1:
                    return CACHE.getOrPut(EnumSet.of(enumValues.get(0)));
                case 2:
                    return CACHE.getOrPut(EnumSet.of(enumValues.get(0), enumValues.get(1)));
                case 3:
                    return CACHE.getOrPut(EnumSet.of(enumValues.get(0), enumValues.get(1), enumValues.get(2)));
                case 4:
                    return CACHE.getOrPut(EnumSet.of(enumValues.get(0), enumValues.get(1), enumValues.get(2), enumValues.get(3)));
                case 5:
                    return CACHE.getOrPut(EnumSet.of(enumValues.get(0), enumValues.get(1), enumValues.get(2), enumValues.get(3), enumValues.get(4)));
                case 6:
                    return CACHE.getOrPut(EnumSet.of(enumValues.get(0), enumValues.get(1), enumValues.get(2), enumValues.get(3), enumValues.get(4), enumValues.get(5)));
                default:
                    return CACHE.getOrPut(EnumSet.copyOf(enumValues));
                }
            }
        }
    }

    public static final boolean HIDE_CAPTCHA_TYPES_NOT_SUPPORTED_BY_JD = true;

    /** Returns captcha types that should be displayed in GUI. */
    public static Set<CAPTCHA_TYPE> getProcessableCaptchaTypes() {
        final Set<CAPTCHA_TYPE> ctypes = EnumSet.noneOf(CAPTCHA_TYPE.class);
        for (final CAPTCHA_TYPE ctype : CAPTCHA_TYPE.values()) {
            if (HIDE_CAPTCHA_TYPES_NOT_SUPPORTED_BY_JD && !ctype.isJDownloaderSupported()) {
                continue;
            }
            ctypes.add(ctype);
        }
        return ctypes;
    }
}
