/**
 *
 * ====================================================================================================================================================
 *         "AppWork Utilities" License
 *         The "AppWork Utilities" will be called [The Product] from now on.
 * ====================================================================================================================================================
 *         Copyright (c) 2009-2026, AppWork GmbH <e-mail@appwork.org>
 *         Spalter Strasse 58
 *         91183 Abenberg
 *         e-mail@appwork.org
 *         Germany
 * === Preamble ===
 *     This license establishes the terms under which the [The Product] Source Code & Binary files may be used, copied, modified, distributed, and/or redistributed.
 *     The intent is that the AppWork GmbH is able to provide  their utilities library for free to non-commercial projects whereas commercial usage is only permitted after obtaining a commercial license.
 *     These terms apply to all files that have the [The Product] License header (IN the file), a <filename>.license or <filename>.info (like mylib.jar.info) file that contains a reference to this license.
 *
 * === 3rd Party Licences ===
 *     Some parts of the [The Product] use or reference 3rd party libraries and classes. These parts may have different licensing conditions. Please check the *.license and *.info files of included libraries
 *     to ensure that they are compatible to your use-case. Further more, some *.java have their own license. In this case, they have their license terms in the java file header.
 *
 * === Definition: Commercial Usage ===
 *     If anybody or any organization is generating income (directly or indirectly) by using [The Product] or if there's any commercial interest or aspect in what you are doing, we consider this as a commercial usage.
 *     If your use-case is neither strictly private nor strictly educational, it is commercial. If you are unsure whether your use-case is commercial or not, consider it as commercial or contact as.
 * === Dual Licensing ===
 * === Commercial Usage ===
 *     If you want to use [The Product] in a commercial way (see definition above), you have to obtain a paid license from AppWork GmbH.
 *     Contact AppWork for further details: e-mail@appwork.org
 * === Non-Commercial Usage ===
 *     If there is no commercial usage (see definition above), you may use [The Product] under the terms of the
 *     "GNU Affero General Public License" (http://www.gnu.org/licenses/agpl-3.0.en.html).
 *
 *     If the AGPL does not fit your needs, please contact us. We'll find a solution.
 * ====================================================================================================================================================
 * ==================================================================================================================================================== */
package org.appwork.utils;

import java.lang.management.ManagementFactory;

import javax.management.MBeanServer;
import javax.management.ObjectName;
import javax.management.openmbean.CompositeData;

import org.appwork.utils.os.CrossSystem;
import org.appwork.utils.os.CrossSystem.ARCHFamily;

/**
 * @author Daniel Wilhelm
 * @date 04.12.2026
 *
 */
public enum JAVA4SHELL {
    /** Java version or VM (non-HotSpot, flags unknown) not affected/too old. */
    UNAFFECTED_JAVA,
    /**
     * Java version with bugfix. Not set by the check yet (deliberately coarse version check); kept for later, when Connect reports its
     * state to the server itself (user decision).
     */
    SAFE_JAVA,
    /**
     * Affected Java, but UseAVX <= 2: no AVX-512 CPU (or AVX-512 disabled), the vulnerable intrinsic is not used. Also a JVM that is not
     * x86-64: the intrinsic exists only there.
     */
    SAFE_CPU,
    /** Affected Java on an AVX-512 CPU, UseBASE64Intrinsics is off. */
    MITIGATED,
    /** Affected Java on an AVX-512 CPU and the mitigation is not effective. */
    VULNERABLE,
    /**
     * The check itself failed (e.g. jlinked runtime without jdk.management, unexpected MXBean error). Treated as not vulnerable: a failed
     * check must never block Connect, same as a JVM that does not know the flags.
     */
    UNKNOWN,
    ERROR;

    public static JAVA4SHELL get() {
        final JAVA4SHELL javaVersion = isAffectedVersion();
        if (JAVA4SHELL.SAFE_JAVA.equals(javaVersion)) {
            return javaVersion;
        }
        if (!ARCHFamily.X86.equals(CrossSystem.getARCHFamily())) {
            return JAVA4SHELL.SAFE_CPU;
        }
        if (JAVA4SHELL.UNAFFECTED_JAVA.equals(javaVersion) || !Application.is64BitJvm()) {
            return JAVA4SHELL.UNAFFECTED_JAVA;
        } else if (javaVersion != null) {
            return javaVersion;
        }
        try {
            final String avxRaw = getVMOptionValue("UseAVX");
            if (avxRaw == null) {
                return JAVA4SHELL.UNAFFECTED_JAVA;
            }
            final Integer useAvx = Integer.parseInt(avxRaw);
            if (useAvx.intValue() <= 2) {
                return JAVA4SHELL.SAFE_CPU;
            }
        } catch (NumberFormatException ignored) {
            return JAVA4SHELL.ERROR;
        }
        final String base64Raw = getVMOptionValue("UseBASE64Intrinsics");
        if (base64Raw == null) {
            return JAVA4SHELL.UNAFFECTED_JAVA;
        }
        final Boolean useBase64Intrinsics = Boolean.valueOf(base64Raw);
        if (Boolean.FALSE.equals(useBase64Intrinsics)) {
            return JAVA4SHELL.MITIGATED;
        }
        return JAVA4SHELL.VULNERABLE;
    }

    private static final String HOTSPOT_BEAN = "com.sun.management:type=HotSpotDiagnostic";

    private static JAVA4SHELL isAffectedVersion() {
        final JavaVersionInterface version = JavaVersion.getVersion();
        if (!version.isMinimum(JavaVersion.JVM_17_0)) {
            if (version.is(JavaVersion.JVM_1_8) && StringUtils.containsIgnoreCase(version.getVersionString(), "perf")) {
                /* oracle 1.8 perf version */
                if (version.isMinimum(JavaVersion.toJavaVersion("8u513"))) {
                    /* fixed since */
                    return JAVA4SHELL.SAFE_JAVA;
                }
                return null;
            }
            return JAVA4SHELL.UNAFFECTED_JAVA;
        }
        if (version.is(JavaVersion.JVM_17_0)) {
            if (version.isLowerThan(JavaVersion.toJavaVersion("17.0.6"))) {
                /* unaffected */
                return JAVA4SHELL.UNAFFECTED_JAVA;
            } else if (version.isMinimum(JavaVersion.toJavaVersion("17.0.21.1"))) {
                /* fixed since */
                return JAVA4SHELL.SAFE_JAVA;
            }
        }
        if (version.is(JavaVersion.JVM_21_0)) {
            if (version.isMinimum(JavaVersion.toJavaVersion("21.0.13.1"))) {
                return JAVA4SHELL.SAFE_JAVA;
            }
        }
        if (version.is(JavaVersion.JVM_25_0)) {
            if (version.isMinimum(JavaVersion.toJavaVersion("25.0.5.1"))) {
                return JAVA4SHELL.SAFE_JAVA;
            }
        }
        if (version.is(JavaVersion.JVM_27_0)) {
            if (version.isMinimum(JavaVersion.toJavaVersion("27.0.1.1"))) {
                return JAVA4SHELL.SAFE_JAVA;
            }
        }
        if (version.isMinimum(JavaVersion.JVM_28_0)) {
            return JAVA4SHELL.SAFE_JAVA;
        }
        return null;
    }

    private static String getVMOptionValue(String optionName) {
        try {
            final MBeanServer server = ManagementFactory.getPlatformMBeanServer();
            final ObjectName objectName = new ObjectName(HOTSPOT_BEAN);
            if (!server.isRegistered(objectName)) {
                return null;
            }
            final Object result = server.invoke(objectName, "getVMOption", new Object[] { optionName }, new String[] { "java.lang.String" });
            if (result instanceof CompositeData) {
                final Object value = ((CompositeData) result).get("value");
                return value != null ? value.toString() : null;
            }
        } catch (Throwable t) {
        }
        return null;
    }
}