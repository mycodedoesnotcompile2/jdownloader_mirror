//    jDownloader - Downloadmanager
//    Copyright (C) 2009  JD-Team support@jdownloader.org
//
//    This program is free software: you can redistribute it and/or modify
//    it under the terms of the GNU General Public License as published by
//    the Free Software Foundation, either version 3 of the License, or
//    (at your option) any later version.
//
//    This program is distributed in the hope that it will be useful,
//    but WITHOUT ANY WARRANTY; without even the implied warranty of
//    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
//    GNU General Public License for more details.
//
//    You should have received a copy of the GNU General Public License
//    along with this program.  If not, see <http://www.gnu.org/licenses/>.
package jd.http;

import java.net.IDN;
import java.net.URL;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.IdentityHashMap;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Map.Entry;
import java.util.StringTokenizer;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Predicate;
import java.util.function.UnaryOperator;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import jd.http.Cookie.ImportCookie;
import jd.http.Cookie.LegacyCookie;
import jd.http.Cookie.ManualCookie;
import jd.http.Cookie.ServerCookie;
import jd.http.requests.GetRequest;
import jd.parser.Regex;

import org.appwork.exceptions.WTFException;
import org.appwork.loggingv3.LogV3;
import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.storage.JSonMapperException;
import org.appwork.storage.JSonStorage;
import org.appwork.storage.TypeRef;
import org.appwork.utils.DebugMode;
import org.appwork.utils.ReflectionUtils;
import org.appwork.utils.StringUtils;
import org.appwork.utils.formatter.HexFormatter;
import org.appwork.utils.logging2.LogInterface;
import org.appwork.utils.net.httpconnection.HTTPHeaderMap;

public class Cookies {
    public static Cookies parseSetCookies(final Request request) {
        final String protocol = request.getURL().getProtocol();
        final String date = request.getResponseHeader(HTTPConstants.HEADER_REQUEST_DATE);
        final List<String> setCookies = request.getResponseHeaders(HTTPConstants.HEADER_RESPONSE_SET_COOKIE);
        final Cookies ret = new Cookies();
        if (setCookies == null || setCookies.size() == 0) {
            return ret;
        }
        final String domain = request.getURL().getHost();
        setCookie: for (int i = 0; i < setCookies.size(); i++) {
            final String setCookie = setCookies.get(i);
            final ServerCookie cookie = new ServerCookie();
            cookie.setHost(domain);
            cookie.setProtocol(protocol);
            /** default,changes on domain attribute **/
            cookie.setHostOnly(Boolean.TRUE);
            /** default,changes on secure attribute **/
            cookie.setSecure(Boolean.FALSE);
            cookie.setDomain(domain);
            cookie.setHostTime(date);
            cookie.setPath(request.getURL());
            boolean isMaxAgeSet = false;
            final StringTokenizer st = new StringTokenizer(setCookie, ";");
            while (st.hasMoreTokens()) {
                final String cookieKeyValueString = st.nextToken().trim();
                /* Key and Value */
                final String keyValuePair[] = new Regex(cookieKeyValueString, "(.*?)=(.*)").getRow(0);
                final String key;
                final String value;
                if (keyValuePair == null || keyValuePair.length == 0) {
                    if (StringUtils.isNotEmpty(cookieKeyValueString)) {
                        key = cookieKeyValueString.trim();
                        value = null;
                    } else {
                        continue;
                    }
                } else if (keyValuePair.length == 1) {
                    key = keyValuePair[0].trim();
                    value = null;
                } else if (keyValuePair.length == 2) {
                    key = keyValuePair[0].trim();
                    value = keyValuePair[1].trim();
                } else {
                    continue;
                }
                if (cookie.getKey() == null) {
                    /* first key/value in setCookie is our key/value */
                    if (StringUtils.isEmpty(key)) {
                        /* no key -> invalid setCookie */
                        continue setCookie;
                    }
                    cookie.setKey(key);
                    cookie.setValue(value);
                } else if (StringUtils.isEmpty(key)) {
                    /* no key -> invalid attribute */
                    continue;
                } else if ("samesite".equalsIgnoreCase(key)) {
                    cookie.setSameSite(value);
                } else if ("path".equalsIgnoreCase(key)) {
                    if (Cookie.testPath(value)) {
                        cookie.setPath(value);
                    }
                } else if ("expires".equalsIgnoreCase(key)) {
                    /* Max-Age has priority over Expires */
                    if (!isMaxAgeSet) {
                        cookie.setExpires(value);
                    }
                } else if ("domain".equalsIgnoreCase(key)) {
                    /* test on new instance first */
                    if (cookie.newCookieInstance().setDomain(value)) {
                        /* no longer hostOnly */
                        cookie.setDomain(value);
                        cookie.setHostOnly(Boolean.FALSE);
                    }
                } else if ("secure".equalsIgnoreCase(key)) {
                    /** now secure **/
                    cookie.setSecure(Boolean.TRUE);
                } else if ("Partitioned".equalsIgnoreCase(key)) {
                    /** Partitioned **/
                } else if ("HttpOnly".equalsIgnoreCase(key)) {
                    /** HttpOnly **/
                } else if ("Max-Age".equalsIgnoreCase(key)) {
                    /** Max-Age **/
                    try {
                        /** RFC 6265, section 5.2.2 **/
                        final long maxAge = Math.max(0, Long.parseLong(value));
                        final long now = System.currentTimeMillis();
                        cookie.setHostTime(now);
                        cookie.setCreationTime(now);/* expire date uses local/system time as reference */
                        cookie.setExpireDate(now + Math.min((Long.MAX_VALUE - now) / 1000, maxAge) * 1000l - 1l);/*-1 ms for max-age=0 to be instant expired*/
                        isMaxAgeSet = true;
                    } catch (final Throwable e) {
                        LogV3.log(e);
                    }
                } else {
                    LogV3.fine("unknown/unsupported cookie attribute:" + key + " = " + value);
                }
            }
            try {
                if (!cookie.isValid() || !isValidCookieDomain(request.getURL(), cookie)) {
                    LogV3.warning("Invalid cookie:" + cookie);
                    continue;
                }
            } catch (IllegalArgumentException e) {
                LogV3.log(e);
                LogV3.warning("Invalid cookie:" + cookie);
                continue;
            }
            ret.add(cookie);
        }
        return ret;
    }

    /**
     * TODO: add proper support of PublicSuffixList
     *
     * @param url
     * @param cookie
     * @return
     */
    protected static boolean isValidCookieDomain(final URL url, Cookie cookie) throws IllegalArgumentException {
        final String host = url.getHost();
        if (StringUtils.isEmpty(host)) {
            DebugMode.debugger();
            return false;
        }
        final String cookieDomain = cookie.getDomain();
        if (StringUtils.isEmpty(cookieDomain)) {
            return true;
        }
        String normalizedDomain = IDN.toASCII(cookieDomain.trim()).toLowerCase(Locale.ROOT);
        if (normalizedDomain.startsWith(".")) {
            normalizedDomain = normalizedDomain.substring(1);
        }
        final String normalizedHost = IDN.toASCII(host.trim()).toLowerCase(Locale.ROOT);
        if (normalizedHost.equals(normalizedDomain)) {
            return true;
        }
        if (normalizedDomain.isEmpty() || !normalizedDomain.contains(".")) {
            /* invalid pure tld like com/de... */
            DebugMode.debugger();
            return false;
        }
        final boolean ret = normalizedHost.endsWith("." + normalizedDomain);
        if (!ret) {
            DebugMode.debugger();
        }
        return ret;
    }

    @Deprecated
    public static Cookies parseCookies(final String cookieString, final URL url, final String serverTime, final boolean isSetCookie) {
        if (isSetCookie) {
            /*
             * the dummy request only exposes the given Set-Cookie value and server time as response headers. Local name must differ from
             * Request.headers (field shadowing)
             */
            final Request dummyRequest = new GetRequest(url) {
                final HTTPHeaderMap<List<String>> dummyResponseHeaders = new HTTPHeaderMap<List<String>>();
                {
                    if (cookieString != null) {
                        dummyResponseHeaders.put(HTTPConstants.HEADER_RESPONSE_SET_COOKIE, Arrays.asList(cookieString));
                    }
                    if (serverTime != null) {
                        dummyResponseHeaders.put(HTTPConstants.HEADER_REQUEST_DATE, Arrays.asList(serverTime));
                    }
                }

                @Override
                public List<String> getResponseHeaders(String key) {
                    final List<String> ret = getResponseHeaders().get(key);
                    if (ret == null || ret.size() == 0) {
                        return null;
                    } else {
                        return ret;
                    }
                }

                @Override
                public Map<String, List<String>> getResponseHeaders() {
                    return dummyResponseHeaders;
                }

                @Override
                public String getResponseHeader(String key) {
                    final List<String> ret = getResponseHeaders(key);
                    if (ret == null || ret.size() == 0) {
                        return null;
                    } else {
                        return ret.get(0);
                    }
                }
            };
            return parseSetCookies(dummyRequest);
        }
        final String header = cookieString;
        String path = null;
        String expires = null;
        String maxAgeValue = null;
        final String host = url.getHost();
        /*
         * Set-Cookie without Domain attribute is bound to the full host (hostOnly). A Cookie header carries no attributes, so the cookie
         * must stay valid for the whole site (e.g. other subdomains like CDN hosts), the full host is kept as origin host.
         */
        String domain = isSetCookie ? host : Browser.getHost(url);
        /** default,changes on domain attribute **/
        Boolean hostOnly = isSetCookie ? Boolean.TRUE : null;
        String sameSite = isSetCookie ? "Lax" : null;
        /** default,changes on secure attribute **/
        Boolean secure = isSetCookie ? Boolean.FALSE : null;
        final Cookie.SOURCE source = isSetCookie ? Cookie.SOURCE.SERVER : Cookie.SOURCE.MANUAL;
        final String protocol = url.getProtocol();
        final LinkedHashMap<String, String> tmp = new LinkedHashMap<String, String>();
        /** Cookie individual elements **/
        final StringTokenizer st = new StringTokenizer(header, ";");
        setCookie: while (st.hasMoreTokens()) {
            final String cookieKeyValueString = st.nextToken().trim();
            /** Key and Value **/
            final String keyValuePair[] = new Regex(cookieKeyValueString, "(.*?)=(.*)").getRow(0);
            final String key;
            final String value;
            if (keyValuePair == null || keyValuePair.length == 0) {
                if (StringUtils.isNotEmpty(cookieKeyValueString)) {
                    key = cookieKeyValueString.trim();
                    value = null;
                } else {
                    continue;
                }
            } else if (keyValuePair.length == 1) {
                key = keyValuePair[0].trim();
                value = null;
            } else if (keyValuePair.length == 2) {
                key = keyValuePair[0].trim();
                value = keyValuePair[1].trim();
            } else {
                continue;
            }
            if (isSetCookie) {
                if (tmp.size() == 0) {
                    /* first key/value in setCookie is our key/value */
                    if (StringUtils.isEmpty(key)) {
                        /* no key -> invalid setCookie */
                        break setCookie;
                    }
                    tmp.put(key, value);
                } else if (StringUtils.isEmpty(key)) {
                    /* no key -> invalid attribute */
                    continue;
                } else if ("samesite".equalsIgnoreCase(key)) {
                    sameSite = value;
                } else if ("path".equalsIgnoreCase(key)) {
                    if (Cookie.testPath(value)) {
                        path = value;
                    }
                } else if ("expires".equalsIgnoreCase(key)) {
                    expires = value;
                } else if ("domain".equalsIgnoreCase(key)) {
                    if (source.newCookieInstance().setDomain(value)) {
                        /** no longer hostOnly **/
                        domain = value;
                        hostOnly = Boolean.FALSE;
                    }
                } else if ("secure".equalsIgnoreCase(key)) {
                    /** now secure **/
                    secure = Boolean.TRUE;
                } else if ("Partitioned".equalsIgnoreCase(key)) {
                    /** Partitioned **/
                } else if ("HttpOnly".equalsIgnoreCase(key)) {
                    /** HttpOnly **/
                } else if ("Max-Age".equalsIgnoreCase(key)) {
                    /** Max-Age **/
                    maxAgeValue = value;
                } else {
                    LogV3.fine("unknown/unsupported cookie attribute:" + key + " = " + value);
                }
            } else if (StringUtils.isNotEmpty(key)) {
                tmp.put(key, value);
            }
        }
        final Cookies cookies = new Cookies();
        for (final Entry<String, String> next : tmp.entrySet()) {
            final Cookie cookie = source.newCookieInstance();
            cookie.setHost(host);
            if ((path == null || !cookie.setPath(path)) && isSetCookie) {
                cookie.setPath(url);
            }
            cookie.setProtocol(protocol);
            cookie.setDomain(domain != null ? domain : host);
            boolean isMaxAgeSet = false;
            if (maxAgeValue != null) {
                try {
                    /** RFC 6265, section 5.2.2 **/
                    final long maxAge = Math.max(0, Long.parseLong(maxAgeValue));
                    final long now = System.currentTimeMillis();
                    cookie.setHostTime(now);
                    cookie.setCreationTime(now);/* expire date uses local/system time as reference */
                    cookie.setExpireDate(now + Math.min((Long.MAX_VALUE - now) / 1000, maxAge) * 1000l - 1l);/*-1 ms for max-age=0 to be instant expired*/
                    isMaxAgeSet = true;
                } catch (final Throwable e) {
                    LogV3.log(e);
                }
            }
            if (!isMaxAgeSet) {
                cookie.setHostTime(serverTime);
                cookie.setExpires(expires);
            }
            cookie.setHostOnly(hostOnly);
            cookie.setValue(next.getValue());
            cookie.setKey(next.getKey());
            cookie.setSecure(secure);
            cookie.setSameSite(sameSite);
            try {
                if (!cookie.isValid() || isSetCookie && !isValidCookieDomain(url, cookie)) {
                    LogV3.warning("Invalid cookie:" + cookie);
                    continue;
                }
            } catch (IllegalArgumentException e) {
                LogV3.log(e);
                LogV3.warning("Invalid cookie:" + cookie);
                continue;
            }
            cookies.add(cookie);
        }
        return cookies;
    }

    /** Wrapper **/
    public static Cookies parseCookiesFromString(final String str) {
        return Cookies.parseCookiesFromJsonString(str, null);
    }

    private static Long parseTimestamp(Object timeStamp) {
        final Object ret = timeStamp != null ? ReflectionUtils.cast(timeStamp, Number.class) : null;
        if (ret != null && ret instanceof Number) {
            final long ts = ((Number) ret).longValue();
            return ts * 1000l;
        } else {
            return null;
        }
    }

    /**
     * One cookie of the "Netscape HTTP Cookie File" format: domain, includeSubdomains, path, secure, expiry, name and value, separated by
     * tabs. A record ends at a line break or at the spaces in front of the next record, because single line input fields (e.g. password
     * fields) replace line breaks with spaces.
     */
    private static final Pattern NETSCAPE_COOKIE = Pattern.compile("(?<!\\S)(?:#HttpOnly_)?([^\\s#]+)\t(TRUE|FALSE)\t(/[^\t\r\n]*)\t(TRUE|FALSE)\t(\\d{1,15})\t([^\t\r\n]+)\t([^\t\r\n]*?)(?=[\t ]*(?:[\r\n]|$)| +(?:#HttpOnly_)?[^\\s#]+\t(?:TRUE|FALSE)\t)");

    /**
     * Parses cookies in "Netscape HTTP Cookie File" format, e.g. exported via browser addon 'Cookie-Editor':
     * https://github.com/Moustachauve/cookie-editor
     *
     * @return null if the given string does not contain any cookie in this format
     */
    private static Cookies parseCookiesFromNetscapeString(final String str) {
        final Cookies ret = new Cookies();
        final Matcher matcher = NETSCAPE_COOKIE.matcher(str);
        while (matcher.find()) {
            final String domain = matcher.group(1);
            final String value = matcher.group(7);
            if (StringUtils.isEmpty(value)) {
                continue;
            }
            final ImportCookie cookie = new ImportCookie();
            cookie.setPath(matcher.group(3));
            cookie.setDomain(domain);
            cookie.setHost(domain);
            cookie.setKey(matcher.group(6));
            cookie.setValue(value);
            final boolean secure = "TRUE".equals(matcher.group(4));
            cookie.setSecure(secure);
            if (secure) {
                cookie.setProtocol(Cookie.SECURE_HTTPS);
            }
            final boolean hostOnly = "FALSE".equals(matcher.group(2));
            if (hostOnly && domain.startsWith(".")) {
                DebugMode.debugger();
            }
            cookie.setHostOnly(hostOnly);
            /* Expiry is given in seconds, 0 means session cookie. */
            final long expiry = Long.parseLong(matcher.group(5));
            cookie.setExpireDate(expiry > 0 ? expiry * 1000l : -1);
            if (!cookie.isValid()) {
                LogV3.warning("Invalid cookie:" + cookie);
                continue;
            }
            ret.add(cookie);
        }
        if (ret.isEmpty()) {
            return null;
        } else {
            return ret;
        }
    }

    /**
     * Parses exported cookies from other applications. 2020-04-30: So far supported formats: Chrome/Opera addon editthiscookie.com ||
     * Firefox: FlagThisCookie: https://github.com/jrie/flagCookies || Netscape HTTP Cookie File
     */
    public static Cookies parseCookiesFromJsonString(final String str, final LogInterface logger) {
        return Cookies.parseCookiesFromObject(str, logger);
    }

    public static interface CookieParser {
        public Cookies parseFromObject(Object input, LogInterface logger);
    }

    public static Cookies parseCookiesFromObject(Object input, final LogInterface logger) {
        return parseCookiesFromObject(input, logger, null);
    }

    public static Cookies parseCookiesFromObject(Object input, final LogInterface logger, final CookieParser customParser) {
        if (input == null) {
            return null;
        }
        if (customParser != null) {
            final Cookies customParserResult = customParser.parseFromObject(input, logger);
            if (customParserResult != null) {
                return customParserResult;
            }
        }
        if (input instanceof String) {
            final String jsonStr = (String) input;
            if (!jsonStr.matches("(?s)^\\s*\\{.*\\}\\s*$") && !jsonStr.matches("(?s)^\\s*\\[.*\\]\\s*$")) {
                return parseCookiesFromNetscapeString(jsonStr);
            }
            try {
                input = JSonStorage.restoreFromString(jsonStr, TypeRef.OBJECT);
            } catch (final JSonMapperException jme) {
                if (logger != null) {
                    logger.exception(HexFormatter.byteArrayToHex(String.valueOf(jsonStr).getBytes()), jme);
                    logger.info("Failed to parse cookie json");
                }
                return null;
            }
        } else if (input instanceof CharSequence) {
            return parseCookiesFromObject(input.toString(), logger, customParser);
        }
        final class BooleanHelper {
            Boolean convert(Object value) {
                if (value instanceof Boolean) {
                    return (Boolean) value;
                }
                if (value instanceof String) {
                    if ("true".equals(value)) {
                        return Boolean.TRUE;
                    }
                    if ("false".equals(value)) {
                        return Boolean.FALSE;
                    }
                }
                if (value instanceof Number) {
                    final Number num = (Number) value;
                    if (num.intValue() == 1) {
                        return Boolean.TRUE;
                    }
                    if (num.intValue() == 0) {
                        return Boolean.FALSE;
                    }
                }
                return null;
            }
        }
        final BooleanHelper booleanHelper = new BooleanHelper();
        try {
            final List<Object> entries = ReflectionUtils.wrapList(input, false, Object.class);
            if (entries != null) {
                final Cookies ret = new Cookies();
                nextEntry: for (final Object entry : entries) {
                    if (customParser != null) {
                        final Cookies customParserResult = customParser.parseFromObject(entry, logger);
                        if (customParserResult != null) {
                            ret.add(customParserResult);
                            final String userAgent = customParserResult.getUserAgent();
                            if (userAgent != null) {
                                ret.setUserAgent(userAgent);
                            }
                            continue nextEntry;
                        }
                    }
                    final Cookie cookie;
                    final List<String> cookiesList = ReflectionUtils.wrapList(entry, false, String.class);
                    if (cookiesList != null) {
                        cookie = new LegacyCookie();
                        final int listSize = cookiesList.size();
                        if (listSize == 1) {
                            cookie.setKey(cookiesList.get(0));
                        } else if (listSize == 2) {
                            cookie.setKey(cookiesList.get(0));
                            cookie.setValue(cookiesList.get(1));
                        } else if (listSize == 3) {
                            cookie.setKey(cookiesList.get(0));
                            cookie.setValue(cookiesList.get(1));
                            cookie.setHost(cookiesList.get(2));
                        } else {
                            // wtf
                            continue;
                        }
                    } else if (entry instanceof Map) {
                        cookie = new ImportCookie();
                        /* Cookies exported via browser addon 'EditThisCookie': https://www.editthiscookie.com/ */
                        final Map<String, Object> cookieInfo = (Map<String, Object>) entry;
                        final String domain = (String) cookieInfo.get("domain");
                        final String key = (String) cookieInfo.get("name");
                        final String value = (String) cookieInfo.get("value");
                        final String path = (String) cookieInfo.get("path");
                        final String sameSite = (String) cookieInfo.get("sameSite");
                        final Boolean secure = booleanHelper.convert(cookieInfo.get("secure"));
                        Boolean hostOnly = booleanHelper.convert(cookieInfo.get("hostOnly"));
                        if (StringUtils.isEmpty(domain) || StringUtils.isEmpty(key) || StringUtils.isEmpty(value) || StringUtils.isEmpty(path)) {
                            /** Skip invalid objects **/
                            continue;
                        }
                        cookie.setSameSite(sameSite);
                        cookie.setPath(path);
                        cookie.setDomain(domain);
                        cookie.setHost(domain);
                        cookie.setKey(key);
                        cookie.setValue(value);
                        cookie.setSecure(secure);
                        if (domain != null && hostOnly == null && !domain.startsWith(".")) {
                            hostOnly = Boolean.TRUE;
                        }
                        cookie.setHostOnly(hostOnly);
                        if (Boolean.TRUE.equals(secure)) {
                            cookie.setProtocol(Cookie.SECURE_HTTPS);
                        }
                        final Long expirationDate = Cookies.parseTimestamp(cookieInfo.get("expirationDate"));
                        if (expirationDate != null) {
                            cookie.setExpireDate(expirationDate.longValue());
                        } else {
                            cookie.setExpireDate(-1);
                        }
                    } else {
                        continue;
                    }
                    if (!cookie.isValid()) {
                        LogV3.warning("Invalid cookie:" + cookie);
                        continue;
                    }
                    ret.add(cookie);
                }
                if (ret.isEmpty()) {
                    throw new Exception("no parsed cookies!?");
                } else {
                    return ret;
                }
            } else if (input instanceof Map) {
                final Cookies ret = new Cookies();
                /* E.g. cookies exported via browser addon 'FlagCookies' */
                final Map<String, Object> cookieMap = (Map<String, Object>) input;
                final String userAgent = (String) cookieMap.get("userAgent");
                ret.setUserAgent(userAgent);
                final Iterator<Entry<String, Object>> iteratorOuter = cookieMap.entrySet().iterator();
                while (iteratorOuter.hasNext()) {
                    final Entry<String, Object> entryOuter = iteratorOuter.next();
                    if (!(entryOuter.getValue() instanceof Map)) {
                        /* Skip invalid entries */
                        continue;
                    }
                    /* Go through all domains */
                    final Iterator<Entry<String, Object>> iteratorDomain = ((Map<String, Object>) entryOuter.getValue()).entrySet().iterator();
                    while (iteratorDomain.hasNext()) {
                        final Entry<String, Object> entryDomain = iteratorDomain.next();
                        /* Go through cookie objects */
                        final Iterator<Entry<String, Object>> iteratorCookies = ((Map<String, Object>) entryDomain.getValue()).entrySet().iterator();
                        while (iteratorCookies.hasNext()) {
                            final Entry<String, Object> entryCookie = iteratorCookies.next();
                            final Map<String, Object> cookieInfo = (Map<String, Object>) entryCookie.getValue();
                            final String domain = (String) cookieInfo.get("domain");
                            final String key = (String) cookieInfo.get("name");
                            final String value = (String) cookieInfo.get("value");
                            final String path = (String) cookieInfo.get("path");
                            final String sameSite = (String) cookieInfo.get("sameSite");
                            final Boolean secure = booleanHelper.convert(cookieInfo.get("secure"));
                            Boolean hostOnly = booleanHelper.convert(cookieInfo.get("hostOnly"));
                            if (StringUtils.isEmpty(domain) || StringUtils.isEmpty(key) || StringUtils.isEmpty(value) || StringUtils.isEmpty(path)) {
                                /* Skip invalid objects */
                                continue;
                            }
                            final ImportCookie cookie = new ImportCookie();
                            cookie.setSameSite(sameSite);
                            cookie.setHost(domain);
                            cookie.setPath(path);
                            cookie.setDomain(domain);
                            cookie.setKey(key);
                            cookie.setValue(value);
                            cookie.setSecure(secure);
                            if (domain != null && hostOnly == null && !domain.startsWith(".")) {
                                hostOnly = Boolean.TRUE;
                            }
                            cookie.setHostOnly(hostOnly);
                            if (Boolean.TRUE.equals(secure)) {
                                cookie.setProtocol(Cookie.SECURE_HTTPS);
                            }
                            final Long expirationDate = Cookies.parseTimestamp(cookieInfo.get("expirationDate"));
                            if (expirationDate != null) {
                                cookie.setExpireDate(expirationDate.longValue());
                            } else {
                                cookie.setExpireDate(-1);
                            }
                            if (!cookie.isValid()) {
                                LogV3.warning("Invalid cookie:" + cookie);
                                continue;
                            }
                            ret.add(cookie);
                        }
                    }
                }
                if (ret.isEmpty()) {
                    throw new Exception("no parsed cookies!?");
                } else {
                    return ret;
                }
            } else {
                /* Unknown/Unsupported format */
                throw new WTFException("unknown/unsupported format");
            }
        } catch (final Exception e) {
            if (logger != null) {
                logger.log(e);
                logger.info("Failed to process cookie object: Invalid/unsupported format?");
            }
            return null;
        }
    }

    @Deprecated
    public static Cookies parseCookies(final String cookieString, final URL url, final String serverTime) {
        return Cookies.parseCookies(cookieString, url, serverTime, false);
    }

    private final CopyOnWriteArrayList<Cookie> cookies   = new CopyOnWriteArrayList<Cookie>();
    private String                             userAgent = null;

    public Cookies() {
    }

    public Cookies(final Cookies cookies) {
        this.add(cookies);
    }

    public synchronized void add(final Cookie newCookie) {
        if (newCookie.getKey() == null) {
            DebugMode.debugger();
            return;
        }
        final Map<Cookie.SOURCE, List<Cookie>> candidatesMap = new HashMap<Cookie.SOURCE, List<Cookie>>();
        for (Cookie.SOURCE source : Cookie.SOURCE.values()) {
            candidatesMap.put(source, new ArrayList<Cookie>(0));
        }
        boolean hasAtLeastOneCandidate = false;
        final List<Cookie> cookies = getCookies();
        for (final Cookie existingCookie : cookies) {
            if (!StringUtils.equalsIgnoreCase(existingCookie.getHost(), newCookie.getHost())) {
                /* collection might contain cookies from different hosts */
                continue;
            }
            if (existingCookie == newCookie) {
                /* newCookie already part of this collection */
                return;
            }
            if (newCookie.matchesScope(existingCookie) || existingCookie.matchesScope(newCookie)) {
                /* we want to collect/further process all *matching* cookie candidates, thus we use A.equals(B) and B.equals(A) */
                final List<Cookie> candidates = candidatesMap.get(existingCookie.getSource());
                candidates.add(existingCookie);
                hasAtLeastOneCandidate = true;
            }
        }
        if (!hasAtLeastOneCandidate) {
            cookies.add(newCookie);
            return;
        } else {
            final ManualCookie dummyCookie = new ManualCookie();
            dummyCookie.setPersistent(false);
            dummyCookie.setExpired();
            final IdentityHashMap<Cookie, Object> replaceMap = new IdentityHashMap<Cookie, Object>();
            final AtomicReference<Cookie> newCookieReplaced = new AtomicReference<Cookie>(newCookie);
            switch (newCookie.getSource()) {
            case SERVER:
                if (!newCookie.isSecureProtocol()) {
                    /* insecure protocol cookies never can replace secure cookies */
                    for (List<Cookie> candidates : candidatesMap.values()) {
                        for (Cookie candidate : candidates) {
                            if (candidate.isValid() && !candidate.isExpired() && Boolean.TRUE.equals(candidate.isSecure())) {
                                return;
                            }
                        }
                    }
                }
                /* fallthrough */
            case IMPORT:
                /* new server/import cookie replaces all matching cookies */
                for (List<Cookie> candidates : candidatesMap.values()) {
                    for (Cookie candidate : candidates) {
                        replaceMap.put(candidate, this);
                    }
                }
                break;
            case LEGACY:
            case MANUAL:
                /* new manual/legacy cookie only replaces matching manual/legacy cookies */
                for (Cookie candidate : candidatesMap.get(Cookie.SOURCE.MANUAL)) {
                    replaceMap.put(candidate, this);
                }
                for (Cookie candidate : candidatesMap.get(Cookie.SOURCE.LEGACY)) {
                    replaceMap.put(candidate, this);
                }
                break;
            default:
                DebugMode.debugger();
                return;
            }
            /* atomic replace/remove */
            cookies.replaceAll(new UnaryOperator<Cookie>() {
                @Override
                public Cookie apply(Cookie t) {
                    if (replaceMap.get(t) != null) {
                        return newCookieReplaced.getAndSet(dummyCookie);
                    }
                    return t;
                }
            });
            if (newCookieReplaced.get() == newCookie) {
                cookies.add(newCookie);
                removeCookiesByIdentity(new ArrayList<Cookie>(replaceMap.keySet()));
            } else {
                removeCookieByIdentity(dummyCookie);
            }
        }
    }

    public synchronized void add(final Cookies newcookies) {
        if (newcookies == null) {
            return;
        }
        for (final Cookie cookie : newcookies.getCookies()) {
            this.add(cookie);
        }
    }

    public boolean setUserAgent(final String useragent) {
        if (StringUtils.isEmpty(useragent)) {
            this.userAgent = null;
            return false;
        }
        this.userAgent = useragent;
        return true;
    }

    public String getUserAgent() {
        return this.userAgent;
    }

    public void clear() {
        this.getCookies().clear();
    }

    public static String NOTDELETEDPATTERN = "^(?i)((?!^deleted$).)*$";

    @Deprecated
    public Cookie get(final String key, final String valuePattern) {
        return get(null, key, valuePattern);
    }

    private static final Comparator<Cookie> BEST_MATCH_COMPARATOR = new Comparator<Cookie>() {
        @Override
        public int compare(Cookie c1, Cookie c2) {
            // 0. Custom-Cookie Check, gewollt, Custom-Cookie haben immer
            // Vorrang
            final boolean custom1 = c1.isCustomCookie();
            final boolean custom2 = c2.isCustomCookie();
            if (custom1 != custom2) {
                return custom1 ? -1 : 1; // Custom-Cookie
                // gewinnt
                // sofort
            }
            // 1. Pfadlänge (absteigend)
            final int p1 = c1.getPath().length();
            final int p2 = c2.getPath().length();
            if (p1 != p2) {
                return Integer.compare(p2, p1);
            }
            // 2. Host-Only (true vor false)
            final boolean h1 = Boolean.TRUE.equals(c1.isHostOnly());
            final boolean h2 = Boolean.TRUE.equals(c2.isHostOnly());
            if (h1 != h2) {
                return h1 ? -1 : 1;
            }
            // 3. Domain-Länge (absteigend)
            final int d1 = c1.getDomain() != null ? c1.getDomain().length() : 0;
            final int d2 = c2.getDomain() != null ? c2.getDomain().length() : 0;
            if (d1 != d2) {
                return Integer.compare(d2, d1);
            }
            return 0;
        }
    };

    public String getCookieString(Request request, URL url) {
        if (getCookies().isEmpty()) {
            return null;
        }
        final Map<String, List<Cookie>> keyValues = new LinkedHashMap<String, List<Cookie>>();
        final StringBuilder cookieString = new StringBuilder();
        final List<Cookie> toSend = new ArrayList<Cookie>();
        for (final Cookie cookie : getCookies()) {
            if (cookie.isExpired()) {
                continue;
            } else if (!cookie.isValid()) {
                continue;
            } else if (!cookie.matches(url)) {
                continue;
            }
            toSend.add(cookie);
        }
        for (final Cookie cookie : toSend) {
            List<Cookie> list = keyValues.get(cookie.getKey());
            if (list == null) {
                list = new ArrayList<Cookie>();
                keyValues.put(cookie.getKey(), list);
            }
            list.add(cookie);
        }
        for (List<Cookie> values : keyValues.values()) {
            if (values.size() == 1) {
                continue;
            }
            Collections.sort(values, BEST_MATCH_COMPARATOR);
        }
        for (final Entry<String, List<Cookie>> keyValue : keyValues.entrySet()) {
            if (cookieString.length() > 0) {
                cookieString.append("; ");
            }
            /*
             * only send one cookie per key: a single cookie, the preferred custom cookie or (default/firefox handling) the best match, all
             * sorted to the first position by BEST_MATCH_COMPARATOR
             */
            final List<Cookie> values = keyValue.getValue();
            cookieString.append(keyValue.getKey()).append("=");
            cookieString.append(StringUtils.valueOrEmpty(values.get(0).getValue()));
        }
        return cookieString.toString();
    }

    public Cookie get(URL url, final String key, final String valuePattern) {
        final List<Cookie> cookies = list(url, key);
        if (cookies == null) {
            return null;
        }
        if (valuePattern == null) {
            return cookies.get(0);
        }
        final Pattern pattern = Pattern.compile(valuePattern);
        for (Cookie cookie : cookies) {
            final String cookieValue = cookie.getValue();
            if (cookieValue != null && pattern.matcher(cookieValue).matches()) {
                return cookie;
            }
        }
        return null;
    }

    @Deprecated
    public Cookie get(final String key) {
        return get(null, key, null);
    }

    public List<Cookie> list(URL url, final String key) {
        if (key == null) {
            return null;
        }
        final List<Cookie> ret = new ArrayList<Cookie>();
        for (final Cookie cookie : this.getCookies()) {
            if (cookie.isExpired()) {
                continue;
            } else if (key.equals(cookie.getKey()) && (url == null || cookie.matches(url))) {
                ret.add(cookie);
            }
        }
        if (ret.size() == 0) {
            for (final Cookie cookie : this.getCookies()) {
                if (cookie.isExpired()) {
                    continue;
                } else if (key.equalsIgnoreCase(cookie.getKey()) && (url == null || cookie.matches(url)) && !ret.contains(cookie)) {
                    ret.add(cookie);
                }
            }
        }
        if (ret.isEmpty()) {
            return null;
        }
        if (url != null) {
            /*
             * Only sort if an url is given, BEST_MATCH_COMPARATOR (custom cookie first, longest path, hostOnly, longest domain) is about
             * the cookie that would be sent to this url. Without url the result keeps the insertion order, so get(key) may return a server
             * cookie even if a custom/manual cookie with the same key exists.
             */
            Collections.sort(ret, BEST_MATCH_COMPARATOR);
        }
        return ret;
    }

    public Cookie get(URL url, final String key) {
        return get(url, key, null);
    }

    public List<Cookie> getCookies() {
        return this.cookies;
    }

    public boolean isEmpty() {
        return this.getCookies().isEmpty();
    }

    @Deprecated
    public boolean remove(final Cookie cookie) {
        return removeCookieByIdentity(cookie);
    }

    public boolean removeCookieByIdentity(final Cookie cookie) {
        return cookie != null && getCookies().removeIf(new Predicate<Cookie>() {
            @Override
            public boolean test(Cookie t) {
                return t == cookie;
            }
        });
    }

    public boolean removeCookiesByIdentity(final List<Cookie> cookies) {
        return cookies != null && getCookies().removeIf(new Predicate<Cookie>() {
            final IdentityHashMap<Cookie, Object> removeCookies = new IdentityHashMap<Cookie, Object>();
            {
                for (Cookie cookie : cookies) {
                    removeCookies.put(cookie, this);
                }
            }

            @Override
            public boolean test(Cookie cookie) {
                return removeCookies.containsKey(cookie);
            }
        });
    }

    /**
     * Remove all Cookies from current session, based on keyName
     *
     */
    @Deprecated
    public boolean remove(final String keyName) {
        if (keyName == null) {
            return false;
        }
        boolean ret = cookies.removeIf(new Predicate<Cookie>() {
            @Override
            public boolean test(Cookie cookie) {
                return keyName.equals(cookie.getKey());
            }
        });
        if (ret) {
            return true;
        }
        ret = cookies.removeIf(new Predicate<Cookie>() {
            @Override
            public boolean test(Cookie cookie) {
                return keyName.equalsIgnoreCase(cookie.getKey());
            }
        });
        return ret;
    }

    @Override
    public String toString() {
        final StringBuilder ret = new StringBuilder();
        for (final Cookie el : this.getCookies()) {
            if (ret.length() > 0) {
                ret.append("\r\n");
            }
            ret.append(el.toString());
        }
        return ret.toString();
    }
}
