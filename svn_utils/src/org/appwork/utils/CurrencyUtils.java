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

import java.util.Collections;
import java.util.Currency;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

public class CurrencyUtils {

    private static final Map<String, Set<Currency>> SYMBOL_TO_CURRENCIES;
    private static final Map<String, Currency>      PRIMARY_SYMBOL_MAP;
    static {
        // Priority locales determine which currency wins for ambiguous symbols like "$" or "kr"
        final Locale[] priorityLocales = new Locale[] { Locale.US, Locale.GERMANY, Locale.UK, Locale.JAPAN, Locale.CANADA, new Locale("en", "AU"), new Locale("de", "CH") };
        final Set<Locale> orderedLocales = new LinkedHashSet<Locale>();
        Collections.addAll(orderedLocales, priorityLocales);
        Collections.addAll(orderedLocales, Locale.getAvailableLocales());
        final Map<String, Set<Currency>> allMatches = new HashMap<String, Set<Currency>>();
        final Map<String, Currency> primary = new HashMap<String, Currency>();
        final Set<Currency> currencies = Currency.getAvailableCurrencies();
        for (Locale locale : orderedLocales) {
            for (Currency currency : currencies) {
                final String symbol = currency.getSymbol(locale);
                // Skip entries where the JDK falls back to the 3-letter ISO code itself
                if (symbol != null && !symbol.isEmpty() && !symbol.equals(currency.getCurrencyCode())) {
                    Set<Currency> set = allMatches.get(symbol);
                    if (set == null) {
                        set = new LinkedHashSet<Currency>();
                        allMatches.put(symbol, set);
                    }
                    set.add(currency);
                    if (!primary.containsKey(symbol)) {
                        primary.put(symbol, currency);
                    }
                }
            }
        }
        // Also map direct ISO 4217 codes (e.g., "USD", "EUR") and common ASCII aliases
        for (final Currency currency : currencies) {
            final String code = currency.getCurrencyCode();
            primary.putIfAbsent(code, currency);
        }
        SYMBOL_TO_CURRENCIES = Collections.unmodifiableMap(allMatches);
        PRIMARY_SYMBOL_MAP = Collections.unmodifiableMap(primary);
    }

    /** Returns the highest-priority Currency for a symbol (e.g. "$" -> USD, "€" -> EUR), or null. */
    public static Currency resolvePrimary(String symbol) {
        if (symbol == null) {
            return null;
        }
        final String trimmed = symbol.trim();
        final Currency direct = PRIMARY_SYMBOL_MAP.get(trimmed);
        if (direct != null) {
            return direct;
        }
        // Fallback: try uppercase in case an ISO code like "usd" was passed
        return PRIMARY_SYMBOL_MAP.get(trimmed.toUpperCase(Locale.ROOT));
    }

    /** Returns all matching Currencies for an ambiguous symbol (e.g. "$" -> [USD, CAD, AUD, ...]). */
    public static Set<Currency> resolveAll(String symbol) {
        if (symbol == null) {
            return Collections.emptySet();
        }
        final Set<Currency> matches = SYMBOL_TO_CURRENCIES.get(symbol.trim());
        return matches != null ? Collections.unmodifiableSet(matches) : Collections.emptySet();
    }

}
