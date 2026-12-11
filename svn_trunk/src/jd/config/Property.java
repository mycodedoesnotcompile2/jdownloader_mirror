//    jDownloader - Downloadmanager
//    Copyright (C) 2008  JD-Team support@jdownloader.org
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
package jd.config;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.Charset;
import java.util.Iterator;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Objects;
import java.util.zip.GZIPInputStream;
import java.util.zip.GZIPOutputStream;

import org.appwork.exceptions.WTFException;
import org.appwork.storage.JSonStorage;
import org.appwork.storage.SimpleMapper;
import org.appwork.storage.TypeRef;
import org.appwork.storage.simplejson.MinimalMemoryMap;
import org.appwork.utils.DebugMode;
import org.appwork.utils.ReflectionUtils;
import org.appwork.utils.WeakObjectCache;
import org.appwork.utils.net.Base64InputStream;
import org.appwork.utils.net.Base64OutputStream;
import org.appwork.utils.net.CharSequenceInputStream;

/**
 * Von dieser Klasse kann abgeleitet werden wenn die Neue Klasse Properties unterstützen soll. Die SimpleGUI elemente nutzen das um einfache
 * Dialogelemente zu erstellen. Ein Automatisiertes speichern/laden wird dadurch möglich
 *
 * @author JD-Team
 *
 */
public class Property {
    private final static WeakObjectCache<String> DEDUPEMAP = new WeakObjectCache<String>(512) {
        @Override
        protected boolean equalsObject(String a, String b) {
            return a.equals(b);
        }

        @Override
        protected int hashCodeObject(String a) {
            return a.hashCode();
        }
    };

    public static String dedupeString(String string) {
        if (string == null) {
            return null;
        }
        synchronized (DEDUPEMAP) {
            return DEDUPEMAP.getOrPut(string);
        }
    }

    public static String returnDedupeStringInstance(String string) {
        if (string == null) {
            return null;
        }
        synchronized (DEDUPEMAP) {
            return DEDUPEMAP.get(string);
        }
    }

    private static final long  serialVersionUID  = -6093927038856757256L;
    /**
     * Null value used to remove a key completly.
     */
    public static final Object NULL              = new Object();
    private final Object       NEWIMPLEMENTATION = new Object();
    private Object[]           propertiesList    = null;

    private static class Helper {
        public static final boolean SORTED = DebugMode.TRUE_IN_IDE_ELSE_FALSE;

        public static boolean deleteKey(Object[] arr, String targetKey) {
            if (arr == null || targetKey == null) {
                return false;
            }
            // 1. Index per Binary Search finden (nutzt compareKeys, wo null > String ist)
            final int keyIndex = findKeyIndex(arr, targetKey);
            if (keyIndex < 0) {
                return false;
            }
            return deleteAtKeyIndex(arr, keyIndex);
        }

        public static boolean deleteAtKeyIndex(Object[] arr, int keyIndex) {
            if (arr == null || keyIndex < 0 || keyIndex >= arr.length || (keyIndex & 1) != 0) {
                throw new IllegalArgumentException("Ungültiger keyIndex: muss gerade und innerhalb des Arrays sein.");
            }
            if (arr[keyIndex] == null) {
                return false; // Slot ist bereits leer
            }
            // Aktives Ende nur im Bereich ab keyIndex bis Array-Ende suchen (spart Schritte links davon)
            final int activeLength = findActiveLengthFrom(arr, keyIndex);
            final int numElementsToMove = activeLength - keyIndex - 2;
            if (numElementsToMove > 0) {
                System.arraycopy(arr, keyIndex + 2, arr, keyIndex, numElementsToMove);
            }
            // Den letzten bisher aktiven Slot auf null setzen
            arr[activeLength - 2] = null;
            arr[activeLength - 1] = null;
            return true;
        }

        /**
         * Findet in O(log n) die Länge der aktiven (nicht-null) Elemente.
         */
        private static int findActiveLength(Object[] arr) {
            return findActiveLengthFrom(arr, 0);
        }

        public static int countActivePairs(Object[] arr) {
            if (arr == null || arr.length == 0) {
                return 0;
            }
            return findActiveLength(arr) >>> 1; // Entspricht findActiveLength(arr) / 2
        }

        public static int findFirstNullKeyIndex(Object[] arr) {
            if (arr == null || arr.length == 0) {
                return -1;
            }
            int firstNullIndex = findActiveLength(arr); // Nutzt findActiveLengthFrom(arr, 0)
            // Wenn firstNullIndex == arr.length, ist das Array komplett voll (kein null vorhanden)
            return firstNullIndex < arr.length ? firstNullIndex : -1;
        }

        private static int findActiveLengthFrom(Object[] arr, int startKeyIndex) {
            int lowPair = startKeyIndex >>> 1;
            int highPair = (arr.length >>> 1) - 1;
            int activePairs = lowPair;
            while (lowPair <= highPair) {
                int midPair = (lowPair + highPair) >>> 1;
                if (arr[midPair * 2] != null) {
                    activePairs = midPair + 1;
                    lowPair = midPair + 1;
                } else {
                    highPair = midPair - 1;
                }
            }
            return activePairs * 2;
        }

        public static Object get(Object[] arr, String targetKey) {
            final int keyIndex = findKeyIndex(arr, targetKey);
            return keyIndex >= 0 ? arr[keyIndex + 1] : null;
        }

        private static int findKeyIndex(Object[] arr, String targetKey) {
            if (arr == null || targetKey == null) {
                return -1;
            }
            int lowPair = 0;
            int highPair = (arr.length / 2) - 1;
            while (lowPair <= highPair) {
                int midPair = (lowPair + highPair) >>> 1;
                int keyIndex = midPair * 2;
                String currentKey = (String) arr[keyIndex];
                // null liegt immer rechts -> wir müssen nach links (highPair = midPair - 1)
                if (currentKey == null) {
                    highPair = midPair - 1;
                    continue;
                }
                int cmp = currentKey.compareTo(targetKey);
                if (cmp == 0) {
                    return keyIndex;
                } else if (cmp < 0) {
                    lowPair = midPair + 1;
                } else {
                    highPair = midPair - 1;
                }
            }
            return -1;
        }

        public static void sortFlatKeyValueArray(Object[] arr) {
            if (arr == null || arr.length <= 2) {
                return;
            }
            if (arr.length % 2 != 0) {
                throw new IllegalArgumentException("Array-Länge muss gerade sein (Key-Value-Paare).");
            }
            // Wir arbeiten auf Paar-Indizes: 0 bis (arr.length / 2) - 1
            quickSortPairs(arr, 0, (arr.length / 2) - 1);
        }

        private static void quickSortPairs(Object[] arr, int lowPair, int highPair) {
            if (lowPair >= highPair) {
                return;
            }
            int pivotIndex = partition(arr, lowPair, highPair);
            quickSortPairs(arr, lowPair, pivotIndex - 1);
            quickSortPairs(arr, pivotIndex + 1, highPair);
        }

        private static int partition(Object[] arr, int lowPair, int highPair) {
            // Pivot-Element (immer aus der Mitte wählen, um O(n²) bei vorsortierten Arrays zu vermeiden)
            int midPair = lowPair + (highPair - lowPair) / 2;
            swapPairs(arr, midPair, highPair);
            String pivotKey = (String) arr[highPair * 2];
            int i = lowPair;
            for (int j = lowPair; j < highPair; j++) {
                String currentKey = (String) arr[j * 2];
                // Lexikografischer Vergleich (UTF-16 Code-Units, identisch zu < / >)
                if (compareKeys(currentKey, pivotKey) < 0) {
                    swapPairs(arr, i, j);
                    i++;
                }
            }
            swapPairs(arr, i, highPair);
            return i;
        }

        public static Object[] put(Object[] arr, String key, Object value) {
            if (key == null) {
                throw new IllegalArgumentException("Key darf nicht null sein.");
            }
            if (arr == null || arr.length == 0) {
                return new Object[] { key, value };
            }
            // 1. Binary Search: Gibt entweder den exakten keyIndex (>= 0) zurück,
            // oder die codierte Einfügeposition (-(insertionIndex) - 1)
            int searchResult = findKeyIndexOrInsertionPoint(arr, key);
            // Fall A: Key existiert bereits -> Value einfach überschreiben
            if (searchResult >= 0) {
                arr[searchResult + 1] = value;
                return arr;
            }
            // Fall B: Key ist neu -> exakte Einfügeposition dekodieren
            int insertionKeyIndex = -(searchResult + 1);
            int activeLength = findActiveLength(arr);
            // Prüfen, ob noch Platz im bestehenden Array ist (entspricht findFirstNullKeyIndex != -1)
            if (activeLength < arr.length) {
                int elementsToMove = activeLength - insertionKeyIndex;
                if (elementsToMove > 0) {
                    System.arraycopy(arr, insertionKeyIndex, arr, insertionKeyIndex + 2, elementsToMove);
                }
                arr[insertionKeyIndex] = key;
                arr[insertionKeyIndex + 1] = value;
                return arr;
            }
            // Fall C: Kein null-Slot mehr frei (-1) -> Neues, größeres Array anlegen
            // Kapazität verdoppeln (mindestens +2 Slots)
            int newLength = Math.max(arr.length * 2, arr.length + 2);
            Object[] newArr = new Object[newLength];
            // 1. Alles VOR der Einfügeposition kopieren
            if (insertionKeyIndex > 0) {
                System.arraycopy(arr, 0, newArr, 0, insertionKeyIndex);
            }
            // 2. Neues Paar direkt an der richtigen Position einsetzen
            newArr[insertionKeyIndex] = key;
            newArr[insertionKeyIndex + 1] = value;
            // 3. Alles AB der Einfügeposition um 2 Plätze versetzt kopieren
            int remainingElements = arr.length - insertionKeyIndex;
            if (remainingElements > 0) {
                System.arraycopy(arr, insertionKeyIndex, newArr, insertionKeyIndex + 2, remainingElements);
            }
            return newArr;
        }

        private static int findKeyIndexOrInsertionPoint(Object[] arr, String targetKey) {
            int lowPair = 0;
            int highPair = (arr.length >>> 1) - 1;
            while (lowPair <= highPair) {
                int midPair = (lowPair + highPair) >>> 1;
                int keyIndex = midPair * 2;
                String currentKey = (String) arr[keyIndex];
                if (currentKey == null) {
                    highPair = midPair - 1;
                    continue;
                }
                int cmp = currentKey.compareTo(targetKey);
                if (cmp == 0) {
                    return keyIndex;
                } else if (cmp < 0) {
                    lowPair = midPair + 1;
                } else {
                    highPair = midPair - 1;
                }
            }
            // lowPair * 2 ist genau der Index, an dem targetKey einsortiert werden muss
            return -(lowPair * 2 + 1);
        }

        private static int compareKeys(String a, String b) {
            if (a == b) {
                return 0; // Deckt auch (null == null) ab!
            }
            if (a == null) {
                return 1; // a ist null -> nach rechts
            }
            if (b == null) {
                return -1; // b ist null -> a bleibt links
            }
            return a.compareTo(b);
        }

        private static void swapPairs(Object[] arr, int pairA, int pairB) {
            if (pairA == pairB) {
                return;
            }
            int idxA = pairA * 2;
            int idxB = pairB * 2;
            // Key tauschen
            Object tempKey = arr[idxA];
            arr[idxA] = arr[idxB];
            arr[idxB] = tempKey;
            // Value tauschen
            Object tempVal = arr[idxA + 1];
            arr[idxA + 1] = arr[idxB + 1];
            arr[idxB + 1] = tempVal;
        }
    }

    private void ensureCapacity(final int capacity) {
        synchronized (NEWIMPLEMENTATION) {
            if (propertiesList == null) {
                propertiesList = new Object[capacity * 2];
            } else {
                final int length = propertiesList.length;
                final int grow = (capacity * 2) - length;
                if (grow > 0) {
                    final Object[] tmpPropertiesList = new Object[length + grow];
                    System.arraycopy(propertiesList, 0, tmpPropertiesList, 0, length);
                }
            }
        }
    }

    private boolean putObject(String key, Object value) {
        synchronized (NEWIMPLEMENTATION) {
            if (propertiesList == null && (value == null || value == NULL)) {
                return false;
            }
            if (key == null) {
                return false;
            }
            ensureCapacity(1);
            final Object[] propertiesList = this.propertiesList;
            final int length = propertiesList.length;
            int index = getObjectIndex(key);
            if (index != -1) {
                if (value == null || value == NULL) {
                    if (Helper.SORTED) {
                        return Helper.deleteKey(propertiesList, key);
                    } else {
                        propertiesList[index] = null;
                        propertiesList[index + 1] = null;
                        return true;
                    }
                } else {
                    final int writeIndex = index + 1;
                    final Object old = propertiesList[writeIndex];
                    if (value instanceof String) {
                        propertiesList[writeIndex] = dedupeValueString(key, (String) value);
                    } else {
                        propertiesList[writeIndex] = value;
                    }
                    if (old == null && value != null) {
                        return true;
                    } else {
                        return !old.equals(value);
                    }
                }
            } else if (value == null || value == NULL) {
                return false;
            }
            if (Helper.SORTED) {
                final Object[] maybeNewPropertiesList = Helper.put(propertiesList, key, value instanceof String ? dedupeValueString(key, (String) value) : value);
                if (maybeNewPropertiesList != propertiesList) {
                    this.propertiesList = maybeNewPropertiesList;
                }
                return true;
            } else {
                for (index = 0; index < length; index += 2) {
                    if (propertiesList[index] == null) {
                        propertiesList[index] = dedupeKeyString(key);
                        if (value instanceof String) {
                            propertiesList[index + 1] = dedupeValueString(key, (String) value);
                        } else {
                            propertiesList[index + 1] = value;
                        }
                        return true;
                    }
                }
                final Object[] tmpPropertiesList = new Object[length + 2];
                System.arraycopy(propertiesList, 0, tmpPropertiesList, 0, length);
                tmpPropertiesList[length] = dedupeKeyString(key);
                if (value instanceof String) {
                    tmpPropertiesList[length + 1] = dedupeValueString(key, (String) value);
                } else {
                    tmpPropertiesList[length + 1] = value;
                }
                this.propertiesList = tmpPropertiesList;
                return true;
            }
        }
    }

    private Object getObject(String key) {
        synchronized (NEWIMPLEMENTATION) {
            final Object[] propertiesList = this.propertiesList;
            if (propertiesList != null && key != null) {
                if (Helper.SORTED) {
                    final Object value = Helper.get(propertiesList, key);
                    if (DebugMode.TRUE_IN_IDE_ELSE_FALSE) {
                        if (!Objects.equals(value, _getObject_old(key))) {
                            DebugMode.debugger();
                            return _getObject_old(key);
                        }
                    }
                    return value;
                }
                return _getObject_old(key);
            }
        }
        return null;
    }

    private Object _getObject_old(String key) {
        synchronized (NEWIMPLEMENTATION) {
            final Object[] propertiesList = this.propertiesList;
            if (propertiesList != null && key != null) {
                final int length = propertiesList.length;
                for (int index = 0; index < length; index += 2) {
                    if (key.equals(propertiesList[index])) {
                        return propertiesList[index + 1];
                    }
                }
            }
        }
        return null;
    }

    private int getObjectIndex(String key) {
        synchronized (NEWIMPLEMENTATION) {
            final Object[] propertiesList = this.propertiesList;
            if (propertiesList != null && key != null) {
                if (Helper.SORTED) {
                    final int index = Helper.findKeyIndex(propertiesList, key);
                    if (DebugMode.TRUE_IN_IDE_ELSE_FALSE) {
                        if (index != _getObjectIndex_old(key)) {
                            DebugMode.debugger();
                            return _getObjectIndex_old(key);
                        }
                    }
                    return index;
                }
                return _getObjectIndex_old(key);
            }
        }
        return -1;
    }

    private int _getObjectIndex_old(String key) {
        synchronized (NEWIMPLEMENTATION) {
            final Object[] propertiesList = this.propertiesList;
            if (propertiesList != null && key != null) {
                final int length = propertiesList.length;
                for (int index = 0; index < length; index += 2) {
                    if (key.equals(propertiesList[index])) {
                        return index;
                    }
                }
            }
        }
        return -1;
    }

    public Property() {
    }

    public boolean removeProperty(String key) {
        return setProperty(key, Property.NULL);
    }

    /**
     * Gibt einen Boolean zu key zurück. Es wird versuchtden Wert zu einem passendem Wert umzuformen
     *
     * @param key
     * @return
     */
    public Boolean getBooleanProperty(final String key) {
        return getBooleanProperty(key, false);
    }

    public <T> T getObjectProperty(String key, TypeRef<T> typeRef) {
        final Object raw = getProperty(key);
        if (raw == null) {
            return null;
        } else if (typeRef.getType().equals(raw.getClass())) {
            return (T) raw;
        } else {
            final T ret = JSonStorage.convert(raw, typeRef);
            setProperty(key, ret);
            return ret;
        }
    }

    public Boolean getBooleanProperty(final String key, final boolean def) {
        return getBooleanProperty(key, (Boolean) def);
    }

    public Boolean getBooleanProperty(final String key, final Boolean def) {
        try {
            final Object value = getProperty(key, def);
            if (value instanceof Boolean) {
                return (Boolean) value;
            } else if (value == null) {
                return def;
            } else {
                final String stringValue = String.valueOf(value);
                if (stringValue != null) {
                    if ("true".equalsIgnoreCase(stringValue) || "1".equals(stringValue)) {
                        return true;
                    } else if ("false".equalsIgnoreCase(stringValue) || "0".equals(stringValue)) {
                        return false;
                    } else {
                        return stringValue.length() > 0;
                    }
                }
            }
        } catch (final Exception e) {
        }
        return def;
    }

    /**
     * Gibt einen Integerwert zu key zurück. Es wird versucht, den Wert zu einem passendem Integer umzuformen
     *
     * @param key
     *            Schlüssel des Wertes
     * @return Der Wert
     */
    public int getIntegerProperty(final String key) {
        return getIntegerProperty(key, -1);
    }

    public int getIntegerProperty(final String key, final int def) {
        try {
            final Object value = getProperty(key, def);
            if (value instanceof String) {
                return Integer.parseInt((String) value);
            } else if (value instanceof Number) {
                return ((Number) value).intValue();
            }
        } catch (final Exception e) {
        }
        return def;
    }

    /**
     * @since JD2
     */
    public long getLongProperty(final String key, final long def) {
        try {
            final Object value = getProperty(key, def);
            if (value instanceof String) {
                return Long.parseLong((String) value);
            } else if (value instanceof Number) {
                return ((Number) value).longValue();
            }
        } catch (final Exception e) {
        }
        return def;
    }

    public int getPropertiesSize() {
        synchronized (NEWIMPLEMENTATION) {
            final Object[] propertiesList = this.propertiesList;
            if (propertiesList != null) {
                if (Helper.SORTED) {
                    final int ret = Helper.countActivePairs(propertiesList);
                    if (DebugMode.TRUE_IN_IDE_ELSE_FALSE) {
                        if (ret != _getPropertiesSize_old()) {
                            DebugMode.debugger();
                            return _getPropertiesSize_old();
                        }
                    }
                }
            }
            return _getPropertiesSize_old();
        }
    }

    private int _getPropertiesSize_old() {
        synchronized (NEWIMPLEMENTATION) {
            final Object[] propertiesList = this.propertiesList;
            int size = 0;
            if (propertiesList != null) {
                final int length = propertiesList.length;
                for (int index = 0; index < length; index += 2) {
                    if (propertiesList[index] != null) {
                        size++;
                    }
                }
            }
            return size;
        }
    }

    /**
     * returns a copy of the internal Map
     *
     * @return
     */
    public Map<String, Object> getProperties() {
        synchronized (NEWIMPLEMENTATION) {
            final Object[] propertiesList = this.propertiesList;
            final int size = getPropertiesSize();
            final Map<String, Object> ret = newMapInstance(size);
            if (propertiesList != null && size > 0) {
                final int length = propertiesList.length;
                for (int index = 0; index < length; index += 2) {
                    if (propertiesList[index] != null) {
                        ret.put((String) propertiesList[index], propertiesList[index + 1]);
                    }
                }
            }
            return ret;
        }
    }

    public static Map<String, Object> newMapInstance(int size) {
        return new MinimalMemoryMap<String, Object>(size);
    }

    /**
     * Returns the value for key
     *
     * @param key
     * @return Value for key
     */
    public Object getProperty(final String key) {
        if (key == null) {
            throw new WTFException("key ==null is forbidden!");
        } else {
            return getObject(key);
        }
    }

    /**
     * Returns the value for key, and if none is set def
     *
     * @param key
     * @param def
     * @return value
     */
    public Object getProperty(final String key, final Object def) {
        Object ret = getProperty(key);
        if (def instanceof Number && ret instanceof Number) {
            if (def.getClass().equals(ret.getClass())) {
                return ret;
            } else {
                ret = ReflectionUtils.cast(ret, def.getClass());
            }
        }
        if (ret == null) {
            return def;
        } else {
            return ret;
        }
    }

    /**
     * Gibt einen String zu key zurück. Es wird versuchtden Wert zu einem passendem Wert umzuformen
     *
     * @param key
     * @return
     */
    public String getStringProperty(final String key) {
        return getStringProperty(key, null);
    }

    public String getStringProperty(final String key, final String def) {
        try {
            final Object r = getProperty(key, def);
            final String ret = (r == null) ? null : r.toString();
            return ret;
        } catch (final Exception e) {
            return def;
        }
    }

    public boolean hasProperty(final String key) {
        if (key == null) {
            throw new WTFException("key ==null is forbidden!");
        } else {
            return getObjectIndex(key) != -1;
        }
    }

    protected Map<String, Object> optimizeMapInstance(final Map<String, Object> map) {
        if (map != null && map.size() > 0) {
            final Map<String, Object> ret = newMapInstance(0);
            final Iterator<Entry<String, Object>> it = map.entrySet().iterator();
            while (it.hasNext()) {
                final Entry<String, Object> next = it.next();
                String key = next.getKey();
                Object value = next.getValue();
                if (key == null || value == null) {
                    continue;
                } else {
                    key = dedupeKeyString(key);
                    if (value instanceof Map) {
                        value = optimizeMapInstance((Map<String, Object>) value);
                        if (value != null) {
                            ret.put(key, value);
                        }
                    } else if (value instanceof String) {
                        ret.put(key, dedupeValueString(key, (String) value));
                    } else {
                        ret.put(key, value);
                    }
                }
            }
            if (ret.size() > 0) {
                return ret;
            } else {
                return null;
            }
        } else {
            return null;
        }
    }

    protected String dedupeValueString(String key, String value) {
        return dedupeString(value);
    }

    protected String dedupeKeyString(String key) {
        return dedupeString(key);
    }

    public void setProperties(final Map<String, Object> properties) {
        final Map<String, Object> newProperties = optimizeMapInstance(properties);
        if (newProperties != null && newProperties.size() > 0) {
            synchronized (NEWIMPLEMENTATION) {
                propertiesList = null;
                ensureCapacity(newProperties.size());
                for (final Entry<String, Object> entry : newProperties.entrySet()) {
                    putObject(entry.getKey(), entry.getValue());
                }
            }
        } else {
            synchronized (NEWIMPLEMENTATION) {
                propertiesList = null;
            }
        }
    }

    public static final Charset UTF8 = Charset.forName("UTF-8");

    public void setCompressedProperty(final String key, final Object value) {
        final ByteArrayOutputStream bos = new ByteArrayOutputStream();
        final Base64OutputStream b64os = new Base64OutputStream(bos);
        final SimpleMapper mapper = new SimpleMapper() {
            @Override
            protected void initMapper() {
            }

            @Override
            public boolean isPrettyPrintEnabled() {
                return false;
            }
        };
        try {
            final GZIPOutputStream gos = new GZIPOutputStream(b64os);
            mapper.writeObject(gos, value);
            gos.close();
            setProperty(key + ".gz", new String(bos.toByteArray(), UTF8));
        } catch (IOException e) {
            throw new WTFException(e);
        }
    }

    public boolean hasCompressedProperty(final String key) {
        return hasProperty(key + ".gz");
    }

    public <T> T getCompressedProperty(final String key, TypeRef<T> typeRef) {
        String compressedGZJSonString = getStringProperty(key + ".gz");
        if (compressedGZJSonString == null) {
            // old key from UsenetFile
            compressedGZJSonString = getStringProperty(key);
        }
        if (compressedGZJSonString == null) {
            return null;
        }
        try {
            final InputStream is = new GZIPInputStream(new Base64InputStream(new CharSequenceInputStream(compressedGZJSonString, UTF8)));
            final T ret = JSonStorage.getMapper().inputStreamToObject(is, typeRef);
            return ret;
        } catch (IOException e) {
            throw new WTFException(e);
        }
    }

    /**
     * Stores a value. Warning: DO not store other stuff than primitives/lists/maps!!
     *
     * @param key
     * @param value
     */
    public boolean setProperty(String key, Object value) {
        if (key == null) {
            throw new WTFException("key ==null is forbidden!");
        }
        return putObject(key, value);
    }

    /**
     * GIbt die Proprties als String zurück
     *
     * @return PropertyString
     */
    @Override
    public String toString() {
        final Map<String, Object> lInternal = getProperties();
        if (lInternal == null || lInternal.size() == 0) {
            return "Property: empty";
        } else {
            synchronized (lInternal) {
                return "Property: " + lInternal;
            }
        }
    }
}