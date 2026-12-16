/*
 * Copyright 2020-2026 the original author or authors.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package com.apicatalog.jsonld.lang;

import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.SequencedCollection;
import java.util.Set;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import com.apicatalog.web.uri.UriUtils;

/**
 * Provides predicates for recognizing JSON-LD object types and operations for
 * retrieving and accumulating their associated values.
 *
 * <p>
 * Includes experimental support for JSON-LD-star annotations and embedded
 * nodes.
 *
 * @since 2.0.0
 */
public final class JsonLdAdapter {

    private static final Set<String> GRAPH_ALLOWED_KEYS = Set.of(
            Keywords.GRAPH,
            Keywords.ID,
            Keywords.INDEX,
            Keywords.CONTEXT);

    private static final Collection<String> VALUE_KEYWORDS = Set.of(
            Keywords.TYPE,
            Keywords.VALUE,
            Keywords.DIRECTION,
            Keywords.LANGUAGE,
            Keywords.INDEX,
            Keywords.ANNOTATION);

    /**
     * Determines whether the supplied object is a JSON-LD node object.
     *
     * @param node the candidate node object
     * @return {@code true} if the object satisfies the structural requirements of a
     *         node object
     * @see <a href="https://www.w3.org/TR/json-ld11/#dfn-node-object">Node
     *      Object</a>
     */
    public static boolean isNode(Object node) {
        return node instanceof Map<?, ?> map
                && ((!map.containsKey(Keywords.VALUE)
                        && !map.containsKey(Keywords.LIST)
                        && !map.containsKey(Keywords.SET))
                        || Set.of(Keywords.CONTEXT, Keywords.GRAPH).containsAll(map.keySet()));
    }

    /**
     * Determines whether the supplied object is a node reference.
     *
     * <p>
     * A node reference identifies a node by its {@code @id} without containing
     * additional properties.
     *
     * @param node the candidate node reference
     * @return {@code true} if the object consists exclusively of {@code @id}
     * @see <a href="https://www.w3.org/TR/json-ld11/#node-identifiers">Node
     *      Identifiers</a>
     */
    public static boolean isReference(Object node) {
        return node instanceof Map<?, ?> map
                && map.size() == 1
                && map.containsKey(Keywords.ID);
    }

    /**
     * Determines whether the supplied object satisfies the structural requirements
     * of a JSON-LD graph object.
     * 
     * @param node the object to inspect
     * @return {@code true} if the object satisfies the graph object requirements
     * @see <a href="https://www.w3.org/TR/json-ld11/#graph-objects">Graph
     *      Objects</a>
     */
    public static boolean isGraph(Object node) {
        return node instanceof Map<?, ?> map
                && map.containsKey(Keywords.GRAPH)
                && GRAPH_ALLOWED_KEYS.containsAll(map.keySet());
    }

    /**
     * Determines whether a graph object has no explicit graph identifier.
     *
     * @param node the candidate graph object
     * @return {@code true} if the map represents a graph object without {@code @id}
     * @see <a href="https://www.w3.org/TR/json-ld11/#graph-objects">Graph
     *      Objects</a>
     */
    public static final boolean isSimpleGraph(Map<?, ?> node) {
        return isGraph(node) && !node.containsKey(Keywords.ID);
    }

    /**
     * Determines whether the supplied object does not satisfy the structural
     * requirements of a JSON-LD graph object.
     * 
     * @param node the object to inspect
     * @return {@code true} if the object is not a graph object
     * @see <a href="https://www.w3.org/TR/json-ld11/#graph-objects">Graph
     *      Objects</a>
     */
    public static boolean isNotGraph(Object node) {
        return node == null
                || !(node instanceof Map<?, ?> map)
                || !map.containsKey(Keywords.GRAPH)
                || !GRAPH_ALLOWED_KEYS.containsAll(map.keySet());
    }

    /**
     * Determines whether the supplied object is a {@link Map} that contains an
     * {@code @default} keyword.
     *
     * @param node the object to inspect
     * @return {@code true} if the object contains {@code @default}
     * @see <a href="https://www.w3.org/TR/json-ld11/#dfn-default-object">Default
     *      Object</a>
     */
    public static boolean isDefault(Object node) {
        return node instanceof Map<?, ?> map && map.keySet().contains(Keywords.DEFAULT);
    }

    /**
     * Retrieves the value associated with {@code @default}.
     *
     * @param node the default object
     * @return the default value, or an empty {@link Optional} if unavailable
     * @see <a href="https://www.w3.org/TR/json-ld11/#dfn-default-object">Default
     *      Object</a>
     */
    public static Optional<?> findDefaultValue(Object node) {
        return node instanceof Map<?, ?> map
                ? Optional.ofNullable(map.get(Keywords.DEFAULT))
                : Optional.empty();
    }

    /**
     * Determines whether the supplied object satisfies the structural requirements
     * of a JSON-LD list object.
     *
     * <p>
     * A list object contains {@code @list} and may additionally contain
     * {@code @index}, but no other entries.
     *
     * @param node the object to inspect
     * @return {@code true} if the object satisfies the list object requirements
     * @see <a href="https://www.w3.org/TR/json-ld11/#dfn-list-object">List
     *      Object</a>
     */
    public static boolean isList(Map<?, ?> node) {
        return node.containsKey(Keywords.LIST)
                && (node.size() == 1
                        || node.size() == 2
                                && node.containsKey(Keywords.INDEX));
    }

    /**
     * Creates a JSON-LD list object containing the supplied property value.
     *
     * <p>
     * A collection is used as the list contents; any other property value becomes
     * the sole list element.
     *
     * @param node the property value to represent as a list
     * @return the corresponding JSON-LD list object
     * @see <a href="https://www.w3.org/TR/json-ld11/#lists">Lists</a>
     */
    public static Map<String, ?> toList(Object node) {
        return node instanceof Collection
                ? Map.of(Keywords.LIST, node)
                : Map.of(Keywords.LIST, List.of(node));
    }

    /**
     * Determines whether the supplied object contains the {@code @value} keyword.
     *
     * @param node the object to inspect
     * @return {@code true} if the object contains {@code @value}
     * @see <a href="https://www.w3.org/TR/json-ld11/#value-objects">Value
     *      Objects</a>
     */
    public static boolean isValueNode(Map<?, ?> node) {
        return node.containsKey(Keywords.VALUE);
    }

    /**
     * Determines whether the supplied object contains a keyword or property that is
     * not permitted by the value object structure recognized here.
     * 
     * @param node the object to inspect
     * @return {@code true} if the object does not satisfy the allowed-key
     *         requirements
     * @see <a href="https://www.w3.org/TR/json-ld11/#value-objects">Value
     *      Objects</a>
     */
    public static boolean isNotValueNode(Object node) {
        return !(node instanceof Map map && VALUE_KEYWORDS.containsAll(map.keySet()));
    }

    /**
     * Retrieves the value associated with {@code @value} in a value object.
     *
     * @param node the value object to inspect
     * @return the associated value, or an empty {@link Optional} if the object is
     *         not a map or its {@code @value} value is {@code null}
     * @see <a href="https://www.w3.org/TR/json-ld11/#value-objects">Value
     *      Objects</a>
     */
    public static Optional<Object> findValue(Object node) {
        return (node instanceof Map<?, ?> map)
                ? Optional.ofNullable(map.get(Keywords.VALUE))
                : Optional.empty();
    }

    /* --- */

    /**
     * Adds a property value to the supplied result map, representing the property
     * values as a collection.
     *
     * <p>
     * If the property already exists, its existing value is retained and the
     * supplied value is appended. Collection arguments contribute their individual
     * elements.
     *
     * @param result the map containing the property values
     * @param key    the property name
     * @param value  the property value to add
     */
    public static void setOrAdd(
            Map<String, Object> result,
            String key,
            Object value) {
        setOrAdd(result, key, value, true);
    }

    /**
     * Sets or appends property values in the supplied map.
     *
     * <p>
     * The {@code asArray} flag controls whether a newly assigned property value is
     * represented as a collection. When disabled, single-element collections may be
     * unwrapped. When a property already exists, its existing values are retained
     * and the supplied values are appended.
     *
     * <p>
     * A {@code null} property value assigned to an absent property is represented
     * by an empty collection when {@code asArray} is enabled.
     *
     * @param source  the map containing the property values
     * @param key     the property name
     * @param value   the property value to set or append
     * @param asArray whether a newly assigned property value must be represented as
     *                a collection
     */
    public static void setOrAdd(
            final Map<String, Object> source,
            final String key,
            final Object value,
            final boolean asArray) {

        var previous = source.get(key);

        if (previous == null) {
            if (value instanceof SequencedCollection<?> array) {
                if (!asArray && array.size() == 1) {
                    source.put(key, array.getFirst());
                    return;
                }
                source.put(key, value);
                return;
            }
            if (asArray) {
                if (value == null) {
                    source.put(key, List.of());
                    return;
                }
                source.put(key, List.of(value));
                return;
            }
            source.put(key, value);
            return;
        }

        final Collection<Object> array;

        if (previous instanceof ArrayList<?> list) {

            @SuppressWarnings("unchecked")
            var typedList = (Collection<Object>) list;

            if (!asArray && typedList.isEmpty()) {
                if (value instanceof Collection<?> single && single.size() == 1) {
                    source.put(key, single.iterator().next());
                    return;
                }

                source.put(key, value);
                return;
            }

            array = typedList;

        } else if (previous instanceof Collection<?> col) {

            if (!asArray && col.isEmpty()) {
                if (value instanceof Collection<?> single && single.size() == 1) {
                    source.put(key, single.iterator().next());
                    return;
                }

                source.put(key, value);
                return;
            }

            array = new ArrayList<Object>(col);
            source.put(key, array);

        } else {
            array = new ArrayList<>();
            array.add(previous);
            source.put(key, array);
        }

        if (value instanceof Collection<?> col) {
            array.addAll(col);
        } else {
            array.add(value);
        }
    }

    /* ------ JSON-LD-STAR (Experimental) ----- */

    /**
     * Determines whether the supplied structure satisfies the JSON-LD-star
     * annotation requirements implemented by this class.
     * 
     * @param node the annotation structure to inspect
     * @return {@code true} if the structure satisfies these requirements
     */
    public static boolean isAnnotation(final Object node) {

        if (node instanceof Collection<?> array) {
            for (final var element : array) {
                if (!isAnnotation(element)) {
                    return false;
                }
            }
            return true;
        }

        if (node instanceof Map<?, ?> map) {
            for (final var entry : map.entrySet()) {
                if (!(entry.getKey() instanceof String key)
                        || (Keywords.ANNOTATION.equals(key)
                                && !isAnnotation(entry.getValue()))
                        || (Keywords.matchForm(key)
                                && !Keywords.TYPE.equals(key)
                                && !Keywords.REVERSE.equals(key))) {
                    return false;
                }
            }
            return true;
        }
        return false;
    }

    /**
     * Determines whether the supplied object satisfies the structural requirements
     * for an embedded node.
     * 
     * @param node the object to inspect
     * @return {@code true} if the object satisfies the embedded node requirements
     */
    public static boolean isEmbedded(final Object node) {

        if (!(node instanceof Map<?, ?> map)) {
            return false;
        }

        boolean found = false;

        for (final var entry : map.entrySet()) {

            if (entry.getKey().equals(Keywords.INDEX)
                    || entry.getKey().equals(Keywords.CONTEXT)
                    || entry.getKey().equals(Keywords.REVERSE)) {
                return false;
            }

            if (!Keywords.TYPE.equals(entry.getKey())
                    && entry.getKey() instanceof String key
                    && Keywords.matchForm(key)) {
                continue;
            }

            // validate property name
            if (!found && (Keywords.TYPE.equals(entry.getKey())
                    || (entry.getKey() instanceof String key
                            && UriUtils.isURI(key)))) {

                // validate property value
                var propertyValue = entry.getValue();

                if (propertyValue instanceof Collection array) {

                    if (array.size() != 1) {
                        return false;
                    }

                    propertyValue = array.iterator().next();
                }

                if (propertyValue instanceof Map valueMap
                        && isValueNode(valueMap)) {
                    propertyValue = findValue(valueMap).orElse(null);
                }

                if (propertyValue instanceof String
                        || (propertyValue instanceof Map valueMap
                                && isEmbedded(valueMap))) {
                    found = true;
                    continue;
                }
            }
            return false;
        }
        return true;
    }

    // helpers

    /**
     * Returns the node's contents as a universal {@link Collection}. This is a
     * convenience method that enables uniform iteration logic.
     * <ul>
     * <li>If the node is a collection, returns its elements.</li>
     * <li>If the node is not a collection, wraps it in a single-element
     * iterable.</li>
     * <li>If the node is {@code null}, returns an empty collection.</li>
     * </ul>
     *
     * @param node the node to convert.
     * @return a non-null {@link Collection} representing the node's contents.
     */
    public static Collection<?> asCollection(Object node) {
        return switch (node) {
        case Collection<?> col -> col;
        case Stream<?> stream -> stream.collect(Collectors.toList());
        case null -> {
            var result = new ArrayList<>(1);
            result.add(null);
            yield result;
        }
        default -> List.of(node);
        };
    }

    /**
     * Determines whether the supplied node is a scalar JSON value.
     *
     * @param node the node to inspect
     * @return {@code true} if the node is a scalar JSON value
     */
    public static boolean isScalar(Object node) {
        return node == null
                || node instanceof String
                || node instanceof Boolean
                || node instanceof Number;
    }

    /**
     * Determines whether the supplied node is {@code } null or an empty node or an
     * empty collection.
     *
     * @param node the node to inspect
     * @return {@code true} if the node is an empty structure or {@code null}
     */
    public static boolean isEmptyOrNull(Object node) {
        return node == null || node instanceof Collection col && col.isEmpty()
                || node instanceof Map map && map.isEmpty();
    }
}