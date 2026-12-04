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
package com.apicatalog.jsonld.custom;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTimeoutPreemptively;

import java.time.Duration;
import java.util.ArrayList;
import java.util.Collection;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicLong;
import java.util.logging.Logger;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import com.apicatalog.jsonld.JsonLd;
import com.apicatalog.jsonld.JsonLdException;
import com.apicatalog.jsonld.Options;

class NodeMapLargePropertyTest {

    private static final Logger LOGGER = Logger.getLogger(NodeMapLargePropertyTest.class.getName());

    private static final String SUBJECT = "http://example.com/s";
    private static final String PROPERTY = "http://example.com/p";

    private static final int VALUES = 100;
    private static final int LARGE_VALUES = 100_000;
    private static final Duration TIMEOUT = Duration.ofSeconds(5);

    @Test
    void testDuplicateValuesAreRemoved() throws JsonLdException {

        final var values = new ArrayList<>();
        values.addAll(literals(VALUES));
        values.addAll(literals(VALUES));

        assertEquals(literals(VALUES), flattenedValues(List.of(node(SUBJECT, values))));
    }

    @Test
    void testDuplicateNodeReferencesAreRemoved() throws JsonLdException {

        final var values = new ArrayList<>();
        values.addAll(references(VALUES));
        values.addAll(references(VALUES));

        assertEquals(references(VALUES), flattenedValues(List.of(node(SUBJECT, values))));
    }

    @Test
    void testDuplicateReverseReferencesAreRemoved() throws JsonLdException {

        // each object references the subject twice in reverse
        final var document = new ArrayList<>();
        for (int pass = 0; pass < 2; pass++) {
            for (int index = 0; index < VALUES; index++) {
                document.add(Map.of(
                        "@id", "http://example.com/o" + index,
                        "@reverse", Map.of(PROPERTY, List.of(Map.of("@id", SUBJECT)))));
            }
        }

        assertEquals(references(VALUES), flattenedValues(document));
    }

    @Test
    void testEqualListObjectsAreKeptAfterValues() throws JsonLdException {

        // the values are indexed before the list objects are added
        final var values = new ArrayList<>();
        values.addAll(literals(VALUES));
        values.addAll(lists(5));
        values.addAll(literals(VALUES));
        values.addAll(lists(5));

        final var expected = new ArrayList<>();
        expected.addAll(literals(VALUES));
        expected.addAll(lists(10));

        assertEquals(expected, flattenedValues(List.of(node(SUBJECT, values))));
    }

    @Test
    void testEqualListObjectsAreKeptBeforeValues() throws JsonLdException {

        // the list objects are indexed with the values
        final var values = new ArrayList<>();
        values.addAll(lists(VALUES));
        values.addAll(literals(VALUES));
        values.addAll(literals(VALUES));

        final var expected = new ArrayList<>();
        expected.addAll(lists(VALUES));
        expected.addAll(literals(VALUES));

        assertEquals(expected, flattenedValues(List.of(node(SUBJECT, values))));
    }

    @Test
    void testDuplicateTriplesAreRemoved() throws JsonLdException {

        final var values = new ArrayList<>();
        values.addAll(references(VALUES));
        values.addAll(references(VALUES));

        final var objects = new ArrayList<String>();
        JsonLd.toRdf(
                List.of(node(SUBJECT, values)),
                (subject, predicate, object, datatype, language, direction, graph) -> objects.add(object),
                Options.create());

        assertEquals(
                references(VALUES).stream().map(reference -> reference.get("@id")).toList(),
                objects);
    }

    @ParameterizedTest(name = "{0}")
    @ValueSource(strings = { "flatten", "toRdf" })
    void testManyValuesPerformance(final String operation) {

        final var document = List.of(node(SUBJECT, references(LARGE_VALUES)));
        final var elapsedMillis = new AtomicLong();

        assertTimeoutPreemptively(
                TIMEOUT,
                () -> {
                    final long startedAt = System.nanoTime();
                    if ("flatten".equals(operation)) {
                        assertEquals(LARGE_VALUES, flattenedValues(document).size());

                    } else {
                        final var quads = new AtomicLong();
                        JsonLd.toRdf(document, (s, p, o, dt, l, d, g) -> quads.incrementAndGet(), Options.create());
                        assertEquals(LARGE_VALUES, quads.get());
                    }
                    elapsedMillis.set((System.nanoTime() - startedAt) / 1_000_000L);
                });

        LOGGER.info(() -> "%s with %d values of one property took: %d ms.".formatted(operation, LARGE_VALUES, elapsedMillis.get()));
    }

    private static Collection<?> flattenedValues(final Collection<?> document) throws JsonLdException {

        for (final var node : (Collection<?>) JsonLd.flatten(document, Options.create())) {
            if (SUBJECT.equals(((Map<?, ?>) node).get("@id"))) {
                return (Collection<?>) normalize(((Map<?, ?>) node).get(PROPERTY));
            }
        }
        throw new AssertionError("Subject " + SUBJECT + " not found.");
    }

    // list object contents may be any collection, compare them as lists
    private static Object normalize(final Object value) {
        if (value instanceof Map<?, ?> map) {
            final var normalized = new LinkedHashMap<Object, Object>();
            map.forEach((key, item) -> normalized.put(key, normalize(item)));
            return normalized;
        }
        if (value instanceof Collection<?> collection) {
            return collection.stream().map(NodeMapLargePropertyTest::normalize).toList();
        }
        return value;
    }

    private static Map<String, Object> node(final String id, final List<?> values) {
        return Map.of("@id", id, PROPERTY, values);
    }

    private static List<Map<String, String>> literals(final int count) {
        final var literals = new ArrayList<Map<String, String>>(count);
        for (int index = 0; index < count; index++) {
            literals.add(Map.of("@value", "value " + index));
        }
        return literals;
    }

    private static List<Map<String, String>> references(final int count) {
        final var references = new ArrayList<Map<String, String>>(count);
        for (int index = 0; index < count; index++) {
            references.add(Map.of("@id", "http://example.com/o" + index));
        }
        return references;
    }

    private static List<Map<String, List<?>>> lists(final int count) {
        final var lists = new ArrayList<Map<String, List<?>>>(count);
        for (int index = 0; index < count; index++) {
            lists.add(Map.of("@list", List.of(Map.of("@value", "item"))));
        }
        return lists;
    }
}
