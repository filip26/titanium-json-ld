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
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertTimeoutPreemptively;

import java.time.Duration;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicLong;
import java.util.logging.Logger;

import org.junit.jupiter.api.Test;

import com.apicatalog.jsonld.JsonLd;
import com.apicatalog.jsonld.JsonLdException;

class FromRdfLargePredicateTest {

    private static final Logger LOGGER = Logger.getLogger(FromRdfLargePredicateTest.class.getName());

    private static final String SUBJECT = "http://example.com/s";
    private static final String PREDICATE = "http://example.com/p";
    private static final String RDF_TYPE = "http://www.w3.org/1999/02/22-rdf-syntax-ns#type";
    private static final String XSD_STRING = "http://www.w3.org/2001/XMLSchema#string";

    private static final int VALUES = 100;
    private static final int LARGE_VALUES = 100_000;
    private static final Duration TIMEOUT = Duration.ofSeconds(5);

    @Test
    void testDuplicateObjectsAreRemoved() throws JsonLdException {

        final var reader = JsonLd.fromRdf();
        for (int pass = 0; pass < 2; pass++) {
            for (int index = 0; index < VALUES; index++) {
                reader.quad(SUBJECT, PREDICATE, "http://example.com/o" + index, null, null, null, null);
            }
        }

        final var values = values(reader.toJsonLd(), PREDICATE);

        assertInstanceOf(List.class, values);
        assertEquals(references(VALUES), values);
    }

    @Test
    void testDuplicateLiteralsAreRemoved() throws JsonLdException {

        final var reader = JsonLd.fromRdf();
        for (int pass = 0; pass < 2; pass++) {
            for (int index = 0; index < VALUES; index++) {
                reader.quad(SUBJECT, PREDICATE, "value " + index, XSD_STRING, null, null, null);
            }
        }

        final var expected = new ArrayList<>(VALUES);
        for (int index = 0; index < VALUES; index++) {
            expected.add(Map.of("@value", "value " + index));
        }

        final var values = values(reader.toJsonLd(), PREDICATE);

        assertInstanceOf(List.class, values);
        assertEquals(expected, values);
    }

    @Test
    void testManyTypesAreKept() throws JsonLdException {

        final var reader = JsonLd.fromRdf();
        final var expected = new ArrayList<>(VALUES);
        for (int index = 0; index < VALUES; index++) {
            reader.quad(SUBJECT, RDF_TYPE, "http://example.com/T" + index, null, null, null, null);
            expected.add("http://example.com/T" + index);
        }

        assertEquals(expected, values(reader.toJsonLd(), "@type"));
    }

    @Test
    void testManyObjectsPerformance() {

        final var elapsedMillis = new AtomicLong();

        assertTimeoutPreemptively(
                TIMEOUT,
                () -> {
                    final long startedAt = System.nanoTime();
                    final var reader = JsonLd.fromRdf();
                    for (int index = 0; index < LARGE_VALUES; index++) {
                        reader.quad(SUBJECT, PREDICATE, "http://example.com/o" + index, null, null, null, null);
                    }
                    assertEquals(LARGE_VALUES, values(reader.toJsonLd(), PREDICATE).size());
                    elapsedMillis.set((System.nanoTime() - startedAt) / 1_000_000L);
                });

        LOGGER.info(() -> "fromRdf with %d objects of one predicate took: %d ms.".formatted(LARGE_VALUES, elapsedMillis.get()));
    }

    private static Collection<?> values(final Collection<?> nodes, final String property) {

        for (final var node : nodes) {
            if (SUBJECT.equals(((Map<?, ?>) node).get("@id"))) {
                return (Collection<?>) ((Map<?, ?>) node).get(property);
            }
        }
        throw new AssertionError("Subject " + SUBJECT + " not found.");
    }

    private static List<Map<String, String>> references(final int count) {
        final var references = new ArrayList<Map<String, String>>(count);
        for (int index = 0; index < count; index++) {
            references.add(Map.of("@id", "http://example.com/o" + index));
        }
        return references;
    }
}
