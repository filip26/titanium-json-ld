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
package com.apicatalog.jsonld.processor;

import java.net.URI;
import java.util.ArrayList;
import java.util.Collection;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import com.apicatalog.jsonld.Document;
import com.apicatalog.jsonld.JsonLdException;
import com.apicatalog.jsonld.Options;
import com.apicatalog.jsonld.compaction.Compaction;
import com.apicatalog.jsonld.compaction.UriCompaction;
import com.apicatalog.jsonld.context.Context;
import com.apicatalog.jsonld.context.ContextBuilder;
import com.apicatalog.jsonld.flattening.NodeMap;
import com.apicatalog.jsonld.flattening.NodeMapBuilder;
import com.apicatalog.jsonld.framing.Frame;
import com.apicatalog.jsonld.framing.Framing;
import com.apicatalog.jsonld.framing.FramingState;
import com.apicatalog.jsonld.lang.Keywords;
import com.apicatalog.jsonld.runtime.Execution;
import com.apicatalog.web.uri.BlankNode;

/**
 * Frames JSON-LD document using a supplied frame and optionally a context.
 *
 * @see <a href=
 *      "https://www.w3.org/TR/json-ld11-framing/#dom-jsonldprocessor-frame">JsonLdProcessor.frame()</a>
 */
public final class Framer {

    public static Context context(
            URI baseUrl,
            Object localContext,
            URI localContextBase,
            Options options,
            Execution runtime) throws JsonLdException {

        // 10-11.
        return ContextBuilder.create(options.loader(), options.droppedNodes(), runtime)
                .useInline(options.useInlineContexts())
                .init(options.mode(), baseUrl, baseUrl)
                .addContext(localContext, localContextBase)
                .build();
    }

    public static Collection<?> expand(
            Document document,
            Options options,
            Execution runtime) throws JsonLdException {
        return Expander.expand(
                document,
                Options.copyOf(options).ordered(false),
                runtime);
    }

    public static Collection<?> expand(
            Map<String, ?> document,
            Options options,
            Execution runtime) throws JsonLdException {
        return Expander.expand(
                document,
                Expander.context(
                        null,
                        null,
                        options,
                        runtime),
                options.base(),
                Options.copyOf(options).ordered(false),
                runtime);
    }

    public static Collection<?> expand(
            Collection<?> document,
            Options options,
            Execution runtime) throws JsonLdException {
        return Expander.expand(
                document,
                Expander.context(
                        null,
                        null,
                        options,
                        runtime),
                options.base(),
                Options.copyOf(options).ordered(false),
                runtime);
    }

    public static Map<String, ?> frame(
            Document document,
            Document frame,
            Options options,
            Execution runtime) throws JsonLdException {

        final var contextNode = Frame.unwrapContext(frame.content());

        return Context.inject(
                Framer.frame(
                        Framer.expand(document, options, runtime),
                        Frame.create(frame, options, runtime),
                        Framer.context(
                                document.url(),
                                contextNode,
                                Frame.contextBase(frame, options),
                                options,
                                runtime),
                        options),
                contextNode);
    }

    public static Map<String, ?> frame(
            Collection<?> expanded,
            Frame frame,
            Context context,
            Options options) throws JsonLdException {

        final var runtime = Execution.create(options);

        // 14.
        final var state = new FramingState();

        state.setEmbed(options.embed()); // 14.1.
        state.setEmbedded(false); // 14.2.
        state.setExplicitInclusion(options.isExplicit()); // 14.3.
        state.setRequireAll(options.isRequiredAll()); // 14.4.
        state.setOmitDefault(options.isOmitDefault()); // 14.5.
        state.setGraphMap(new NodeMapBuilder(expanded, new NodeMap()).build()); // 14.7.

        final var graphKey = UriCompaction.withVocab(context, Keywords.GRAPH, options);

        if (frame.isDefault(graphKey)) {
            state.setGraphName(Keywords.DEFAULT); // 14.6.

        } else {
            state.setGraphName(Keywords.MERGED);
            state.getGraphMap().merge();
        }

        // Build reverse property index for efficient lookups
        state.setReversePropertyIndex(buildReversePropertyIndex(state.getGraphMap()));

        // 15.
        final var resultMap = new LinkedHashMap<String, Object>();

        // 16.
        Framing.with(state,
                new ArrayList<>(state.getGraphMap().subjects(state.getGraphName())),
                frame,
                resultMap,
                null)
                .ordered(options.isOrdered())
                .frame();

        Collection<Object> result = null;

        // 17. - remove blank @id
        if (!context.isV10()) {

            final var values = resultMap.values();

            final var remove = findBlankNodes(values);

            if (!remove.isEmpty()) {
                result = new ArrayList<>(values.size());
                for (var value : values) {
                    result.add(Framer.removeBlankIdKey(value, remove));
                }

            } else {
                result = values;
            }
        }

        if (result == null) {
            result = resultMap.values();
        }

        // 18. - remove preserve
        final var filtered = new ArrayList<>(result.size());

        for (var value : result) {
            filtered.add(Framer.removePreserve(value));
        }

        // 19.
        var compactedOutput = Compaction
                .with(context, options, runtime)
                .compactArrays(options.isCompactArrays())
                .ordered(options.isOrdered())
                .compact(filtered);

        // 19.1.
        if (compactedOutput instanceof Collection<?> col) {

            if (col.isEmpty()) {
                compactedOutput = Map.of();

            } else {
                // 19.2.
                compactedOutput = Map.of(graphKey, compactedOutput);
            }
        }

        // 20.
        compactedOutput = replaceNull(compactedOutput);

        final var omitGraph = options.isOmitGraph() == null
                ? context.isV11()
                : options.isOmitGraph();

        // 21.
        if (!omitGraph && !((Map<?, ?>) compactedOutput).containsKey(graphKey)) {
            if (((Map<?, ?>) compactedOutput).isEmpty()) {

                compactedOutput = Map.of(
                        graphKey,
                        List.of());

            } else {
                compactedOutput = Map.of(
                        graphKey,
                        List.of(compactedOutput));
            }
        }

        // 19.3.
        if (compactedOutput instanceof Map map) {
            @SuppressWarnings("unchecked")
            final var typedMap = (Map<String, ?>) map;
            return typedMap;
        }

        throw new IllegalStateException();
    }

    private static Object removePreserve(Object value) {

        if (value instanceof Collection<?> array) {

            final var result = new ArrayList<>(array.size());

            for (var el : array) {
                result.add(Framer.removePreserve(el));
            }

            return result;
        }

        if (value instanceof Map<?, ?> map) {

            final var object = new LinkedHashMap<Object, Object>();

            for (final var entry : map.entrySet()) {

                if (Keywords.PRESERVE.equals(entry.getKey())) {
                    return entry.getValue();
                }

                object.put(entry.getKey(), removePreserve(entry.getValue()));
            }

            return object;
        }

        return value;
    }

    private static Object replaceNull(Object node) {

        if (node == null || Keywords.NULL.equals(node)) {
            return null;
        }

        if (node instanceof Collection<?> col) {

            final var result = new ArrayList<>(col.size());

            for (var el : col) {
                result.add(Framer.replaceNull(el));
            }

            return result.size() != 1
                    || result.getFirst() != null
                            ? result
                            : List.of();
        }

        if (node instanceof Map<?, ?> map) {

            final var result = new LinkedHashMap<>(map.size());

            for (var entry : map.entrySet()) {
                result.put(entry.getKey(), replaceNull(entry.getValue()));
            }

            return result;
        }

        return node;
    }

    private static Object removeBlankIdKey(Object value, List<String> blankNodes) {

        if (value instanceof Collection<?> array) {

            final var result = new ArrayList<>(array.size());

            for (final var el : array) {
                result.add(removeBlankIdKey(el, blankNodes));
            }

            return result;
        }

        if (value instanceof Map<?, ?> map) {

            final var object = new LinkedHashMap<Object, Object>();

            for (final var entry : map.entrySet()) {

                if (Keywords.ID.equals(entry.getKey())
                        && entry.getValue() instanceof String stringValue
                        && blankNodes.contains(stringValue)) {
                    continue;
                }

                object.put(entry.getKey(), removeBlankIdKey(entry.getValue(), blankNodes));
            }

            return object;
        }

        return value;
    }

    private static List<String> findBlankNodes(Collection<?> array) {

        final var candidates = new HashMap<String, Integer>();

        array.forEach(v -> findBlankNodes(v, candidates));

        final var result = new ArrayList<String>();

        for (var candidate : candidates.entrySet()) {
            if (candidate.getValue() == 1) {
                result.add(candidate.getKey());
            }
        }

        return result;
    }

    private static void findBlankNodes(Object value, Map<String, Integer> blankNodes) {

        if (value instanceof String string) {

            if (BlankNode.isWellFormed(string)) {
                var count = blankNodes.computeIfAbsent(string, x -> 0);
                blankNodes.put(string, ++count);
            }

            return;
        }
        if (value instanceof Collection<?> array) {
            array.forEach(el -> findBlankNodes(el, blankNodes));
            return;
        }

        if (value instanceof Map<?, ?> map) {
            map.values().forEach(v -> findBlankNodes(v, blankNodes));
        }
    }

    private static Map<String, Map<String, Map<String, Set<String>>>> buildReversePropertyIndex(NodeMap graphMap) {

        final var index = new HashMap<String, Map<String, Map<String, Set<String>>>>();

        for (final var graphName : graphMap.graphs()) {

            final var graphIndex = index.computeIfAbsent(graphName, k -> new HashMap<>());

            for (final var subject : graphMap.subjects(graphName)) {

                final var node = (Map<String, ?>) graphMap
                        .find(graphName, subject)
                        .orElse(Map.of());

                if (node == null) {
                    continue;
                }

                for (final var propEntry : node.entrySet()) {

                    final var property = propEntry.getKey();

                    if (Keywords.contains(property)) {
                        continue;
                    }

                    final var value = propEntry.getValue();

                    if (value instanceof Collection<?> items) {

                        for (final var item : items) {

                            if (item instanceof Map map
                                    && map.get(Keywords.ID) instanceof String targetId) {

                                graphIndex
                                        .computeIfAbsent(property, k -> new HashMap<>())
                                        .computeIfAbsent(targetId, k -> new HashSet<>())
                                        .add(subject);
                            }
                        }

                    } else if (value instanceof Map map
                            && map.get(Keywords.ID) instanceof String targetId) {

                        graphIndex
                                .computeIfAbsent(property, k -> new HashMap<>())
                                .computeIfAbsent(targetId, k -> new HashSet<>())
                                .add(subject);
                    }
                }
            }
        }
        return index;
    }
}
