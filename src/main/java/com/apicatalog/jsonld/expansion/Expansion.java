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
package com.apicatalog.jsonld.expansion;

import java.net.URI;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.logging.Level;
import java.util.logging.Logger;

import com.apicatalog.jsonld.JsonLdException;
import com.apicatalog.jsonld.JsonLdException.ErrorCode;
import com.apicatalog.jsonld.Options;
import com.apicatalog.jsonld.Options.ProcessingPolicy;
import com.apicatalog.jsonld.context.Context;
import com.apicatalog.jsonld.context.ContextBuilder;
import com.apicatalog.jsonld.context.TermDefinition;
import com.apicatalog.jsonld.lang.Keywords;
import com.apicatalog.jsonld.runtime.Execution;
import com.apicatalog.jsonld.runtime.Execution.EventType;

/**
 *
 * @see <a href=
 *      "https://www.w3.org/TR/json-ld11-api/#expansion-algorithm">Expansion
 *      Algorithm</a>
 *
 */
public final class Expansion {

    public static record Params(
            boolean frameExpansion,
            boolean fromMap,
            URI baseUrl,
            Options options,
            Execution runtime) {

        /**
         * The {@code frameExpansion} flag.
         *
         * @return {@code true}, indicates that expansion is being performed as part of
         *         the JSON-LD Framing algorithm.
         */
        @Override
        public boolean frameExpansion() {
            return frameExpansion;
        }

        /**
         * The {@code fromMap} flag.
         *
         * @return {@code true}, indicates that the expanded element originates from a
         *         map (JSON object).
         */
        @Override
        public boolean fromMap() {
            return fromMap;
        }
    }
    
    private static final Logger LOGGER = Logger.getLogger(Expansion.class.getName());

    public static Object expand(
            final Context activeContext,
            final Object node,
            final String activeProperty,
            final String term,
            final String expandedTerm,
            final Params params) throws JsonLdException {

        // 1. If element is null, return null
        if (node == null) {
            return null;
        }

        // 5. If element is an array,
        if (node instanceof Collection<?> col) {
            return array(activeContext, col, activeProperty, term, expandedTerm, params);
        }

        // 3. If active property has a term definition in active context with a local
        // context, initialize property-scoped context to that local context.
        var propertyContext = activeContext.findTerm(activeProperty).orElse(null);

        // Extension: CBOR-LD context keys collector
        if (params.runtime().hasContextKeysCollector()
                && propertyContext != null
                && propertyContext.localContext() instanceof Map<?, ?> propertyContextMap) {

            @SuppressWarnings("unchecked")
            final var object = (Map<String, ?>) propertyContextMap;

            params.runtime().acceptContextKeys(object.keySet());
        }

        if (node instanceof Map<?, ?> map) {

            @SuppressWarnings("unchecked")
            final var object = (Map<String, ?>) map;

            return new ObjectExpansion(
                    propertyContext,
                    object,
                    new Params(
                            params.frameExpansion && !Keywords.DEFAULT.equals(activeProperty),
                            params.fromMap,
                            params.baseUrl,
                            params.options,
                            params.runtime))
                    .term(term)
                    .expand(activeContext, activeProperty);
        }

        // Otherwise element is a scalar
        final var scalar = scalar(
                activeContext,
                activeProperty,
                propertyContext,
                node,
                params);

        if (Keywords.SET.equals(expandedTerm)) {
            params.runtime().fireEvent(EventType.TERM_KEY, term);
        }
        return scalar;
    }

    /**
     * Expands a scalar value based on the active context and property.
     * <p>
     * This method implements the following steps from the Expansion Algorithm:
     * </p>
     * <ul>
     * <li><b>4.1.</b> If the {@code property} is {@code null} or {@code "@graph"},
     * the free-floating scalar is dropped by returning {@code null}.</li>
     * <li><b>4.2.</b> If a {@code propertyContext} is defined, a new active context
     * is created by processing it. The value is then expanded against this new
     * context.</li>
     * <li><b>4.3.</b> The scalar {@code element} is expanded by invoking the
     * <a href="https://www.w3.org/TR/json-ld11-api/#value-expansion">Value
     * Expansion</a> algorithm.</li>
     * </ul>
     *
     * @param context         the active context
     * @param property        the active property, which is the key associated with
     *                        the {@code element}
     * @param propertyContext a property-scoped context to apply, or {@code null} if
     *                        none
     * @param node            the scalar to expand
     * @param nodeAdapter
     * @param params
     * 
     * @return a {@link Map} representing the expanded value object, or {@code null}
     *         if the scalar is dropped
     * 
     * @throws JsonLdException if an error occurs during expansion
     */
    private static Map<String, ?> scalar(
            final Context context,
            final String property,
            final TermDefinition propertyContext,
            final Object node,
            final Params params) throws JsonLdException {

        /*
         * 4.1. If active property is null or @graph, drop the free-floating scalar by
         * returning null.
         */
        if (property == null || Keywords.GRAPH.equals(property)) {
            enforceNodePolicy(params.options().droppedNodes(), property);
            return null;
        }

        /*
         * 4.2. If property-scoped context is defined, set active context to the result
         * of the Context Processing algorithm, passing active context, property-scoped
         * context as local context, and base URL from the term definition for active
         * property in active context.
         */
        if (propertyContext != null && propertyContext.hasLocalContext()) {
            return ValueExpansion.expand(
                    ContextBuilder.create(params.options().loader(), params.options().droppedNodes(), params.runtime())
                            .build(context, propertyContext.localContext(), context.findTerm(property)
                                    .map(TermDefinition::baseUrl)
                                    .orElse(null)),
                    property,
                    node,
                    params);
        }

        /*
         * 4.3. Return the result of the Value Expansion algorithm, passing the active
         * context, active property, and element as value.
         */
        return ValueExpansion.expand(context, property, node, params);
    }

    /**
     * Executes the array expansion logic.
     * <p>
     * This method implements the following steps from the Expansion Algorithm:
     * </p>
     * <ul>
     * <li><b>5.2.</b> Iterates through each item in the input array.</li>
     * <li><b>5.2.1.</b> Recursively expands each item by invoking the main
     * Expansion algorithm.</li>
     * <li><b>5.2.2.</b> If the active property has a {@code @list} container
     * mapping and the expanded item is an array, it is converted into a list
     * object.</li>
     * <li><b>5.2.3.</b> Appends the expanded item(s) to the result list, filtering
     * out any {@code null} values and flattening nested arrays.</li>
     * <li><b>5.3.</b> Returns the resulting collection.</li>
     * </ul>
     *
     * @param context
     * @param node
     * @param nodeAdapter
     * @param property
     * @param term
     * @param expandedTerm
     * @param params
     * 
     * @return a {@link Collection} containing the expanded values, which may
     *         include {@link java.util.Map}s, {@link String}s, or other JSON-LD
     *         node representations.
     * 
     * @throws JsonLdException if an error occurs during the recursive expansion of
     *                         an item
     */
    static Collection<?> array(
            final Context context,
            final Collection<?> node,
            final String property,
            final String term,
            final String expandedTerm,
            final Params params) throws JsonLdException {

        if (node.isEmpty()) {
            return List.of();
        }

        final var indexedSingleton = Keywords.INDEX.equals(expandedTerm) && node.size() == 1;

        if (!indexedSingleton) {
            params.runtime().fireEvent(EventType.BEGIN_LIST, term);
        }

        final var result = new ArrayList<>();

        var counter = 0;

        // 5.2.
        for (final var item : node) {

            // 5.2.1
            var expanded = expand(
                    context,
                    item,
                    property,
                    indexedSingleton
                            ? term
                            : Integer.toString(counter++),
                    null,
                    params);

            // 5.2.2
            if (expanded instanceof Collection<?> list
                    && context.findTerm(property)
                            .map(TermDefinition::containerMapping)
                            .filter(c -> c.contains(Keywords.LIST)).isPresent()) {

                expanded = Map.of(Keywords.LIST, list);
            }

            // 5.2.3
            if (expanded instanceof Collection<?> collection) {

                for (var el : collection) {
                    if (el != null) {
                        result.add(el);
                    }
                }

            } else if (expanded != null) {
                // append non-null element
                result.add(expanded);
            }
        }

        if (!indexedSingleton) {
            params.runtime().fireEvent(EventType.END_LIST, term);
        }

        // 5.3
        return result;
    }
    

    static void enforceTermPolicy(ProcessingPolicy policy, String key) throws JsonLdException {
        switch (policy) {
        case Fail:
            throw new JsonLdException(ErrorCode.UNDEFINED_TERM,
                    "An undefined term has been found [" + key
                            + "]. Change policy to Ignore or Warn or define the term in a context");
        case Warn:
            LOGGER.log(Level.WARNING, "An undefined term has been detected, term={0}", key);

        case Ignore:
            return;
        }
    }

    static void enforceNodePolicy(ProcessingPolicy policy, String key) throws JsonLdException {
        switch (policy) {
        case Fail:
            throw new JsonLdException(ErrorCode.DROPPED_NODE,
                    "A dropped node has been detected [" + key + "]. Change policy to Ignore or Warn");
        case Warn:
            LOGGER.log(Level.WARNING, "A dropped node has been detected, key={0}", key);

        case Ignore:
            return;
        }
    }
    
}