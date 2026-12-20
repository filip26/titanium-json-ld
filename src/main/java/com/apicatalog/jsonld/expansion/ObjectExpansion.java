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

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import com.apicatalog.jsonld.JsonLdException;
import com.apicatalog.jsonld.JsonLdException.ErrorCode;
import com.apicatalog.jsonld.context.Context;
import com.apicatalog.jsonld.context.ContextBuilder;
import com.apicatalog.jsonld.context.TermDefinition;
import com.apicatalog.jsonld.expansion.Expansion.Params;
import com.apicatalog.jsonld.lang.JsonLdAdapter;
import com.apicatalog.jsonld.lang.Keywords;
import com.apicatalog.jsonld.runtime.Execution.EventType;
import com.apicatalog.web.uri.UriUtils;

/**
 * 
 * 
 * @see <a href=
 *      "https://www.w3.org/TR/json-ld11-api/#expansion-algorithm">Expansion
 *      Algorithm</a>
 *
 */
public final class ObjectExpansion {

    private final Map<String, ?> element;
    private final TermDefinition propertyContext;
    private final Params params;

    private Context activeContext;
    private String term;

    public ObjectExpansion(
            TermDefinition propertyContext,
            Map<String, ?> element,
            Params params) {

        this.propertyContext = propertyContext;
        this.element = element;
        this.params = params;
    }

    public Object expand(final Context context, final String property) throws JsonLdException {

        if (property != null || term != null) {
            params.runtime().fireEvent(EventType.BEGIN_MAP, term != null ? term : property);
        }

        activeContext = initPreviousContext(
                context,
                element,
                params);

        // 8. initialize property context
        if (propertyContext != null && propertyContext.hasLocalContext()) {
            activeContext = ContextBuilder
                    .create(params.options().loader(), params.options().droppedNodes(), params.runtime())
                    .overrideProtected(true)
                    .build(activeContext, propertyContext.localContext(), activeContext
                            .findTerm(property)
                            .map(TermDefinition::baseUrl)
                            .orElse(null));
        }

        // 9. initialize local context
        if (element.containsKey(Keywords.CONTEXT)) {
            activeContext = ContextBuilder
                    .create(params.options().loader(), params.options().droppedNodes(), params.runtime())
                    .useInline(params.options().useInlineContexts())
                    .collectTerms(params.runtime().hasContextKeysCollector()
                            ? params.runtime()::acceptContextKeys
                            : null)
                    .build(activeContext, element.get(Keywords.CONTEXT), params.baseUrl());
        }

        // 10.
        final var typeContext = activeContext;

        final var typeKey = processTypeScoped(typeContext);

        final var inputType = findInputType(typeKey);

        final var result = new LinkedHashMap<String, Object>();

        ObjectExpansion1314
                .with(params)
                .inputType(inputType)
                .result(result)
                .typeContext(typeContext)
                .nest(new LinkedHashMap<>())
                .expand(activeContext, element, property, term);

        final var normalized = normalize(result, property, params);

        if (property != null || term != null) {
            params.runtime().fireEvent(EventType.END_MAP, term != null ? term : property);
        }

        return normalized;

    }

    private Object normalize(
            final Map<String, Object> result,
            final String property,
            final Params params) throws JsonLdException {
        // 15.
        if (result.containsKey(Keywords.VALUE)) {
            return normalizeValue(result, property, params.frameExpansion());
        }
        // 16.
        if (result.containsKey(Keywords.TYPE)) {
            return normalizeType(result, property, params.frameExpansion());
        }
        // 17.
        if (result.containsKey(Keywords.LIST) || result.containsKey(Keywords.SET)) {
            return normalizeContainer(result, property, params.frameExpansion());
        }

        return normalize(result, property, params.frameExpansion());
    }

    private static Context initPreviousContext(
            final Context context,
            final Map<String, ?> element,
            final Params params) throws JsonLdException {

        // 7. If active context has a previous context, the active context is not
        // propagated.
        // If from map is undefined or false, and element does not contain an entry
        // expanding to @value,
        // and element does not consist of a single entry expanding to @id (where
        // entries are URI expanded),
        // set active context to previous context from active context,
        // as the scope of a term-scoped context does not apply when processing new node
        // objects.
        if (context.previousContext() != null && !params.fromMap()) {

            boolean revert = true;

            final var keys = new ArrayList<>(element.keySet());
            Collections.sort(keys);

            for (var key : keys) {

                final var expandedKey = UriExpansion
                        .with(
                                context,
                                params.options(),
                                params.runtime())
                        .vocab(true)
                        .expand(key);

                if (Keywords.VALUE.equals(expandedKey)
                        || (Keywords.ID.equals(expandedKey) && (element.size() == 1))) {
                    revert = false;
                    break;
                }
            }

            if (revert) {
                return context.previousContext();
            }
        }
        return context;
    }

    private String processTypeScoped(final Context typeContext) throws JsonLdException {

        String typeKey = null;

        final var typeKeys = new ArrayList<>(element.keySet());
        Collections.sort(typeKeys);

        // 11.
        for (var key : typeKeys) {

            var expandedKey = UriExpansion
                    .with(
                            activeContext,
                            params.options(),
                            params.runtime())
                    .vocab(true)
                    .expand(key);

            if (Keywords.TYPE.equals(expandedKey)) {

                if (typeKey == null) {
                    typeKey = key;
                }

                if (!Keywords.TYPE.equals(key)) {
//                    params.runtime().fireEvent(EventType.TYPE_KEY, key, Keywords.TYPE);
                }

                // 11.2
                var typeValue = element.get(key);
                // params.runtime().fireEvent(EventType.TYPE_KEY, Keywords.TYPE, typeValue);
                final List<String> terms;

                if (typeValue instanceof Collection<?> typeSet) {

                    @SuppressWarnings("unchecked")
                    var typeStringSet = (Collection<String>) typeSet;

                    terms = new ArrayList<>(typeStringSet);
                    Collections.sort(terms);

                } else if (typeValue instanceof String typeString) {
                    terms = List.of(typeString);

                } else {
                    terms = List.<String>of();
                }

                for (var term : terms) {

                    final var termDefinition = typeContext
                            .findTerm(term)
                            .orElse(null);

                    if (termDefinition != null && termDefinition.hasLocalContext()) {
                        activeContext = ContextBuilder.create(
                                params.options().loader(), params.options().droppedNodes(), params.runtime())
                                .propagate(false)
                                .collectTerms(params.runtime().hasContextKeysCollector()
                                        ? params.runtime()::acceptContextKeys
                                        : null)
                                .build(activeContext, termDefinition.localContext(), activeContext.findTerm(term)
                                        .map(TermDefinition::baseUrl)
                                        .orElse(null));
                    }
                }
            }
        }

        return typeKey;
    }

    private String findInputType(final String typeKey) throws JsonLdException {

        // Initialize input type to expansion of the last value of the first entry in
        // element
        // expanding to @type (if any), ordering entries lexicographically by key. Both
        // the key and
        // value of the matched entry are URI expanded.
        if (typeKey != null) {

            final var typeValue = element.get(typeKey);

            if (typeValue instanceof Collection<?> col) {

                if (!col.isEmpty()) {
                    @SuppressWarnings("unchecked")
                    final var values = new ArrayList<>((Collection<String>) col);
                    Collections.sort(values);

                    return UriExpansion.with(activeContext, params.options(), params.runtime())
                            .vocab(true)
                            .expand(values.getLast());
                }

            } else if (typeValue instanceof String type) {
                return UriExpansion.with(activeContext, params.options(), params.runtime())
                        .vocab(true)
                        .expand(type);
            }
        }

        return null;
    }

    private Map<String, ?> normalizeValue(
            final Map<String, ?> result,
            final String activeProperty,
            final boolean frameExpansion) throws JsonLdException {

        // 15.1.
        if (JsonLdAdapter.isNotValueNode(result)) {
            throw new JsonLdException(ErrorCode.INVALID_VALUE_OBJECT);
        }

        if ((result.containsKey(Keywords.DIRECTION) || result.containsKey(Keywords.LANGUAGE))
                && result.containsKey(Keywords.TYPE)) {
            throw new JsonLdException(ErrorCode.INVALID_VALUE_OBJECT, "Invalid value object=" + result);
        }

        // 15.2.
        var type = result.get(Keywords.TYPE);

        if (type == null
                || type instanceof Collection c && !c.contains(Keywords.JSON)
                || type instanceof String s && !s.equals(Keywords.JSON)) {

            var value = result.get(Keywords.VALUE);

            // 15.3.
            if (value == null || value instanceof Collection c && c.isEmpty()) {
                return null;

            } else if (!frameExpansion
                    && !(value instanceof String) && result.containsKey(Keywords.LANGUAGE)) {
                // 15.4
                throw new JsonLdException(ErrorCode.INVALID_LANGUAGE_TAGGED_VALUE, "Invalid @language=" + value);

            } else if (!frameExpansion
                    && type != null
                    && (!(type instanceof String uri) || UriUtils.isNotURI(uri))) {
                // 15.5
                throw new JsonLdException(ErrorCode.INVALID_TYPED_VALUE, "Invalid @type=" + type);
            }
        }
        return normalize(result, activeProperty, frameExpansion);
    }

    private Map<String, ?> normalizeType(
            final Map<String, Object> result,
            final String activeProperty,
            final boolean frameExpansion) throws JsonLdException {

        final var type = result.get(Keywords.TYPE);

        if (type != null && !(type instanceof Collection)) {
            result.put(Keywords.TYPE, List.of(type));
        }

        return normalize(result, activeProperty, frameExpansion);
    }

    private Object normalizeContainer(
            final Map<String, ?> result,
            final String activeProperty,
            final boolean frameExpansion) throws JsonLdException {

        // 17.1.
        if (result.size() > 2 || result.size() == 2 && !result.containsKey(Keywords.INDEX)) {
            throw new JsonLdException(ErrorCode.INVALID_SET_OR_LIST_OBJECT, "Invalid set or list object=" + result);
        }

        // 17.2.
        var set = result.get(Keywords.SET);

        if (set instanceof Map<?, ?> rawMap) {
            @SuppressWarnings("unchecked")
            var map = (Map<String, Object>) rawMap;
            return normalize(map, activeProperty, frameExpansion);

        } else if (set != null) {
            return set;
        }

        return normalize(result, activeProperty, frameExpansion);
    }

    private Map<String, ?> normalize(
            final Map<String, ?> result,
            final String activeProperty,
            final boolean frameExpansion) throws JsonLdException {

        // Extension: JSON-LD-STAR (Experimental)
        if (result.containsKey(Keywords.ANNOTATION)
                && ((activeProperty == null || activeProperty.isBlank())
                        || Keywords.GRAPH.equals(activeProperty)
                        || Keywords.INCLUDED.equals(activeProperty)
                        || !JsonLdAdapter.isAnnotation(result.get(Keywords.ANNOTATION)))) {
            throw new JsonLdException(ErrorCode.INVALID_ANNOTATION);
        }

        // 18.
        if (result.size() == 1 && result.containsKey(Keywords.LANGUAGE)) {
            Expansion.enforceNodePolicy(params.options().droppedNodes(), term);
            return null;
        }

        // 19.
        if (activeProperty == null || Keywords.GRAPH.equals(activeProperty)) {

            // 19.1. If result is a map which is empty, or contains only the entries @value
            // or @list, set result to null
            if (!frameExpansion && result.isEmpty()
                    || result.containsKey(Keywords.VALUE)
                    || result.containsKey(Keywords.LIST)) {
                if (!result.isEmpty()) {
                    Expansion.enforceNodePolicy(params.options().droppedNodes(), term);
                }
                return null;
            }

            // 19.2. if result is a map whose only entry is @id, set result to null. When
            // the frameExpansion flag is set, a map containing only the @id entry is
            // retained.
            if (!frameExpansion && result.size() == 1 && result.containsKey(Keywords.ID)) {
                Expansion.enforceNodePolicy(params.options().droppedNodes(), term);
                return null;
            }

        }
        return result;
    }

    public ObjectExpansion term(String term) {
        this.term = term;
        return this;
    }
}