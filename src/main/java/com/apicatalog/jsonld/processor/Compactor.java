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
import java.util.Collection;
import java.util.Map;

import com.apicatalog.jsonld.Document;
import com.apicatalog.jsonld.JsonLdException;
import com.apicatalog.jsonld.Options;
import com.apicatalog.jsonld.compaction.Compaction;
import com.apicatalog.jsonld.compaction.UriCompaction;
import com.apicatalog.jsonld.context.Context;
import com.apicatalog.jsonld.context.ContextBuilder;
import com.apicatalog.jsonld.lang.JsonLdAdapter;
import com.apicatalog.jsonld.lang.Keywords;
import com.apicatalog.jsonld.runtime.Execution;

/**
 *
 * @see <a href=
 *      "https://www.w3.org/TR/json-ld11-api/#dom-jsonldprocessor-compact">JsonLdProcessor.compact()</a>
 *
 */
public final class Compactor {

    private Compactor() {
    }

    public static final Collection<?> expand(
            final Map<String, ?> input,
            final Options options,
            final Execution runtime) throws JsonLdException {

        final var expansionOptions = Options.copyOf(options)
                .ordered(false)
                .extractAllScripts(false);

        return Expander.expand(
                input,
                Expander.context(
                        null,
                        null,
                        options,
                        runtime),
                Expander.baseUrl(null, options),
                expansionOptions,
                runtime);
    }

    public static final Collection<?> expand(
            final Collection<?> input,
            final Options options,
            final Execution runtime) throws JsonLdException {

        final var expansionOptions = Options.copyOf(options)
                .ordered(false)
                .extractAllScripts(false);

        return Expander.expand(
                input,
                Expander.context(
                        null,
                        null,
                        options,
                        runtime),
                Expander.baseUrl(null, options),
                expansionOptions,
                runtime);
    }

    public static final Map<String, ?> compact(
            final Document input,
            final Document context,
            final Options options,
            final Execution runtime) throws JsonLdException {

        final var expandedInput = Expander.expand(
                input,
                Options.copyOf(options)
                        .ordered(false)
                        .extractAllScripts(false),
                runtime);

        return compact(
                expandedInput,
                input.url(),
                context.content(),
                options,
                runtime);
    }

    public static final Map<String, ?> compact(
            final Object expanded,
            final URI baseUrl,
            final Object context,
            final Options options,
            final Execution runtime) throws JsonLdException {

        URI contextBase = baseUrl;

        if (contextBase == null) {
            contextBase = options.base();
        }

        final var localContext = Context.unwrap(context);

        // 6.
//        final JsonValue contextValue = context.getJsonContent()
//                .map(ctx -> JsonUtils.flatten(ctx, Keywords.CONTEXT))
//                .orElse(JsonValue.EMPTY_JSON_OBJECT);

        // 7.
        final var activeContext = ContextBuilder.with(options.loader(), runtime)
                .useInline(options.useInlineContexts())
                .init(options.mode(), null, null)
                .addContext(localContext, contextBase)
                .build();

        // 8.
        if (activeContext.baseUri() == null) {
            if (options.base() != null) {
                activeContext.baseUri(options.base());

            } else if (options.isCompactToRelative()) {
                activeContext.baseUri(baseUrl);
            }
        }

        // 9.
        var compactedOutput = Compaction
                .with(activeContext, options, runtime)
                .compactArrays(options.isCompactArrays())
                .ordered(options.isOrdered())
                .compact(expanded);

        // 9.1.
        if (compactedOutput instanceof Collection<?> col) {

            if (col.isEmpty()) {
                return Map.of();

            } else if (JsonLdAdapter.isEmptyOrNull(localContext)) {
                return Map.of(
                        UriCompaction.withVocab(activeContext, Keywords.GRAPH, options),
                        compactedOutput);

            } else {
                return Map.of(
                        Keywords.CONTEXT,
                        localContext,
                        UriCompaction.withVocab(activeContext, Keywords.GRAPH, options),
                        compactedOutput);
            }
        }

        if (compactedOutput == null || compactedOutput instanceof Map map && map.isEmpty()) {
            return Map.of();
        }

        if (compactedOutput instanceof Map map) {
            @SuppressWarnings("unchecked")
            final var typedMap = (Map<String, ?>) map;

            if (localContext != null) {
                return Context.inject(typedMap, localContext);
            }

            return typedMap;
        }

        throw new IllegalStateException();
    }
}
