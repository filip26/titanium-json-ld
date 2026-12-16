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
import com.apicatalog.jsonld.flattening.Flattening;
import com.apicatalog.jsonld.runtime.Execution;

/**
 * Flattens JSON-LD document.
 *
 * @see <a href=
 *      "https://www.w3.org/TR/json-ld11-api/#dom-jsonldprocessor-flatten">JsonLdProcessor.flatten()</a>
 */
public final class Flattener {

    private Flattener() {
    }

    public static Object flatten(
            Document document,
            Object context,
            Options options,
            Execution runtime) throws JsonLdException {

        // 4.
        final var expansionOptions = Options.copyOf(options).ordered(false);

        var expandedInput = Expander.expand(document, expansionOptions, runtime);

        return flatten(
                expandedInput,
                document.url(),
                context,
                options,
                runtime);
    }

    public static Object flatten(
            Map<String, ?> document,
            Object context,
            Options options,
            Execution runtime) throws JsonLdException {

        // 4.
        final var expansionOptions = Options.copyOf(options).ordered(false);

        var expandedInput = Expander.expand(
                document,
                Expander.context(
                        null,
                        null,
                        options,
                        runtime),
                null,
                expansionOptions,
                runtime);

        return flatten(
                expandedInput,
                null,
                context,
                options,
                runtime);
    }

    public static Object flatten(
            Collection<?> document,
            Object context,
            Options options,
            Execution runtime) throws JsonLdException {

        // 4.
        final var expansionOptions = Options.copyOf(options).ordered(false);

        var expandedInput = Expander.expand(
                document,
                Expander.context(
                        null,
                        null,
                        options,
                        runtime),
                null,
                expansionOptions,
                runtime);

        return flatten(
                expandedInput,
                null,
                context,
                options,
                runtime);
    }

    private static Object flatten(
            final Collection<?> expandedInput,
            final URI documentUrl,
            final Object context,
            final Options options,
            final Execution runtime) throws JsonLdException {

        // 6.
        var flattenedOutput = Flattening.flatten(expandedInput, options.isOrdered());

        // 6.1.
        if (context != null) {

            Options compactionOptions = Options.copyOf(options);

            if (options.base() != null) {
                compactionOptions.base(options.base());

            } else if (options.isCompactArrays() && documentUrl != null) {
                compactionOptions.base(documentUrl);
            }

            flattenedOutput = Compactor.compact(
                    flattenedOutput,
                    documentUrl,
                    context,
                    compactionOptions,
                    runtime);
        }
        return flattenedOutput;
    }
}
