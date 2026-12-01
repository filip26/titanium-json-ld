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
package com.apicatalog.jsonld;

import java.net.URI;
import java.util.Collection;
import java.util.Map;
import java.util.Objects;

import com.apicatalog.jsonld.context.Context;
import com.apicatalog.jsonld.framing.Frame;
import com.apicatalog.jsonld.fromrdf.QuadsToJsonLd;
import com.apicatalog.jsonld.loader.DocumentLoader;
import com.apicatalog.jsonld.processor.Compactor;
import com.apicatalog.jsonld.processor.Expander;
import com.apicatalog.jsonld.processor.Flattener;
import com.apicatalog.jsonld.processor.Framer;
import com.apicatalog.jsonld.processor.RdfEmitter;
import com.apicatalog.jsonld.runtime.Execution;
import com.apicatalog.jsonld.tordf.JsonLdToQuads.QuadConsumer;

/**
 * The {@code JsonLd} class provides high-level static methods to process
 * {@code JSON-LD} data according to the
 * <a href="https://www.w3.org/TR/json-ld11-api/">JSON-LD 1.1 Processing
 * API</a>.
 *
 * <p>
 * It supports expansion, compaction, flattening, framing, and conversion
 * between {@code RDF} and {@code JSON-LD} representations.
 * </p>
 *
 * <p>
 * All methods are thread-safe and stateless.
 * </p>
 */
public final class JsonLd {

    /**
     * Represents supported JSON-LD versions.
     */
    public enum Version {

        /**
         * JSON-LD 1.0 specification version.
         */
        V1_0("json-ld-1.0"),

        /**
         * JSON-LD 1.1 specification version.
         */
        V1_1("json-ld-1.1");

        private final String text;

        /**
         * Creates a version constant with its string identifier.
         *
         * @param text version identifier string
         */
        Version(final String text) {
            this.text = text;
        }

        /**
         * Gets {@link Version} from a string value.
         *
         * @param version textual representation of the JSON-LD version
         * @return the corresponding {@link Version}, or {@code null} if unrecognized
         * @throws NullPointerException if {@code version} is null
         */
        public static Version from(String version) {

            Objects.requireNonNull(version);

            if ("1.1".equals(version) || V1_1.text.equalsIgnoreCase(version)) {
                return V1_1;
            }

            if ("1.0".equals(version) || V1_0.text.equalsIgnoreCase(version)) {
                return V1_0;
            }
            return null;
        }

        /**
         * Returns the string form of this version.
         *
         * @return the JSON-LD version identifier
         */
        @Override
        public String toString() {
            return text;
        }
    }

    private JsonLd() {
        // Prevents instantiation of this utility class.
    }

    /* --- EXPAND -- */

    /**
     * Expands the referenced document. DocumentLoader must be set in order to fetch
     * the referenced document. See {@link Options#loader(DocumentLoader)} method.
     *
     * @param document {@link URI} referencing JSON-LD document to expand
     * @param options  options to configure expansion
     * @return expanded JSON-LD document
     * @throws JsonLdException if expansion fails
     */
    public static Collection<?> expand(URI document, Options options) throws JsonLdException {
        return Expander.expand(Document.load(document, options), options, Execution.create(options));
    }

    /**
     * Expands the provided {@code JSON-LD} document.
     *
     * @param document to expand
     * @param options  options to configure expansion
     * @return the expanded JSON-LD document
     * @throws JsonLdException if expansion fails
     */
    public static Collection<?> expand(Document document, Options options) throws JsonLdException {
        return Expander.expand(
                document,
                options,
                Execution.create(options));
    }

    /**
     * Expands a {@code JSON-LD} document provided as a {@link Map}.
     *
     * @param document a {@link Map} representation of the JSON-LD document to
     *                 expand
     * @param options  options to configure expansion
     * @return the expanded JSON-LD document
     * @throws JsonLdException if expansion fails
     */
    public static Collection<?> expand(Map<String, ?> document, Options options) throws JsonLdException {
        return Expander.expand(
                document,
                options,
                Execution.create(options));
    }

    /**
     * Expands a JSON-LD document provided as a {@link Collection}.
     *
     * @param document a {@link Collection} representation of the JSON-LD document
     *                 to expand
     * @param options  options to configure expansion
     * @return the expanded JSON-LD document
     * @throws JsonLdException if expansion fails
     */
    public static Collection<?> expand(Collection<?> document, Options options) throws JsonLdException {
        return Expander.expand(
                document,
                options,
                Execution.create(options));
    }
    /* --- COMPACT -- */

    /**
     * Compacts the referenced document using the context.
     *
     * @param document {@link URI} referencing JSON-LD document to compact
     * @param context  {@link URI} referencing the context to use when compacting
     *                 the document
     * @param options  options to configure compaction
     * @return the compacted JSON-LD document
     * @throws JsonLdException if compaction fails
     */
    public static Map<String, ?> compact(
            URI document,
            URI context,
            Options options) throws JsonLdException {
        return compact(
                Document.load(document, options),
                Context.load(context, options.loader()),
                options);
    }

    /**
     * Compacts the referenced document using the context.
     *
     * @param document {@link URI} referencing JSON-LD document to compact
     * @param context  {@link Document} representing the context to use when
     *                 compacting the document
     * @param options  options to configure compaction
     * @return the compacted JSON-LD document
     * @throws JsonLdException if compaction fails
     */
    public static Map<String, ?> compact(
            URI document,
            Document context,
            Options options) throws JsonLdException {
        return compact(Document.load(document, options), context, options);
    }

    /**
     * Compacts a {@link Document} using the given context.
     *
     * @param document {@link Document} to compact
     * @param context  {@link URI} referencing the context to use when compacting
     *                 the document
     * @param options  options to configure compaction
     * @return the compacted JSON-LD document
     * @throws JsonLdException if compaction fails
     */
    public static Map<String, ?> compact(
            Document document,
            URI context,
            Options options) throws JsonLdException {
        return compact(
                document,
                Context.load(context, options.loader()),
                options);
    }

    /**
     * Compacts a {@link Document} using the given context.
     *
     * @param document {@link Document} to compact
     * @param context  {@link Document} representing the context
     * @param options  options to configure compaction
     * @return the compacted JSON-LD document
     * @throws JsonLdException if compaction fails
     */
    public static Map<String, ?> compact(
            Document document,
            Document context,
            Options options) throws JsonLdException {
        return Compactor.compact(
                document,
                context,
                options,
                Execution.create(options));
    }

    /**
     * Compacts a JSON-LD document provided as a {@link Collection} using a context
     * provided as a {@link Map}.
     *
     * @param document a {@link Collection} representing the JSON-LD document to
     *                 compact
     * @param context  a {@link Map} representation of the context to use
     * @param options  options to configure compaction
     * @return the compacted JSON-LD document
     * @throws JsonLdException if compaction fails
     */
    public static Map<String, ?> compact(
            Collection<?> document,
            Map<String, ?> context,
            Options options) throws JsonLdException {

        final var runtime = Execution.create(options);

        return Compactor.compact(
                Compactor.expand(document, options, runtime),
                null,
                context,
                options,
                runtime);
    }

    /**
     * Compacts a JSON-LD document provided as a {@link Collection} using a context
     * provided as a {@link Collection}.
     *
     * @param document a {@link Collection} representing the JSON-LD document to
     *                 compact
     * @param context  a {@link Collection} representation of the context to use
     * @param options  options to configure compaction
     * @return the compacted JSON-LD document
     * @throws JsonLdException if compaction fails
     */
    public static Map<String, ?> compact(
            Collection<?> document,
            Collection<?> context,
            Options options) throws JsonLdException {

        final var runtime = Execution.create(options);

        return Compactor.compact(
                Compactor.expand(document, options, runtime),
                null,
                context,
                options,
                runtime);
    }

    /**
     * Compacts a JSON-LD document provided as a {@link Map} using a context
     * provided as a {@link Map}.
     *
     * @param document a {@link Map} representing the JSON-LD document to compact
     * @param context  a {@link Map} representation of the context to use
     * @param options  options to configure compaction
     * @return the compacted JSON-LD document
     * @throws JsonLdException if compaction fails
     */
    public static Map<String, ?> compact(
            Map<String, ?> document,
            Map<String, ?> context,
            Options options) throws JsonLdException {

        final var runtime = Execution.create(options);

        return Compactor.compact(
                Compactor.expand(document, options, runtime),
                null,
                context,
                options,
                runtime);
    }

    /**
     * Compacts a JSON-LD document provided as a {@link Map} using a context
     * provided as a {@link Collection}.
     *
     * @param document a {@link Map} representing the JSON-LD document to compact
     * @param context  a {@link Collection} representation of the context to use
     * @param options  options to configure compaction
     * @return the compacted JSON-LD document
     * @throws JsonLdException if compaction fails
     */
    public static Map<String, ?> compact(
            Map<String, ?> document,
            Collection<?> context,
            Options options) throws JsonLdException {

        final var runtime = Execution.create(options);

        return Compactor.compact(
                Compactor.expand(document, options, runtime),
                null,
                context,
                options,
                runtime);
    }

    /* --- FLATTEN -- */

    /**
     * Flattens the referenced JSON-LD document.
     *
     * @param document a {@link URI} referencing the JSON-LD document to flatten
     * @param options  options to configure flattening
     * @return the flattened JSON-LD document; {@link Map} or {@link Collection}.
     * @throws JsonLdException if flattening fails
     */
    public static Object flatten(
            URI document,
            Options options) throws JsonLdException {
        return Flattener.flatten(
                Document.load(document, options),
                null,
                options,
                Execution.create(options));
    }

    /**
     * Flattens the given input and compacts it using a context.
     *
     * @param document {@link URI} referencing JSON-LD document to flatten
     * @param context  {@link URI} referencing the context to use when flattening
     * @param options  options to configure flattening
     * @return the flattened JSON-LD document; {@link Map} or {@link Collection}.
     * @throws JsonLdException if flattening fails
     */
    public static Object flatten(
            URI document,
            URI context,
            Options options) throws JsonLdException {
        return Flattener.flatten(
                Document.load(document, options),
                context != null
                        ? Context.load(context, options.loader()).content()
                        : null,
                options,
                Execution.create(options));
    }

    /**
     * Flattens the given input and compacts it using a context.
     *
     * @param document {@link Document} representing the JSON-LD document to flatten
     * @param context  {@link URI} referencing the context to use when flattening
     * @param options  options to configure flattening
     * @return the flattened JSON-LD document; {@link Map} or {@link Collection}.
     * @throws JsonLdException if flattening fails
     */
    public static Object flatten(
            Document document,
            URI context,
            Options options) throws JsonLdException {
        return Flattener.flatten(
                document,
                context != null
                        ? Context.load(context, options.loader()).content()
                        : null,
                options,
                Execution.create(options));
    }

    /**
     * Flattens the given input and compacts it using a context.
     *
     * @param document {@link URI} referencing JSON-LD document to flatten
     * @param context  {@link Document} representing the context to use when
     *                 flattening
     * @param options  options to configure flattening
     * @return the flattened JSON-LD document; {@link Map} or {@link Collection}.
     * @throws JsonLdException if flattening fails
     */
    public static Object flatten(
            URI document,
            Document context,
            Options options) throws JsonLdException {
        return Flattener.flatten(
                Document.load(document, options),
                context,
                options,
                Execution.create(options));
    }

    /**
     * Flattens a JSON-LD document.
     *
     * @param document a {@link Document} representing the JSON-LD document to
     *                 flatten
     * @param options  options to configure flattening
     * @return the flattened JSON-LD document; {@link Map} or {@link Collection}.
     * @throws JsonLdException if flattening fails
     */
    public static Object flatten(
            Document document,
            Options options) throws JsonLdException {
        return Flattener.flatten(
                document,
                null,
                options,
                Execution.create(options));
    }

    /**
     * Flattens the remote input and optionally compacts it using context.
     *
     * @param document a {@link Document} representing the JSON-LD document to
     *                 flatten
     * @param context  an optional {@link Document} representing the context to
     *                 apply during compaction
     * @param options  options to configure flattening
     * @return the flattened JSON-LD document; {@link Map} or {@link Collection}.
     * @throws JsonLdException if flattening fails
     */
    public static Object flatten(
            Document document,
            Document context,
            Options options) throws JsonLdException {
        return Flattener.flatten(
                document,
                context != null
                        ? context.content()
                        : null,
                options,
                Execution.create(options));
    }

    /**
     * Flattens {@code Map} representing JSON-LD document.
     *
     * @param document a {@link Map} representation of the JSON-LD document to
     *                 flatten
     * @param options  options to configure flattening
     * @return the flattened JSON-LD document; {@link Map} or {@link Collection}.
     * @throws JsonLdException if flattening fails
     */
    public static Object flatten(
            Map<String, ?> document,
            Options options) throws JsonLdException {
        return flatten(
                document,
                (Map<String, ?>) null,
                options);
    }

    /**
     * Flattens JSON-LD document and applies a context, both provided as
     * {@link Map}.
     *
     * @param document a {@link Map} representation of the JSON-LD document to
     *                 flatten
     * @param context  a {@link Map} representation of the context to apply
     * @param options  options to configure flattening
     * @return the flattened JSON-LD document; {@link Map} or {@link Collection}.
     * @throws JsonLdException if flattening fails
     */
    public static Object flatten(
            Map<String, ?> document,
            Map<String, ?> context,
            Options options) throws JsonLdException {
        return Flattener.flatten(
                document,
                context,
                options,
                Execution.create(options));
    }

    /**
     * Flattens JSON-LD document and applies a context, both provided as
     * {@link Map}.
     *
     * @param document a {@link Map} representation of the JSON-LD document to
     *                 flatten
     * @param context  a {@link Collection} representation of the context to apply
     * @param options  options to configure flattening
     * @return the flattened JSON-LD document; {@link Map} or {@link Collection}.
     * @throws JsonLdException if flattening fails
     */
    public static Object flatten(
            Map<String, ?> document,
            Collection<?> context,
            Options options) throws JsonLdException {
        return Flattener.flatten(
                document,
                context,
                options,
                Execution.create(options));
    }

    /**
     * Flattens a JSON-LD document provided as a {@link Collection}.
     *
     * @param document a {@link Collection} representing the JSON-LD document to
     *                 flatten
     * @param options  options to configure flattening
     * @return the flattened JSON-LD document; {@link Map} or {@link Collection}.
     * @throws JsonLdException if flattening fails
     */
    public static Object flatten(
            Collection<?> document,
            Options options) throws JsonLdException {
        return flatten(document,
                (Map<String, ?>) null,
                options);
    }

    /**
     * Flattens a JSON-LD document provided as a {@link Collection} and applies a
     * context.
     *
     * @param document a {@link Collection} representing the JSON-LD document to
     *                 flatten
     * @param context  a {@link Map} representation of the context to apply
     * @param options  options to configure flattening
     * @return the flattened JSON-LD document; {@link Map} or {@link Collection}.
     * @throws JsonLdException if flattening fails
     */
    public static Object flatten(
            Collection<?> document,
            Map<String, ?> context,
            Options options) throws JsonLdException {
        return Flattener.flatten(
                document,
                context,
                options,
                Execution.create(options));
    }

    /**
     * Flattens a JSON-LD document provided as a {@link Collection} and applies a
     * context.
     *
     * @param document a {@link Collection} representing the JSON-LD document to
     *                 flatten
     * @param context  a {@link Collection} representation of the context to apply
     * @param options  options to configure flattening
     * @return the flattened JSON-LD document; {@link Map} or {@link Collection}.
     * @throws JsonLdException if flattening fails
     */
    public static Object flatten(
            Collection<?> document,
            Collection<?> context,
            Options options) throws JsonLdException {
        return Flattener.flatten(
                document,
                context,
                options,
                Execution.create(options));
    }
    /* --- FRAME -- */

    /**
     * Frames the given remote JSON-LD document using a remote frame.
     *
     * @param document {@link URI} referencing the JSON-LD document to frame
     * @param frame    {@link URI} referencing the JSON-LD frame
     * @param options  options to configure framing
     * @return the framed JSON-LD document
     * @throws JsonLdException if framing fails
     */
    public static Map<String, ?> frame(
            URI document,
            URI frame,
            Options options) throws JsonLdException {
        return frame(Document.load(document, options), frame, options);
    }

    /**
     * Frames the remote JSON-LD document using the given remote frame.
     *
     * @param document {@link Document} representing the JSON-LD document to frame
     * @param frame    {@link URI} referencing the JSON-LD frame
     * @param options  options to configure framing
     * @return the framed JSON-LD document
     * @throws JsonLdException if framing fails
     */
    public static Map<String, ?> frame(
            Document document,
            URI frame,
            Options options) throws JsonLdException {
        return frame(document, Document.load(frame, options), options);
    }

    /**
     * Frames the remote JSON-LD document using the given local frame.
     *
     * @param document {@link URI} referencing the JSON-LD document to frame
     * @param frame    {@link Document} representing the JSON-LD frame
     * @param options  options to configure framing
     * @return the framed JSON-LD document
     * @throws JsonLdException if framing fails
     */
    public static Map<String, ?> frame(
            URI document,
            Document frame,
            Options options) throws JsonLdException {
        return frame(Document.load(document, options), frame, options);
    }

    /**
     * Frames the local JSON-LD document using the given local frame.
     *
     * @param document {@link Document} to frame
     * @param frame    {@link Document} representing the JSON-LD frame
     * @param options  options to configure framing
     * @return the framed JSON-LD document
     * @throws JsonLdException if framing fails
     */
    public static Map<String, ?> frame(
            Document document,
            Document frame,
            Options options) throws JsonLdException {
        return Framer.frame(
                document,
                frame,
                options,
                Execution.create(options));
    }

    /**
     * Frames a JSON-LD document and frame provided as {@link Map} representations.
     *
     * @param document a {@link Map} representation of the JSON-LD document to frame
     * @param frame    a {@link Map} representation of the JSON-LD frame to apply
     * @param options  options to configure framing
     * @return the framed JSON-LD document
     * @throws JsonLdException if framing fails
     */
    public static Map<String, ?> frame(
            Map<String, ?> document,
            Map<String, ?> frame,
            Options options) throws JsonLdException {

        final var runtime = Execution.create(options);

        final var contextNode = Frame.unwrapContext(frame);

        return Context.inject(
                Framer.frame(
                        Framer.expand(document, options, runtime),
                        Frame.create(frame, options, runtime),
                        Framer.context(
                                null,
                                contextNode,
                                options.base(),
                                options,
                                runtime),
                        options),
                contextNode);
    }

    /**
     * Frames a JSON-LD document and frame provided as {@link Collection}
     * representations.
     *
     * @param document a {@link Collection} representation of the JSON-LD document
     *                 to frame
     * @param frame    a {@link Map} representation of the JSON-LD frame to apply
     * @param options  options to configure framing
     * @return the framed JSON-LD document
     * @throws JsonLdException if framing fails
     */
    public static Map<String, ?> frame(
            Collection<?> document,
            Map<String, ?> frame,
            Options options) throws JsonLdException {

        final var runtime = Execution.create(options);

        final var contextNode = Frame.unwrapContext(frame);

        return Context.inject(
                Framer.frame(
                        Framer.expand(document, options, runtime),
                        Frame.create(frame, options, runtime),
                        Framer.context(
                                null,
                                contextNode,
                                options.base(),
                                options,
                                runtime),
                        options),
                contextNode);
    }

    /* --- TO RDF -- */

    /**
     * Transforms the given input into RDF.
     *
     * @param uri      {@code URI} referencing JSON-LD document to transform
     * @param consumer {@link QuadConsumer} receiving emitted RDF quads
     * @param options  options to configure transformation
     * @throws JsonLdException if transformation fails
     * 
     */
    public static void toRdf(
            URI uri,
            QuadConsumer consumer,
            Options options) throws JsonLdException {
        toRdf(Document.load(uri, options), consumer, options);
    }

    /**
     * Transforms the given JSON-LD document into RDF quads.
     *
     * @param document representing the JSON-LD document to transform
     * @param consumer receiving emitted RDF quads
     * @param options  options to configure transformation
     * @throws JsonLdException if transformation fails
     */
    public static void toRdf(
            Document document,
            QuadConsumer consumer,
            Options options) throws JsonLdException {
        RdfEmitter.toRdf(
                document,
                consumer,
                options,
                Execution.create(options));
    }

    /**
     * Transforms a JSON-LD document represented as {@link Collection} node into RDF
     * quads.
     *
     * @param document a {@link Collection} representation of the JSON-LD document
     *                 to transform
     * @param consumer an {@link QuadConsumer} receiving emitted RDF quads
     * @param options  options to configure transformation
     * @throws JsonLdException if transformation fails
     */
    public static void toRdf(
            Collection<?> document,
            QuadConsumer consumer,
            Options options) throws JsonLdException {

        RdfEmitter.toRdf(
                document,
                consumer,
                options,
                Execution.create(options));
    }

    /**
     * Transforms a JSON-LD document represented as a {@link Map} into RDF quads.
     *
     * @param document a {@link Map} representation of the JSON-LD document to
     *                 transform
     * @param consumer an {@link QuadConsumer} receiving emitted RDF quads
     * @param options  options to configure transformation
     * @throws JsonLdException if transformation fails
     */
    public static void toRdf(
            Map<String, ?> document,
            QuadConsumer consumer,
            Options options) throws JsonLdException {

        RdfEmitter.toRdf(
                document,
                consumer,
                options,
                Execution.create(options));
    }

    /* --- FROM RDF -- */

    /**
     * Transforms an RDF quad set into a JSON-LD document in expanded form.
     * <p>
     * Use <a href="https://github.com/filip26/titanium-rdf-n-quads">Titanium RDF
     * N-QUADS</a> or any 3rd party library to read quads, or manually add them to
     * {@link QuadsToJsonLd} by calling
     * {@link QuadsToJsonLd#quad(String, String, String, String, String, String, String)}.
     * Retrieve the expanded JSON-LD document by calling
     * {@link QuadsToJsonLd#toJsonLd()}.
     * </p>
     * <p>
     * <strong>Note:</strong> {@link QuadsToJsonLd} adopts the {@link QuadConsumer}
     * interface, allowing integration with Jena, Jelly, RDF4J, and other RDF
     * libraries.
     * </p>
     * 
     * @since 1.7.0
     * 
     * @return a {@link QuadsToJsonLd} instance, allowing additional parameter
     *         configuration
     */
    public static QuadsToJsonLd fromRdf() {
        return new QuadsToJsonLd();
    }

    /**
     * Transforms an RDF quad set into a JSON-LD document in expanded form.
     *
     * <p>
     * Use <a href="https://github.com/filip26/titanium-rdf-n-quads">Titanium RDF
     * N-QUADS</a> or any 3rd party library to read quads, or manually add them to
     * {@link QuadsToJsonLd} by calling
     * {@link QuadsToJsonLd#quad(String, String, String, String, String, String, String)}.
     * Retrieve the expanded JSON-LD document by calling
     * {@link QuadsToJsonLd#toJsonLd()}.
     * </p>
     *
     * <p>
     * <strong>Note:</strong> {@link QuadsToJsonLd} adopts the
     * {@link RdfQuadConsumer} interface, allowing integration with Jena, Jelly,
     * RDF4J, and other RDF libraries.
     * </p>
     *
     * @param options options to configure RDF-to-JSON-LD conversion
     * @return a {@link QuadsToJsonLd} instance, allowing additional parameter
     *         configuration
     * @since 2.0.0
     */
    public static QuadsToJsonLd fromRdf(Options options) {
        return new QuadsToJsonLd().options(options);
    }
}
