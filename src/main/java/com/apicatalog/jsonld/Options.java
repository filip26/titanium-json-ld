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
import java.nio.charset.Charset;
import java.time.Duration;
import java.util.Collection;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.function.Function;

import com.apicatalog.jsonld.JsonLd.Version;
import com.apicatalog.jsonld.framing.Frame.Embed;
import com.apicatalog.jsonld.fromrdf.QuadsToJsonLd;
import com.apicatalog.jsonld.fromrdf.QuadsToJsonLd.RdfLiteralParser;
import com.apicatalog.jsonld.loader.DocumentLoader;
import com.apicatalog.jsonld.tordf.JsonLdToQuads;
import com.apicatalog.jsonld.tordf.JsonLdToQuads.RdfLiteralSerializer;
import com.apicatalog.web.uri.UriValidationPolicy;

/**
 * Configuration options used by the JSON-LD processor.
 *
 * <p>
 * These options influence expansion, compaction, flattening, framing, and
 * conversion to and from RDF.
 * </p>
 *
 * <p>
 * Instances can be configured using fluent setter style:
 * </p>
 *
 * <pre>{@code
 * Options options = Options.create()
 *         .base(URI.create("https://example.com/"))
 *         .compactArrays(true)
 *         .ordered(false);
 * }</pre>
 *
 * <p>
 * Use {@link #create()} to create a new options instance with default settings,
 * {@link #with(DocumentLoader)} to initialize with a custom document loader, or
 * {@link #copyOf(Options)} to obtain a copy of an existing options object.
 * </p>
 *
 * @see <a href="https://www.w3.org/TR/json-ld11-api/#the-jsonldoptions-type">
 *      JSON-LD 1.1 API - The JsonLdOptions Type</a>
 */
public final class Options {

    /**
     * Defines how JSON-LD direction information is represented in RDF.
     *
     * @see <a href="https://www.w3.org/TR/json-ld11-api/#rdf-direction"> JSON-LD
     *      1.1 API - RDF Direction</a>
     */
    public enum RdfDirection {
        /** Use internationalization datatype representation. */
        I18N_DATATYPE,
        /** Use compound literal representation. */
        COMPOUND_LITERAL,
        /** RDF 1.2 {@code rdf:dirLangString} type */
        DIR_LANG_STRING,
    }

    /**
     * Defines how the processor handles certain processing conditions, such as
     * undefined terms, dropped free-floating nodes, invalid RDF statements.
     */
    public enum ProcessingPolicy {
        /** Ignore the condition. */
        Ignore,
        /** Stop processing and throw an error. */
        Fail,
        /** Log a warning but continue processing. */
        Warn
    }

    /** Default setting for experimental JSON-LD-star support. */
    public static final boolean DEFAULT_RDF_STAR = false;

    /** Default setting for experimental numeric {@code @id} support. */
    public static final boolean DEFAULT_NUMERIC_ID = false;

    /** Default setting controlling whether inline contexts are allowed. */
    public static final boolean DEFAULT_INLINE_CONTEXTS = true;

    /**
     * Default URI validation policy.
     *
     * @since 1.5.0
     */
    public static final UriValidationPolicy DEFAULT_URI_VALIDATION = UriValidationPolicy.Full;

    /**
     * The callback of the loader to be used to retrieve remote documents and
     * contexts, implementing the LoadDocumentCallback. If specified, it is used to
     * retrieve remote documents and contexts; otherwise, if not specified, the
     * processor's built-in loader is used.
     */
    private DocumentLoader loader;

    /**
     * The base URI to use when expanding or compacting the document. If set, this
     * overrides the input document's URI.
     */
    private URI base;

    /**
     * If set to true, the JSON-LD processor replaces arrays with just one element
     * with that element during compaction. If set to false, all arrays will remain
     * arrays even if they have just one element.
     */
    private boolean compactArrays;

    /**
     * Determines if URIs are compacted relative to the base option or document
     * location when compacting.
     */
    private boolean compactToRelative;

    /**
     * A context that is used to initialize the active context when expanding a
     * document.
     */
    private Object expandContext;

    private boolean extractAllScripts;

    private boolean ordered;

    private Version processingMode;

    private boolean generalizedRdf;

    private RdfDirection rdfDirection;

    private boolean useNativeTypes;

    private boolean useRdfType;

    private RdfLiteralParser rdfLiteralParser;
    private RdfLiteralSerializer rdfLiteralSerializer;

    // Framing https://www.w3.org/TR/json-ld11-framing/#jsonldoptions

    private Embed embed;

    private boolean explicit;

    private boolean omitDefault;

    private Boolean omitGraph;

    private boolean requiredAll;

    // Extension: JSON-LD-STAR (Experimental) https://json-ld.github.io/json-ld-star
    private boolean rdfstar;

    // custom

    // allows numeric @id
    private boolean useNumericId;

    // allows inline contexts
    private boolean useInlineContexts;

    private UriValidationPolicy uriValidation;

    private Duration timeout;

    // a policy on how proceed with undefined terms during expansion
    private ProcessingPolicy undefinedTerms;

    // a policy on how proceed with dropped nodes
    private ProcessingPolicy droppedNodes;

    // a policy on how proceed with invalid RDF statements
    private ProcessingPolicy invalidStatements;

    private Options() {
        // default values
        this.loader = null;
        this.base = null;
        this.compactArrays = true;
        this.compactToRelative = true;
        this.expandContext = null;
        this.extractAllScripts = false;
        this.ordered = false;
        this.processingMode = Version.V1_1;
        this.generalizedRdf = true;
        this.rdfDirection = null;
        this.useNativeTypes = false;
        this.useRdfType = false;
        this.rdfLiteralSerializer = null;

        // framing defaults
        this.embed = Embed.ONCE;
        this.explicit = false;
        this.omitDefault = false;
        this.omitGraph = null;
        this.requiredAll = false;

        // Extension: JSON-LD-STAR (Experimental)
        this.rdfstar = DEFAULT_RDF_STAR;

        // custom
        this.useNumericId = DEFAULT_NUMERIC_ID;
        this.useInlineContexts = DEFAULT_INLINE_CONTEXTS;
        this.uriValidation = DEFAULT_URI_VALIDATION;
        this.timeout = null;
        this.undefinedTerms = ProcessingPolicy.Warn;
        this.droppedNodes = ProcessingPolicy.Warn;
        this.invalidStatements = ProcessingPolicy.Warn;
    }

    private Options(Options options) {
        this.loader = options.loader;
        this.base = options.base;
        this.compactArrays = options.compactArrays;
        this.compactToRelative = options.compactToRelative;
        this.expandContext = options.expandContext;
        this.extractAllScripts = options.extractAllScripts;
        this.ordered = options.ordered;
        this.processingMode = options.processingMode;
        this.generalizedRdf = options.generalizedRdf;
        this.rdfDirection = options.rdfDirection;
        this.useNativeTypes = options.useNativeTypes;
        this.useRdfType = options.useRdfType;
        this.rdfLiteralSerializer = options.rdfLiteralSerializer;

        // framing
        this.embed = options.embed;
        this.explicit = options.explicit;
        this.omitDefault = options.omitDefault;
        this.omitGraph = options.omitGraph;
        this.requiredAll = options.requiredAll;

        // Extension: JSON-LD-STAR (Experimental)
        this.rdfstar = options.rdfstar;

        // custom
        this.useNumericId = options.useNumericId;
        this.useInlineContexts = options.useInlineContexts;
        this.uriValidation = options.uriValidation;
        this.timeout = options.timeout;
        this.undefinedTerms = options.undefinedTerms;
        this.droppedNodes = options.droppedNodes;
        this.invalidStatements = options.invalidStatements;
    }

    /**
     * Returns a new options object with default settings.
     *
     * @return a new options object
     */
    public static final Options create() {
        return new Options();
    }

    /**
     * Returns a new options object initialized with the provided document loader.
     *
     * @param loader the loader to use for retrieving remote documents and contexts.
     * @return a new options object with the given loader.
     */
    public static final Options with(DocumentLoader loader) {
        return new Options().loader(loader);
    }

    /**
     * Copies the given options to create a new, distinct options object with the
     * same settings.
     *
     * @param options the options to copy
     * @return a new options object with the same values.
     */
    public static final Options copyOf(Options options) {
        return new Options(options);
    }

    /**
     * The base URI to use when expanding or
     * <a href="https://www.w3.org/TR/json-ld11-api/#dfn-compact">compacting</a> the
     * document. If set, this overrides the input document's URI.
     *
     * @return the base URI or <code>null</code>
     */
    public URI base() {
        return base;
    }

    /**
     * If set to <code>true</code>, the processor replaces arrays with just one
     * element with that element during
     * <a href="https://www.w3.org/TR/json-ld11-api/#dfn-compact">compaction</a>. If
     * set to false, all arrays will remain arrays even if they have just one
     * element.
     *
     * @return <code>true</code> if array compaction is enabled
     */
    public boolean isCompactArrays() {
        return compactArrays;
    }

    /**
     * Determines if URIs are compacted relative to the {@link #base()} option or
     * document location when
     * <a href="https://www.w3.org/TR/json-ld11-api/#dfn-compact">compacting</a>.
     *
     * @return <code>true</code> if URI relativization is enabled
     */
    public boolean isCompactToRelative() {
        return compactToRelative;
    }

    /**
     * The callback of the loader to be used to retrieve remote documents and
     * contexts, implementing the {@link DocumentLoader}. If specified, it is used
     * to retrieve remote documents and contexts; otherwise, if not specified, the
     * processor's built-in loader is used.
     *
     * @return the loader or <code>null</code> is is not set
     */
    public DocumentLoader loader() {
        return loader;
    }

    /**
     * If set to <code>true</code>, when extracting <a href=
     * "https://www.w3.org/TR/json-ld11-api/#dfn-json-ld-script-element">JSON-LD
     * script elements</a> from HTML, unless a specific
     * <a href="https://tools.ietf.org/html/rfc3986#section-3.5">fragment
     * identifier</a> is targeted, extracts all encountered JSON-LD script elements
     * using an array form, if necessary.
     *
     * @return <code>true</code> if script extraction is enabled
     */
    public boolean isExtractAllScripts() {
        return extractAllScripts;
    }

    /**
     * If set to <code>true</code>, certain algorithm processing steps where
     * indicated are ordered lexicographically. If <code>false</code>, order is not
     * considered in processing.
     *
     * @return <code>true</code> if array sorting is enabled
     */
    public boolean isOrdered() {
        return ordered;
    }

    /**
     * Specifies which version of the JSON-LD specification (e.g., 1.0 or 1.1) the
     * processor adheres to for all subsequent operations.
     *
     * @return the processing mode.
     */
    public Version mode() {
        return processingMode;
    }

    /**
     * Indicates if the processor is configured to convert the data into generalized
     * RDF, which permits subjects or objects that are not strict URIs or Literals.
     *
     * @return <code>true</code> if generalized RDF is enabled.
     */
    public boolean isProduceGeneralizedRdf() {
        return generalizedRdf;
    }

    /**
     * Returns the configured RDF direction handling strategy.
     *
     * @return the RDF direction strategy or {@code null} if not set.
     */
    public RdfDirection rdfDirection() {
        return rdfDirection;
    }

    /**
     * Indicates whether native JSON types (such as numbers and booleans) should be
     * used when converting <strong>from RDF to JSON-LD</strong>, instead of using
     * typed string values (e.g., {@code "xsd:boolean"}).
     *
     * @return {@code true} if native JSON types are used when converting from RDF;
     *         otherwise {@code false}.
     */
    public boolean useNativeTypes() {
        return useNativeTypes;
    }

    /**
     * Indicates whether the JSON-LD processor uses the RDF type (i.e.,
     * {@code rdf:type}) instead of the JSON-LD keyword {@code @type}.
     *
     * @return {@code true} if RDF type is used; otherwise {@code false}.
     */
    public boolean useRdfType() {
        return useRdfType;
    }

    /**
     * Returns the serializer used when converting native Java object into
     * corresponding typed RDF literals. e.g. {@code @json} type <strong>to
     * RDF</strong> to serialize JSON as {@code rdf:JSON}.
     *
     * @return the configured serializer, might be {@code null}.
     */
    public RdfLiteralSerializer rdfLiteralSerializer() {
        return rdfLiteralSerializer;
    }

    /**
     * Returns the expand context used to initialize the active context when
     * expanding a document.
     *
     * @return {@link Map} or {@link Collection} representing the expand context, or
     *         {@code null} if none is set.
     */
    public Object expandContext() {
        return expandContext;
    }

    /**
     * Sets the base URI to use when expanding or compacting a document.
     *
     * @param base the base URI as a {@link URI}, or {@code null} to clear it
     * @return this {@link Options} instance, for method chaining
     */
    public Options base(URI base) {
        this.base = base;
        return this;
    }

    /**
     * Sets the base URI to use when expanding or compacting a document.
     *
     * <p>
     * This is a convenience method equivalent to {@link #base(URI)}, using
     * {@link URI#create(String)} to construct the URI.
     * </p>
     *
     * @param base the base URI as a string
     * @return this {@link Options} instance, for method chaining
     * @throws IllegalArgumentException if the given string violates {@link URI}
     *                                  syntax rules
     */
    public Options base(String base) {
        this.base = URI.create(base);
        return this;
    }

    /**
     * Enables or disables array compaction during JSON-LD compaction.
     *
     * <p>
     * If {@code true}, arrays with a single element are replaced by that element.
     * If {@code false}, all arrays are preserved.
     * </p>
     *
     * @param enable {@code true} to enable array compaction; {@code false}
     *               otherwise
     * @return this {@link Options} instance, for method chaining
     */
    public Options compactArrays(boolean enable) {
        this.compactArrays = enable;
        return this;
    }

    /**
     * Sets whether URIs are compacted relative to the base URI or document location
     * during compaction.
     *
     * @param enable {@code true} to enable relative compaction; {@code false} to
     *               disable it
     * @return this {@link Options} instance, for method chaining
     */
    public Options compactToRelative(boolean enable) {
        this.compactToRelative = enable;
        return this;
    }

    /**
     * Sets the {@link DocumentLoader} to be used for retrieving remote documents
     * and contexts.
     *
     * @param loader the loader to use, or {@code null} to use the default loader
     * @return this {@link Options} instance, for method chaining
     */
    public Options loader(DocumentLoader loader) {
        this.loader = loader;
        return this;
    }

    /**
     * Enables or disables extraction of all JSON-LD script elements from HTML
     * input.
     *
     * @param enable {@code true} to extract all JSON-LD script elements;
     *               {@code false} otherwise
     * @return this {@link Options} instance, for method chaining
     */
    public Options extractAllScripts(boolean enable) {
        this.extractAllScripts = enable;
        return this;
    }

    /**
     * Sets the {@code ordered} flag.
     *
     * @param ordered if {@code true}, properties and values are processed in
     *                lexical order.
     * @return this instance, for method chaining.
     */
    public Options ordered(boolean ordered) {
        this.ordered = ordered;
        return this;
    }

    /**
     * Sets the JSON-LD processing mode (e.g., 1.0 or 1.1) that determines the
     * algorithm behavior.
     *
     * @param mode the {@link Version} to apply
     * @return this {@link Options} instance, for method chaining
     */
    public Options mode(Version mode) {
        this.processingMode = mode;
        return this;
    }

    /**
     * Sets whether the processor produces generalized RDF, which allows subjects or
     * objects that are not URIs or literals (for example, blank nodes as
     * predicates).
     * 
     * <p>
     * When set to {@code false}, output RDF will conform strictly to the RDF 1.1
     * specification.
     * </p>
     *
     * @param enable {@code true} to enable generalized RDF
     * @return this {@link Options} instance, for method chaining
     */
    public Options generalizedRdf(boolean enable) {
        this.generalizedRdf = enable;
        return this;
    }

    /**
     * Sets the RDF direction handling strategy used when converting to or from RDF
     * literals that include language direction information.
     *
     * @param direction the RDF direction strategy to apply
     * @return this {@link Options} instance, for method chaining
     */
    public Options rdfDirection(RdfDirection direction) {
        this.rdfDirection = direction;
        return this;
    }

    /**
     * If set to {@code true}, the JSON-LD processor will use native JSON types
     * (such as numbers and booleans) when converting <strong>from RDF to
     * JSON-LD</strong>, instead of using typed string values (e.g.,
     * {@code "xsd:boolean"} or {@code "xsd:integer"}).
     *
     * @param enable whether to use native JSON types when converting from RDF
     * @return this {@link Options} instance, for method chaining
     */
    public Options useNativeTypes(boolean enable) {
        this.useNativeTypes = enable;
        return this;
    }

    /**
     * Sets whether RDF {@code rdf:type} statements are represented using the RDF
     * type predicate rather than the JSON-LD {@code @type} keyword when converting
     * from RDF to JSON-LD.
     *
     * @param enable {@code true} to use {@code rdf:type}; {@code false} to use
     *               {@code @type}
     * @return this {@link Options} instance, for method chaining
     */
    public Options useRdfType(boolean enable) {
        this.useRdfType = enable;
        return this;
    }

    /**
     * Sets the function used to serialize Java values as RDF typed literals.
     * <p>
     * The JSON-LD specification requires JSON Canonicalization Scheme (JCS)
     * serialization for {@code rdf:JSON} literals.
     *
     * @param serializer the typed JSON-LD object literal serializer
     * @return this {@link Options} instance, for method chaining
     */
    public Options literalSerializer(RdfLiteralSerializer serializer) {
        this.rdfLiteralSerializer = serializer;
        return this;
    }

    /**
     * Sets the function used to serialize JSON values as RDF {@code rdf:JSON}
     * literals.
     *
     * <p>
     * The JSON-LD specification requires JSON Canonicalization Scheme (JCS)
     * serialization for {@code rdf:JSON} literals. The supplied writer is
     * responsible for producing the required serialized representation.
     * </p>
     *
     * @param serializer the JSON literal serialization function, must not be
     *                   {@code null}
     * @param charset    the character set used to decode the resulting byte array
     * @return this {@link Options} instance, for method chaining
     */
    public Options rdfJsonSerializer(Function<Object, byte[]> serializer, Charset charset) {
        Objects.requireNonNull(serializer);
        Objects.requireNonNull(charset);
        this.rdfLiteralSerializer = (json, type) -> JsonLdToQuads.toRdfJson(serializer, charset, json, type);
        return this;
    }

    /**
     * Sets the expand context using the location of a remote context document.
     *
     * <p>
     * The supplied URI is stored as the expand context and resolved using the
     * configured {@link DocumentLoader} during processing. Passing {@code null}
     * clears the expand context.
     * </p>
     *
     * @param uri the location of the remote context document, or {@code null} to
     *            clear the expand context
     * @return this {@link Options} instance, for method chaining
     */
    public Options expandContext(final String uri) {

        if (uri == null) {
            this.expandContext = null;
            return this;
        }
        this.expandContext = Set.of(uri);
        return this;
    }

    /**
     * Sets the expand context by providing its location as a {@link URI}.
     *
     * <p>
     * If the provided URI is {@code null}, the expand context is cleared.
     * </p>
     *
     * @param uri the URI of the expand context, or {@code null} to clear it
     * @return this {@link Options} instance, for method chaining
     */
    public Options expandContext(URI uri) {

        if (uri == null) {
            this.expandContext = null;
            return this;
        }

        return expandContext(uri.toString());
    }

    /**
     * Sets the expand context.
     *
     * <p>
     * If {@code null} is provided, the expand context is cleared.
     * </p>
     *
     * @param context {@link Map} or {@link Collection} representing the context, or
     *                {@code null} to clear it
     * @return this {@link Options} instance, for method chaining
     */
    public Options expandContext(Object context) {
        if (context == null) {
            this.expandContext = null;
            return this;
        }

        this.expandContext = context;
        return this;
    }

    /**
     * Sets the expand context.
     *
     * <p>
     * If {@code null} is provided, the expand context is cleared.
     * </p>
     *
     * @param context {@link Collection} representing the context, or {@code null}
     *                to clear it
     * @return this {@link Options} instance, for method chaining
     */
    public Options expandContext(Collection<?> context) {
        if (context == null) {
            this.expandContext = null;
            return this;
        }

        this.expandContext = context;
        return this;
    }

    // Framing

    /**
     * Returns the current {@link Embed} mode used during framing.
     *
     * @return the embed mode.
     */
    public Embed embed() {
        return embed;
    }

    /**
     * Sets the {@link Embed} mode used during framing.
     *
     * @param embed the embed mode to use
     * @return this {@link Options} instance, for method chaining
     */
    public Options embed(Embed embed) {
        this.embed = embed;
        return this;
    }

    /**
     * Indicates whether framing should include only explicitly defined properties.
     *
     * @return {@code true} if only explicitly defined properties are included
     *         during framing
     */
    public boolean isExplicit() {
        return explicit;
    }

    /**
     * Sets whether framing should include only explicitly defined properties.
     *
     * @param enable {@code true} to include only explicitly defined properties
     * @return this {@link Options} instance, for method chaining
     */
    public Options explicitOnly(boolean enable) {
        this.explicit = enable;
        return this;
    }

    /**
     * Indicates whether default values are omitted during framing output.
     *
     * @return {@code true} if default values are omitted
     */
    public boolean isOmitDefault() {
        return omitDefault;
    }

    /**
     * Sets whether framing should omit default values from the output.
     *
     * @param enable {@code true} to omit default values
     * @return this {@link Options} instance, for method chaining
     */
    public Options omitDefault(boolean enable) {
        this.omitDefault = enable;
        return this;
    }

    /**
     * Indicates whether framing should omit the top-level graph container when only
     * a single node exists.
     *
     * @return {@code true} to omit the graph; {@code false} to include it; or
     *         {@code null} if the default behavior is used
     */
    public Boolean isOmitGraph() {
        return omitGraph;
    }

    /**
     * Sets whether framing output should omit the top-level graph container when
     * only a single node exists.
     *
     * @param enable {@code true} to omit the graph; {@code false} to include it; or
     *               {@code null} to use the default behavior
     * @return this {@link Options} instance, for method chaining
     */
    public Options omitGraph(Boolean enable) {
        this.omitGraph = enable;
        return this;
    }

    /**
     * Indicates whether all properties listed in a frame must be present in the
     * matched nodes during framing.
     *
     * <p>
     * If {@code true}, only nodes that include every property defined in the frame
     * will match. If {@code false}, partial matches are allowed.
     * </p>
     *
     * @return {@code true} if all frame properties are required; otherwise
     *         {@code false}
     */
    public boolean isRequiredAll() {
        return requiredAll;
    }

    /**
     * Sets whether framing requires all properties listed in the frame to appear in
     * the matched nodes.
     *
     * @param enable {@code true} if all properties must be present
     * @return this {@link Options} instance, for method chaining
     */
    public Options requiredAll(boolean enable) {
        this.requiredAll = enable;
        return this;
    }

    /**
     * Experimental: Enables/Disables numeric @id support.
     *
     * @param enable numeric @id support
     * @return this {@link Options} instance, for method chaining
     */
    public Options useNumericId(boolean enable) {
        this.useNumericId = enable;
        return this;
    }

    /**
     * Experimental: Numeric @id support state. Disabled by default.
     *
     * @return <code>true</code> if numeric @id support is enabled
     */
    public boolean useNumericId() {
        return useNumericId;
    }

    /**
     * Indicates whether the JSON-LD-star is enabled.
     *
     * @return {@code true} if JSON-LD-star is enabled; otherwise {@code false}.
     */
    public boolean isRdfStar() {
        return rdfstar;
    }

    /**
     * Experimental: Enables or disables JSON-LD-star support. Only expansion is
     * supported. Disabled by default.
     *
     * @param enable {@code true} to enable JSON-LD-star; {@code false} to disable
     *               it
     * @return this {@link Options} instance, for method chaining
     * @see <a href="https://json-ld.github.io/json-ld-star">JSON-LD-star Draft</a>
     */
    public Options rdfStar(boolean enable) {
        this.rdfstar = enable;
        return this;
    }

    /**
     * Returns the URI validation policy currently in use.
     *
     * <p>
     * The default policy is {@link UriValidationPolicy#Full}.
     * </p>
     *
     * @return the current URI validation policy, never {@code null}
     *
     * @since 1.5.0
     */
    public UriValidationPolicy uriValidation() {
        return uriValidation;
    }

    /**
     * Sets the URI validation policy applied during JSON-LD processing.
     *
     * <p>
     * The default policy is {@link UriValidationPolicy#Full}. Relaxing URI
     * validation may result in unexpected or non-compliant processing results.
     * </p>
     *
     * @param policy the URI validation policy to apply
     * @return this {@link Options} instance, for method chaining
     * @since 1.5.0
     */
    public Options uriValidation(UriValidationPolicy policy) {
        this.uriValidation = policy;
        return this;
    }

    /**
     * Returns a processing timeout duration. Processing throws an exception if
     * execution time exceeds this duration, if set. Termination is not guaranteed
     * to be immediate.
     *
     * <p>
     * The timeout does not include time spent in {@link DocumentLoader}.
     *
     * @return the timeout duration, or {@code null} if no timeout is set
     */
    public Duration timeout() {
        return timeout;
    }

    /**
     * Sets the maximum duration allowed for JSON-LD processing.
     *
     * <p>
     * If the specified duration is exceeded, processing is interrupted and an
     * exception is thrown. Termination is not guaranteed to be immediate.
     * </p>
     *
     * <p>
     * Time spent in the {@link DocumentLoader} is excluded from the timeout.
     * Passing {@code null} disables the timeout.
     * </p>
     *
     * @param timeout the maximum processing duration, or {@code null} to disable
     *                the timeout
     * @return this {@link Options} instance, for method chaining
     */
    public Options timeout(Duration timeout) {
        this.timeout = timeout;
        return this;
    }

    /**
     * Returns the policy applied when undefined terms are encountered during
     * expansion.
     *
     * <p>
     * Defaults to {@link ProcessingPolicy#Warn}.
     * </p>
     *
     * @return the undefined-term processing policy, never {@code null}
     */
    public ProcessingPolicy undefinedTerms() {
        return undefinedTerms;
    }

    /**
     * Sets the policy applied when undefined terms are encountered during
     * expansion.
     *
     * <p>
     * Defaults to {@link ProcessingPolicy#Warn}.
     * </p>
     *
     * @param policy the processing policy to apply, not {@code null}
     * @return this {@link Options} instance, for method chaining
     */
    public Options undefinedTerms(ProcessingPolicy policy) {
        this.undefinedTerms = Objects.requireNonNull(policy);
        return this;
    }

    /**
     * Returns whether inline contexts are allowed during processing. Enabled
     * ({@code true}) by default.
     *
     * @return {@code true} if inline contexts are allowed; {@code false} otherwise
     * @since 2.0.0
     */
    public boolean useInlineContexts() {
        return useInlineContexts;
    }

    /**
     * Enables or disables inline contexts during processing. Enabled ({@code true})
     * by default.
     *
     * @param enable {@code true} to allow inline contexts; {@code false} to
     *               disallow them
     * @return this {@link Options} instance, for method chaining
     * @since 2.0.0
     */
    public Options useInlineContexts(boolean enable) {
        this.useInlineContexts = enable;
        return this;
    }

    /**
     * Returns the policy applied when free-floating or malformed nodes are dropped
     * during expansion.
     *
     * <p>
     * Defaults to {@link ProcessingPolicy#Warn}.
     * </p>
     *
     * @return the dropped-node processing policy, never {@code null}
     * @since 2.0.0
     */
    public ProcessingPolicy droppedNodes() {
        return droppedNodes;
    }

    /**
     * Sets the policy applied when free-floating or malformed nodes are dropped
     * during expansion.
     *
     * <p>
     * Defaults to {@link ProcessingPolicy#Warn}.
     * </p>
     *
     * @param policy the processing policy to apply, not {@code null}
     * @return this {@link Options} instance, for method chaining
     * @since 2.0.0
     */
    public Options droppedNodes(ProcessingPolicy policy) {
        this.droppedNodes = Objects.requireNonNull(policy);
        return this;
    }

    /**
     * Configures the parser used for selected typed RDF literals.
     * <p>
     * The parser determines which datatypes it supports through
     * {@link RdfLiteralParser#datatypes()}. Supported literals are passed to
     * {@link RdfLiteralParser#parse(String, String)} when the processing mode is
     * not JSON-LD 1.0.
     * </p>
     * <p>
     * When parsing fails, the exception is recorded in {@link #error} and
     * propagated to the caller.
     * </p>
     *
     * @param literalParser the literal parser, or {@code null} to disable custom
     *                      literal parsing
     * @return this {@link Options} instance, for method chaining
     * @since 2.0.0
     */
    public Options rdfLiteralParser(RdfLiteralParser parser) {
        this.rdfLiteralParser = parser;
        return this;
    }

    public RdfLiteralParser rdfLiteralParser() {
        return rdfLiteralParser;
    }

    public Options rdfJsonParser(Function<String, ?> jsonParser) {
        this.rdfLiteralParser = (literal, datatype) -> QuadsToJsonLd.toJson(jsonParser, literal, datatype);
        return this;
    }

    public Options processingPolicy(ProcessingPolicy policy) {
        Objects.requireNonNull(policy);
        this.droppedNodes = policy;
        this.undefinedTerms = policy;
        this.invalidStatements = policy;
        return this;
    }

    /**
     * Sets how invalid RDF statements and components are handled during toRDF
     * transformation.
     * 
     * The default is {@link ProcessingPolicy#Warn}.
     *
     * @param policy the processing policy; must not be {@code null}
     * @return this converter instance, for method chaining
     */
    public Options invalidStatements(ProcessingPolicy policy) {
        this.invalidStatements = Objects.requireNonNull(policy);
        return this;
    }

    public ProcessingPolicy invalidStatements() {
        return invalidStatements;
    }

}