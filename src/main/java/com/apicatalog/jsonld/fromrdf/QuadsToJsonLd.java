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
package com.apicatalog.jsonld.fromrdf;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.SequencedCollection;
import java.util.Set;
import java.util.function.Function;

import com.apicatalog.jsonld.JsonLd.Version;
import com.apicatalog.jsonld.JsonLdException;
import com.apicatalog.jsonld.JsonLdException.ErrorCode;
import com.apicatalog.jsonld.Options;
import com.apicatalog.jsonld.Options.RdfDirection;
import com.apicatalog.jsonld.fromrdf.GraphMap.Reference;
import com.apicatalog.jsonld.lang.JsonLdAdapter;
import com.apicatalog.jsonld.lang.Keywords;
import com.apicatalog.jsonld.lang.Terms;
import com.apicatalog.web.lang.LanguageTag;
import com.apicatalog.web.uri.BlankNode;
import com.apicatalog.web.uri.UriUtils;
import com.apicatalog.web.uri.UriValidationPolicy;

/**
 * Converts an RDF dataset, represented as a sequence of RDF quads, into an
 * expanded JSON-LD document.
 * <p>
 * The converter incrementally builds an internal graph representation as RDF
 * quads are received through
 * {@link #quad(String, String, String, String, String, String, String)}. The
 * accumulated dataset is converted into JSON-LD by {@link #toJsonLd()}.
 * </p>
 * <p>
 * The conversion supports:
 * </p>
 * <ul>
 * <li>Default and named graphs.</li>
 * <li>IRI and blank-node references.</li>
 * <li>RDF collections and their conversion into {@code @list} objects.</li>
 * <li>Compound literals, including language and direction information.</li>
 * <li>Language-tagged and direction-tagged string values.</li>
 * <li>Native Java representations for supported XML Schema datatypes.</li>
 * <li>Custom parsing of selected typed literals through
 * {@link RdfLiteralParser}.</li>
 * <li>Conversion of RDF {@code rdf:type} statements into JSON-LD {@code @type}
 * entries.</li>
 * </ul>
 * <p>
 * Configuration can be applied through individual methods or collectively
 * through {@link #options(Options)}. Configuration methods return the current
 * instance to support method chaining.
 * </p>
 * <p>
 * The converter maintains mutable internal state and is not intended for
 * concurrent use. Invoke {@link #reset()} before reusing an instance for
 * another dataset.
 * </p>
 *
 * @since 1.7.0
 * @see Options
 * @see RdfLiteralParser
 */
public final class QuadsToJsonLd {

    /**
     * Parses selected typed RDF literals into their corresponding Java objects.
     * <p>
     * Implementations can specify the datatypes they support through
     * {@link #datatypes()}. Only literals whose datatype is included in that set
     * are passed to {@link #parse(String, String)}.
     * </p>
     * <p>
     * The parser is invoked only when the configured JSON-LD processing mode is not
     * {@link Version#V1_0}.
     * </p>
     * <p>
     * By default, the parser handles {@code rdf:JSON} literals. Implementations may
     * override {@link #datatypes()} to support additional typed literals.
     * </p>
     */
    @FunctionalInterface
    public interface RdfLiteralParser {

        /**
         * Parses a typed RDF literal.
         *
         * @param literal  the lexical representation of the RDF literal
         * @param datatype the datatype IRI identifying the literal's type
         * @return the parsed JSON-LD representation; might be {@code null}
         */
        Map<String, Object> parse(String literal, String datatype);

        /**
         * Returns the datatype IRIs supported by this parser.
         * <p>
         * Only literals whose datatype is contained in the returned set are passed to
         * {@link #parse(String, String)}.
         * </p>
         * <p>
         * The default implementation supports {@code rdf:JSON}.
         * </p>
         *
         * @return the set of supported datatype IRIs; never {@code null}
         */
        default Set<String> datatypes() {
            return Set.of(Terms.RDF_JSON);
        }
    }

    /**
     * Default converters for supported XML Schema datatypes.
     * <p>
     * The map associates datatype IRIs with functions that convert lexical
     * representations into native Java values:
     * </p>
     * <ul>
     * <li>{@code xsd:string} to {@link String}</li>
     * <li>{@code xsd:boolean} to {@link Boolean}</li>
     * <li>{@code xsd:int}, {@code xsd:integer}, and {@code xsd:long} to
     * {@link Long}</li>
     * <li>{@code xsd:float} and {@code xsd:double} to {@link Double}</li>
     * </ul>
     * <p>
     * If conversion fails or produces {@code null}, the original lexical value and
     * datatype are retained in the resulting JSON-LD value object.
     * </p>
     */
    public static final Map<String, Function<String, Object>> DEFAULT_NATIVE_ADAPTERS = Map.of(
            Terms.XSD_STRING, s -> s,
            Terms.XSD_BOOLEAN, QuadsToJsonLd::toBoolean,
            Terms.XSD_INT, Long::parseLong,
            Terms.XSD_INTEGER, Long::parseLong,
            Terms.XSD_LONG, Long::parseLong,
            Terms.XSD_FLOAT, QuadsToJsonLd::toDouble,
            Terms.XSD_DOUBLE, QuadsToJsonLd::toDouble);

    // optional
    private boolean ordered;
    private RdfDirection rdfDirection;
    private boolean useRdfType;

    private UriValidationPolicy uriValidation;
    private Version processingMode;

    private RdfLiteralParser literalParser;
    private Map<String, Function<String, Object>> nativeTypes;

    // runtime
    private GraphMap graphMap;
    private Map<String, Map<String, Boolean>> compoundLiteralSubjects;
    private Map<String, Reference> referenceOnce;
    private JsonLdException error;

    // Predicate values are scanned for duplicates up to this size, then
    // indexed
    private static final int INDEX_THRESHOLD = 16;

    // Index of predicate values larger than INDEX_THRESHOLD, keyed by
    // the values collection instance, so adding N values to one predicate is not O(N^2)
    private final Map<Collection<?>, Set<Object>> indexes;

    /**
     * Creates a new RDF-to-JSON-LD converter.
     * <p>
     * The converter is initialized with an empty dataset and the following default
     * configuration:
     * </p>
     * <ul>
     * <li>Ordering disabled.</li>
     * <li>No RDF direction conversion configured.</li>
     * <li>Native datatype conversion disabled.</li>
     * <li>RDF types converted to JSON-LD {@code @type}.</li>
     * <li>Default URI validation policy.</li>
     * <li>JSON-LD 1.1 processing mode.</li>
     * <li>No custom literal parser.</li>
     * </ul>
     */
    public QuadsToJsonLd() {
        this.graphMap = new GraphMap();
        this.referenceOnce = new LinkedHashMap<>();
        this.compoundLiteralSubjects = new LinkedHashMap<>();
        this.indexes = new IdentityHashMap<>();

        // default values
        this.ordered = false;
        this.rdfDirection = null;
        this.literalParser = null;
        this.nativeTypes = Map.of();
        this.useRdfType = false;
        this.uriValidation = Options.DEFAULT_URI_VALIDATION;
        this.processingMode = Version.V1_1;
        this.error = null;
    }

    /**
     * Configures whether generated JSON-LD nodes and properties are ordered.
     * <p>
     * When enabled, graph subjects and properties are processed in sorted order.
     * Otherwise, their internal iteration order is used.
     * </p>
     *
     * @param ordered {@code true} to enable ordering; {@code false} otherwise
     * @return this converter instance
     */
    public QuadsToJsonLd ordered(boolean ordered) {
        this.ordered = ordered;
        return this;
    }

    /**
     * Configures how RDF literal direction information is represented.
     *
     * @param rdfDirection the RDF direction conversion strategy, or {@code null} if
     *                     no explicit strategy is configured
     * @return this converter instance
     */
    public QuadsToJsonLd rdfDirection(RdfDirection rdfDirection) {
        this.rdfDirection = rdfDirection;
        return this;
    }

    /**
     * Enables or disables the default native datatype converters.
     * <p>
     * When enabled, {@link #DEFAULT_NATIVE_ADAPTERS} is used to convert supported
     * XML Schema literal values into native Java values. When disabled, literals
     * retain their lexical representation and datatype information.
     * </p>
     *
     * @param useNativeTypes {@code true} to enable default native conversion;
     *                       {@code false} to disable it
     * @return this converter instance
     */
    public QuadsToJsonLd useNativeTypes(boolean useNativeTypes) {
        this.nativeTypes = useNativeTypes
                ? DEFAULT_NATIVE_ADAPTERS
                : Map.of();
        return this;
    }

    /**
     * Configures custom datatype converters.
     * <p>
     * Each map entry associates a datatype IRI with a function that converts its
     * lexical literal representation into a Java object.
     * </p>
     * <p>
     * If a converter returns {@code null} or throws an exception, the original
     * lexical value and datatype are retained.
     * </p>
     *
     * @param converters datatype-to-value conversion functions; {@code null}
     *                   disables native datatype conversion
     * @return this converter instance
     */
    public QuadsToJsonLd useNativeTypes(Map<String, Function<String, Object>> converters) {
        this.nativeTypes = converters != null
                ? converters
                : Map.of();
        return this;
    }

    /**
     * Configures whether RDF {@code rdf:type} statements are represented using the
     * JSON-LD {@code @type} keyword.
     * <p>
     * When {@code false}, resource-valued {@code rdf:type} statements are mapped to
     * {@code @type}. When {@code true}, they are retained as ordinary RDF
     * properties.
     * </p>
     *
     * @param useRdfType {@code true} to retain {@code rdf:type} as an ordinary
     *                   property; {@code false} to use {@code @type}
     * @return this converter instance
     */
    public QuadsToJsonLd useRdfType(boolean useRdfType) {
        this.useRdfType = useRdfType;
        return this;
    }

    /**
     * Sets the JSON-LD processing version.
     * <p>
     * The processing mode influences version-dependent literal handling, including
     * whether the configured {@link RdfLiteralParser} is invoked.
     * </p>
     *
     * @param processingMode the JSON-LD processing version
     * @return this converter instance
     */
    public QuadsToJsonLd mode(Version processingMode) {
        this.processingMode = processingMode;
        return this;
    }

    /**
     * Sets the URI validation policy used during conversion.
     *
     * @param uriValidation the URI validation policy
     * @return this converter instance
     */
    public QuadsToJsonLd uriValidation(UriValidationPolicy uriValidation) {
        this.uriValidation = uriValidation;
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
     * @return this converter instance
     */
    public QuadsToJsonLd literalParser(RdfLiteralParser literalParser) {
        this.literalParser = literalParser;
        return this;
    }

    /**
     * Applies the supplied JSON-LD options to this converter.
     * <p>
     * Updates the ordering, RDF direction, native datatype conversion, RDF type
     * handling, URI validation, and processing mode settings. The currently
     * configured literal parser is not modified.
     * </p>
     *
     * @param options the configuration options to apply
     * @return this converter instance
     */
    public QuadsToJsonLd options(Options options) {
        this.ordered = options.isOrdered();
        this.rdfDirection = options.rdfDirection();
        this.useNativeTypes(options.useNativeTypes());
        this.useRdfType = options.useRdfType();
        this.uriValidation = options.uriValidation();
        this.processingMode = options.mode();
        this.literalParser = options.rdfLiteralParser();
        return this;
    }

    /**
     * Clears the accumulated RDF dataset and internal reference tracking.
     * <p>
     * The converter can subsequently be reused to process another dataset.
     * Configuration settings, including the configured literal parser and native
     * datatype converters, are preserved.
     * </p>
     *
     * @return this converter instance after resetting its internal state
     */
    public QuadsToJsonLd reset() {
        this.graphMap.clear();
        this.referenceOnce.clear();
        this.compoundLiteralSubjects.clear();
        return this;
    }

    /**
     * Generates a new JSON-LD representation based on the received quads.
     * <p>
     * This method processes all the quads stored in the internal graph map and
     * transforms them into a JSON-LD document in expanded form.
     * </p>
     * 
     * @return a collection containing the generated JSON-LD data
     * @throws JsonLdException if an error occurs during JSON-LD generation
     */
    public Collection<?> toJsonLd() throws JsonLdException {

        // 6.
        for (final var graphName : graphMap.keys()) {

            // 6.1.
            if (compoundLiteralSubjects.containsKey(graphName)) {

                for (final var cl : compoundLiteralSubjects.get(graphName).keySet()) {

                    // 6.1.1.
                    final var clEntry = referenceOnce.get(cl);

                    if (clEntry == null) {
                        continue;
                    }

                    // 6.1.5.
                    final var clNodeValue = graphMap.get(graphName, cl);

                    graphMap.remove(graphName, cl);

                    if (!clNodeValue.isPresent()) {
                        continue;
                    }

                    final var clNode = clNodeValue.get();

                    final var clArray = new ArrayList<Object>();

                    // 6.1.6.
                    for (final var clReference : graphMap
                            .get(
                                    clEntry.graphName(),
                                    clEntry.subject(),
                                    clEntry.property())
                            .map(JsonLdAdapter::asCollection)
                            .orElse(List.of())) {

                        if (clReference == null || !(clReference instanceof Map)) {
                            continue;
                        }

                        @SuppressWarnings({ "unchecked" })
                        final var clReferenceObject = (Map<String, Object>) clReference;

                        if (!clReferenceObject.containsKey(Keywords.ID)
                                || !cl.equals(clReferenceObject.get(Keywords.ID))) {
                            continue;
                        }

                        final var clObject = new LinkedHashMap<String, Object>(clReferenceObject);

                        // 6.1.6.1.
                        clObject.remove(Keywords.ID);

                        clObject.put(Keywords.VALUE, flatten(clNode.get(Terms.RDF_VALUE), Keywords.VALUE));

                        // 6.1.6.3.
                        if (clNode.containsKey(Terms.RDF_LANGUAGE)) {

                            final var lang = flatten(clNode.get(Terms.RDF_LANGUAGE), Keywords.VALUE);

                            if (!(lang instanceof String langString)
                                    || !LanguageTag.isWellFormed(langString)) {
                                throw new JsonLdException(ErrorCode.INVALID_LANGUAGE_TAGGED_STRING);
                            }

                            clObject.put(Keywords.LANGUAGE, lang);
                        }

                        // 6.1.6.4.
                        if (clNode.containsKey(Terms.RDF_DIRECTION)) {

                            final var direction = flatten(clNode.get(Terms.RDF_DIRECTION), Keywords.VALUE);

                            if (!(direction instanceof String dirString)
                                    || (!"ltr".equalsIgnoreCase(dirString)
                                            && !"rtl".equalsIgnoreCase(dirString))) {
                                throw new JsonLdException(ErrorCode.INVALID_BASE_DIRECTION);
                            }

                            clObject.put(Keywords.DIRECTION, direction);
                        }

                        clArray.add(clObject);
                    }
                    graphMap.set(
                            clEntry.graphName(),
                            clEntry.subject(),
                            clEntry.property(),
                            clArray);
                }
            }

            // 6.2.
            if (!graphMap.contains(graphName, Terms.RDF_NIL)) {
                continue;
            }

            // 6.4.
            for (var usage : graphMap.getUsages(graphName, Terms.RDF_NIL)) {

                // 6.4.1.
                var node = graphMap
                        .get(usage.graphName(), usage.subject())
                        .orElse(Map.of());

                // 6.4.2.
                final var list = new ArrayList<>();
                final var listNodes = new ArrayList<String>();

                String nodeId = ((String) node.get(Keywords.ID));

                // 6.4.3.
                while (Terms.RDF_REST.equals(usage.property())
                        && BlankNode.isWellFormed(nodeId)
                        && referenceOnce.get(nodeId) != null
                        && node.containsKey(Terms.RDF_FIRST)
                        && node.containsKey(Terms.RDF_REST)
                        && ((Collection<?>) node.get(Terms.RDF_FIRST)).size() == 1
                        && ((Collection<?>) node.get(Terms.RDF_REST)).size() == 1
                        && (node.size() == 3 /* keywords: @id, @first, @last */
                                || (node.size() == 4 && node.containsKey(Keywords.TYPE)
                                        && ((Collection<?>) node.get(Keywords.TYPE)).size() == 1
                                        && ((Collection<?>) node.get(Keywords.TYPE)).contains(Terms.RDF_LIST)))) {

                    // 6.4.3.1.
                    // reverse order -> index = 0 see 6.4.5.
                    list.add(0, ((Collection<?>) node.get(Terms.RDF_FIRST)).iterator().next());

                    // 6.4.3.2.
                    listNodes.add(nodeId);

                    // 6.4.3.3.
                    usage = referenceOnce.get(nodeId);

                    // 6.4.3.4.
                    final var nextNode = graphMap.get(usage.graphName(), usage.subject());

                    if (!nextNode.isPresent()) {
                        break;
                    }

                    node = nextNode.get();

                    if (!node.containsKey(Keywords.ID)) {
                        break;
                    }

                    nodeId = (String) node.get(Keywords.ID);

                    // 6.4.3.5.
                    if (UriUtils.isAbsoluteUri(nodeId, uriValidation)) {
                        break;
                    }
                }

                final var head = usage.value();

                // 6.4.4.
                head.remove(Keywords.ID);

                // 6.4.6.
                head.put(Keywords.LIST, list);

                // 6.4.7.
                listNodes.forEach(nid -> graphMap.remove(graphName, nid));
            }
        }

        // 7.
        final var result = new ArrayList<Object>();

        final Collection<String> subjects;

        if (ordered) {
            var sorted = new ArrayList<>(graphMap.keys(Keywords.DEFAULT));
            Collections.sort(sorted);
            subjects = sorted;

        } else {
            subjects = graphMap.keys(Keywords.DEFAULT);
        }

        // 8.
        for (final var subject : subjects) {

            final var node = graphMap
                    .get(Keywords.DEFAULT, subject)
                    .orElseGet(() -> new LinkedHashMap<>());

            // 8.1.
            if (graphMap.contains(subject)) {

                final var array = new ArrayList<Object>();

                final var keys = ordered
                        ? graphMap.keys(subject).stream().sorted().iterator()
                        : graphMap.keys(subject).iterator();

                while (keys.hasNext()) {

                    final var entry = graphMap
                            .get(subject, keys.next())
                            .orElse(Map.of());

                    if (entry.size() > 1 || !entry.containsKey(Keywords.ID)) {
                        array.add(Map.copyOf(entry));
                    }
                }

                node.put(Keywords.GRAPH, array);
            }

            // 8.2.
            if (node.size() > 1 || !node.containsKey(Keywords.ID)) {
                result.add(Map.copyOf(node));
            }
        }
        // 9.
        return result;
    }

    /**
     * Processes an RDF quad and adds it to the internal dataset representation.
     * <p>
     * Resource objects are represented as node references, while literal objects
     * are converted into JSON-LD value objects.
     * </p>
     * <p>
     * Literal conversion considers the datatype, language, and direction
     * information, together with the configured native datatype converters and
     * custom {@link RdfLiteralParser}.
     * </p>
     * <p>
     * Resource-valued RDF type statements may be mapped to JSON-LD {@code @type}.
     * Named graphs are maintained separately and registered in the default graph.
     * </p>
     * <p>
     * Duplicate property values are ignored. Blank-node references are tracked to
     * identify nodes eligible for embedding or RDF collection conversion.
     * </p>
     *
     * @param subject   the RDF subject identifier
     * @param predicate the RDF predicate IRI
     * @param object    the RDF object identifier or literal lexical value
     * @param datatype  the literal datatype IRI, or {@code null} when absent
     * @param language  the literal language tag, or {@code null} when absent
     * @param direction the literal base direction, or {@code null} when absent
     * @param graph     the graph identifier, or {@code null} for the default graph
     */
    public void quad(
            final String subject,
            final String predicate,
            final String object,
            final String datatype,
            final String language,
            final String direction,
            final String graph) {

        final var graphName = graph == null ? Keywords.DEFAULT : graph;

        // 5.3.
        if (!compoundLiteralSubjects.containsKey(graphName)) {
            compoundLiteralSubjects.put(graphName, new LinkedHashMap<>());
        }

        // 5.4.
        if (!Keywords.DEFAULT.equals(graphName) && !graphMap.contains(Keywords.DEFAULT, graphName)) {
            graphMap.set(Keywords.DEFAULT, graphName, Keywords.ID, graphName);
        }

        // 5.7.1.
        if (!graphMap.contains(graphName, subject)) {
            graphMap.set(graphName, subject, Keywords.ID, subject);
        }

        // 5.7.3.
        if (rdfDirection == RdfDirection.COMPOUND_LITERAL && Terms.RDF_DIRECTION.equals(predicate)) {
            compoundLiteralSubjects.get(graphName).put(subject, Boolean.TRUE);
        }

        final var isObjectResource = isObject(datatype, language, direction);

        // 5.7.4.
        if (isObjectResource && !graphMap.contains(graphName, object)) {
            graphMap.set(graphName, object, Keywords.ID, object);
        }

        // 5.7.5.
        if (!useRdfType && isObjectResource && Terms.RDF_TYPE.equals(predicate)) {

            final var type = graphMap.get(graphName, subject, Keywords.TYPE);

            if (type.isPresent()) {
                graphMap.set(graphName, subject, Keywords.TYPE, append((Collection<?>) type.get(), object));
                return;
            }

            graphMap.set(graphName, subject, Keywords.TYPE, Set.of(object));
            return;
        }

        // 5.7.6.
        final Map<String, Object> value;

        // 1.
        if (isObjectResource) {
            final var ref = new LinkedHashMap<String, Object>(1);
            ref.put(Keywords.ID, object);
            value = ref;

        } else {
            value = toObject(object, datatype, language, direction);
        }

        final var predicateValue = graphMap.get(graphName, subject, predicate);

        // 5.7.7.
        if (predicateValue.isPresent()) {

            final var current = (Collection<?>) predicateValue.get();
            final var values = addIfAbsent(current, value);

            if (values != current) {
                graphMap.set(graphName, subject, predicate, values);
            }

        } else {
            // 5.7.8.
            graphMap.set(graphName, subject, predicate, List.of(value));
        }

        // 5.7.9.
        if (Terms.RDF_NIL.equals(object)) {

            graphMap.addUsage(graphName, object, new Reference(
                    graphName,
                    subject,
                    predicate,
                    value));

        } else if (referenceOnce.containsKey(object)) {
            // 5.7.10.
            referenceOnce.put(object, null);

        } else if (isBlank(object)) {
            // 5.7.11.
            referenceOnce.put(object, new Reference(
                    graphName,
                    subject,
                    predicate,
                    value));
        }
    }

    /**
     * Adds the value to the predicate values unless an equal value is already
     * present (5.7.7.).
     *
     * @return the collection holding the values, to be stored in place of
     *         {@code values} if it is a different instance
     */
    private Collection<?> addIfAbsent(final Collection<?> values, final Object value) {

        // more than one value, a mutable list updated in place
        if (values.size() > INDEX_THRESHOLD) {
            if (indexes.computeIfAbsent(values, HashSet::new).add(value)) {
                append(values, value);
            }
            return values;
        }

        return values.contains(value)
                ? values
                : append(values, value);
    }

    /**
     * Appends a value to a collection, in place if it is a mutable
     * {@link ArrayList}, so repeated appends do not copy the whole collection
     * every time.
     */
    @SuppressWarnings("unchecked")
    private static Collection<?> append(final Collection<?> values, final Object value) {

        if (values instanceof ArrayList<?> array) {
            ((List<Object>) array).add(value);
            return array;
        }

        final var array = new ArrayList<Object>(values);
        array.add(value);
        return array;
    }

    /**
     * Returns the exception recorded during the most recent typed literal parsing
     * failure.
     * <p>
     * The exception is recorded before being propagated from the literal conversion
     * process.
     * </p>
     *
     * @return the recorded exception, or {@code null} if no parsing error has been
     *         recorded
     */
    public JsonLdException error() {
        return error;
    }

    /**
     * Converts an XML Schema boolean lexical representation into a {@link Boolean}.
     * <p>
     * The lexical values {@code "true"} and {@code "1"} are converted to
     * {@code true}. The values {@code "false"} and {@code "0"} are converted to
     * {@code false}.
     * </p>
     *
     * @param literal the lexical boolean representation
     * @return the corresponding Boolean value, or {@code null} if the
     *         representation is not recognized
     */
    public static Boolean toBoolean(String literal) {
        if ("true".equals(literal) || "1".equals(literal)) {
            return true;

        } else if ("false".equals(literal) || "0".equals(literal)) {
            return false;
        }
        return null;
    }

    /**
     * Converts a numeric lexical representation into a {@link Double}.
     * <p>
     * Infinite and NaN results are represented by {@code null}.
     * </p>
     *
     * @param literal the lexical numeric representation
     * @return the parsed finite double value, or {@code null} for infinity or NaN
     * @throws NumberFormatException if the supplied value cannot be parsed
     */
    public static Double toDouble(String literal) {
        final Double number = Double.parseDouble(literal);

        if (!number.isInfinite() && !number.isNaN()) {
            return number;
        }
        return null;
    }

    public static Map<String, Object> toJson(Function<String, ?> parser, String literal, String datatype) {

        if (!Terms.RDF_JSON.equals(datatype)) {
            throw new IllegalArgumentException("Only rdf:JSON is supported by this parser.");
        }

        var json = parser.apply(literal);

        if (json == null) {
            final var result = HashMap.<String, Object>newHashMap(2);
            result.put(Keywords.TYPE, Keywords.JSON);
            result.put(Keywords.VALUE, null);
            return result;
        }
        return Map.of(
                Keywords.TYPE, Keywords.JSON,
                Keywords.VALUE, json);
    };

    public QuadsToJsonLd rdfJsonParser(Function<String, ?> jsonParser) {
        this.literalParser = (literal, datatype) -> QuadsToJsonLd.toJson(jsonParser, literal, datatype);
        return this;
    }

    /**
     * Converts an RDF literal into its JSON-LD value-object representation.
     * <p>
     * Conversion follows this precedence:
     * </p>
     * <ol>
     * <li>Configured native datatype converters.</li>
     * <li>The configured {@link RdfLiteralParser}, when the processing mode is not
     * JSON-LD 1.0 and the datatype is supported by the parser.</li>
     * <li>RDF internationalized-string datatype handling.</li>
     * <li>Generic typed, language-tagged, or direction-tagged literal
     * representation.</li>
     * </ol>
     * <p>
     * If native conversion fails or produces {@code null}, the original lexical
     * value and datatype are retained. If custom parsing fails, the corresponding
     * JSON-LD error is recorded and the exception is propagated.
     * </p>
     *
     * @param object    the literal lexical value
     * @param datatype  the literal datatype IRI, or {@code null}
     * @param language  the literal language tag, or {@code null}
     * @param direction the literal base direction, or {@code null}
     * @return the JSON-LD value object representing the literal
     * @throws Exception if the configured literal parser fails
     */
    private Map<String, Object> toObject(
            final String object,
            final String datatype,
            final String language,
            final String direction) {

        // 2.2.
        Object convertedValue = null;

        // 2.4.
        if (nativeTypes.containsKey(datatype)) {

            final var convertor = nativeTypes.get(datatype);

            if (convertor != null) {
                try {
                    convertedValue = convertor.apply(object);

                    if (convertedValue != null) {
                        return Map.of(Keywords.VALUE, convertedValue);
                    }

                } catch (Exception e) {
                    // ignored, fall back to typed literal
                }
            }

            return Map.of(
                    Keywords.VALUE, object,
                    Keywords.TYPE, datatype);
        }

        // 2.5.
        if (literalParser != null
                && processingMode != Version.V1_0
                && datatype != null
                && literalParser.datatypes().contains(datatype)) {

            try {
                var valueObject = literalParser.parse(object, datatype);

                if (valueObject != null) {
                    return valueObject;
                }

            } catch (Exception e) {
                this.error = new JsonLdException(
                        Terms.RDF_JSON.equals(datatype)
                                ? ErrorCode.INVALID_JSON_LITERAL
                                : ErrorCode.INVALID_TYPED_LITERAL,
                        e);
                throw e;
            }
        }

        String valueType = datatype;
        String valueLanguage = language;
        String valueDirection = direction;

        // 2.6.
        if (datatype != null && datatype.startsWith(Terms.RDF_I18N_BASE)) {

            if (rdfDirection == RdfDirection.I18N_DATATYPE
                    && datatype.length() == Terms.RDF_I18N_BASE.length()) {
                valueType = null;

            } else if (rdfDirection != RdfDirection.I18N_DATATYPE
                    && datatype.length() == Terms.RDF_I18N_BASE.length()) {

                if (language != null) {
                    valueType = datatype + language;
                    valueLanguage = null;
                }
                if (direction != null) {
                    valueType = valueType + '_' + direction;
                    valueDirection = null;
                }

            } else if (rdfDirection == RdfDirection.I18N_DATATYPE
                    && datatype.length() > (Terms.RDF_I18N_BASE.length() + 1)) {

                convertedValue = object;

                final var dirLang = datatype.substring(Terms.RDF_I18N_BASE.length());

                final var directionIndex = dirLang.indexOf('_');

                if (directionIndex > 1) {
                    valueLanguage = dirLang.substring(0, directionIndex);
                    valueDirection = dirLang.substring(directionIndex + 1);
                    valueType = Terms.RDF_I18N_BASE;

                } else if (directionIndex == 0) {
                    valueDirection = dirLang.substring(1);
                    valueType = Terms.RDF_I18N_BASE;
                }
            }
        }

        final var result = HashMap.<String, Object>newHashMap(4);

        // 2.7.
        if (valueLanguage != null && !(Terms.RDF_DIR_LANG_STRING.equals(valueType) && "und".equals(language))) {
            result.put(Keywords.LANGUAGE, valueLanguage);
        }

        if (valueDirection != null) {
            result.put(Keywords.DIRECTION, valueDirection);
        }

        if (valueType != null
                && !Terms.XSD_STRING.equals(valueType)
                && !Terms.RDF_LANG_STRING.equals(valueType)
                && !Terms.RDF_DIR_LANG_STRING.equals(valueType)) {
            result.put(Keywords.TYPE, valueType);
        }

        // 2.9.
        result.put(Keywords.VALUE,
                (convertedValue != null)
                        ? convertedValue
                        : object);

        // 2.11.
        return result;
    }

    private static Object flatten(Object value, String key) {

        var result = value;

        if (result instanceof SequencedCollection array && array.size() == 1) {
            result = array.getFirst();

        } else if (result instanceof Collection array && array.size() == 1) {
            result = array.iterator().next();
        }

        if (result instanceof Map map) {
            result = map.get(key);
        }

        return result;
    }

    /**
     * Determines whether an RDF object represents a resource rather than a literal.
     * <p>
     * An object is considered a resource when no datatype, language tag, or
     * direction information is supplied.
     * </p>
     *
     * @param datatype  the datatype IRI, or {@code null}
     * @param language  the language tag, or {@code null}
     * @param direction the base direction, or {@code null}
     * @return {@code true} if all three arguments are {@code null}; {@code false}
     *         otherwise
     */
    private static boolean isObject(String datatype, String language, String direction) {
        return datatype == null && language == null && direction == null;
    }

    /**
     * Checks whether the provided resource identifier represents a blank node. A
     * blank node identifier must start with "<code>_:</code>".
     *
     * @param resource the resource identifier to check; may be {@code null}.
     * @return {@code true} if the resource is a non-null blank node identifier;
     *         otherwise {@code false}.
     */
    private static boolean isBlank(String resource) {
        return resource != null && resource.startsWith("_:");
    }
}