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
package com.apicatalog.jsonld.tordf;

import java.math.BigDecimal;
import java.nio.charset.Charset;
import java.text.DecimalFormat;
import java.text.DecimalFormatSymbols;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Locale;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Objects;
import java.util.Set;
import java.util.function.Function;
import java.util.logging.Level;
import java.util.logging.Logger;

import com.apicatalog.jsonld.JsonLdException;
import com.apicatalog.jsonld.JsonLdException.ErrorCode;
import com.apicatalog.jsonld.Options;
import com.apicatalog.jsonld.Options.ProcessingPolicy;
import com.apicatalog.jsonld.Options.RdfDirection;
import com.apicatalog.jsonld.flattening.NodeMap;
import com.apicatalog.jsonld.lang.JsonLdAdapter;
import com.apicatalog.jsonld.lang.Keywords;
import com.apicatalog.jsonld.lang.Terms;
import com.apicatalog.web.lang.LanguageTag;
import com.apicatalog.web.uri.BlankNode;
import com.apicatalog.web.uri.UriUtils;
import com.apicatalog.web.uri.UriValidationPolicy;

/**
 * Converts an expanded JSON-LD document into an RDF dataset and emits its
 * statements as RDF quads.
 * <p>
 * The conversion follows the JSON-LD to RDF algorithm. It supports named and
 * default graphs, RDF collections, typed literals, language-tagged strings, and
 * directional language-tagged strings.
 * </p>
 * <p>
 * The conversion behavior can be configured through this class's fluent
 * methods, including generalized RDF support, RDF direction handling, URI
 * validation, literal serialization, and the policy for invalid statements.
 * </p>
 * <p>
 * Instances are created with {@link #create(NodeMap)} and emit quads through
 * {@link #emit(QuadConsumer)}.
 * </p>
 *
 * @since 1.7.0
 */
public final class JsonLdToQuads {

    /**
     * Receives RDF quads produced during JSON-LD to RDF conversion.
     * <p>
     * The consumer is invoked for each generated quad. A {@code null} graph
     * identifies the default graph.
     * </p>
     *
     * @see #quad(String, String, String, String, String, String, String)
     */
    @FunctionalInterface
    public interface QuadConsumer {

        /**
         * Consumes an RDF quad where the {@code object} may be an IRI, blank node,
         * typed literal, or language-tagged literal.
         * <p>
         * This method provides fine-grained control over RDF quad data, allowing
         * precise handling of datatypes and language tags.
         *
         * @param subject   the subject of the quad; must be an IRI or blank node
         *                  identifier prefixed with "<code>_:</code>". Must not be
         *                  {@code null}.
         * @param predicate the predicate of the quad; must be an IRI. Must not be
         *                  {@code null}.
         * @param object    the object of the quad; must be either:
         *                  <ul>
         *                  <li>an IRI</li>
         *                  <li>a blank node identifier prefixed with
         *                  "<code>_:</code>"</li>
         *                  <li>a literal value, when {@code datatype} is not
         *                  {@code null}</li>
         *                  </ul>
         *                  Must not be {@code null}.
         *                  <p>
         *                  Use {@link #isLiteral(String, String, String)},
         *                  {@link #isLangString(String, String, String)},
         *                  {@link #isDirLangString(String, String, String)}, and
         *                  {@link #isI18nString(String, String, String)} to validate
         *                  and classify the input.
         * @param datatype  the datatype IRI of the literal. Must be {@code null} if
         *                  {@code object} is not a literal. Must not be {@code null}
         *                  when {@code language} is provided.
         * @param language  the language tag of the literal. May be {@code null}.
         * @param direction the text direction, or null
         * @param graph     the graph name of the quad; must be an IRI or blank node
         *                  identifier prefixed with "<code>_:</code>". May be
         *                  {@code null} to indicate the default graph.
         *
         * @throws IllegalArgumentException if the supplied quad components are invalid
         *                                  or cannot be processed
         */
        void quad(
                String subject,
                String predicate,
                String object,
                String datatype,
                String language,
                String direction,
                String graph);
    }

    /**
     * Serializes Java values into lexical representations of typed RDF literals.
     * <p>
     * Implementations declare the datatype IRIs they support through
     * {@link #datatypes()}. The serializer is invoked for values whose datatype is
     * included in that set.
     * </p>
     * <p>
     * By default, the serializer supports {@code rdf:JSON}. JSON-LD {@code @json}
     * values are serialized using the {@code rdf:JSON} datatype.
     * </p>
     */
    @FunctionalInterface
    public interface RdfLiteralSerializer {

        /**
         * Serializes a JSON-LD object into the lexical representation of an RDF
         * literal.
         *
         * @param value    the JSON-LD object to serialize
         * @param datatype the datatype IRI of the RDF literal
         * @return the lexical representation of the literal and datatype; must not be
         *         {@code null}
         */
        Entry<String, String> serialize(Object value, String datatype);

        /**
         * Returns the datatype IRIs supported by this serializer.
         * <p>
         * Only literals whose datatype is contained in the returned set are passed to
         * {@link #serialize(Object, String)}.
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

    private static final Logger LOGGER = Logger.getLogger(JsonLdToQuads.class.getName());

    /**
     * Decimal formatter used to produce lexical representations of RDF numeric
     * literals that require scientific notation.
     */
    private static final DecimalFormat xsdDecimalFormat = new DecimalFormat("0.0##############E0",
            new DecimalFormatSymbols(Locale.ENGLISH));

    static {
        xsdDecimalFormat.setMinimumFractionDigits(1);
    }

    // required
    private final NodeMap nodeMap;

    // optional
    private boolean useGeneralizedRdf;
    private RdfDirection rdfDirection;
    private UriValidationPolicy uriValidation;
    private RdfLiteralSerializer literalSerializer;
    private ProcessingPolicy invalidStatementPolicy;

    /**
     * Creates a converter for the supplied node map.
     *
     * @param nodeMap the expanded JSON-LD node map to convert
     */
    public JsonLdToQuads(NodeMap nodeMap) {
        this.nodeMap = nodeMap;

        this.useGeneralizedRdf = false;
        this.rdfDirection = null;
        this.uriValidation = Options.DEFAULT_URI_VALIDATION;
        this.literalSerializer = null;
        this.invalidStatementPolicy = ProcessingPolicy.Warn;
    }

    /**
     * Converts the node map into RDF quads and passes each quad to the supplied
     * consumer.
     * <p>
     * Graphs, subjects, and properties are processed in sorted order. Invalid
     * statements are handled according to the configured
     * {@linkplain #invalidStatementPolicy(ProcessingPolicy) statement policy}.
     * </p>
     *
     * @param consumer the consumer that receives the generated RDF quads
     * @throws JsonLdException if conversion fails under the configured processing
     *                         policy
     */
    public void emit(QuadConsumer consumer) throws JsonLdException {
        emit(new QuadEmitter(consumer));
    }

    /**
     * Sets whether generalized RDF is allowed during conversion.
     * <p>
     * When enabled, blank nodes may be used as predicates. When disabled, only
     * predicates permitted by standard RDF are emitted.
     * </p>
     * <p>
     * The default is {@code false}.
     * </p>
     *
     * @param enable {@code true} to enable generalized RDF; {@code false} otherwise
     * @return this converter instance, for method chaining
     */
    public JsonLdToQuads generalizedRdf(boolean enable) {
        this.useGeneralizedRdf = enable;
        return this;
    }

    /**
     * Sets the strategy for converting JSON-LD values that contain text direction
     * information into RDF.
     * <p>
     * Supported strategies include compound literals, i18n datatype IRIs, and
     * directional language strings. If no strategy is configured, values with
     * direction information are omitted according to the configured statement
     * policy.
     * </p>
     * <p>
     * The default is {@code null}.
     * </p>
     *
     * @param rdfDirection the RDF direction strategy, or {@code null} if none is
     *                     configured
     * @return this converter instance, for method chaining
     */
    public JsonLdToQuads rdfDirection(RdfDirection rdfDirection) {
        this.rdfDirection = rdfDirection;
        return this;
    }

    /**
     * Sets the URI validation policy used when checking RDF identifiers and
     * datatype IRIs.
     * <p>
     * The default is {@link Options#DEFAULT_URI_VALIDATION}.
     * </p>
     *
     * @param uriValidation the URI validation policy
     * @return this converter instance, for method chaining
     */
    public JsonLdToQuads uriValidation(UriValidationPolicy uriValidation) {
        this.uriValidation = uriValidation;
        return this;
    }

    /**
     * Sets the serializer used to convert supported Java values into RDF literal
     * lexical representations.
     * <p>
     * The serializer declares its supported datatype IRIs through
     * {@link RdfLiteralSerializer#datatypes()}. It is used for {@code rdf:JSON}
     * values and for other datatypes explicitly supported by the serializer.
     * </p>
     * <p>
     * If no serializer is configured, encountering an {@code @json} value causes
     * conversion to fail.
     * </p>
     *
     * @param serializer the literal serializer, or {@code null} to disable custom
     *                   literal serialization
     * @return this converter instance, for method chaining
     */
    public JsonLdToQuads literalSerializer(RdfLiteralSerializer serializer) {
        this.literalSerializer = serializer;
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
     * @return this converter instance, for method chaining
     */
    public JsonLdToQuads rdfJsonSerializer(Function<Object, byte[]> serializer, Charset charset) {
        Objects.requireNonNull(serializer);
        Objects.requireNonNull(charset);
        this.literalSerializer = (json, type) -> toRdfJson(serializer, charset, json, type);
        return this;
    }

    public static Entry<String, String> toRdfJson(
            Function<Object, byte[]> serializer,
            Charset charset,
            Object json,
            String datatype) {
        if (!Terms.RDF_JSON.equals(datatype)) {
            throw new IllegalArgumentException("Only rdf:JSON is supported by this serializer but got " + datatype);
        }
        return Map.entry(new String(serializer.apply(json), charset), Terms.RDF_JSON);
    }

    /**
     * Sets how invalid RDF statements and components are handled during conversion.
     * <p>
     * The available policies are:
     * <ul>
     * <li>{@link ProcessingPolicy#Warn}: log a warning and skip the invalid
     * statement or component</li>
     * <li>{@link ProcessingPolicy#Fail}: throw a {@link JsonLdException}</li>
     * <li>{@link ProcessingPolicy#Ignore}: skip the invalid statement or component
     * without logging</li>
     * </ul>
     * The default is {@link ProcessingPolicy#Warn}.
     *
     * @param policy the processing policy; must not be {@code null}
     * @return this converter instance, for method chaining
     */
    public JsonLdToQuads invalidStatementPolicy(ProcessingPolicy policy) {
        this.invalidStatementPolicy = Objects.requireNonNull(policy);
        return this;
    }

    private void emit(TripleConsumer consumer) throws JsonLdException {

        final var graphNames = new ArrayList<>(nodeMap.graphs());
        Collections.sort(graphNames);

        for (final var graphName : graphNames) {

            if (Keywords.DEFAULT.equals(graphName)) {
                consumer.defaultGraph();

            } else if (BlankNode.isWellFormed(graphName)) {
                consumer.namedGraph(graphName);

            } else if (UriUtils.isAbsoluteUri(graphName, uriValidation)) {
                consumer.namedGraph(graphName);

            } else {
                enforcePolicy(
                        "Graph has been skipped because of non well-formed graph name [{0}]",
                        graphName);
                continue;
            }

            final var subjects = new ArrayList<>(nodeMap.subjects(graphName));
            Collections.sort(subjects);

            for (final var subject : subjects) {

                if (!BlankNode.isWellFormed(subject) && UriUtils.isNotAbsoluteUri(subject, uriValidation)) {
                    enforcePolicy(
                            "Non well-formed subject [{0}] has been skipped.",
                            subject);
                    continue;
                }

                final var properties = new ArrayList<>(nodeMap.properties(graphName, subject));
                Collections.sort(properties);

                for (final var property : properties) {

                    if (Keywords.TYPE.equals(property)) {

                        for (final var type : (Collection<?>) nodeMap.get(graphName, subject, property)) {

                            if (type instanceof String typeString) {

                                if (!BlankNode.isWellFormed(typeString)
                                        && UriUtils.isNotAbsoluteUri(typeString, uriValidation)) {
                                    enforcePolicy(
                                            "Non well-formed type [{0}] has been skipped.",
                                            typeString);
                                    continue;
                                }

                                consumer.triple(
                                        subject,
                                        Terms.RDF_TYPE,
                                        typeString);

                            } else {
                                enforcePolicy(
                                        "Non well-formed type [{0}] has been skipped.",
                                        type);
                                continue;
                            }
                        }

                    } else if (!Keywords.contains(property)) {

                        if ((!BlankNode.isWellFormed(property)
                                || useGeneralizedRdf)
                                && UriUtils.isNotAbsoluteUri(property, uriValidation)) {
                            enforcePolicy(
                                    "Non well-formed property [{0}] has been skipped.",
                                    property);
                            continue;
                        }

                        @SuppressWarnings("unchecked")
                        final var items = (Collection<Map<String, Object>>) nodeMap.get(graphName, subject, property);

                        for (final var item : items) {
                            fromObject(
                                    consumer,
                                    item,
                                    subject,
                                    property);
                        }
                    }
                }
            }
        }
    }

    /**
     * Converts an expanded JSON-LD node, value object, or list object into RDF
     * statements.
     * <p>
     * Node objects are converted to resource references, list objects are converted
     * to RDF collections, and value objects are converted to RDF literals. Language
     * and direction information is handled according to the configured RDF
     * direction strategy.
     * </p>
     *
     * @param consumer  the consumer receiving generated RDF statements
     * @param item      the expanded JSON-LD object to convert
     * @param subject   the RDF subject of the resulting statement
     * @param predicate the RDF predicate of the resulting statement
     * @throws JsonLdException if conversion fails under the configured processing
     *                         policy
     *
     * @see <a href=
     *      "https://w3c.github.io/json-ld-api/#deserialize-json-ld-to-rdf-algorithm">
     *      JSON-LD to RDF Conversion</a>
     */
    private void fromObject(
            final TripleConsumer consumer,
            final Map<String, ?> item,
            final String subject,
            final String predicate) throws JsonLdException {

        // 1. - 2.
        if (JsonLdAdapter.isNode(item)) {
            if (item.get(Keywords.ID) instanceof String nodeId
                    && (BlankNode.isWellFormed(nodeId)
                            || UriUtils.isAbsoluteUri(nodeId, uriValidation))) {

                consumer.triple(subject, predicate, nodeId);
            }
            return;
        }

        // 3.
        if (JsonLdAdapter.isList(item)) {

            @SuppressWarnings("unchecked")
            final var list = (Collection<Map<String, Object>>) item.get(Keywords.LIST);

            fromList(consumer, list, subject, predicate);
        }

        // 4.
        if (!JsonLdAdapter.isValueNode(item)) {
            return;
        }

        final var value = item.get(Keywords.VALUE);

        // 5.
        var datatype = item.get(Keywords.TYPE) instanceof String type
                ? type
                : null;

        // 6.
        if (datatype != null
                && !Keywords.JSON.equals(datatype)
                && !UriUtils.isAbsoluteUri(datatype, uriValidation)) {
            enforcePolicy(
                    "Datatype [{0}] is not an absolute URI nor @json and value is skipped.",
                    datatype);
            return;
        }

        // 7.
        String language = null;

        if (item.containsKey(Keywords.LANGUAGE)) {
            if (item.get(Keywords.LANGUAGE) instanceof String langString
                    && LanguageTag.isWellFormed(langString)) {
                language = langString.toLowerCase();

            } else {
                enforcePolicy(
                        "Language tag [{0}] is not well formed string and value is skipped.",
                        item.get(Keywords.LANGUAGE));
                return;
            }
        }

        String literal = null;

        // 8.
        if (Keywords.JSON.equals(datatype)) {
            if (literalSerializer == null || !literalSerializer.datatypes().contains(Terms.RDF_JSON)) {
                throw new IllegalStateException(
                        "rdf:JSON literal writer is not set but JSON-LD @type has been found.");
            }

            var entry = literalSerializer.serialize(value, Terms.RDF_JSON);
            literal = entry.getKey();
            datatype = entry.getValue();

        } else if (Boolean.TRUE.equals(value)) {
            // 9.
            literal = "true";

            if (datatype == null) {
                datatype = Terms.XSD_BOOLEAN;
            }

        } else if (Boolean.FALSE.equals(value)) {
            // 9.
            literal = "false";

            if (datatype == null) {
                datatype = Terms.XSD_BOOLEAN;
            }

        } else if (value instanceof Number number) {
            // 10. - 11.
            if (Terms.XSD_DOUBLE.equals(datatype)
                    || Terms.XSD_FLOAT.equals(datatype)
//                    || (!JavaAdapter.instance().isIntegral(number) && number.doubleValue() % -1 != 0)
                    || (number instanceof BigDecimal decimal
                            && ((decimal.doubleValue() % -1 != 0)
                                    || (decimal.doubleValue() >= 1e21)
//                            && (decimal.compareTo(BigDecimal.ONE.movePointRight(21)) >= 0)                            
                            ))
                    || (number instanceof Double decimal && decimal >= 1e21)
                    || (number instanceof Float decimal && decimal >= 1e21f)) {

                literal = xsdDecimalFormat.format(number.doubleValue());

                if (datatype == null) {
                    datatype = Terms.XSD_DOUBLE;
                }

            } else {
                literal = Long.toString(number.longValue());

                if (datatype == null) {
                    datatype = Terms.XSD_INTEGER;
                }
            }

        } else if (datatype != null
                && literalSerializer != null
                && literalSerializer.datatypes().contains(datatype)) {

            var entry = literalSerializer.serialize(value, datatype);
            literal = entry.getKey();
            datatype = entry.getValue();
        }

        if (literal == null) {

            if (value instanceof String valueAsString) {
                literal = valueAsString;

            } else {
                enforcePolicy(
                        "Unknown @value [{0}] has been skipped.",
                        value);
                return;
            }
        }

        // 13.
        if (item.containsKey(Keywords.DIRECTION)) {

            final var directionValue = item.get(Keywords.DIRECTION);

            if (directionValue instanceof String direction) {

                if (RdfDirection.COMPOUND_LITERAL == rdfDirection) {

                    final var blankNodeId = nodeMap.createIdentifier();

                    // 13.3.2.
                    consumer.triple(
                            blankNodeId,
                            Terms.RDF_VALUE,
                            literal,
                            Terms.XSD_STRING);

                    // 13.3.3.
                    if (language != null) {
                        consumer.triple(
                                blankNodeId,
                                Terms.RDF_LANGUAGE,
                                language,
                                Terms.XSD_STRING);
                    }

                    // 13.3.4.
                    consumer.triple(
                            blankNodeId,
                            Terms.RDF_DIRECTION,
                            direction,
                            Terms.XSD_STRING);

                    consumer.triple(subject, predicate, blankNodeId);
                    return;
                }

                if (RdfDirection.I18N_DATATYPE == rdfDirection) {
                    consumer.triple(
                            subject,
                            predicate,
                            literal,
                            Terms.RDF_I18N_BASE,
                            language,
                            direction);
                    return;
                }

                if (RdfDirection.DIR_LANG_STRING == rdfDirection) {
                    consumer.triple(
                            subject,
                            predicate,
                            literal,
                            Terms.RDF_DIR_LANG_STRING,
                            language,
                            direction);
                    return;
                }

                enforcePolicy(
                        "Direction policy is not set and value [{0}] is omitted.",
                        direction);

            } else {
                enforcePolicy(
                        "Direction [{0}] is invalid and value is omitted.",
                        directionValue);
            }
        }

        if (language != null) {
            consumer.triple(
                    subject,
                    predicate,
                    literal,
                    datatype != null
                            ? datatype
                            : Terms.RDF_LANG_STRING,
                    language,
                    null);
            return;
        }

        consumer.triple(
                subject,
                predicate,
                literal,
                datatype != null
                        ? datatype
                        : Terms.XSD_STRING);
    }

    /**
     * Converts a JSON-LD list into an RDF collection.
     * <p>
     * An empty list is represented by {@code rdf:nil}. A non-empty list is
     * represented by a chain of newly allocated blank nodes connected through
     * {@code rdf:first} and {@code rdf:rest} statements.
     * </p>
     *
     * @param consumer  the consumer receiving generated RDF statements
     * @param list      the JSON-LD list items
     * @param subject   the subject referencing the list
     * @param predicate the predicate connecting the subject to the list
     * @throws JsonLdException if conversion of a list item fails
     *
     * @see <a href="https://w3c.github.io/json-ld-api/#list-to-rdf-conversion">
     *      List to RDF Conversion</a>
     */
    private void fromList(
            final TripleConsumer consumer,
            final Collection<Map<String, Object>> list,
            final String subject,
            final String predicate) throws JsonLdException {

        // 1.
        if (list.isEmpty()) {
            consumer.triple(subject, predicate, Terms.RDF_NIL);
            return;
        }

        // 2.
        final var bnodes = new String[list.size()];

        for (int i = 0; i < bnodes.length; i++) {
            bnodes[i] = nodeMap.createIdentifier();
        }

        consumer.triple(subject, predicate, bnodes[0]);

        // 3.
        int index = 0;
        for (final var item : list) {

            final String blankNodeSubject = bnodes[index];
            index++;

            fromObject(
                    consumer,
                    item,
                    blankNodeSubject,
                    Terms.RDF_FIRST);

            // 3.4.
            if (index < bnodes.length) {
                consumer.triple(blankNodeSubject, Terms.RDF_REST, bnodes[index]);

            } else {
                consumer.triple(blankNodeSubject, Terms.RDF_REST, Terms.RDF_NIL);
            }
        }
    }

    /**
     * Applies the configured policy to an invalid RDF statement or component.
     * <p>
     * Depending on the configured policy, this method logs a warning, throws a
     * {@link JsonLdException}, or ignores the condition.
     * </p>
     *
     * @param message the log message pattern
     * @param params  parameters substituted into the message pattern
     * @throws JsonLdException if the configured policy is
     *                         {@link ProcessingPolicy#Fail}
     */
    private void enforcePolicy(String message, Object... params) throws JsonLdException {
        switch (invalidStatementPolicy) {
        case Warn -> LOGGER.log(
                Level.WARNING,
                message,
                params);

        case Fail -> throw new JsonLdException(
                ErrorCode.INVALID_STATEMENT,
                message.replaceAll("\\{\\d+\\}", "%s").formatted(params));

        case Ignore -> {
        }
        }
    }
}