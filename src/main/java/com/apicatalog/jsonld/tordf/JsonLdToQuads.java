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
import java.text.DecimalFormat;
import java.text.DecimalFormatSymbols;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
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

public final class JsonLdToQuads {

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
         * @throws IllegalArgumentException if an error occurs while processing the quad
         *                                  statement.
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
     * Serializes selected Java objects into their corresponding typed RDF literals.
     * <p>
     * Implementations can specify the datatypes they support through
     * {@link #datatypes()}. Only literals whose datatype is included in that set
     * are passed to {@link #serialize(Object, String)}.
     * </p>
     * <p>
     * By default, the serializer handles {@code rdf:JSON} literals. Implementations
     * may override {@link #datatypes()} to support additional typed literals.
     * </p>
     */
    @FunctionalInterface
    public interface RdfLiteralSerializer {

        /**
         * Serializes Java object into a typed RDF literal.
         *
         * @param object   the Java object
         * @param datatype the datatype IRI identifying the literal's type
         * @return the serialized RDF literal representation; may be {@code null}
         * @throws Exception if fails
         */
        String serialize(Object value, String datatype);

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
    private ProcessingPolicy statementPolicy;

    private JsonLdToQuads(NodeMap nodeMap) {
        this.nodeMap = nodeMap;

        this.useGeneralizedRdf = false;
        this.rdfDirection = null;
        this.uriValidation = Options.DEFAULT_URI_VALIDATION;
        this.literalSerializer = null;
        this.statementPolicy = ProcessingPolicy.Warn;
    }

    public static final JsonLdToQuads with(NodeMap nodeMap) {
        return new JsonLdToQuads(nodeMap);
    }

    /**
     * Emits RDF quads representing this JSON-LD document to the supplied consumer.
     * The document is transformed into an RDF dataset according to the JSON-LD to
     * RDF conversion algorithm, and each resulting quad is passed to the consumer
     * as it is generated.
     *
     * @param consumer the consumer that receives the generated RDF quads
     * @throws JsonLdException if an error occurs while transforming the JSON-LD
     *                         document into RDF
     */
    public void emit(QuadConsumer consumer) throws JsonLdException {
        emit(new QuadEmitter(consumer));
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
     * @return this {@link JsonLdToQuads} instance, for method chaining
     */
    public JsonLdToQuads generalizedRdf(boolean enable) {
        this.useGeneralizedRdf = enable;
        return this;
    }

    /**
     * Sets the RDF direction handling strategy used when converting to or from RDF
     * literals that include language direction information.
     *
     * @param rdfDirection the RDF direction strategy to apply
     * @return this {@link JsonLdToQuads} instance, for method chaining
     */
    public JsonLdToQuads rdfDirection(RdfDirection rdfDirection) {
        this.rdfDirection = rdfDirection;
        return this;
    }

    /**
     * Sets the URI validation policy. By default, the policy is set to
     * {@code Full}.
     * 
     * <p>
     * Note: Changing this policy may produce unexpected or non-compliant results,
     * depending on the specified validation rules.
     * </p>
     * 
     * @param uriValidation the desired URI validation policy
     * @return this {@link JsonLdToQuads} instance, for method chaining
     */
    public JsonLdToQuads uriValidation(UriValidationPolicy uriValidation) {
        this.uriValidation = uriValidation;
        return this;
    }

    /**
     * Sets the function used to serialize Java values as RDF typed literals.
     * <p>
     * The JSON-LD specification requires JSON Canonicalization Scheme (JCS)
     * serialization for {@code rdf:JSON} literals.
     *
     * @param serializer the typed JSON-LD object literal serializer
     * @return this {@link JsonLdToQuads} instance, for method chaining
     */
    public JsonLdToQuads literalSerializer(RdfLiteralSerializer serializer) {
        this.literalSerializer = serializer;
        return this;
    }

    /**
     * Sets the policy for handling invalid RDF statements, such as statements with
     * malformed subjects or literals. By default, a warning is issued.
     *
     * @param policy the processing policy for invalid statements, must not be
     *               {@code null}
     * @return this {@link JsonLdToQuads} instance, for method chaining
     */
    public JsonLdToQuads invalidStatementPolicy(ProcessingPolicy policy) {
        this.statementPolicy = Objects.requireNonNull(policy);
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

    /*
     * @see <a href=
     * "https://w3c.github.io/json-ld-api/#deserialize-json-ld-to-rdf-algorithm">
     * Object to RDF Conversion</a>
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
                Objects.requireNonNull(literalSerializer,
                        "rdf:JSON literal writer is not set but JSON-LD @type has been found.");
            }

            literal = literalSerializer.serialize(value, Terms.RDF_JSON);
            datatype = Terms.RDF_JSON;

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

            literal = literalSerializer.serialize(value, datatype);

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

    /*
     * @see <a href="https://w3c.github.io/json-ld-api/#list-to-rdf-conversion">List
     * to RDF Conversion</a>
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

    private void enforcePolicy(String message, Object... params) throws JsonLdException {
        switch (statementPolicy) {
        case Warn -> LOGGER.log(
                Level.WARNING,
                message,
                params);

        case Fail -> throw new JsonLdException(ErrorCode.INVALID_STATEMENT);
        case Ignore -> {
        }
        }
    }
}
