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
package com.apicatalog.jsonld.lang;

/**
 * Constants for XML Schema, RDF, internationalization, and JSON-LD profile IRIs
 * used during JSON-LD expansion, compaction, flattening, framing, and RDF
 * conversion.
 * 
 * @since 2.0.0
 */
public final class Terms {

    /**
     * Marks typed literals as XML Schema string values when converting or expanding
     * JSON-LD values.
     */
    public static final String XSD_STRING = "http://www.w3.org/2001/XMLSchema#string";

    /**
     * Marks typed literals as XML Schema boolean values in RDF and JSON-LD type
     * coercion.
     */
    public static final String XSD_BOOLEAN = "http://www.w3.org/2001/XMLSchema#boolean";

    /**
     * Marks numeric literals as 32-bit XML Schema {@code int} values during literal
     * typing and conversion.
     */
    public static final String XSD_INT = "http://www.w3.org/2001/XMLSchema#int";

    /**
     * Marks numeric literals as arbitrary-precision XML Schema {@code integer}
     * values in RDF and JSON-LD.
     */
    public static final String XSD_INTEGER = "http://www.w3.org/2001/XMLSchema#integer";

    /**
     * Marks numeric literals as 64-bit XML Schema {@code long} values during
     * literal typing and conversion.
     */
    public static final String XSD_LONG = "http://www.w3.org/2001/XMLSchema#long";

    /**
     * Marks floating-point literals as single-precision XML Schema {@code float}
     * values.
     */
    public static final String XSD_FLOAT = "http://www.w3.org/2001/XMLSchema#float";

    /**
     * Marks floating-point literals as double-precision XML Schema {@code double}
     * values in JSON-LD number conversion.
     */
    public static final String XSD_DOUBLE = "http://www.w3.org/2001/XMLSchema#double";

    /**
     * Marks exact decimal literals as XML Schema {@code decimal} values in RDF and
     * JSON-LD processing.
     */
    public static final String XSD_DECIMAL = "http://www.w3.org/2001/XMLSchema#decimal";

    /**
     * Identifies the RDF term for base text direction metadata in directional
     * language strings and i18n representations.
     */
    public static final String RDF_DIRECTION = "http://www.w3.org/1999/02/22-rdf-syntax-ns#direction";

    /**
     * Identifies RDF type assertions linking a node or resource to its class or
     * type IRIs.
     */
    public static final String RDF_TYPE = "http://www.w3.org/1999/02/22-rdf-syntax-ns#type";

    /**
     * Represents an empty RDF list or terminates a linked RDF list chain during
     * list deserialization and serialization.
     */
    public static final String RDF_NIL = "http://www.w3.org/1999/02/22-rdf-syntax-ns#nil";

    /**
     * Links an RDF list node to the head element stored at that position in the
     * list.
     */
    public static final String RDF_FIRST = "http://www.w3.org/1999/02/22-rdf-syntax-ns#first";

    /**
     * Links an RDF list node to the remaining tail list or {@link #RDF_NIL}.
     */
    public static final String RDF_REST = "http://www.w3.org/1999/02/22-rdf-syntax-ns#rest";

    /**
     * Types RDF literals that carry raw JSON content (such as {@code @json} values
     * in JSON-LD 1.1).
     */
    public static final String RDF_JSON = "http://www.w3.org/1999/02/22-rdf-syntax-ns#JSON";

    /**
     * Identifies the RDF list class when recognizing or constructing list
     * structures.
     */
    public static final String RDF_LIST = "http://www.w3.org/1999/02/22-rdf-syntax-ns#List";

    /**
     * Associates a property/value node with its main value when converting JSON-LD
     * value objects to RDF.
     */
    public static final String RDF_VALUE = "http://www.w3.org/1999/02/22-rdf-syntax-ns#value";

    /**
     * Identifies the RDF term for language tags in internationalization and
     * language-tagged value handling.
     */
    public static final String RDF_LANGUAGE = "http://www.w3.org/1999/02/22-rdf-syntax-ns#language";

    /**
     * Serves as the base IRI for constructing W3C internationalization IRIs for
     * language and text direction.
     */
    public static final String RDF_I18N_BASE = "https://www.w3.org/ns/i18n#";
    /**
     * Types RDF literals that carry a language tag without a base text direction.
     */
    public static final String RDF_LANG_STRING = "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString";

    /**
     * Types RDF literals that carry both a language tag and a base text direction
     * (left-to-right or right-to-left).
     */
    public static final String RDF_DIR_LANG_STRING = "http://www.w3.org/1999/02/22-rdf-syntax-ns#dirLangString";

    /**
     * Identifies or requests a JSON-LD document in expanded form.
     *
     * @see <a href="https://www.w3.org/TR/json-ld11/#iana-considerations">IANA
     *      Considerations</a>
     */
    public static final String PROFILE_EXPANDED = "http://www.w3.org/ns/json-ld#expanded";

    /**
     * Identifies or requests a JSON-LD document in compacted form using a context.
     *
     * @see <a href="https://www.w3.org/TR/json-ld11/#iana-considerations">IANA
     *      Considerations</a>
     */
    public static final String PROFILE_COMPACTED = "http://www.w3.org/ns/json-ld#compacted";

    /**
     * Identifies or requests a JSON-LD context document.
     *
     * @see <a href="https://www.w3.org/TR/json-ld11/#iana-considerations">IANA
     *      Considerations</a>
     */
    public static final String PROFILE_CONTEXT = "http://www.w3.org/ns/json-ld#context";

    /**
     * Identifies or requests a JSON-LD document in flattened form.
     *
     * @see <a href="https://www.w3.org/TR/json-ld11/#iana-considerations">IANA
     *      Considerations</a>
     */
    public static final String PROFILE_FLATTENED = "http://www.w3.org/ns/json-ld#flattened";

    /**
     * Identifies or requests a JSON-LD frame used to shape or query document
     * structure.
     *
     * @see <a href="https://www.w3.org/TR/json-ld11/#iana-considerations">IANA
     *      Considerations</a>
     */
    public static final String PROFILE_FRAME = "http://www.w3.org/ns/json-ld#frame";

    /**
     * Identifies or requests a JSON-LD document that has already been framed.
     *
     * @see <a href="https://www.w3.org/TR/json-ld11/#iana-considerations">IANA
     *      Considerations</a>
     */
    public static final String PROFILE_FRAMED = "http://www.w3.org/ns/json-ld#framed";

    private Terms() {
        // Prevents instantiation of this utility constant class.
    }
}