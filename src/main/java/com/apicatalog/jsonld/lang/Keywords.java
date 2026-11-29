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

import java.util.Set;

/**
 * JSON-LD 1.1 keywords, framing keywords, and experimental JSON-LD-star
 * keywords used during document parsing, expansion, compaction, flattening, and
 * framing.
 *
 * @see <a href="https://www.w3.org/TR/json-ld11/#keywords">JSON-LD Keywords</a>
 */
public final class Keywords {

    /**
     * Matches any value or index in JSON-LD framing and index maps when a specific
     * value is not required.
     */
    public static final String ANY = "@any";

    /**
     * Sets the base IRI used to resolve relative IRIs within a context or document.
     */
    public static final String BASE = "@base";

    /**
     * Specifies how values associated with a term are structured in containers such
     * as lists, sets, indexes, or maps.
     */
    public static final String CONTAINER = "@container";

    /**
     * Defines or references a JSON-LD context that maps terms to IRIs and controls
     * value and container behavior.
     */
    public static final String CONTEXT = "@context";

    /**
     * Specifies the base text direction ({@code ltr} or {@code rtl}) for
     * directional strings or contexts.
     */
    public static final String DIRECTION = "@direction";

    /**
     * Groups nodes into a named or default graph within a JSON-LD document.
     */
    public static final String GRAPH = "@graph";

    /**
     * Identifies a node or graph by IRI or blank node identifier.
     */
    public static final String ID = "@id";

    /**
     * Imports an external or inline context definition into the enclosing context.
     */
    public static final String IMPORT = "@import";

    /**
     * Embeds included node objects within a node object without creating a direct
     * property relationship in the graph.
     */
    public static final String INCLUDED = "@included";

    /**
     * Specifies index values or keys used to organize values in index or
     * language/type/id maps.
     */
    public static final String INDEX = "@index";

    /**
     * Indicates that a literal value is a raw JSON value represented as an RDF JSON
     * literal.
     */
    public static final String JSON = "@json";

    /**
     * Specifies the language tag for string values or a default language in a
     * context.
     */
    public static final String LANGUAGE = "@language";

    /**
     * Represents an ordered list of values in JSON-LD and converts to an RDF
     * collection.
     */
    public static final String LIST = "@list";

    /**
     * Nests properties inside a designated property in compacted output without
     * adding intermediate graph nodes.
     */
    public static final String NEST = "@nest";

    /**
     * Represents missing or default keys in map containers or framing rules.
     */
    public static final String NONE = "@none";

    /**
     * Marks a term as a compact IRI prefix delimiter when combined with a trailing
     * colon.
     */
    public static final String PREFIX = "@prefix";

    /**
     * Preserves value objects during compaction so expansion or framing does not
     * discard type, language, or index metadata.
     */
    public static final String PRESERVE = "@preserve";

    /**
     * Controls whether a scoped context propagates to nested node objects or stops
     * at the current scope.
     */
    public static final String PROPAGATE = "@propagate";

    /**
     * Protects term or context definitions from being redefined or overridden in
     * nested contexts.
     */
    public static final String PROTECTED = "@protected";

    /**
     * Expresses reverse properties so relationships are serialized from target node
     * to subject node in JSON-LD.
     */
    public static final String REVERSE = "@reverse";

    /**
     * Represents an unordered set of values or forces array serialization for
     * single values.
     */
    public static final String SET = "@set";

    /**
     * Specifies the datatype IRI of a typed literal or the RDF/JSON-LD type of a
     * node.
     */
    public static final String TYPE = "@type";

    /**
     * Holds the literal value inside a value object alongside optional
     * {@code @type}, {@code @language}, or {@code @direction}.
     */
    public static final String VALUE = "@value";

    /**
     * Declares the JSON-LD processing mode version (such as {@code 1.1}) in a
     * context.
     */
    public static final String VERSION = "@version";

    /**
     * Sets the base IRI used to expand terms and compact properties into
     * vocabulary-relative IRIs.
     */
    public static final String VOCAB = "@vocab";

    // framing

    /**
     * Provides a fallback value in a frame when a property is absent on a matched
     * node.
     */
    public static final String DEFAULT = "@default";

    /**
     * Controls whether matched child nodes are embedded inline or linked by
     * reference during framing.
     */
    public static final String EMBED = "@embed";

    /**
     * Forces a node to be embedded every time it is referenced during framing.
     */
    public static final String ALWAYS = "@always";

    /**
     * Embeds a node only on its first occurrence during framing and references it
     * thereafter.
     */
    public static final String ONCE = "@once";

    /**
     * Prevents embedding a matched node during framing so only a reference is
     * emitted.
     */
    public static final String NEVER = "@never";

    /**
     * Restricts framed output to properties explicitly declared in the frame.
     */
    public static final String EXPLICIT = "@explicit";

    /**
     * Matches nodes or properties whose value is {@code null} or absent in framing
     * patterns.
     */
    public static final String NULL = "@null";

    /**
     * Omits {@code @default} values from framed output when a property has no
     * matching value.
     */
    public static final String OMIT_DEFAULT = "@omitDefault";

    /**
     * Requires a node to match all properties specified in a frame rather than at
     * least one.
     */
    public static final String REQUIRE_ALL = "@requireAll";

    /**
     * Merges multiple matched nodes or graphs during framing when specified by
     * framing options.
     */
    public static final String MERGED = "@merged";

    /**
     * Attaches annotations or statement-level metadata to a node or property under
     * experimental JSON-LD-star support.
     */
    public static final String ANNOTATION = "@annotation";

    private static final Set<String> ALL_KEYWORDS = Set.of(ANY, BASE, CONTAINER, CONTEXT,
            DIRECTION, GRAPH, ID, IMPORT, INCLUDED, INDEX, JSON, LANGUAGE, LIST, NEST, NONE, PREFIX,
            PRESERVE, PROPAGATE, PROTECTED, REVERSE, SET, TYPE, VALUE, VERSION, VOCAB,
            // framing
            DEFAULT, EMBED, ALWAYS, ONCE, NEVER, EXPLICIT, NULL, OMIT_DEFAULT, REQUIRE_ALL, MERGED,
            // star
            ANNOTATION);

    private Keywords() {
        // Prevents instantiation of this utility constant class.
    }

    /**
     * Checks whether the given string is one of the recognized JSON-LD, framing, or
     * experimental star keywords.
     *
     * @param value candidate string to test
     * @return {@code true} if {@code value} is a known keyword constant,
     *         {@code false} otherwise
     */
    public static boolean contains(final String value) {
        return ALL_KEYWORDS.contains(value);
    }

    /**
     * Checks whether the given string matches the ABNF rule ({@code "@"1*ALPHA}
     * followed by one or more alphabetic characters, per RFC 5234).
     *
     * @param value candidate string to check
     * @return {@code true} if {@code value} has keyword form, {@code false}
     *         otherwise
     */
    public static boolean matchForm(final String value) {

        if (value.length() < 2 || value.charAt(0) != '@') {
            return false;
        }

        // vanilla approach is 3 times faster than stream.allMatch
        for (int i = 1; i < value.length(); i++) {
            if (!Character.isAlphabetic(value.charAt(i))) {
                return false;
            }
        }
        return true;
    }

    /**
     * Checks that {@code value} does not equal any of the specified
     * {@code keywords}.
     *
     * @param value    value to test against the exclusion list
     * @param keywords disallowed keyword strings
     * @return {@code true} if {@code value} matches none of {@code keywords},
     *         {@code false} if any match
     */
    public static boolean noneMatch(final String value, final String... keywords) {
        // vanilla approach is 3 times faster than stream.noneMatch
        for (final var key : keywords) {
            if (key.equals(value)) {
                return false;
            }
        }
        return true;
    }
}
