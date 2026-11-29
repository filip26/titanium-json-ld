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
package com.apicatalog.web.link;

import java.net.URI;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;

import com.apicatalog.web.http.HttpAlphabet;
import com.apicatalog.web.media.MediaType;
import com.apicatalog.web.uri.UriResolver;

/**
 * Stateful character-by-character parser for HTTP {@code Link} header fields
 * implementing RFC 8288 Appendix B.
 *
 * @see <a href="https://tools.ietf.org/html/rfc8288#appendix-B">Appendix B.
 *      Algorithms for Parsing Link Header Fields</a>
 */
final class LinkHeaderParser {

    private static final String REL = "rel";
    private static final String ANCHOR = "anchor";
    private static final String TYPE = "type";

    private static final Pattern REL_SPLIT_RE = Pattern.compile("[\\s\\t]+");

    /**
     * Parser state machine states for scanning {@code Link} header syntax.
     */
    private enum State {
        INIT, URI_REF, PARAMS, PARAM_NAME_BEGIN, PARAM_NAME, PARAM_NAME_END, PARAM_VALUE,
        STRING_VALUE, LITERAL_VALUE, ESCAPE, UNEXPECTED
    }

    private URI baseUri;

    private final StringBuilder valueBuilder;

    private List<Link> links;
    private State state;

    private boolean foundLink;
    private URI targetUri;
    private String attributeName;
    private String attributeValue;
    private Map<String, List<Link.Attribute>> attributes;

    /**
     * Creates a parser configured with an optional base URI for resolving relative
     * target and anchor URIs.
     *
     * @param baseUri base URI used to resolve relative URIs, or {@code null}
     */
    public LinkHeaderParser(URI baseUri) {
        this.baseUri = baseUri;
        this.valueBuilder = new StringBuilder();
    }

    /**
     * Parses an HTTP {@code Link} header string into a list of {@link Link}
     * objects.
     *
     * @param httpLink raw {@code Link} header string to parse
     * @return list of parsed {@link Link} entries
     */
    public List<Link> parse(String httpLink) {

        resetState(baseUri);

        final char[] linkHeader = httpLink.toCharArray();

        for (final char ch : linkHeader) {

            switch (state) {
            case INIT:
                initParser(ch);
                break;

            case URI_REF:
                parseTargetUri(ch);
                break;

            case PARAMS:
                parseParameters(ch);
                break;

            case PARAM_NAME_BEGIN:
                parseParamNameBegin(ch);
                break;

            case PARAM_NAME:
                parseParamName(ch);
                break;

            case PARAM_NAME_END:
                parseParamNameEnd(ch);
                break;

            case PARAM_VALUE:
                parseParamValue(ch);
                break;

            case LITERAL_VALUE:
                parseLiteral(ch);
                break;

            case STRING_VALUE:
                parseString(ch);
                break;

            case ESCAPE:
                escape(ch);
                break;

            default:
                addParameter();
                addLink();
                return links;
            }
        }

        return sweep();
    }

    /**
     * Finalizes any pending parameter or link at the end of the header input.
     *
     * @return list of parsed {@link Link} entries
     */
    private List<Link> sweep() {
        switch (state) {
        case PARAM_NAME_BEGIN:
        case PARAM_NAME:
        case PARAM_NAME_END:
            if (valueBuilder.length() > 0) {
                attributeName = valueBuilder.toString().stripTrailing();
            }
            break;

        case LITERAL_VALUE:
            if (valueBuilder.length() > 0) {
                attributeValue = valueBuilder.toString().stripTrailing();
            }
            break;

        case UNEXPECTED:
            return links;

        default:
            break;
        }

        addParameter();
        addLink();

        return links;
    }

    /**
     * Builds and appends a {@link Link} from the accumulated target URI and
     * attributes if a link was found.
     */
    private void addLink() {
        if (foundLink) {

            Set<String> rel = Set.of();
            URI context = null;
            MediaType type = null;

            if (attributes.containsKey(REL) && attributes.get(REL) != null) {
                rel = new HashSet<>(Arrays.asList(REL_SPLIT_RE.split(attributes.get(REL).get(0).value().strip())));
                attributes.remove(REL);
            }
            if (attributes.containsKey(ANCHOR) && attributes.get(ANCHOR) != null) {
                context = UriResolver.resolveAsUri(baseUri, attributes.get(ANCHOR).get(0).value().strip());
                attributes.remove(ANCHOR);
            }
            if (attributes.containsKey(TYPE) && attributes.get(TYPE) != null) {
                type = MediaType.from(attributes.get(TYPE).get(0).value());
                if (type != null) {
                    attributes.remove(TYPE);
                }
            }

            links.add(new Link(context, targetUri, rel, type, attributes));
            targetUri = null;
            attributes = new LinkedHashMap<>();
            foundLink = false;
        }
    }

    /**
     * Records the current parameter name and optional value into {@code attributes}
     * and resets parameter fields.
     */
    private void addParameter() {
        if (attributeName != null) {
            if (attributeValue != null) {
                attributes
                        .computeIfAbsent(attributeName, l -> new ArrayList<>())
                        .add(new Link.Attribute(attributeName, attributeValue));

                attributeValue = null;

            } else {

                attributes
                        .computeIfAbsent(attributeName, l -> new ArrayList<>())
                        .add(new Link.Attribute(attributeName));
            }

            attributeName = null;
        }
    }

    /**
     * Resets parser state and output collections before parsing a new header
     * string.
     *
     * @param baseUri base URI to use for the parse run
     */
    private void resetState(URI baseUri) {
        this.baseUri = baseUri;
        this.links = new ArrayList<>();
        this.attributes = new LinkedHashMap<>();
        this.state = State.INIT;

        this.foundLink = false;
        this.targetUri = null;
        this.attributeName = null;
        this.attributeValue = null;
    }

    /**
     * Handles characters in {@link State#INIT}, expecting leading whitespace or
     * {@code <} to start a URI reference.
     *
     * @param ch current character
     */
    private void initParser(char ch) {
        // skip white-spaces
        if (HttpAlphabet.WHITESPACE.test(ch)) {
            return;
        }
        if (ch == '<') {
            valueBuilder.setLength(0);
            state = State.URI_REF;
            return;
        }
        state = State.UNEXPECTED;
    }

    /**
     * Handles characters in {@link State#URI_REF}, collecting the target URI until
     * {@code >}.
     *
     * @param ch current character
     */
    private void parseTargetUri(char ch) {
        if (ch != '>') {
            // skip leading white-spaces
            if (valueBuilder.length() > 0 || HttpAlphabet.WHITESPACE.negate().test(ch)) {
                valueBuilder.append(ch);
            }
            return;
        }
        targetUri = UriResolver.resolveAsUri(baseUri, valueBuilder.toString().stripTrailing());
        foundLink = true;
        state = State.PARAMS;
    }

    /**
     * Handles characters in {@link State#PARAMS}, expecting {@code ;} for another
     * parameter or {@code ,} for the next link.
     *
     * @param ch current character
     */
    private void parseParameters(char ch) {
        // skip leading white-spaces
        if (HttpAlphabet.WHITESPACE.test(ch)) {
            return;
        }
        // next link
        if (ch == ',') {
            addLink();
            state = State.INIT;
            return;
        }
        // next attribute
        if (ch == ';') {
            valueBuilder.setLength(0);
            state = State.PARAM_NAME_BEGIN;
            return;
        }
        addLink();
        state = State.UNEXPECTED;
    }

    /**
     * Handles characters in {@link State#PARAM_NAME_BEGIN}, skipping whitespace
     * until a token character starts a parameter name.
     *
     * @param ch current character
     */
    private void parseParamNameBegin(char ch) {
        // skip leading white-spaces
        if (HttpAlphabet.WHITESPACE.test(ch)) {
            return;
        }
        if (HttpAlphabet.T_CHAR.test(ch)) {
            valueBuilder.append(ch);
            state = State.PARAM_NAME;
            return;
        }
        addLink();
        state = State.UNEXPECTED;
    }

    /**
     * Handles characters in {@link State#PARAM_NAME}, reading parameter name tokens
     * or delimiters ({@code =}, {@code ;}, {@code ,}, whitespace).
     *
     * @param ch current character
     */
    private void parseParamName(char ch) {
        if (ch == '=') {
            attributeName = valueBuilder.toString();
            valueBuilder.setLength(0);
            state = State.PARAM_VALUE;
            return;
        }
        if (ch == ';') {
            attributeName = valueBuilder.toString();
            valueBuilder.setLength(0);
            addParameter();
            return;
        }
        if (ch == ',') {
            attributeName = valueBuilder.toString();
            addParameter();
            addLink();
            state = State.INIT;
            return;
        }
        if (HttpAlphabet.T_CHAR.test(ch)) {
            valueBuilder.append(ch);
            return;
        }
        if (HttpAlphabet.WHITESPACE.test(ch)) {
            attributeName = valueBuilder.toString();
            valueBuilder.setLength(0);
            state = State.PARAM_NAME_END;
            return;
        }
        addLink();
        state = State.UNEXPECTED;
    }

    /**
     * Handles characters in {@link State#PARAM_NAME_END}, awaiting {@code =},
     * {@code ;}, or {@code ,} after whitespace following a name.
     *
     * @param ch current character
     */
    private void parseParamNameEnd(char ch) {
        if (HttpAlphabet.WHITESPACE.test(ch)) {
            return;
        }
        if (ch == '=') {
            state = State.PARAM_VALUE;
            return;
        }
        if (ch == ';') {
            addParameter();
            state = State.PARAM_NAME_BEGIN;
            return;
        }
        if (ch == ',') {
            addParameter();
            addLink();
            state = State.INIT;
            return;
        }
        addLink();
        state = State.UNEXPECTED;
    }

    /**
     * Handles characters in {@link State#PARAM_VALUE}, transitioning to quoted
     * string or unquoted literal value parsing.
     *
     * @param ch current character
     */
    private void parseParamValue(char ch) {
        if (HttpAlphabet.WHITESPACE.test(ch)) {
            return;
        }
        if (ch == '"') {
            state = State.STRING_VALUE;
            return;
        }
        if (HttpAlphabet.T_CHAR.test(ch)) {
            valueBuilder.append(ch);
            state = State.LITERAL_VALUE;
            return;
        }
        addLink();
        state = State.UNEXPECTED;
    }

    /**
     * Handles characters inside a double-quoted parameter value in
     * {@link State#STRING_VALUE}.
     *
     * @param ch current character
     */
    private void parseString(char ch) {
        if (ch == '"') {
            attributeValue = valueBuilder.toString();
            addParameter();
            state = State.PARAMS;
            return;
        }
        if (ch == '\\') {
            state = State.ESCAPE;
            return;
        }
        if (HttpAlphabet.QD_TEXT.test(ch)) {
            valueBuilder.append(ch);
            return;
        }
        addLink();
        state = State.UNEXPECTED;
    }

    /**
     * Handles characters inside an unquoted token parameter value in
     * {@link State#LITERAL_VALUE}.
     *
     * @param ch current character
     */
    private void parseLiteral(char ch) {

        if (ch == ';') {
            attributeValue = valueBuilder.toString();
            valueBuilder.setLength(0);
            addParameter();
            state = State.PARAM_NAME;
            return;
        }
        if (ch == ',') {
            attributeValue = valueBuilder.toString();
            addParameter();
            addLink();
            state = State.INIT;
            return;
        }
        if (HttpAlphabet.T_CHAR.test(ch)) {
            valueBuilder.append(ch);
            return;
        }
        if (HttpAlphabet.WHITESPACE.test(ch)) {
            attributeValue = valueBuilder.toString();
            addParameter();
            state = State.PARAMS;
            return;
        }
        addLink();
        state = State.UNEXPECTED;
    }

    /**
     * Handles an escaped character after {@code \} in {@link State#ESCAPE} and
     * returns to {@link State#STRING_VALUE}.
     *
     * @param ch escaped character
     */
    private void escape(char ch) {
        if (ch == 't') {
            valueBuilder.append('\t');

        } else {
            valueBuilder.append(ch);
        }

        state = State.STRING_VALUE;
    }
}