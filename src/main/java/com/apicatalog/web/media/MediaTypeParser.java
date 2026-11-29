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
package com.apicatalog.web.media;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.function.IntPredicate;

import com.apicatalog.web.http.HttpAlphabet;

/**
 * Character-by-character parser for media type (MIME) strings and optional
 * parameters per RFC 6838 and RFC 7231.
 *
 * @see <a href="https://tools.ietf.org/html/rfc6838#section-4.2">Media Type
 *      Specifications - </a>
 */
final class MediaTypeParser {

    private static final IntPredicate NAME_FIRST = ch -> ch >= '0' && ch <= '9'
            || ch >= 'a' && ch <= 'z'
            || ch >= 'A' && ch <= 'Z';

    private static final IntPredicate NAME_CHARS = ch -> ch >= '0' && ch <= '9'
            || ch >= 'a' && ch <= 'z'
            || ch >= 'A' && ch <= 'Z'
            || ch == '!' || ch == '#'
            || ch == '$' || ch == '&'
            || ch == '-' || ch == '^'
            || ch == '_' || ch == '.'
            || ch == '+';

    /**
     * Parser state machine states for scanning media type, subtype, and parameter
     * syntax.
     */
    private enum State {
        INIT, TYPE, SUBTYPE, PARAMS, PARAM_NAME, PARAM_VALUE,
        STRING_VALUE, LITERAL_VALUE, ESCAPE
    }

    private MediaTypeParser() {
        // Prevents instantiation of this utility parser class.
    }

    /**
     * Parses a media type string (for example,
     * {@code "application/ld+json; profile=\"...\""}) into a {@link MediaType}.
     *
     * @param lexicalValue raw media type string to parse
     * @return parsed {@link MediaType}, or {@code null} if the input is malformed
     *         or incomplete
     */
    public static MediaType parse(String lexicalValue) {

        final var input = lexicalValue.toCharArray();
        final var stringBuilder = new StringBuilder();
        final var params = new LinkedHashMap<String, List<String>>();

        var state = State.INIT;

        String type = null;
        String subtype = null;
        String paramName = null;

        int index = -1;

        for (int i = 0; i < input.length; i++) {

            char ch = input[i];

            switch (state) {
            case INIT:
                if (HttpAlphabet.WHITESPACE.test(ch)) {
                    break;
                }
                if (NAME_FIRST.test(ch)) {
                    state = State.TYPE;
                    index = i;
                    break;
                }
                return null;

            case TYPE:
                if (NAME_CHARS.test(ch)) {
                    break;
                }
                if (ch == '/') {
                    type = String.valueOf(input, index, i - index).strip();
                    state = State.SUBTYPE;
                    index = i + 1;
                    break;
                }
                return null;

            case SUBTYPE:
                if (i == index && NAME_FIRST.test(ch)
                        || i > index && NAME_CHARS.test(ch)) {
                    break;
                }
                if (ch == ';') {
                    subtype = String.valueOf(input, index, i - index).strip();
                    state = State.PARAM_NAME;
                    index = i + 1;
                    break;
                }
                if (HttpAlphabet.WHITESPACE.test(ch)) {
                    subtype = String.valueOf(input, index, i - index).strip();
                    state = State.PARAMS;
                    break;
                }

                return null;

            case PARAMS:
                if (HttpAlphabet.WHITESPACE.test(ch)) {
                    break;
                }
                if (ch != ';') {
                    return new MediaType(type, subtype, params);
                }
                state = State.PARAM_NAME;
                index = i + 1;
                break;

            case PARAM_NAME:
                if (ch == '=') {
                    paramName = String.valueOf(input, index, i - index).strip().toLowerCase();
                    state = State.PARAM_VALUE;
                    break;
                }
                if (ch == ';') {
                    paramName = String.valueOf(input, index, i - index).strip().toLowerCase();
                    params.computeIfAbsent(paramName, p -> new ArrayList<>()).add(paramName);
                    index = i + 1;
                    break;
                }
                break;

            case PARAM_VALUE:
                if (Character.isSpaceChar(ch) || ch == '\t') {
                    break;
                }

                if (ch == '"') {
                    index = i + 1;
                    state = State.STRING_VALUE;
                    break;
                }

                index = i;
                state = State.LITERAL_VALUE;
                break;

            case LITERAL_VALUE:
                if (ch == ';') {

                    params.computeIfAbsent(paramName, p -> new ArrayList<>())
                            .add(String.valueOf(input, index, i - index).strip());
                    index = i + 1;
                    paramName = null;
                    state = State.PARAM_NAME;
                    break;
                }
                break;

            case STRING_VALUE:

                if (ch == '"') {
                    params.computeIfAbsent(paramName, p -> new ArrayList<>()).add(stringBuilder.toString());
                    stringBuilder.setLength(0);
                    paramName = null;
                    state = State.PARAMS;
                    break;
                }
                if (ch == '\\') {
                    state = State.ESCAPE;
                    break;
                }
                stringBuilder.append(ch);
                break;

            case ESCAPE:
                stringBuilder.append(ch);
                state = State.STRING_VALUE;
                break;
            }
        }

        switch (state) {
        case SUBTYPE:
            if (index < input.length) {
                subtype = String.valueOf(input, index, input.length - index).strip().toLowerCase();
            }
            break;

        case PARAM_NAME:
            if (index < input.length) {
                paramName = String.valueOf(input, index, input.length - index).strip().toLowerCase();
            }
            break;

        case LITERAL_VALUE:
            if (index < input.length) {
                params.computeIfAbsent(paramName, p -> new ArrayList<>())
                        .add(String.valueOf(input, index, input.length - index).strip());
                paramName = null;
            }
            break;

        default:
            break;
        }

        if (paramName != null) {
            if (stringBuilder.length() > 0) {
                params.computeIfAbsent(paramName, p -> new ArrayList<>()).add(stringBuilder.toString());
            } else {
                params.computeIfAbsent(paramName, p -> new ArrayList<>()).add(paramName);
            }
        }
        if (type == null || subtype == null) {
            return null;
        }
        return new MediaType(type, subtype, params);
    }
}
