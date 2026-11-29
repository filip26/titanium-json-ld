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
import java.nio.charset.Charset;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.stream.Collectors;

import com.apicatalog.web.media.MediaType;

/**
 * Represents a parsed RFC 8288 web link with context and target URIs, link
 * relation types, target media type, and link parameters (attributes).
 *
 * @param context      link context URI, or {@code null} if not explicitly
 *                     resolved or specified
 * @param target       link target URI
 * @param relations    relation type names associated with the link
 * @param type         target resource {@link MediaType}, or {@code null} if
 *                     unspecified
 * @param attributeMap link attributes indexed by attribute name
 * @see <a href="https://tools.ietf.org/html/rfc8288">Web Linking</a>
 */
public record Link(
        URI context,
        URI target,
        Set<String> relations,
        MediaType type,
        Map<String, List<Attribute>> attributeMap) {

    /**
     * Normalizes {@code null} collections to empty defaults.
     */
    public Link {
        relations = relations != null
                ? relations
                : Set.of();

        attributeMap = attributeMap != null
                ? attributeMap
                : Map.of();
    }

    /**
     * Parses one or more links from an HTTP {@code Link} header string without a
     * base URI.
     *
     * @param linkHeader raw {@code Link} header value
     * @return parsed {@link Link} instances
     * @throws NullPointerException if {@code linkHeader} is {@code null}
     */
    public static List<Link> from(String linkHeader) {
        return from(linkHeader, null);
    }

    /**
     * Parses one or more links from an HTTP {@code Link} header string using
     * {@code baseUri} for resolution.
     *
     * @param linkHeader raw {@code Link} header value
     * @param baseUri    base URI used to resolve relative references, or
     *                   {@code null}
     * @return parsed {@link Link} instances
     * @throws NullPointerException if {@code linkHeader} is {@code null}
     */
    public static List<Link> from(String linkHeader, URI baseUri) {
        return new LinkHeaderParser(baseUri).parse(Objects.requireNonNull(linkHeader));
    }

    /**
     * Returns all attributes matching {@code attributeName}.
     *
     * @param attributeName name of the link attribute to look up
     * @return list of matching {@link Attribute} instances, or an empty list if
     *         none exist
     */
    public List<Attribute> attributes(String attributeName) {
        return attributeMap.containsKey(attributeName)
                ? attributeMap.get(attributeName)
                : List.of();
    }

    /**
     * Returns all attributes across all attribute names in insertion order of the
     * underlying map values.
     *
     * @return flat list of all {@link Attribute} instances on this link
     */
    public List<Attribute> attributes() {
        return attributeMap.values().stream().flatMap(Collection::stream).collect(Collectors.toList());
    }

    /**
     * Returns the first attribute registered under {@code attributeName}, if
     * present.
     *
     * @param attributeName name of the link attribute to look up
     * @return an {@link Optional} containing the first {@link Attribute}, or empty
     *         if none exists
     */
    public Optional<Attribute> findFirstAttribute(String attributeName) {
        return Optional.ofNullable(attributeMap.get(attributeName)).map(attrs -> attrs.get(0));
    }

    /**
     * Returns the set of attribute names present on this link.
     *
     * @return set of attribute names
     */
    public Set<String> attributeNames() {
        return attributeMap.keySet();
    }

    /**
     * Represents a link attribute (parameter) with a name, value, and optional
     * language tag.
     *
     * @param name        attribute name
     * @param value       attribute value
     * @param languageTag optional language tag for extended attributes, or
     *                    {@code null}
     */
    public static record Attribute(String name, String value, String languageTag) {

        /**
         * Creates an attribute using {@code name} as both name and value and no
         * language tag.
         *
         * @param name attribute name and value
         * @throws NullPointerException if {@code name} is {@code null}
         */
        public Attribute(String name) {
            this(name, name, null);
        }

        /**
         * Creates an attribute with the given name and value and no language tag.
         *
         * @param name  attribute name
         * @param value attribute value
         * @throws NullPointerException if {@code name} or {@code value} is {@code null}
         */
        public Attribute(String name, String value) {
            this(name, value, null);
        }

        /**
         * Validates that {@code name} and {@code value} are non-null.
         */
        public Attribute {
            Objects.requireNonNull(name);
            Objects.requireNonNull(value);
        }

        /**
         * Formats the attribute as {@code name=value} or
         * {@code name=charset'languageTag'value} when {@code languageTag} is set.
         *
         * @return formatted attribute string
         */
        @Override
        public String toString() {
            if (value == null) {
                return name;
            }

            final var builder = new StringBuilder()
                    .append(name)
                    .append('=');

            if (languageTag != null) {
                builder
                        .append(Charset.defaultCharset().name())
                        .append('\'')
                        .append(languageTag)
                        .append('\'');
            }
            return builder
                    .append(value)
                    .toString();
        }
    }
}
