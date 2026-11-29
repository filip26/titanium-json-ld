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
package com.apicatalog.web.uri;

import java.net.URI;
import java.net.URISyntaxException;
import java.util.ArrayList;
import java.util.List;

/**
 * Resolves relative URI references against a base URI according to RFC 3986
 * relative resolution rules.
 *
 * @see <a href="https://tools.ietf.org/html/rfc3986#section-5.2">Relative
 *      Resolution</a>
 */
public final class UriResolver {

    private UriResolver() {
        // Prevents instantiation of this utility class.
    }

    /**
     * Resolves a relative URI string against a base {@link URI} and returns the
     * resulting URI as a string.
     *
     * @param base     the base URI used for resolution, or {@code null}
     * @param relative the relative URI string to resolve against {@code base}
     * @return the resolved URI string, or {@code relative} when {@code base} is
     *         {@code null}
     */
    public static String resolve(final URI base, final String relative) {

        if (base == null) {
            return relative;
        }

        return resolve(base, UriUtils.create(relative));
    }

    /**
     * Resolves a relative {@link URI} against a base {@link URI} and returns the
     * recomposed URI string.
     *
     * @param base     the base URI used for resolution, or {@code null}
     * @param relative the relative URI to resolve against {@code base}, or
     *                 {@code null}
     * @return the resolved URI string, or {@code null} if both inputs are
     *         {@code null}
     */
    public static String resolve(final URI base, final URI relative) {

        if (relative == null) {
            return base != null ? base.toString() : null;
        }

        if (base == null) {
            return relative.toString();
        }

        final String[] components = resolveAsComponents(base, relative);

        return UriUtils.recompose(
                components[0],
                components[1],
                components[2],
                components[3],
                components[4]);
    }

    /**
     * Resolves a relative URI string against a base {@link URI} and returns the
     * result as a {@link URI}.
     *
     * @param base     the base URI used for resolution, or {@code null}
     * @param relative the relative URI string to resolve against {@code base}
     * @return the resolved {@link URI}, or {@code base} if {@code relative} is
     *         {@code null} or blank
     */
    public static URI resolveAsUri(final URI base, final String relative) {

        if (relative == null || relative.isBlank()) {
            return base;
        }

        if (base == null) {
            return UriUtils.create(relative);
        }

        return resolveAsUri(base, UriUtils.create(relative));
    }

    /**
     * Resolves a relative {@link URI} against a base {@link URI} and returns the
     * result as a {@link URI}.
     *
     * @param base     the base URI used for resolution, or {@code null}
     * @param relative the relative URI to resolve against {@code base}, or
     *                 {@code null}
     * @return the resolved {@link URI}, or {@code base} if {@code relative} is
     *         {@code null}
     * @throws IllegalStateException if the resolved components cannot form a valid
     *                               {@link URI}
     */
    public static URI resolveAsUri(final URI base, final URI relative) {

        if (relative == null) {
            return base;
        }

        if (base == null) {
            return relative;
        }

        final String[] components = resolveAsComponents(base, relative);

        try {
            if (components[0] != null
                    && components[1] == null) {
                return new URI(components[0], components[2].trim().isEmpty() ? "." : components[2], components[4]);
            }

            return new URI(components[0], components[1], components[2], components[3], components[4]);

        } catch (URISyntaxException e) {
            throw new IllegalStateException(e); // should never happen
        }
    }

    /**
     * Computes target URI components (scheme, authority, path, query, and fragment)
     * from a base and relative URI.
     *
     * @param base     the base URI
     * @param relative the relative URI to resolve
     * @return a 5-element array containing scheme, authority, normalized path,
     *         query, and fragment
     */
    private static final String[] resolveAsComponents(final URI base, final URI relative) {

        String basePath = base.getPath();
        String baseAuthority = base.getAuthority();

        String componentPath = relative.getPath();

        // hacks
        if (baseAuthority == null && base.getSchemeSpecificPart().startsWith("///")) {
            baseAuthority = "";
        }
        if (basePath == null && base.getSchemeSpecificPart() != null) {
            basePath = base.getSchemeSpecificPart();
        }

        if (componentPath == null && relative.getSchemeSpecificPart() != null) {
            componentPath = relative.getSchemeSpecificPart();
        }

        final String[] target = new String[5];
        target[4] = relative.getFragment();

        if (relative.getScheme() != null && !relative.getScheme().isBlank()) {
            target[0] = relative.getScheme();
            target[1] = relative.getAuthority();
            target[2] = removeDotSegments(componentPath);
            target[3] = relative.getQuery();

        } else {

            if (relative.getAuthority() != null && !relative.getAuthority().isBlank()) {
                target[1] = relative.getAuthority();
                target[2] = removeDotSegments(componentPath);
                target[3] = relative.getQuery();

            } else {

                if (componentPath != null && !componentPath.isBlank()) {
                    if (componentPath.startsWith("/")) {
                        target[2] = removeDotSegments(componentPath);

                    } else if (basePath != null && !basePath.isBlank()) {
                        target[2] = removeDotSegments(merge(basePath, componentPath));

                    } else {
                        target[2] = "/" + removeDotSegments(componentPath);

                    }
                    target[3] = relative.getQuery();

                } else {
                    target[2] = basePath;

                    if (relative.getQuery() != null) {
                        target[3] = relative.getQuery();

                    } else {
                        target[3] = base.getQuery();
                    }

                }
                target[1] = baseAuthority;
            }
            target[0] = base.getScheme();
        }

        return target;
    }

    /**
     * Removes {@code .} and {@code ..} path segments from a URI path according to
     * RFC 3986.
     *
     * @param path the path string to normalize, or {@code null}
     * @return the path with dot segments removed, or {@code null} if {@code path}
     *         is {@code null}
     * @see <a href="https://tools.ietf.org/html/rfc3986#section-5.2.4">Remove Dot
     *      Segments</a>
     */
    private static final String removeDotSegments(final String path) {

        if (path == null) {
            return null;
        }

        String input = path;
        List<String> output = new ArrayList<>();

        while (input != null && !input.isBlank()) {

            // A.
            if (input.startsWith("../")) {
                input = input.substring(3);

            } else if (input.startsWith("./")) {
                input = input.substring(2);

                // B.
            } else if (input.startsWith("/./")) {
                input = "/" + input.substring(3);

            } else if ("/.".equals(input)) {
                input = "/";

                // C.
            } else if (input.startsWith("/../")) {
                input = "/" + input.substring(4);
                if (!output.isEmpty()) {
                    output.remove(output.size() - 1);
                }

            } else if ("/..".equals(input)) {
                input = "/";
                if (!output.isEmpty()) {
                    output.remove(output.size() - 1);
                }

                // D.
            } else if ("..".equals(input) || ".".equals(input)) {
                input = "";

                // E.
            } else {
                int nextSlashIndex = input.indexOf('/', 1);

                if (nextSlashIndex != -1) {
                    output.add(input.substring(0, nextSlashIndex));
                    input = input.substring(nextSlashIndex);

                } else {
                    output.add(input);
                    input = "";
                }
            }
        }

        return String.join("", output);
    }

    /**
     * Merges a relative path segment against a base URI path according to RFC 3986.
     *
     * @param basePath the base URI path, or {@code null}
     * @param path     the relative path to append
     * @return the merged path string
     * @see <a href="https://tools.ietf.org/html/rfc3986#section-5.2.3">Merge
     *      Paths</a>
     */
    private static final String merge(String basePath, String path) {

        if (basePath == null) {
            return "/" + path;
        }

        int rightMostSlash = basePath.lastIndexOf('/');

        if (rightMostSlash == -1) {
            return path;
        }

        return basePath.substring(0, rightMostSlash + 1) + path;
    }
}
