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
import java.util.Objects;

/**
 * Converts a target URI into a relative URI reference against a base URI when
 * possible.
 */
public final class UriRelativizer {

    private UriRelativizer() {
        // Prevents instantiation of this utility class.
    }

    /**
     * Relativizes a target URI string against a base {@link URI}.
     *
     * @param base the base URI used as the reference point, or {@code null}
     * @param uri  the target URI string to relativize
     * @return a relative URI string if possible, or {@code uri} when {@code base}
     *         is {@code null}
     */
    public static String relativize(final URI base, final String uri) {

        if (base == null) {
            return uri;
        }

        return relativize(base, URI.create(uri));
    }

    /**
     * Relativizes a target {@link URI} against a base {@link URI} by comparing
     * scheme, authority, path, query, and fragment.
     *
     * @param base the base URI used as the reference point, or {@code null}
     * @param uri  the target URI to relativize
     * @return a relative URI string if {@code base} and {@code uri} are absolute
     *         and share scheme and authority, or {@code uri.toString()} otherwise
     */
    public static String relativize(final URI base, final URI uri) {

        if (base == null || !base.isAbsolute() || !uri.isAbsolute()) {
            return uri.toString();
        }

        if (!Objects.equals(base.getScheme(), uri.getScheme())) {
            return uri.toString();
        }

        if (!Objects.equals(base.getAuthority(), uri.getAuthority())) {
            return uri.toString();
        }

        final Path uriPath = Path.from(uri.getPath());
        final Path basePath = Path.from(base.getPath());

        final Path path = uriPath.relativize(basePath);

        if (path.isNotEmpty()) {
            return UriUtils.recompose(null, null, path.toString(), uri.getQuery(), uri.getFragment());
        }

        if (!Objects.equals(base.getQuery(), uri.getQuery())) {
            return UriUtils.recompose(null, null, null, uri.getQuery(), uri.getFragment());
        }

        if (!Objects.equals(base.getFragment(), uri.getFragment())) {
            return UriUtils.recompose(null, null, null, null, uri.getFragment());
        }

        return uriPath.leaf() != null
                ? uriPath.leaf()
                : "./";
    }
}
