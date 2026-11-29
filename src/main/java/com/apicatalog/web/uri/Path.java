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

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;
import java.util.regex.Pattern;

/**
 * Represents a parsed URI path consisting of directory segments, an optional
 * trailing leaf segment, and relativeness state.
 *
 * @param segments non-null immutable list of intermediate path segments
 * @param leaf     trailing segment name, or {@code null} if the path ends with
 *                 {@code /} or has no leaf
 * @param relative {@code true} if the path does not begin with {@code /},
 *                 {@code false} if absolute
 */
public record Path(
        List<String> segments,
        String leaf,
        boolean relative) {

    private static final Path EMPTY = new Path(null, null, true);

    private static final Pattern SEGMENTS_DEL_RE = Pattern.compile("/");

    /**
     * Normalizes {@code segments} into an immutable list, replacing {@code null}
     * with an empty list.
     */
    public Path {
        segments = segments != null ? List.copyOf(segments) : List.of();
    }

    /**
     * Returns a shared empty relative path instance.
     *
     * @return an empty {@code Path} with no segments, no leaf, and
     *         {@code relative = true}
     */
    public static Path empty() {
        return EMPTY;
    }

    /**
     * Parses a raw path string into a {@code Path} instance.
     *
     * @param path raw path string to parse
     * @return parsed {@code Path} with extracted segments, optional leaf, and
     *         relativeness flag
     */
    public static Path from(final String path) {

        final var relative = !path.startsWith("/");

        final var segments = new ArrayList<String>(
                List.of(SEGMENTS_DEL_RE.split(
                        (relative
                                ? path
                                : path.substring(1)))));

        final var leaf = (path.length() > 1 && path.endsWith("/"))
                ? null
                : segments.remove(segments.size() - 1);

        return new Path(segments, (leaf == null || leaf.isBlank()) ? null : leaf, relative);
    }

    /**
     * Computes a relative path from a base path string to this path.
     *
     * @param base base path string used as the reference point
     * @return relativized {@code Path} expression
     */
    public Path relativize(final String base) {
        return relativize(Path.from(base));
    }

    /**
     * Computes a relative path from {@code base} to this path.
     *
     * @param base base {@code Path} used as the reference point
     * @return relativized {@code Path} expression
     */
    public Path relativize(final Path base) {

        if (segments.isEmpty() && base.segments.isEmpty()) {
            if (Objects.equals(leaf, base.leaf)) {
                return new Path(EMPTY.segments, null, !base.relative);
            }
            return new Path(EMPTY.segments, leaf, !relative && !base.relative);
        }

        if (base.segments.isEmpty() && base.leaf == null) {
            return new Path(segments, leaf, !base.relative && !relative);
        }

        int leftIndex = 0;

        for (; leftIndex < Math.min(segments.size(), base.segments.size()); leftIndex++) {
            if (!segments.get(leftIndex).equals(base.segments.get(leftIndex))) {
                break;
            }
        }

        if (leftIndex == segments.size() && leftIndex == base.segments.size()) {
            if (Objects.equals(leaf, base.leaf)) {
                return EMPTY;
            }
            return new Path(EMPTY.segments, leaf, !segments.isEmpty());
        }

        if (leftIndex >= base.segments.size()) {

            if ((segments.size() - leftIndex == 1) && segments.get(leftIndex).equals(base.leaf)) {
                return new Path(Arrays.asList("."), leaf, true);
            }

            return new Path(segments.subList(leftIndex, segments.size()), leaf, true);
        }

        int rightIndex = 0;

        List<String> diff = new ArrayList<>();

        for (; rightIndex < Math.min(segments.size(), base.segments.size()) - leftIndex; rightIndex++) {
            if (!segments.get(segments.size() - rightIndex - 1)
                    .equals(base.segments.get(base.segments.size() - rightIndex - 1))) {
                break;
            }
            diff.add(".."); // TOD ?!?
        }
        for (int i = 0; i < (base.segments.size() - leftIndex - rightIndex); i++) {
            diff.add("..");
        }

        for (int i = 0; i < (segments.size() - leftIndex - rightIndex); i++) {
            diff.add(segments.get(i + leftIndex));
        }

        return new Path(diff, Objects.equals(leaf, base.leaf) ? null : leaf, true);
    }

    /**
     * Checks whether this path has no segments, no leaf, and is not marked
     * relative.
     *
     * @return {@code true} if empty and non-relative, {@code false} otherwise
     */
    public boolean isEmpty() {
        return segments.isEmpty() && leaf == null && !relative;
    }

    /**
     * Checks whether this path contains segments, a leaf, or is non-relative.
     *
     * @return {@code true} if non-empty, {@code false} otherwise
     */
    public boolean isNotEmpty() {
        return !segments.isEmpty() || leaf != null || !relative;
    }

    /**
     * Checks whether this path is absolute (not relative).
     *
     * @return {@code true} if {@code relative} is {@code false}, {@code false}
     *         otherwise
     */
    public boolean isAbsolute() {
        return !relative;
    }

    /**
     * Formats this path back into a slash-delimited path string.
     *
     * @return string representation of the path
     */
    @Override
    public String toString() {
        return (relative
                ? ""
                : "/")
                + String.join("/", segments)
                + (segments.isEmpty() ? "" : "/")
                + (leaf != null ? leaf : "");
    }
}
