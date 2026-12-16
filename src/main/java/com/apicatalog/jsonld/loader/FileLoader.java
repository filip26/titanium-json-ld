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
package com.apicatalog.jsonld.loader;

import java.io.File;
import java.io.FileNotFoundException;
import java.io.FileReader;
import java.net.URI;
import java.util.Map;
import java.util.Objects;

import com.apicatalog.jsonld.Document;
import com.apicatalog.jsonld.loader.LoaderException.ErrorCode;
import com.apicatalog.web.media.MediaType;

/**
 * Loads JSON-LD documents directly from the local file system.
 *
 * <p>
 * This loader only supports {@code file:} URIs. It reads the referenced file,
 * parses it with the provided {@link Document.ContentReader}, and wraps the
 * result in a {@link Document}. Files must exist and be readable by the current
 * process.
 * </p>
 *
 * @see DocumentLoader
 * @see HttpLoader
 */
public final class FileLoader implements DocumentLoader {

    public static final Map<String, MediaType> DEFAULT_FILE_EXTENSIONS = Map.of(
            ".jsonld", MediaType.JSON_LD,
            ".json", MediaType.JSON,
            ".html", MediaType.HTML,
            ".xhtml", MediaType.XHTML,
            ".nq", MediaType.N_QUADS,
            ".cbor", MediaType.CBOR,
            ".cborld", MediaType.CBOR_LD,
            ".yml", MediaType.YAML,
            ".yaml", MediaType.YAML,
            ".yamlld", MediaType.YAML_LD);

    private final Document.ContentReader contentParser;
    private final Map<String, MediaType> contentTypes;

    private FileLoader(Document.ContentReader contentParser, Map<String, MediaType> contentTypes) {
        this.contentParser = contentParser;
        this.contentTypes = contentTypes;
    }

    /**
     * Creates a loader that parses local files using the given
     * {@link Document.ContentReader}.
     *
     * @param parser parser used to decode the file content
     */
    public static FileLoader create(Document.ContentReader parser) {
        return create(parser, DEFAULT_FILE_EXTENSIONS);
    }

    /**
     * Creates a loader that parses local files using the given
     * {@link Document.ContentReader}.
     *
     * @param parser       parser used to decode the file content
     * @param contentTypes
     */
    public static FileLoader create(Document.ContentReader parser, Map<String, MediaType> contentTypes) {
        return new FileLoader(Objects.requireNonNull(parser), contentTypes);
    }

    /**
     * Resolves and loads a JSON-LD document from a local {@code file:} URI.
     *
     * <p>
     * Only {@code file:} URIs are supported. Other schemes will cause a
     * {@link LoaderException} to be thrown.
     * </p>
     *
     * @param uri     the {@code file:} URI of the document
     * @param options loading options (ignored for file resources)
     * @return the loaded {@link Document}
     * @throws LoaderException if the file cannot be accessed or parsed
     */
    @Override
    public Document loadDocument(URI uri, Options options) throws LoaderException {

        if (!"file".equalsIgnoreCase(uri.getScheme())) {
            throw new LoaderException(
                    ErrorCode.UNSUPPORTED_SCHEME,
                    uri,
                    "Unsupported URI scheme [" + uri.getScheme() + "]. FileLoader accepts only file scheme.");
        }

        final File file = new File(uri);

        if (!file.canRead()) {
            throw new LoaderException(
                    ErrorCode.FORBIDDEN,
                    uri,
                    "File [" + uri + "] is not accessible to read.");
        }

        final var contentType = fromFileExtension(file.getName(), contentTypes);

        try (final var reader = new FileReader(file)) {

            var node = contentParser.read(contentType, reader);

            return new Document(uri, node, contentType, null, null);

        } catch (FileNotFoundException e) {
            throw new LoaderException(ErrorCode.NOT_FOUND, uri, "File not found [" + uri + "].");

        } catch (Exception e) {
            throw new LoaderException(ErrorCode.UNSUPPORTED_CONTENT_TYPE, uri, e);
        }
    }

    public static MediaType fromFileExtension(String filename, Map<String, MediaType> contentTypes) {
        if (filename == null || filename.isBlank()) {
            return null;
        }

        int lastDotIndex = filename.lastIndexOf('.');
        if (lastDotIndex != -1) {
            return contentTypes.get(filename.substring(lastDotIndex).toLowerCase());
        }

        return null;
    }
}
