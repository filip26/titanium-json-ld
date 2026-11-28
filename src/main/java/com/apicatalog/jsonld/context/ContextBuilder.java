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
package com.apicatalog.jsonld.context;

import java.net.URI;
import java.util.ArrayList;
import java.util.Collection;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;
import java.util.logging.Level;
import java.util.logging.Logger;

import com.apicatalog.jsonld.Document;
import com.apicatalog.jsonld.JsonLd.Version;
import com.apicatalog.jsonld.JsonLdException;
import com.apicatalog.jsonld.JsonLdException.ErrorCode;
import com.apicatalog.jsonld.context.Context.Direction;
import com.apicatalog.jsonld.expansion.UriExpansion;
import com.apicatalog.jsonld.lang.JsonLdAdapter;
import com.apicatalog.jsonld.lang.Keywords;
import com.apicatalog.jsonld.lang.Terms;
import com.apicatalog.jsonld.loader.DocumentLoader;
import com.apicatalog.jsonld.loader.LoaderException;
import com.apicatalog.jsonld.runtime.Execution;
import com.apicatalog.web.lang.LanguageTag;
import com.apicatalog.web.uri.BlankNode;
import com.apicatalog.web.uri.UriResolver;
import com.apicatalog.web.uri.UriUtils;

/**
 * @see <a href=
 *      "https://www.w3.org/TR/json-ld11-api/#context-processing-algorithms">Context
 *      Processing Algorithm</a>
 *
 */
public final class ContextBuilder {

    private static final int DEFAULT_MAX_REMOTE_CONTEXTS = 256;

    private static final Logger LOGGER = Logger.getLogger(ContextBuilder.class.getName());

    // mandatory
    private final DocumentLoader loader;
    private final Execution runtime;

    // optional
    private Collection<String> remoteContexts;

    private boolean overrideProtected;

    private boolean propagate;

    private boolean validateScopedContext;

    private boolean acceptInlineContext;

    private Consumer<Collection<String>> collectTerms;

    private int maxRemoteContexts;

    // runtime
    private ActiveContext result;

    private ContextBuilder(final DocumentLoader loader, final Execution runtime) {
        this.loader = loader;
        this.runtime = runtime;

        // default optional values
        this.remoteContexts = new ArrayList<>();
        this.overrideProtected = false;
        this.propagate = true;
        this.validateScopedContext = true;
        this.acceptInlineContext = true;
        this.collectTerms = null;
        this.maxRemoteContexts = DEFAULT_MAX_REMOTE_CONTEXTS;

        // runtime
        this.result = null;
    }

    public static ContextBuilder with(
            DocumentLoader loader,
            Execution runtime) {
        return new ContextBuilder(loader, runtime);
    }

    public ContextBuilder init(Version version, URI baseUri, URI baseUrl) throws JsonLdException {
        // 1. Initialize result to the result of cloning context, with inverse
        // context set to null.
        result = new ActiveContext(version, baseUri, baseUrl);
        result.resetInverseContext();
        return this;
    }

    public ContextBuilder addContext(Object contextValue, URI baseUrl) throws JsonLdException {
        if (result == null) {
            throw new IllegalStateException("init method must be called prior this method ..."); // TODO
        }
        build(result, contextValue, baseUrl);
        return this;
    }

    public ActiveContext build() {
        if (result == null) {
            throw new IllegalStateException("init method must be called prior this method ..."); // TODO
        }
        return result;
    }

    public ActiveContext build(
            final Context context,
            final Object contextValue,
            final URI baseUrl) throws JsonLdException {

        // 1. Initialize result to the result of cloning context, with inverse
        // context set to null.
        result = ActiveContext.from(context);
        result.resetInverseContext();

        // 2. If local context is an object containing the member @propagate,
        // its value MUST be boolean true or false, set propagate to that value.
        if (contextValue instanceof Map contextMap) {

            if (!acceptInlineContext) {
                throw new JsonLdException(ErrorCode.INLINE_CONTEXT_IS_NOT_ALLOWED);
            }

            var propagateValue = contextMap.get(Keywords.PROPAGATE);

            if (propagateValue != null) {

                if (propagateValue instanceof Boolean propagageBool) {
                    propagate = propagageBool;

                } else {
                    throw new JsonLdException(ErrorCode.INVALID_KEYWORD_PROPAGATE_VALUE);
                }
            }
        }

        // 3. If propagate is false, and result does not have a previous context, set
        // previous context in result to active context.
        if (!propagate && result.previousContext() == null) {
            result.previousContext(context);
        }

        // 5. For each item context in local context:
        for (var itemContext : JsonLdAdapter.asCollection(contextValue)) {

            // 5.1. If context is null:
            if (itemContext == null) {

                // 5.1.1. If override protected is false and active context contains any
                // protected term definitions, an invalid context nullification has been
                // detected and processing is aborted.
                if (!overrideProtected && result.containsProtectedTerm()) {
                    throw new JsonLdException(ErrorCode.INVALID_CONTEXT_NULLIFICATION);
                }

                // 5.1.2. Initialize result as a newly-initialized active context, setting both
                // base URI and original base URL to the value of original base URL in active
                // context, and, if propagate is false, previous context in result to the
                // previous value of result.
                result = propagate
                        ? new ActiveContext(result.version(), baseUrl, baseUrl)
                        : new ActiveContext(result.version(), baseUrl, baseUrl, result.previousContext());

                // 5.1.3. Continue with the next context
                continue;
            }

            // 5.2. if context is a string,
            if (itemContext instanceof String contextUri) {
                fetch(contextUri, baseUrl);
                continue;
            }

            if (!acceptInlineContext) {
                throw new JsonLdException(ErrorCode.INLINE_CONTEXT_IS_NOT_ALLOWED);
            }

            // 5.3. If context is not a map, an invalid local context error has been
            // detected and processing is aborted.
            if (!(itemContext instanceof Map itemContextMap)) {
                throw new JsonLdException(ErrorCode.INVALID_LOCAL_CONTEXT,
                        "A context must be a map, context=" + itemContext);
            }

            // Extension: CBOR-LD context keys collector
            if (collectTerms != null) {
                collectTerms.accept(itemContextMap.keySet());
            }

            // 5.4. Otherwise, it's a context definition
            var versionNode = itemContextMap.get(Keywords.VERSION);

            // 5.5. If context has an @version
            if (versionNode != null) {

                String versionString = null;

                if (versionNode instanceof String versionNodeString) {
                    versionString = versionNodeString;

                } else if (versionNode instanceof Number versionNodeNumber) {
                    versionString = versionNodeNumber.toString();
                }

                // 5.5.1. If the associated value is not 1.1, an invalid @version value has been
                // detected, and processing is aborted.
                if (!"1.1".equals(versionString)) {
                    throw new JsonLdException(ErrorCode.INVALID_KEYWORD_VERSION_VALUE);
                }

                // 5.5.2.
                if (result.isV10()) {
                    throw new JsonLdException(ErrorCode.PROCESSING_MODE_CONFLICT);
                }

                result.version(Version.V1_1);
            }

            // 5.6. If context has an @import
            var contextImport = itemContextMap.get(Keywords.IMPORT);
            var contextDefinition = itemContextMap;

            if (contextImport != null) {

                // 5.6.1.
                if (result.isV10()) {
                    throw new JsonLdException(ErrorCode.INVALID_CONTEXT_ENTRY);
                }

                // 5.6.3.
                final URI contextImportUri;

                if (contextImport instanceof String contextImportString) {
                    contextImportUri = UriResolver.resolveAsUri(
                            baseUrl,
                            contextImportString);

                } else {
                    // 5.6.2.
                    throw new JsonLdException(ErrorCode.INVALID_KEYWORD_IMPORT_VALUE,
                            "Invalid context @import value [" + contextImport + "].");
                }

                // 5.6.4.
                if (loader == null) {
                    throw new JsonLdException(ErrorCode.MISSING_DOCUMENT_LOADER,
                            "Remote context cannot be loaded, a loader is not present, uri = " + contextImportUri);
                }

                final var loaderOptions = new DocumentLoader.Options(
                        false,
                        Terms.PROFILE_CONTEXT,
                        List.of(Terms.PROFILE_CONTEXT));

                Object importedContent = null;

                try {

                    final var importedDocument = loader.loadDocument(contextImportUri, loaderOptions);

                    if (importedDocument == null) {
                        throw new JsonLdException(ErrorCode.INVALID_REMOTE_CONTEXT,
                                "Imported context is null, uri = " + contextImportUri);
                    }

//                    if (importedDocument instanceof JsonDocument jsonDocument) {
//                    if (importedDocument.content() instanceof PolyNode adaptedContent) {
                    importedContent = importedDocument.content();
//                    } else {
//                        throw new JsonLdError(JsonLdErrorCode.INVALID_REMOTE_CONTEXT, "Invalid context " + contextImportUri + " to import.");
//                    }
//                    importedStructure = importedDocument
//                            .getJsonContent()
//                            .orElseThrow(() -> new JsonLdError(JsonLdErrorCode.INVALID_KEYWORD_IMPORT_VALUE));

                    // 5.6.5
                } catch (LoaderException e) {
                    throw new JsonLdException(ErrorCode.INVALID_KEYWORD_IMPORT_VALUE, e);
                }

//                final var importedNode = importedContent;
                Map<String, ?> importedContextMap;

                if (importedContent instanceof Map nodeMap) {

                    var importedContext = nodeMap.get(Keywords.CONTEXT);

                    if (importedContext instanceof Map<?, ?> contextMap) {

                        if (!contextMap.containsKey(Keywords.IMPORT)) {
                            importedContextMap = (Map<String, ?>) contextMap;

                        } else {
                            throw new JsonLdException(ErrorCode.INVALID_CONTEXT_ENTRY);
                        }

                    } else {
                        throw new JsonLdException(ErrorCode.INVALID_REMOTE_CONTEXT);
                    }

                } else {
                    // 5.6.6
                    throw new JsonLdException(ErrorCode.INVALID_REMOTE_CONTEXT);
                }

                // 5.6.8
                final var merged = new LinkedHashMap<Object, Object>(importedContextMap);

                if (contextDefinition instanceof Map<?, ?> map) {
                    merged.putAll(map);
                }

                contextDefinition = merged;
            }

            // 5.7. If context has an @base entry and remote contexts is empty,
            // i.e., the currently being processed context is not a remote context:
            if (contextDefinition.containsKey(Keywords.BASE) /* && remoteContexts.isEmpty() */) {

                var baseValue = contextDefinition.get(Keywords.BASE);

                // 5.7.2.
                if (baseValue == null) {
                    result.baseUri(null);

                } else if (baseValue instanceof String valueString) {

                    final var valueUri = valueString != null && !valueString.isBlank()
                            ? UriUtils.create(valueString)
                            : null;

                    if (valueUri != null) {

                        // 5.7.3
                        if (valueUri.isAbsolute()) {
                            result.baseUri(valueUri);

                            // 5.7.4
                        } else if (result.baseUri() != null) {
                            result.baseUri(UriResolver.resolveAsUri(result.baseUri(), valueUri));

                        } else {
                            LOGGER.log(Level.FINE,
                                    "5.7.4: valueString={0}, localContext={1}, baseUrl={2}",
                                    new Object[] { valueString, contextValue, baseUrl });

                            throw new JsonLdException(ErrorCode.INVALID_BASE_IRI,
                                    "A relative base URI cannot be resolved, @base=" + valueString +
                                            ". Use Options.setBase() method to set an absolute URI.");
                        }

                    } else if (valueString != null && !valueString.isBlank()) {
                        throw new JsonLdException(ErrorCode.INVALID_BASE_IRI,
                                "An invalid base URI has been detected, @base=" + valueString);
                    }

                } else {
                    throw new JsonLdException(ErrorCode.INVALID_BASE_IRI,
                            "An invalid base URI has been detected, @base=" + baseValue);
                }
            }

            // 5.8.
            if (contextDefinition.containsKey(Keywords.VOCAB)) {

                var vocabValue = contextDefinition.get(Keywords.VOCAB);

                // 5.8.2.
                if (vocabValue == null) {
                    result.vocabularyMapping(null);

                    // 5.8.3
                } else if (vocabValue instanceof String valueString) {

                    if (valueString == null
                            || valueString.isBlank()
                            || BlankNode.hasPrefix(valueString)
                            || UriUtils.isURI(valueString)) {

                        final var vocabularyMapping = UriExpansion.with(result, loader, runtime)
                                .vocab(true)
                                .documentRelative(true)
                                .expand(valueString);

                        if (BlankNode.hasPrefix(valueString) || UriUtils.isURI(vocabularyMapping)) {
                            result.vocabularyMapping(vocabularyMapping);

                        } else {
                            throw new JsonLdException(ErrorCode.INVALID_VOCAB_MAPPING,
                                    "An invalid vocabulary mapping has been detected, @vocab=" + vocabularyMapping);
                        }

                    } else {
                        throw new JsonLdException(ErrorCode.INVALID_VOCAB_MAPPING,
                                "An invalid vocabulary mapping has been detected, @vocab=" + valueString);
                    }

                } else {
                    throw new JsonLdException(ErrorCode.INVALID_VOCAB_MAPPING,
                            "A vocabulary mapping is not string value, @vocab=" + vocabValue);
                }
            }

            // 5.9.
            if (contextDefinition.containsKey(Keywords.LANGUAGE)) {

                var langValue = contextDefinition.get(Keywords.LANGUAGE);

                // 5.9.2.
                if (langValue == null) {
                    result.defaultLanguage(null);

                    // 5.9.3
                } else if (langValue instanceof String langString) {

                    result.defaultLanguage(langString);

                    if (!LanguageTag.isWellFormed(result.defaultLanguage())) {
                        LOGGER.log(Level.WARNING, "Language tag [{0}] is not well formed.",
                                result.defaultLanguage());
                    }

                } else {
                    throw new JsonLdException(ErrorCode.INVALID_DEFAULT_LANGUAGE,
                            "Language tag is not string value, @language=" + langValue);
                }
            }

            // 5.10.
            if (contextDefinition.containsKey(Keywords.DIRECTION)) {

                final var dirValue = contextDefinition.get(Keywords.DIRECTION);

                // 5.10.1.
                if (result.isV10()) {
                    throw new JsonLdException(ErrorCode.INVALID_CONTEXT_ENTRY);
                }

                // 5.10.3.
                if (dirValue == null) {
                    result.defaultDirection(Direction.NULL);

                    // 5.10.4.
                } else if (dirValue instanceof String direction) {

                    if ("ltr".equalsIgnoreCase(direction)) {
                        result.defaultDirection(Direction.LTR);

                    } else if ("rtl".equalsIgnoreCase(direction)) {
                        result.defaultDirection(Direction.RTL);

                    } else {
                        throw new JsonLdException(ErrorCode.INVALID_BASE_DIRECTION);
                    }

                } else {
                    throw new JsonLdException(ErrorCode.INVALID_BASE_DIRECTION);
                }
            }

            // 5.11.
            if (contextDefinition.containsKey(Keywords.PROPAGATE)) {

                var propagateValue = contextDefinition.get(Keywords.PROPAGATE);

                // 5.11.1.
                if (result.isV10()) {
                    throw new JsonLdException(ErrorCode.INVALID_CONTEXT_ENTRY);
                }
                // 5.11.2.
                if (!(propagateValue instanceof Boolean)) {
                    throw new JsonLdException(
                            ErrorCode.INVALID_KEYWORD_PROPAGATE_VALUE,
                            "Expected boolean but got %s".formatted(propagateValue));
                }
            }

            final var termBuilder = TermDefinitionBuilder
                    .newInstance(result,
                            contextDefinition,
                            new HashMap<>(),
                            loader,
                            runtime)
                    .baseUrl(baseUrl)
                    .overrideProtectedFlag(overrideProtected);

            // 5.13
            for (var keyValue : contextDefinition.keySet()) {

                if (keyValue instanceof String key
                        && Keywords.noneMatch((String) key,
                                Keywords.BASE, Keywords.DIRECTION, Keywords.IMPORT, Keywords.LANGUAGE,
                                Keywords.PROPAGATE, Keywords.PROTECTED, Keywords.VERSION, Keywords.VOCAB)) {

                    termBuilder
                            .protectedFlag(Boolean.TRUE.equals(contextDefinition.get(Keywords.PROTECTED)))
                            .remoteContexts(remoteContexts)
                            .addTerm(key);
                }
            }
        }

        // 6.
        return result;
    }

    public ContextBuilder remoteContexts(Collection<String> value) {
        this.remoteContexts = value;
        return this;
    }

    public ContextBuilder overrideProtected(boolean value) {
        this.overrideProtected = value;
        return this;
    }

    public ContextBuilder propagate(boolean value) {
        this.propagate = value;
        return this;
    }

    public ContextBuilder validateScopedContext(boolean value) {
        this.validateScopedContext = value;
        return this;
    }

    public ContextBuilder useInline(boolean accept) {
        this.acceptInlineContext = accept;
        return this;
    }

    public ContextBuilder collectTerms(Consumer<Collection<String>> collectTerms) {
        this.collectTerms = collectTerms;
        return this;
    }

    public ContextBuilder maxRemoteContexts(int maxRemoteContexts) {
        this.maxRemoteContexts = maxRemoteContexts;
        return this;
    }

    private void fetch(final String uri, final URI baseUrl) throws JsonLdException {

        URI contextUri;

        try {
            contextUri = URI.create(uri);

            // 5.2.1
            if (baseUrl != null) {
                contextUri = UriResolver.resolveAsUri(baseUrl, contextUri);
            }

            if (!contextUri.isAbsolute()) {
                throw new JsonLdException(ErrorCode.LOADING_REMOTE_CONTEXT_FAILED,
                        "Context URI is not absolute [" + contextUri + "].");
            }

        } catch (IllegalArgumentException e) {
            throw new JsonLdException(ErrorCode.LOADING_REMOTE_CONTEXT_FAILED,
                    "Context URI is not URI [" + uri + "].");
        }

        final var contextKey = contextUri.toString();

        // 5.2.2
        if (!validateScopedContext && remoteContexts.contains(contextKey)) {
            return;
        }

        // 5.2.3
        if (remoteContexts.size() > maxRemoteContexts) {
            throw new JsonLdException(ErrorCode.CONTEXT_OVERFLOW,
                    "Too many contexts; limit=" + maxRemoteContexts);
        }

        remoteContexts.add(contextKey);

        // FIXME
//        if (activeContext.runtime().getContextCache() != null
//                && activeContext.runtime().getContextCache().containsKey(contextKey) && !validateScopedContext) {
//
//            var cachedContext = activeContext.runtime().getContextCache().get(contextKey);
//            result = result
//                    .newContext()
//                    .remoteContexts(new ArrayList<>(remoteContexts))
//                    .validateScopedContext(validateScopedContext)
//                    // FIXME adapter
//                    .build(cachedContext, JakartaAdapter.instance(), contextUri);
//            return;
//        }

        // 5.2.5.
        if (loader == null) {
            throw new JsonLdException(
                    ErrorCode.MISSING_DOCUMENT_LOADER,
                    "Document loader is not present; cannot fetch %s".formatted(contextUri));
        }

        Document remoteDocument = null;

        // FIXME
//        if (activeContext.runtime().getDocumentCache() != null
//                && activeContext.runtime().getDocumentCache().containsKey(contextKey)) {
//
//            remoteImport = activeContext.runtime().getDocumentCache().get(contextKey);
//        }

        if (remoteDocument == null) {

            final var loaderOptions = new DocumentLoader.Options(
                    false,
                    Terms.PROFILE_CONTEXT,
                    List.of(Terms.PROFILE_CONTEXT));

            try {

                remoteDocument = loader.loadDocument(contextUri, loaderOptions);

                // 5.2.5.1.
            } catch (LoaderException e) {
                throw new JsonLdException(ErrorCode.LOADING_REMOTE_CONTEXT_FAILED,
                        "There was a problem encountered loading a remote context, uri=" + contextUri, e);
            }

            if (remoteDocument == null) {
                throw new JsonLdException(ErrorCode.INVALID_REMOTE_CONTEXT,
                        "Remote context cannot be retrieved, uri=" + contextUri);
            }
        }

        final var importedContent = remoteDocument.content();

        if (importedContent == null) {
            throw new JsonLdException(ErrorCode.INVALID_REMOTE_CONTEXT,
                    "Remote context cannot be retrieved, uri=" + contextUri);
        }

        // 5.2.5.2.
        if (!(importedContent instanceof Map<?, ?> importedContextMap)) {
            throw new JsonLdException(ErrorCode.INVALID_REMOTE_CONTEXT,
                    "An invalid remote context, uri=" + contextUri + ", context=" + importedContent);
        }

        // 5.2.5.3.
        final var importedContext = importedContextMap.get(Keywords.CONTEXT);

        if (importedContext == null) {
            throw new JsonLdException(ErrorCode.INVALID_REMOTE_CONTEXT,
                    "The remote context does not contain @context key, uri=" + contextUri);
        }

        var newContext = importedContext;

        // remove @base from a remote context
        if (newContext instanceof Map<?, ?> newContextMap && newContextMap.containsKey(Keywords.BASE)) {
            var hashMap = new LinkedHashMap<>(newContextMap);
            hashMap.remove(Keywords.BASE);
            newContext = hashMap;
        }

        // 5.2.6
        try {
            result = ContextBuilder.with(loader, runtime)
                    .remoteContexts(remoteContexts)
                    .validateScopedContext(validateScopedContext)
                    .collectTerms(collectTerms)
                    .build(result, newContext, remoteDocument.url());

        } catch (JsonLdException e) {
            throw new JsonLdException(ErrorCode.LOADING_REMOTE_CONTEXT_FAILED, e);
        }
    }
}
