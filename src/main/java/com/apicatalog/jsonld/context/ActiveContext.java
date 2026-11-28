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
import java.util.LinkedHashMap;
import java.util.Map;

import com.apicatalog.jsonld.JsonLd.Version;
import com.apicatalog.jsonld.JsonLdException;
import com.apicatalog.jsonld.loader.DocumentLoader;
import com.apicatalog.jsonld.runtime.Execution;

/**
 * A context that is used to resolve terms while the context processing
 * algorithm is running.
 * 
 * @see <a href=
 *      "https://www.w3.org/TR/json-ld11-api/#context-processing-algorithms">Context
 *      Processing Algorithm</a>
 */
public final class ActiveContext implements Context {

    // JSON-LD context version
    private Version version;

    // the active term definitions which specify how keys and values have to be
    // interpreted
    private Map<String, TermDefinition> terms;

    // the current base URI
    private URI baseUri;

    // the original base URL
    private URI baseUrl;

    private InverseContext inverseContext;

    // an optional previous context, used when a non-propagated context is defined.
    private Context previousContext;

    // an optional vocabulary mapping
    private String vocabularyMapping;

    // an optional default language
    private String defaultLanguage;

    // an optional default base direction ("ltr" or "rtl")
    private Direction defaultDirection;

    ActiveContext(Version version, URI baseUri, URI baseUrl) {
        this(version, baseUri, baseUrl, null);
    }

    ActiveContext(Version version, URI baseUri, URI baseUrl, Context previousContext) {
        this.version = version;
        this.baseUri = baseUri;
        this.baseUrl = baseUrl;
        this.previousContext = previousContext;
        this.terms = new LinkedHashMap<>();
    }

    public static ActiveContext from(Context origin) {
        var context = new ActiveContext(origin.version(), origin.baseUri(), origin.baseUrl());
        context.terms = new LinkedHashMap<>(origin.terms());
        context.inverseContext = origin.inverseContext();
        context.previousContext = origin.previousContext();
        context.vocabularyMapping = origin.vocabularyMapping();
        context.defaultLanguage = origin.defaultLanguage();
        context.defaultDirection = origin.defaultDirection();
        return context;
    }

    public void addTerm(
            String term,
            Map<String, ?> localContext,
            Map<String, Boolean> defined,
            DocumentLoader loader,
            Execution runtime) throws JsonLdException {
        TermDefinitionBuilder.newInstance(this, localContext, defined, loader, runtime).addTerm(term);
    }

    public InverseContext createInverseContext() {
        if (this.inverseContext == null) {
            this.inverseContext = InverseContext.newInstance(this);
        }
        return this.inverseContext;
    }

    @Override
    public String toString() {
        return "ActiveContext["
                + "version=" + version
                + ", defaultDirection=" + defaultDirection
                + ", defaultLanguage=" + defaultLanguage
                + ", baseUri=" + baseUri
                + ", baseUrl=" + baseUrl
                + ", vocabularyMapping=" + vocabularyMapping
                + ", previousContext=" + previousContext
                + ", inverseContext=" + inverseContext
                + ", terms=" + terms
                + ']';
    }

    public Direction defaultDirection() {
        return defaultDirection;
    }

    @Override
    public String defaultLanguage() {
        return defaultLanguage;
    }

    @Override
    public URI baseUri() {
        return baseUri;
    }

    public String vocabularyMapping() {
        return vocabularyMapping;
    }

    public Context previousContext() {
        return previousContext;
    }

    public URI baseUrl() {
        return baseUrl;
    }

    public void baseUri(URI baseUri) {
        this.baseUri = baseUri;
    }

    public InverseContext inverseContext() {
        return inverseContext;
    }

    @Override
    public Map<String, TermDefinition> terms() {
        return terms;
    }
    
    @Override
    public Version version() {
        return version;
    }

    void defaultDirection(Direction defaultBaseDirection) {
        this.defaultDirection = defaultBaseDirection;
    }

    void defaultLanguage(String defaultLanguage) {
        this.defaultLanguage = defaultLanguage;
    }

    void vocabularyMapping(String vocabularyMapping) {
        this.vocabularyMapping = vocabularyMapping;
    }

    void previousContext(Context previousContext) {
        this.previousContext = previousContext;
    }

    void resetInverseContext() {
        this.inverseContext = null;
    }

    void version(Version version) {
        this.version = version;
    }

    TermDefinition remove(String term) {
        return terms.remove(term);
    }
    
    boolean containsProtectedTerm() {
        for (var term : terms.values()) {
            if (term.isProtected()) {
                return true;
            }
        }
        return false;
    }

    void addTerm(String term, TermDefinition def) {
        terms.put(term, def);
    }
}
