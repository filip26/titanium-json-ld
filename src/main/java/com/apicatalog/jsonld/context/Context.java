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
import java.util.Collection;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.SequencedCollection;

import com.apicatalog.jsonld.Document;
import com.apicatalog.jsonld.JsonLd.Version;
import com.apicatalog.jsonld.JsonLdException;
import com.apicatalog.jsonld.JsonLdException.ErrorCode;
import com.apicatalog.jsonld.lang.Keywords;
import com.apicatalog.jsonld.lang.Terms;
import com.apicatalog.jsonld.loader.DocumentLoader;
import com.apicatalog.jsonld.loader.LoaderException;

/**
 * A context that is used to resolve terms while the transform algorithms are
 * running.
 */
public interface Context {

    /** directional language string base direction */
    public enum Direction {
        LTR,
        RTL,
        NULL
    }

    default boolean isV11() {
        return version() == null
                ? true
                : Version.V1_1 == version();
    }

    default boolean isV10() {
        return Version.V1_0 == version();
    }

    /** context version, might be null if unspecified */
    Version version();

    URI baseUri();

    URI baseUrl();

    /**
     * 
     * @return the language ISO code or {@code nulll} if the language is undefined.
     *         Might return {@link Keywords#NULL} if language is set to
     *         {@code null}.
     */
    String defaultLanguage();

    Direction defaultDirection();

    String vocabularyMapping();

    Context previousContext();

    InverseContext inverseContext();

    InverseContext createInverseContext();

    Map<String, TermDefinition> terms();

    default boolean containsTerm(String term) {
        return terms().containsKey(term);
    }

    default Optional<TermDefinition> findTerm(String value) {
        if (value == null) {
            return Optional.empty();
        }
        return Optional.ofNullable(terms().get(value));
    }

    default String selectTerm(
            Collection<String> preferredValues,
            String variable,
            Collection<String> containerMapping,
            String typeLanguage) {
        return TermSelector.match(this, preferredValues, variable, containerMapping, typeLanguage);
    }

    // ---

    public static Object unwrap(Object context) {

        Object node = context;
        boolean changed = false;

        if (node instanceof Collection<?> col) {
            if (col.size() == 1) {
                node = col instanceof SequencedCollection<?> seq
                        ? seq.getFirst()
                        : col.iterator().next();
                changed = true;

            } else if (col.isEmpty()) {
                node = Map.of();
                changed = true;
            }
        }

        if (node instanceof Map map) {

            if (map.isEmpty()) {
                node = Map.of();
                changed = true;

            } else {
                final var ctx = map.get(Keywords.CONTEXT);
                if (ctx != null) {
                    node = ctx;
                    changed = true;
                }
            }
        }

        return changed
                ? node
                : context;
    }

    public static Map<String, ?> inject(
            final Map<String, ?> node,
            final Object context) throws JsonLdException {
        // 9.3.
        if (context != null
                && (context instanceof String uri && !uri.isBlank()
                        || context instanceof Map map && !map.isEmpty()
                        || context instanceof Collection col && !col.isEmpty())) {
            final var compacted = LinkedHashMap.<String, Object>newLinkedHashMap(node.size() + 1);
            compacted.put(Keywords.CONTEXT, context);
            compacted.putAll(node);
            return compacted;
        }
        return node;
    }

    public static Document load(URI uri, DocumentLoader loader) throws JsonLdException {

        Document document = null;

        if (document == null) {

            final var loaderOptions = new DocumentLoader.Options(
                    false,
                    Terms.PROFILE_CONTEXT,
                    List.of(Terms.PROFILE_CONTEXT));

            try {

                document = loader.loadDocument(uri, loaderOptions);

                // 5.2.5.1.
            } catch (LoaderException e) {
                throw new JsonLdException(ErrorCode.LOADING_REMOTE_CONTEXT_FAILED,
                        "There was a problem encountered loading a remote context [" + uri + "]", e);
            }

            if (document == null) {
                throw new JsonLdException(ErrorCode.INVALID_REMOTE_CONTEXT, "Imported context is null.");
            }
        }

        // 5.2.5.2.
        if (document.content() == null || !(document.content() instanceof Map)) {
            throw new JsonLdException(ErrorCode.INVALID_REMOTE_CONTEXT,
                    "Imported context is not valid JSON-LD context: " + document.content() + ".");
        }

        return document;
    }

//  
//  // 5.2.5.3.
//  final var contextNode = imported.property(Keywords.CONTEXT);
//
//  if(contextNode==null)
//  {
//      throw new JsonLdError(JsonLdErrorCode.INVALID_REMOTE_CONTEXT, "Imported context does not contain @context key and is not valid JSON-LD context.");
//  }
//
////      var newContext = new NativeMaterializer3().node(contextNode, imported.adapter());
////
////      // remove @base from a remote context
////      if (newContext instanceof Map map && map.containsKey(Keywords.BASE)) {
////          @SuppressWarnings("unchecked")
////          var hashMap = new HashMap<>(map);
////          hashMap.remove(Keywords.BASE);
////          newContext = hashMap;
////      }
//
////5.2.6
//  try
//  {
//      ctx = ctx
//              .newContext(loader)
////                  .remoteContexts(new ArrayList<>(remoteContexts))
////                  .validateScopedContext(validateScopedContext)
//              .build(contextNode, imported.adapter(), document.getDocumentUrl());
////          .build(newContext, NativeAdapter.instance(), document.getDocumentUrl());                
////
////
//      return this;
//
//  }catch(
//  JsonLdError e)
//  {
//      throw new JsonLdError(JsonLdErrorCode.LOADING_REMOTE_CONTEXT_FAILED, e);
//  }
    // FIXME
//      return null;
//}
}
