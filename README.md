# Titanium JSON-LD 1.1 Processor & API

[![Java 21 CI](https://github.com/filip26/titanium-json-ld/actions/workflows/java21-build.yml/badge.svg)](https://github.com/filip26/titanium-json-ld/actions/workflows/java21-build.yml)
[![CodeQL](https://github.com/filip26/titanium-json-ld/actions/workflows/codeql.yml/badge.svg)](https://github.com/filip26/titanium-json-ld/actions/workflows/codeql.yml)
[![Codacy Badge](https://app.codacy.com/project/badge/Grade/c530c6b43b0243c08ce81521c5b4cf6a)](https://app.codacy.com/gh/filip26/titanium-json-ld/dashboard?utm_source=gh&utm_medium=referral&utm_content=&utm_campaign=Badge_grade)
[![Codacy Badge](https://app.codacy.com/project/badge/Coverage/c530c6b43b0243c08ce81521c5b4cf6a)](https://app.codacy.com/gh/filip26/titanium-json-ld/dashboard?utm_source=gh&utm_medium=referral&utm_content=&utm_campaign=Badge_coverage)
[![Javadoc](https://javadoc.io/badge2/com.apicatalog/titanium-json-ld/javadoc.svg)](https://javadoc.io/doc/com.apicatalog/titanium-json-ld)
[![Maven Central](https://img.shields.io/maven-central/v/com.apicatalog/titanium-json-ld.svg?label=Maven%20Central)](https://mvnrepository.com/artifact/com.apicatalog/titanium-json-ld)
[![License](https://img.shields.io/badge/License-Apache%202.0-blue.svg)](https://opensource.org/licenses/Apache-2.0)
[![NO VIBE CODING AI](https://raw.githubusercontent.com/nuxy/no-ai-badge/master/badge.svg)](https://github.com/nuxy/no-ai-badge)

An implementation of the [W3C JSON-LD 1.1](https://www.w3.org/TR/json-ld/) (JSON-based Serialization for Linked Data) specification in Java.

### ✨ Features

* Full conformance with the W3C JSON-LD 1.1 specification.
* Secure, stable, high-performance implementation backed by ~1,800 automated tests.
* ZERO external dependencies; processes native Java types (`Map`, `Collection`, `String`, `Number`, `Boolean`).
* Clean, customizable API with configurable processing policies (undefined terms, dropped values, resource limits).
* Built-in document loaders (HTTPS, file, classpath, scheme router, URI rewriter/filter, LRU/in-memory cache).
* RDF 1.2 directional language-tagged string support (`rdf:dirLangString`).
* `🧬 Experimental` JSON-LD-star expansion and generated term maps.

### 🧩 Libraries & Tools

- [LD-CLI](https://github.com/filip26/ld-cli) - A native command line utility for Ubuntu, Mac, and Windows
- [Titanium JCS](https://github.com/filip26/titanium-jcs) - RFC 8785 JSON Canonicalization Scheme (JCS)
- [Titanium RDFC](https://github.com/filip26/titanium-rdfc) - W3C Standard RDF Dataset Canonicalization
- [Titanium N-QUADS](https://github.com/filip26/titanium-rdf-n-quads) - W3C RDF 1.1 N-Quads
- [Iridium CBOR-LD](https://github.com/filip26/iridium-cbor-ld) - CBOR-based Processor for Linked Data

## ✅ Conformance

| Feature | Tests | Pass | Pass Rate | Notes |
| :-- | --: | --: | --: | :-- |
| [Expansion](https://www.w3.org/TR/json-ld/#expanded-document-form) | 380 | 380 | 100% | |
| [Compaction](https://www.w3.org/TR/json-ld/#compacted-document-form) | 245 | 245 | 100% | |
| [Flattening](https://www.w3.org/TR/json-ld/#flattened-document-form) | 55 | 55 | 100% | |
| [JSON-LD to RDF](https://www.w3.org/TR/json-ld/#relationship-to-rdf) | 457 | 455 | 99.6% | <ul><li>[te075 - Blank node as a predicate](https://w3c.github.io/json-ld-api/tests/toRdf-manifest#te075)</li><li>[tli12 - CURIE as a predicate](https://w3c.github.io/json-ld-api/tests/toRdf-manifest#tli12)</li></ul> |
| [RDF to JSON-LD](https://www.w3.org/TR/json-ld/#relationship-to-rdf) | 53 | 53 | 100% | |
| [Framing](https://www.w3.org/TR/json-ld11-framing/#framing) | 91 | 90 | 98.9% | <ul><li>[t0059 - @embed: @last (deprecated)](https://w3c.github.io/json-ld-framing/tests/frame-manifest#t0059)</li></ul> |
| [Remote Document and Context Retrieval](https://www.w3.org/TR/json-ld11-api/#remote-document-and-context-retrieval) | 18 | 17 | 94.4% | <ul><li>[t0013 - HTML document](https://w3c.github.io/json-ld-api/tests/remote-doc-manifest#t0013)</li></ul> |

📄 **See also:** [EARL Results from the JSON-LD 1.1 Test Suite](https://w3c.github.io/json-ld-api/reports/#subj_Titanium_JSON_LD_Java)

## Example

Convert JSON-LD written in plain Java into RDF using a custom static document loader and UUID URN space.

```javascript
static DocumentLoader loader = StaticLoader.builder()
    .document(
        "urn:uuid:133e236f-e96a-400b-a009-6f8e08618b99",
        Map.of(
            "@context", Map.of(
                "name", "http://xmlns.com/foaf/0.1/name",
                "project", Map.of(
                        "@id", "http://xmlns.com/foaf/0.1/project",
                        "@type", "@id"),
                "Person", "http://xmlns.com/foaf/0.1/Person",
                "modified", Map.of(
                        "@id", "https://schema.org/dateModified",
                        "@type", "http://www.w3.org/2001/XMLSchema#dateTime"))))
    .build();

var document = Map.of(
    "@context", "urn:uuid:133e236f-e96a-400b-a009-6f8e08618b99",
    "@type", "Person",
    "name", "Filip Kolařík",
    "project", "https://github.com/filip26/titanium-json-ld",
    "modified", "2025-11-25T01:02:03Z");

var writer = new StringWriter();

try (var nquadsWriter = new NQuadsWriter(writer)) {
    JsonLd.toRdf(
        document, 
        nquadsWriter::quad, 
        Options.with(loader));
}

IO.println(writer.toString());
// prints
// _:b0 <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://xmlns.com/foaf/0.1/Person> .
// _:b0 <http://xmlns.com/foaf/0.1/name> "Filip Kolařík" .
// _:b0 <http://xmlns.com/foaf/0.1/project> <https://github.com/filip26/titanium-json-ld> .
// _:b0 <https://schema.org/dateModified> "2025-11-25T01:02:03Z"^^<http://www.w3.org/2001/XMLSchema#dateTime> .
```

💡 You can use the high-level [`JsonLd`](https://javadoc.io/doc/com.apicatalog/titanium-json-ld/latest/com/apicatalog/jsonld/JsonLd.html) API to work with JSON-LD documents.

👉 See the [Javadoc API Reference](https://javadoc.io/doc/com.apicatalog/titanium-json-ld/latest/) for advanced configuration and usage options.

## ⚙️ Installation

```xml
<dependency>
    <groupId>com.apicatalog</groupId>
    <artifactId>titanium-json-ld</artifactId>
    <version>${titanium.version}</version>
</dependency>
```

## 🤝 Contributing

Contributions of all kinds are welcome - whether it’s code, documentation, testing, or community support! Please open a pull request or issue to get started.

### 🌟 Promote
- Star ⭐ and share the project  
- Write a blog post, article, or social media post about it  
- Help answer questions or guide new contributors  

### 💖 Sponsor
Your support helps sustain development.

### 🏗️ Building

Fork and clone the project repository.

```bash
> cd titanium-json-ld
> mvn package
```

## 📚 Resources

- [JSON-LD 1.1](https://www.w3.org/TR/json-ld/)
- [JSON-LD 1.1 Processing Algorithms and API](https://www.w3.org/TR/json-ld-api/)
- [JSON-LD 1.1 Framing](https://www.w3.org/TR/json-ld-framing/)
- [JSON-LD Best Practices](https://w3c.github.io/json-ld-bp/)
- [JSON-LD-star](https://json-ld.github.io/json-ld-star/)
- [JSON-LD Playground](https://json-ld.org/playground/)

## 💼 Commercial Support

Commercial support and consulting are available.
For inquiries, please contact: filip26@gmail.com
