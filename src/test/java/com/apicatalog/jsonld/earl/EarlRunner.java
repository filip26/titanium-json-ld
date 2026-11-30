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
package com.apicatalog.jsonld.earl;

import static org.junit.jupiter.api.Assertions.assertNotNull;

import java.io.IOException;
import java.util.Objects;
import java.util.Set;

import com.apicatalog.jsonld.JsonLdException;
import com.apicatalog.jsonld.Options;
import com.apicatalog.jsonld.loader.LoaderException;
import com.apicatalog.jsonld.test.JunitRunner;
import com.apicatalog.jsonld.test.TestCase;
import com.apicatalog.jsonld.test.TestMethod;
import com.apicatalog.rdf.model.RdfQuad;

public class EarlRunner {

    enum TestOutcome {
        PASSED,
        FAILED,
        NOT_APPLICABLE;

        String toRdf() {
            return switch (this) {
            case PASSED -> "earl:passed";
            case FAILED -> "earl:failed";
            case NOT_APPLICABLE -> "earl:inapplicable";
            };
        }
    }

    static final Set<String> NOT_APPLICABLE_CASES = Set.of(
            "https://w3c.github.io/json-ld-api/tests/toRdf-manifest#te075", // @vocab as blank node identifier
            "https://w3c.github.io/json-ld-api/tests/toRdf-manifest#tli12", // List with bad @base
            "https://w3c.github.io/json-ld-api/tests/remote-doc-manifest#t0013", // HTML document
            "https://w3c.github.io/json-ld-framing/tests/frame-manifest#t0059" // @embed: @last
    );

    final TestCase testCase;

    public EarlRunner(TestCase testCase) {
        this.testCase = testCase;
    }

    public TestOutcome execute(TestMethod<?> method) {

        if (NOT_APPLICABLE_CASES.contains(testCase.uri)) {
            System.out.println("Not Applicable: " + testCase.uri);
            return TestOutcome.NOT_APPLICABLE;
        }

        assertNotNull(testCase.baseUri);
        assertNotNull(testCase.input);

        final Options options = testCase.options();

        assertNotNull(options);
        assertNotNull(options.loader());

        try {

            var result = method.invoke(options);

            if (result == null || testCase.expectErrorCode != null) {
                return TestOutcome.FAILED;
            }

            return JunitRunner.validateJsonLd(testCase, options, result, false)
                    ? TestOutcome.PASSED
                    : TestOutcome.FAILED;

        } catch (IOException e) {
            throw new IllegalStateException(e);

        } catch (JsonLdException e) {
            if ((e.code() == testCase.expectErrorCode)
                    || (JsonLdException.ErrorCode.LOADING_DOCUMENT_FAILED == e.code()
                            && testCase.expectErrorCode != null
                            && e.getCause() instanceof LoaderException le
                            && testCase.expectErrorCode.name() == le.code().name())) {
                return TestOutcome.PASSED;
            }
            e.printStackTrace();

        } catch (Exception e) {
            e.printStackTrace();
        }
        return TestOutcome.FAILED;
    }

    public TestOutcome executeToRdf(final TestMethod<Set<RdfQuad>> method) {

        if (NOT_APPLICABLE_CASES.contains(testCase.uri)) {
            System.out.println("Not Applicable: " + testCase.uri);
            return TestOutcome.NOT_APPLICABLE;
        }

        assertNotNull(testCase.baseUri);
        assertNotNull(testCase.input);

        final Options options = testCase.options();

        assertNotNull(options);
        assertNotNull(options.loader());

        try {

            var result = method.invoke(options);

            if (result == null || testCase.expectErrorCode != null) {
                return TestOutcome.FAILED;
            }

            return JunitRunner.validateQuads(testCase, options, result, false)
                    ? TestOutcome.PASSED
                    : TestOutcome.FAILED;

        } catch (IOException e) {
            throw new IllegalStateException(e);

        } catch (JsonLdException e) {
            return Objects.equals(e.code(), testCase.expectErrorCode)
                    ? TestOutcome.PASSED
                    : TestOutcome.FAILED;

        } catch (Exception e) {
            e.printStackTrace();
        }
        return TestOutcome.FAILED;
    }

}
