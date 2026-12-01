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
package com.apicatalog.jsonld.runtime;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Deque;
import java.util.Objects;
import java.util.function.BiConsumer;

import com.apicatalog.jsonld.JsonLdException;
import com.apicatalog.jsonld.lang.Keywords;
import com.apicatalog.jsonld.runtime.Execution.EventConsumer;
import com.apicatalog.jsonld.runtime.Execution.EventType;

public final class TypeMapCollector implements EventConsumer {

    private final Deque<Object> path = new ArrayDeque<>();
    private final BiConsumer<String, Object> consumer;

    public TypeMapCollector(BiConsumer<String, Object> consumer) {
        this.consumer = consumer;
    }

    @Override
    public void term(EventType type, String key, Object value) throws JsonLdException {
        System.out.println("onEvent " + type + ", " + key + ", " + value);
        if (Keywords.ID.equals(value)) {
            return;
        }
        
        switch (type) {
        case BEGIN_LIST:
            if (key != null) {
                path.push(escapeJsonPointerSegment(key));
            }
            return;

        case END_LIST:
            if (key != null) {
                path.pop();
            }
            return;

        case BEGIN_MAP:
            path.push(escapeJsonPointerSegment(key));
            return;

        case END_MAP:
            path.pop();
            return;

        case TERM_KEY:
            return;

        case TYPE_KEY:
            Object typeValue = value;
            
            if (value instanceof Collection<?> col && col.size() == 1) {
                typeValue = col.iterator().next();
            }
            
            if (path.isEmpty()) {
                if (Keywords.TYPE.equals(key)) {
                    consumer.accept("/", typeValue);
                } else {
                    consumer.accept("/" + escapeJsonPointerSegment(key), typeValue);
                }
                return;
            }

            var pointer = new ArrayList<String>(path.size());
            path.stream().map(Object::toString).forEach(pointer::add);
            Collections.reverse(pointer);
            if (!Keywords.TYPE.equals(key)) {
                pointer.add(escapeJsonPointerSegment(key));
            }

            consumer.accept("/" + String.join("/", pointer), typeValue);

            if (path.peek() instanceof Integer order) {
                path.pop();
                path.push(order + 1);
            }

            return;

        default:
            return;
        }
    }

    /** Escape a single reference token (RFC6901): ~ -> ~0 and / -> ~1 */
    protected static String escapeJsonPointerSegment(String s) {
        Objects.requireNonNull(s, "segment");
        int n = s.length();
        StringBuilder sb = new StringBuilder(n + 4); // small growth room
        for (int i = 0; i < n; ++i) {
            char c = s.charAt(i);
            if (c == '~')
                sb.append("~0");
            else if (c == '/')
                sb.append("~1");
            else
                sb.append(c);
        }
        return sb.toString();
    }

    /**
     * 
     * @Override public void terms(EventType type, Collection<String> values) throws
     *           JsonLdException { switch (type) { case TYPE_KEY: if
     *           (path.isEmpty()) { consumer.accept("/", values); return; }
     * 
     *           var pointer = new ArrayList<String>(path.size());
     *           path.stream().map(Object::toString).forEach(pointer::add);
     *           Collections.reverse(pointer);
     * 
     *           consumer.accept("/" + String.join("/", pointer), values);
     * 
     *           // if (path.peek() instanceof Integer order) { // path.pop(); //
     *           path.push(order + 1); // }
     * 
     *           return;
     * 
     *           default: break; }
     * 
     *           }
     */
}
