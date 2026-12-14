---
title: Parsing and dumping YAML
---

What are our options to parse and write YAML?

## Through libyaml, parsing and dumping: cl-yaml

The library [cl-yaml](https://github.com/eudoxia0/cl-yaml) uses
`libyaml` under the hood through FFI,
for [the YAML 1.2 spec](http://www.yaml.org/spec/1.2/spec.html#id2804923),
so:

- it is faster than the second library we present in this recipe,
- it can write YAML.

It is in Quicklisp:

```lisp
(ql:quickload "cl-yaml")
```

This gives us the `yaml` global nickname.

*NB: this Github repository was archived. [cl-remiyaml](https://fossil.cyberia9.org/cl-remiyaml/index) is an active fork, "with a few fixes", and is NOT considered a drop-in replacement, although it is very similar.*

### Parsing

You can parse a string or the content of a file.

A string:

~~~lisp
(yaml:parse "[1, 2, 3]")
;; => (1 2 3)
~~~


~~~lisp
(yaml:parse "{ a: 1, b: 2 }")
;; => #<HASH-TABLE :TEST EQUALP :COUNT 2 {1203A8E503}>
~~~

To parse a file, don't forget the `#p` to define a pathname:

~~~lisp
(yaml:parse #p"persons.yaml")
~~~

### Parsing: multi-documents

A YAML string can contain multiple documents, separated by `---`.

Use `:multi-document-p t` to parse them.

```txt
persons:
  - Alice
  - Bob

---

languages:
  - Lisp
  - Coalton
```

~~~lisp
(yaml:parse #p"multidocument.yaml" :multi-document-p t)
;; => (:DOCUMENTS #<HASH-TABLE :TEST EQUALP :COUNT 1 {1204118F93}>
 #<HASH-TABLE :TEST EQUALP :COUNT 1 {1204119783}>)
 ;; A list with two hash-tables.
~~~

### Emitting

Use `yaml:emit-to-string`:

~~~lisp
(yaml:emit-to-string (list 1 2 3))
"[1, 2, 3]"
~~~

or `yaml:emit value stream`:

~~~lisp
(yaml:emit (list t 123 3.14) *standard-output*)
;; or
(yaml:emit (list t 123 3.14) t)
;; =>
;; [true, 123, 3.14]
;; "]"
~~~

You can then write to a file, here's a quick recap:

~~~lisp
(uiop:with-output-file (myfile #p"test.yaml")
    (yaml:emit (list t 123 3.14) myfile))

;; or

(with-open-file (file #p"test.yaml" :direction :output :if-exists :supersede :if-does-not-exist :create)
    …)

;; or with a third-party library

(str:to-file …)
~~~


### cl-yaml type mapping

> Common Lisp doesn't natively support the IEEE special floating point values: NaN (Not a number), positive infinity and negative infinity are unrepresentable in portable Common Lisp. Since YAML allows documents to include these values, we have to figure out what to do with them. cl-yaml supports multiple float strategies.

Please see [cl-yaml](https://github.com/eudoxia0/cl-yaml)'s README for more ;)


## Yamson: pure Lisp parsing, not yet dumping

The [Yamson](https://github.com/bohonghuang/yamson/) library is a fast
pure Lisp YAML (and JSON) parser, complying with the YAML 1.2 spec
almost entirely. See its README to read about 3 incompatibilities,
related to anchors and tags.

At the time of writing, it can't *write* YAML.

But it has an extra feature: it can parse YAML from a stream:

> Input doesn’t need to be fully loaded into memory in the first place, improving memory efficiency in scenarios such as reading from files.

### Parse

Use `yamson:parse` with a string, a file (`#p"persons.yaml"`) or a stream.

Here's a difference with cl-yaml: yamson parses mappings as alists, not hash-tables.

~~~lisp
(yamson:parse "{ a: 1, b: 2 }")
;; => (("a" . 1) ("b" . 2))
~~~

Its README gives us a recipe to get a hash-table:

~~~lisp
(yamson:parse "
a: 1
b: 2
c: 3" :mapping (alexandria:rcurry #'alexandria:alist-hash-table :test #'equal))
;; => #<HASH-TABLE :TEST EQUAL :COUNT 3 {1206453BA3}>
~~~

We could also call `alexandria:alist-hash-table` after the fact. And
yes, we'd like to see a shorter key argument too :)

### Parsing: multi-documents

Use `yamson:parse` with the key argument `:mode :yaml-multidoc`:

~~~lisp
(yamson:parse #p"persons.yaml" :mode :yaml-multidoc)
;; => (("Alice" "Bob"))
~~~

### yamson type mapping

The `parse` function has this lambda list:

~~~lisp
(yamson:parse object args... :mode mode
                                      :mapping mapping
                                      :sequence sequence
                                      :boolean boolean
                                      :null null)
~~~

The keys `:sequence`, `:boolean` and `:null` allow to control what to
do with these types.

For example, we force a sequence to be a vector:

~~~lisp
(yamson:parse "
- [1, 2, 3]
- [4, 5, 6]" :sequence (lambda (list) (coerce list 'simple-vector)) )
;; =>
;; #(#(1 2 3) #(4 5 6))
~~~

we force a null to be a vector too:

```lisp
(yamson:parse "
- [1, 2, 3]
- ~ " :sequence (lambda (list) (coerce list 'simple-vector))
      :null (constantly (vector)))
; => #(#(1 2 3) #())
```
