# CHARACTER-CLASSES

`CHARACTER-CLASSES` (also nicknamed `POSIX-CHAR-CLASSES`) is a small, standalone, portable, zero-dependency Common Lisp library that attempts to provide clean, CLHS-idiomatic character predicates missing in Common Lisp standard. It provides all [twelve POSIX.1 character classes](https://pubs.opengroup.org/onlinepubs/9699919799.2018edition/basedefs/V1_chap09.html) alongside a few practical extensions—`ascii-char-p`, `octal-digit-char-p`, `word-char-p`, and `newline-char-p`—without shadowing a single symbol from `COMMON-LISP`, so it is possible to `(:use #:cl #:character-classes)` without collisions. The main idea is to *complement* already existing Common Lisp character predicates.

## Motivation

ANSI Common Lisp provides a handful of character predicates in Section 13.2 (alpha-char-p, alphanumericp, digit-char-p, graphic-char-p, lower-case-p, standard-char-p, and upper-case-p) but leaves out several commonly used ones: there is no whitespace-char-p, no blank-char-p, no punctuation-char-p, and no control-char-p.

The standard and POSIX notions of "printable" and "graphic" also differ slightly. cl:graphic-char-p includes #\Space, which makes it match POSIX [:print:] rather than [:graph:]. Outside the 96 standard characters, the behavior of the standard predicates is left to the implementation.

## Dependencies

### Characters-classes Library

None. Just a conforming Common Lisp implementation.

### Tests

You will need rt package (included as a contrib with SBCL).

### Generator

Needs [SBCL Common Lisp implementation](https://sbcl.org/).

## Getting, building, and testing

Clone the repository into a directory where ASDF can find it (such as `~/common-lisp/character-classes`):

```sh
git clone https://github.com/amno1/character-classes.git
cd character-classes
```

The repository is organized into `src/` for the runtime library, `tools/` for the offline table generator, `doc/` for the dpANS3R/CLHS-style LaTeX specification, and `test/tests.lisp` for the regression suite.

If you have SBCL and `pdflatex` installed, the included `makefile` handles everything:

```sh
make lib       # compile and load the library via ASDF
make test      # run the regression test suite
make doc       # build doc/character-classes-spec.pdf with TOC and index
make generate  # regenerate src/generated-tables.lisp (requires SBCL)
```

From a Lisp REPL with ASDF configured, you can load and test the system directly:

```lisp
(asdf:load-system :character-classes)
(asdf:test-system :character-classes)
```

## Examples

By default, predicates classify characters according to `:unicode`:

```lisp
(use-package :character-classes)

(alphabetic-char-p #\A)                 ; => T
(alphabetic-char-p (code-char #x00E9))  ; => T  (é)
(alphabetic-char-p (code-char #x00E9) :ascii) ; => NIL

(whitespace-char-p (code-char #x00A0))  ; => T  (NO-BREAK SPACE)
(blank-char-p #\Tab)                    ; => T
(newline-char-p (code-char #x2028))     ; => T  (LINE SEPARATOR)
```

You can bind `*default-char-repertoire*` dynamically when a whole section of code needs strict 7-bit ASCII semantics:

```lisp
(let ((*default-char-repertoire* :ascii))
  (remove-if-not #'word-char-p "café_42!"))
; => "caf_42"
```

Pass any sequence of characters as the repertoire to use a custom character bag:

```lisp
(punctuation-char-p #\- "+-*/")         ; => T
(punctuation-char-p #\! "+-*/")         ; => NIL
```

And use the radix predicates directly as both filters and digit decoders:

```lisp
(hex-digit-char-p #\f)                  ; => 15
(octal-digit-char-p #\7)                ; => 7
(octal-digit-char-p #\8)                ; => NIL
(remove-if-not #'octal-digit-char-p "9807a") ; => "07"
```
## Documentation

The full reference specification, with individual dictionary entries for all eighteen exported symbols, lives in `doc/character-classes-spec.tex` and builds to `doc/character-classes-spec.pdf` via `make doc`.

## Things to keep in mind

The Unicode tables are a static snapshot of Unicode 18.0.0 (recorded in `+unicode-version+`), and regenerating them for a newer Unicode release requires SBCL with `:sb-unicode` (library itself is portable Common Lisp). 

Custom sequence repertoires are convenient for ad-hoc character bags, but they scan linearly in `O(n)` time; if you are testing membership in a large custom set inside a tight loop, a custom hash table or bit-vector is probably a better choice. Finally, `newline-char-p` classifies individual characters, so if you are counting lines in a stream or buffer, you still need to treat an adjacent `#\Return` followed by `#\Newline` as a single line boundary per UTS #18 RL1.6.

## Design

I have tried to design this to be as close and similar as built-in standard functions, however I am not sure I am a big fan of all the runtime special variables. In practice, we probably don't want a global flag that silently changes the meaning of every predicate in the image as  special variables do. I also don't want to shadow but neither to use two parallel sets of function names. The design is a bit of compromise, but nothing too complicated or excessive. Instead, the new, repertoire-aware predicates, thirteen of them, take an optional `repertoire` argument that defaults to `*default-char-repertoire*` which can be a keyword or a character sequence. It is initially set to `:unicode` keyword. 

You can pass `:ascii` when  parsing a wire protocol or a strict 7-bit format, `:unicode` when you are handling real-world text, `:base-char` when you want Unicode rules restricted to your implementation's `base-char` type, or any sequence of characters when you want a custom character bag testable under `cl:char=`.

Three predicates intentionally break that two-argument pattern: `ascii-char-p`, `octal-digit-char-p`, and `hex-digit-char-p`. Testing whether a character is 7-bit ASCII has no meaningful repertoire parameter, and octal and hexadecimal digits mirror `cl:digit-char-p` by returning their numeric weight (`0`–`7` and `0`–`15`) or `nil` for strictly ASCII digits. Because `0` is truthy in Common Lisp, they work just as naturally with `find-if` or `remove-if-not` as they do inside an escape-sequence parser.

## Under the hood

Most text is overwhelmingly ASCII, so the hot path matters. Every repertoire-aware predicate checks for ASCII first and handles code points `0` through `127` with a few comparisons or a 128-bit bitmasks split across two `(unsigned-byte 64)` words. On SBCL, all sixteen predicates are declared `sb-ext:maybe-inline`, so tight loops that declare them inline get the dispatch and ASCII fast-path folded right into the caller.

For non-ASCII code points, the library avoids pulling in a runtime Unicode dependency by compiling the Unicode 18.0.0 property sets (following UTS #18 Annex C) into `src/generated-tables.lisp`. Sparse classes like `blank-char-p`, `newline-char-p`, `whitespace-char-p`, and `control-char-p` compile down to tiny inline range checks with zero table memory. Dense classes like `alphabetic-char-p`, `punctuation-char-p`, `word-char-p`, and `visible-char-p` use a two-stage bit-packed table: the Unicode code space is sliced into 256-bit pages, duplicate pages are deduplicated into a flat `simple-bit-vector`, and an `(unsigned-byte 8)` index array is trimmed to the highest active code point. `printing-char-p` needs no table at all—it is derived directly from `visible-char-p` and `blank-char-p`.

Tables are generated offline via code generator, which is SBCL-only and uses `SB-UNICODE`. It verifies every single code point from `0` to `#x10FFFF` against the source bit-vectors after writing the file, and binds standard I/O syntax with `*print-readably*` set to `nil` so SBCL does not print non-portable `#A(...)` array literals into the generated source. The resulting `src/generated-tables.lisp` is plain, portable Common Lisp that loads cleanly on any implementation without SBCL or any external libraries (no need for big cl-unicode library).

## License

`CHARACTER-CLASSES` is released under the MIT License.

The generator uses property tables generated from Unicode data which is licensed under the UNICODE_LICENSE.
