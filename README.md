<p align="center"><img src="docs/assets/banner.png" alt="clojure-paip: Clojure ports of AI programming examples from Peter Norvig's PAIP book" width="880"></p>

<p align="center"><strong>Clojure ports of AI programming examples from Peter Norvig's PAIP book</strong></p>

<p align="center"><a href="LICENSE"><img src="https://img.shields.io/github/license/conao3/clojure-paip" alt="License"></a> <a href="https://github.com/conao3/clojure-paip/stargazers"><img src="https://img.shields.io/github/stars/conao3/clojure-paip?style=flat" alt="GitHub stars"></a></p>

<p align="center"><a href="#requirements">Requirements</a> | <a href="#getting-started">Getting Started</a> | <a href="#running-tests">Running Tests</a> | <a href="#license">License</a></p>

<h1>clojure-paip</h1>


A Clojure implementation of examples from Peter Norvig's classic book "Paradigms of Artificial Intelligence Programming" (PAIP).

## Overview

This project ports selected AI programming techniques from PAIP to Clojure. The original book uses Common Lisp to teach fundamental AI concepts through practical implementations. This repository reimagines those examples using idiomatic Clojure.

### Implemented Chapters

**Chapter 6: Pattern Matching and ELIZA**
- Pattern matching with segment variables
- The ELIZA chatbot - a classic natural language processing demonstration

**Chapter 11: Logic Programming**
- Unification algorithm
- A working Prolog interpreter in Clojure

## Requirements

- A JDK and the Clojure CLI
- Clojure 1.12.8 is pinned in `deps.edn`.

## Getting Started

Clone the repository and start a REPL:

```bash
clj -M:dev
```

### Running ELIZA

Start a plain-text chat with ELIZA. It reads one line at a time and exits at
end of input (Ctrl-D in most Unix terminals):

```bash
clojure -M -m cljpaip.core eliza
```

For a reproducible example:

```console
$ printf 'HELLO!\nWhat about the weather?\n' | clojure -M -m cljpaip.core eliza
How do you do. Please state your problem.
Please go on.
```

You can also call `reply` directly or use the book's interactive EDN forms:

```clojure
(require '[cljpaip.chapter6.eliza :as eliza])
(eliza/reply "I felt hopeful.")
;; => "What other feelings do you have?"

(eliza/eliza)
;; Input: (hello there)
;; Output: (How do you do. Please state your problem.)
```

### Using the Prolog Interpreter

```clojure
(require '[cljpaip.chapter11.prolog :refer [<- ?- clear-db]])

(clear-db)
(<- (parent ada bob))
(<- (parent bob clara))
(<- (grandparent ?x ?z) (parent ?x ?y) (parent ?y ?z))

(?- (grandparent ada ?who))
;; ?who = clara
```

After an answer, enter `;` and press Return to look for another solution,
or enter `.` to stop. `No.` means the search found no further solution.
A bare `?` is an anonymous wildcard: `(?- (parent ada ?))` prints
`Yes` without displaying a binding. Call `(clear-db)` to reset the facts
and rules between examples.

## Running Tests

```bash
clojure -M:dev:test
```

If clj-kondo is installed, run `clj-kondo --lint src test dev` to lint the
Clojure code.

## References

- [Paradigms of Artificial Intelligence Programming](https://github.com/norvig/paip-lisp) by Peter Norvig
- Original source code available on GitHub

## License

This project is provided for educational purposes.
