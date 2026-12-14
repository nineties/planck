Planck
======

.. image:: https://github.com/nineties/planck/actions/workflows/runtests.yaml/badge.svg?branch=main
   :target: https://github.com/nineties/planck/actions/workflows/runtests.yaml
   :alt: runtests

Planck is a programming language for symbolic processing and language processing.

* Metaprogramming with few limits: a program can extend the language itself.
* Partial functions, their fusion, and pattern matching are at its core.
* It continues the `hex-to-compiler <https://github.com/nineties/hex-to-compiler>`_
  project. It starts from hand-written machine code and is built without any
  other language implementation.

Benchmarks and their results for each release are in ``bench/``.

Records
-------

``record`` adds field readers to an M-expression. Write the name on the same
line as ``record``, with no space between the name and ``{``. From
``planck/examples/calc.pk``:

.. code-block:: text

   record Token{kind, value, pos}

   toks.push(Token{'op, string::char(c), i})

   at(kind, v) := Token::kind(peek()) == kind and Token::value(peek()) == v

``Token{...}`` makes a token and ``Token::kind(t)`` reads its field.
Equality, printing and ``match`` work on it as on any M-expression.
