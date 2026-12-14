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

Symbolic math
-------------

``import math`` adds the block ``math{| e |}``. Its value is the term ``e``
as an M-expression (``Add{a, b}``, ``Mul{a, b}``, ``Pow{a, b}``, ``Dot{a, b}``
and so on). Names in the block are symbols, decimals are exact rationals, and
``!c`` puts the value of the planck expression ``c`` in the term. The block
reads the math characters ``·`` ``×`` ``√`` ``²`` and ``|v|``, ``[a, b]`` for
a vector, ``3x`` for ``3 * x``, and ``a_ -> ...`` for a rule.

``math::simplify``, ``math::expand``, ``math::collect``, ``math::subst``,
``math::diff``, ``math::rule`` and ``math::rewrite`` work on terms.
``math::show`` writes a term with the same characters, and the block reads
that text back as the same term. From ``planck/examples/sphere_math.pk``,
the intersection of the ray ``s + t d`` with a sphere of radius ``r``:

.. code-block:: text

   s := math{| [sx, sy, sz] |}
   d := math{| [dx, dy, dz] |}
   f := math::expand(math{| (!s + t * !d)·(!s + t * !d) - r² |})
   b := math::expand(math::subst(math::diff(f, 't), 't, 0))
   c := math::subst(f, 't, 0)
   half_b := math::expand(math{| !b / 2 |})
   disc := math{| !half_b² - !c |}
   print(f"(b/2)² - c = {math::show(disc)}")

prints

.. code-block:: text

   (b/2)² - c = (dx * sx + dy * sy + dz * sz)² - (-r² + sx² + sy² + sz²)
