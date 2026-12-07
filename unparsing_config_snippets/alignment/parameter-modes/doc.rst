.. _alignment-parameter-modes:

Aligning parameter modes
------------------------

In a multiline parameter list, this snippet gives ``aliased``, ``in``,
and ``out`` their own columns and aligns the type names. A parameter with
an omitted mode leaves the mode columns empty. A column takes up space
only when at least one parameter uses that keyword.

.. rubric:: Input

.. include:: input.ada
   :code: ada

.. rubric:: Output

.. include:: test.out
   :code: ada

A comment between ``in`` and ``out`` can widen the spacing between those
columns for the whole parameter list.

.. rubric:: Configuration

.. include:: snippet.json
   :code: json
