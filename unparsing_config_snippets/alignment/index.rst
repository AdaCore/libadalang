Customizing alignment
=====================

To use an alignment snippet, save it as a JSON file and pass it to
|GNATformat| with ``--override-layout``. For example, if you save the
parameter mode snippet as ``parameter_modes.json``, run

.. code-block:: sh

   gnatformat -P prj.gpr --override-layout parameter_modes.json
