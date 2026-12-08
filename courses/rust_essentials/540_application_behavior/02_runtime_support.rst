==========================
Runtime Responsibilities
==========================

--------------------------
Runtime Responsibilities
--------------------------

**Assume the execution environment is ready**

* **Language and compiler**

  - Enforce language rules such as bounds checks
  - May call memory-copy or software arithmetic helpers
  - Required helpers must be available when linking

* **Libraries**

  - :rust:`core` provides types and operations such as :rust:`Result`
  - Required library APIs must be available to the crate

* **Platform and application**

  - Supply services such as diagnostic output
  - Define the required response to failures

--------------------
Who Provides What?
--------------------

*One operation may rely on several sources of support*

.. image:: rust_essentials/540_application_support.svg
   :width: 100%
   :align: center

* Rows classify responsibilities, not execution layers
* A failed bounds check also needs panic support
