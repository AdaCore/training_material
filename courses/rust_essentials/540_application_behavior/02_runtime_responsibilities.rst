==========================
Runtime Responsibilities
==========================

--------------------------
Runtime Responsibilities
--------------------------

**Assume the execution environment is ready**

* **Language and compiler**

  - Enforce language rules such as bounds checks
  - Required helper routines must be available at link time

    * Compiler may insert calls to memory-copy or arithmetic helpers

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

* **Language and compiler**

  - Bounds checks (e.g. array indexing)
  - Failed bounds checks trigger a panic

* :rust:`core` **library**

  - Provides :rust:`Result` for error returns
  - Provides support for initiating panics

* **Platform and application**

  - Provide services for writing text to a destination

* **Panic handler**

  - Provided by :rust:`std` when linked
  - Otherwise provided by the application or a dependency
