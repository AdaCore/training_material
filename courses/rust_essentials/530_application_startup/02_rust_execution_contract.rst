=========================
Rust Execution Contract
=========================

-----------------------------
Startup Guarantees for Rust
-----------------------------

**Code relies on a prepared execution environment**

.. image:: rust_essentials/530_startup_guarantees.svg
   :width: 100%
   :align: center

* Application requires

  * A usable, properly aligned stack before first use
  * Static initialization before any use of static values
  * Any additional processor setup defined by the target

.. warning::

  Compiler cannot verify the physical startup state

-------------------------------
Static Initialization in Rust
-------------------------------

.. code:: rust

  static RETRY_LIMIT: u32 = 3;
  static SELF_TEST: bool = false;

* Static initializers are evaluated at compile time

* Assume static items have storage in the linked program

* Compiler assumes static items have their declared initial values

* Startup must establish these values before code relies on them

  * Read-only storage may already contain the required bytes

  * Writable storage may need initialization at startup

.. note::

  Static storage initialization depends on the target and linked memory layout

--------------------------------------
When Startup Guarantees Are Violated
--------------------------------------

* Assume bytes for :rust:`RETRY_LIMIT` encode 7 instead of 3

  * 7 is valid for :rust:`u32` but is not the declared value

  * Compiler may optimize code based on the declared value

* Assume the byte for :rust:`SELF_TEST` is 2

  * 2 is not a valid :rust:`bool` representation

  * Loading that byte as a :rust:`bool` is undefined behavior

* Invalid stack setup can corrupt unrelated memory

.. warning::

  Incorrect startup can invalidate Rust's safety guarantees
