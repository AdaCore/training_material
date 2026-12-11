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

* Requires stack setup before any use of the stack

* Requires static initialization before any use of static values

* Must rely only on documented hardware and startup guarantees

.. warning::

  Compiler cannot verify the physical startup state

-------------------------------
Static Initialization in Rust
-------------------------------

.. code:: rust

  static RETRY_LIMIT: u32 = 3;
  static SELF_TEST: bool = false;

* Static initializers are evaluated at compile time

* Assume both static items have storage in the linked program

* Rust code assumes the declared initial values are available

* Startup must establish these values before code relies on them

  * Read-only storage may already contain the required bytes

  * Writable storage may need initialization at startup

* Rust does not prescribe ``.data`` or ``.bss`` placement

  * Startup must account for the actual linked memory layout

--------------------------------------
When Startup Guarantees Are Violated
--------------------------------------

**Even safe Rust code relies on valid startup state**

* Assume bytes for :rust:`RETRY_LIMIT` encode 7 instead of 3

  * 7 is valid for :rust:`u32` but is not the declared value

  * Compiler may optimize code based on the declared value

* Assume the byte for :rust:`SELF_TEST` is 2

  * 2 is not a valid :rust:`bool` representation

  * Loading that byte as a :rust:`bool` is undefined behavior

* Invalid stack setup can corrupt unrelated memory

.. warning::

  Incorrect startup can invalidate Rust's safety guarantees
