=========================
Rust Execution Contract
=========================

-----------------------------
Startup Guarantees for Rust
-----------------------------

**Rust code relies on a prepared execution environment**

* Assume target-specific bare-metal startup support is provided

  * It transfers control to the Rust application entry function

* Stack pointer must refer to a usable, aligned stack

  * Setup must precede any code that needs the stack

* Ensure Rust static storage is initialized before entry

  * Any earlier use of static values requires initialization

* Some targets require additional processor setup

* Rely only on documented hardware and startup guarantees

.. warning::

  Rust's compiler cannot verify the physical startup state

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

--------------------------------------
When Startup Guarantees Are Violated
--------------------------------------

**Even safe Rust code relies on valid startup state**

* Assume bytes for :rust:`RETRY_LIMIT` encode 7 instead of 3

  * 7 is valid for :rust:`u32` but is not the declared value

  * Compiler may assume the declared value

* Assume the byte for :rust:`SELF_TEST` is 2

  * 2 is not a valid :rust:`bool` representation

  * Loading that byte as a :rust:`bool` is undefined behavior

* Invalid stack setup can corrupt unrelated memory

.. warning::

  Incorrect startup can invalidate Rust's safety guarantees
