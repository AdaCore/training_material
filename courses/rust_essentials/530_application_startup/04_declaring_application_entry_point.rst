=========================
Application Entry Point
=========================

----------------------
Entry Point Contract
----------------------

**Startup support and application code must agree**

* Startup expects the symbol ``application_entry``

  * Here, the symbol identifies the function to be called

* Startup calls it after stack and static data setup

* **Application Binary Interface (ABI)** defines call rules

  * Argument passing, stack alignment and return conventions

  * :rust:`extern "C"` selects the target's C calling convention

* Our entry function takes no parameters (:rust:`()`)

* Our startup support has no return handling

  * Entry function must never return

* *Other startup contracts* may allow a return

------------------------------
Choosing the Entry Mechanism
------------------------------

**Crate attribute excerpt from our entry point example**

.. code:: rust

  #![no_std]
  #![no_main]

* :rust:`#![no_std]` prevents automatic linking with :rust:`std`

* :rust:`#![no_main]` disables the compiler-generated ``main`` symbol

  * It does not select a replacement entry point

  * It does not provide startup code

* These attributes serve *independent purposes*

* Startup and linker configuration determine the entry path

---------------------------
Matching the Entry Symbol
---------------------------

**Startup must reach the expected function**

* Startup refers to the symbol ``application_entry``

* Compiler-generated symbols may differ from Rust names

* :rust:`no_mangle` exports the function under its Rust name

  * Symbol is exported from the generated object file

* :rust:`pub` controls visibility in Rust code

  * Not required for this symbol export

* Linker resolves the symbol to the function's address

  * At run time, startup calls the function at that address

----------------------------
Safety of Exported Symbols
----------------------------

**Attribute excerpt: exported symbol names must not conflict**

.. code:: rust

  // SAFETY: Symbol reserved for this function
  #[unsafe(no_mangle)]

* This attribute marks a **safety obligation**

  * Verify that the symbol is reserved for this function alone

* Symbol conflicts can direct calls to an incompatible function

  * This can cause **undefined behavior** (no defined outcome)

* Compiler type checks do not establish symbol uniqueness

* This attribute does not declare an unsafe function

------------------------------
Declaring the Entry Function
------------------------------

**Illustrative excerpt: startup and panic support omitted**

.. code:: rust

  #![no_std]
  #![no_main]
  // SAFETY: Symbol reserved for this function
  #[unsafe(no_mangle)]
  extern "C" fn application_entry() -> ! {
      loop {}
  }

* :rust:`extern "C"` selects the agreed calling convention

* :rust:`-> !` expresses the requirement to never return

* Empty loop stands in for application behavior

----------------------------
From Excerpt to Executable
----------------------------

**Declaring the entry function is not enough**

* Select a real target and matching startup support

* Configure linking for its memory layout and entry contract

* Provide a **panic handler**

  * Function called when a panic occurs

* Build the complete program for the selected target

.. note::

  Unsafe attribute syntax requires Rust 1.82 or newer

-------------------
Verifying Startup
-------------------

**Successful linking does not prove correct startup**

* **At build time**

  * Check ABI and signature against the startup contract

  * Check the entry symbol and address in the linked file

* **On the target**

  * Check stack setup before first use

  * Check static initial values before first use

  * Check other required processor state

  * Verify control reaches the expected entry function

-------------------------------
Tracing Startup in Our Example
-------------------------------

**Trace execution from reset to the application entry function**

.. list-table::
  :header-rows: 1
  :widths: 40 60

  * - **Checkpoint**
    - **Expected Condition**
  * - *After SP setup*
    - Initial SP = 2048
  * - After ``.data`` copy
    - :rust:`RETRY_LIMIT` has value 3
  * - After ``.bss`` zero-fill
    - :rust:`RETRY_COUNT` has value 0
  * - *Control transfer*
    - Reaches :rust:`application_entry`

* Inspect memory and processor state before first use

* SP can change during subsequent function calls

* One successful trace does *not* cover every reset path
