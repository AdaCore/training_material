=========================
Application Entry Point
=========================

-------------------------------
no_std and no_main Attributes
-------------------------------

**Both attributes are applied at the crate root**

* :rust:`#![no_std]` disables automatic linking with :rust:`std`

  * Uses the :rust:`core` prelude for names in scope by default

  * Does not prevent explicit linkage with :rust:`std`

  * Entry point examples assume no linked :rust:`std`

* :rust:`#![no_main]` controls the generated entry symbol

  * Suppresses generation of the usual ``main`` symbol

  * Does not select a replacement entry function

* Neither attribute supplies bare-metal startup code

* Each attribute serves a separate purpose

----------------------
Entry Point Contract
----------------------

* Assume startup calls an entry function after setup

  * Named :rust:`application_entry` in the following examples

* Application entry, reset and image entry addresses may differ

* Startup caller and entry function must agree on the signature and ABI

  * Application binary interface (ABI)

  * Defines how arguments and return values are passed

  * Caller uses the target's C ABI and passes no arguments

  * :rust:`extern "C"` selects the matching ABI

  * :rust:`application_entry` takes no parameters

* Our startup support has no return handling

  * Entry function must never return normally

  * Other startup contracts may allow a return

----------------------------
Exporting the Entry Symbol
----------------------------

* Rust symbol names normally differ from source names

  * Name mangling encodes information about items

* :rust:`no_mangle` disables the usual name mangling

  * Exports the function under its Rust name

  * Makes ``application_entry`` available to the linker

* :rust:`pub` controls visibility in Rust code

  * Not required for symbol export with :rust:`no_mangle`

* Linker resolution must select the intended function

----------------------------
Safety of Exported Symbols
----------------------------

**Exported symbol names must not conflict**

* :rust:`#[unsafe(no_mangle)]` is an unsafe attribute

  * Reserve ``application_entry`` for this function alone

* Symbol names may conflict across linked inputs

  * Another definition may export the same symbol name

* Two possible consequences of symbol conflicts

  * Linker fails to resolve the conflict

  * Linker resolves a call to the wrong function

    * Calling it with the wrong ABI causes undefined behavior

* Compiler type checks do not establish symbol uniqueness

------------------------------
Declaring the Entry Function
------------------------------

.. code:: rust

  #![no_std]
  #![no_main]

  // SAFETY: 'application_entry' is unique
  #[unsafe(no_mangle)]
  extern "C" fn application_entry() -> ! {
      loop {}
  }

* Assume ``application_entry`` is reserved for this function

* Empty loop illustrates return type :rust:`!` (no normal return)

----------------------------------
Panic Strategy and Panic Handler
----------------------------------

* Compiler panic strategy determines whether panics can unwind

  * Unwinding can run destructors while propagating up the call stack

* Select a panic strategy supported by the target

* Panic handler defines the response to a panic

  * Executables require exactly one panic handler
  * Provided by :rust:`std` when linked
  * Otherwise provided by the application or a dependency
  * :rust:`#[panic_handler]` marks the panic handler
  * :rust:`core::panic::PanicInfo` describes the panic

* Panic behavior must meet the application's requirements

-----------------------------------
From Entry Function to Executable
-----------------------------------

* Add this handler if no dependency provides one

  .. code:: rust

    #[panic_handler]
    fn on_panic(_info: &core::panic::PanicInfo) -> ! {
        loop {}
    }

  * Empty loop illustrates a possible panic response

* Supply target-specific startup and linker configuration

* Entry function and panic handler alone are not bootable
