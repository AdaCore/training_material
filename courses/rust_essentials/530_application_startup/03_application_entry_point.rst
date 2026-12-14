=========================
Application Entry Point
=========================

--------------------
no_std and no_main
--------------------

**Both attributes apply at the crate root**

* :rust:`#![no_std]` disables automatic linking with :rust:`std`

  * Uses the :rust:`core` prelude for names in scope by default

  * Does not prevent explicit linkage with :rust:`std`

  * Our example assumes no crate links :rust:`std`

* :rust:`#![no_main]` controls the generated entry symbol

  * Suppresses generation of the usual ``main`` symbol

  * Does not select a replacement entry function

* Neither attribute supplies bare-metal startup code

* Each attribute serves a separate purpose

----------------------
Entry Point Contract
----------------------

* Assume provided startup calls ``application_entry`` after setup

* Application entry, reset and image entry addresses may differ

* Both sides must agree on the function signature and ABI

  * ABI means application binary interface

  * It includes rules for passing arguments and returning values

  * Caller uses the target's C ABI and passes no arguments

  * :rust:`extern "C"` selects the matching ABI

  * Our entry function takes no parameters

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

* Conflicting symbols may cause a link failure

* A collision can bind a call to the wrong function

  * Calling it with the wrong ABI causes undefined behavior

* Compiler type checks do not establish symbol uniqueness

* This attribute does not declare an unsafe function

------------------------------
Declaring the Entry Function
------------------------------

**Entry excerpt without startup code or panic support**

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

  * Unwinding can exit calls while running cleanup code

  * Select a strategy supported by the target

* Panic handler defines the response to a panic

  * Our executable needs exactly one panic handler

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
