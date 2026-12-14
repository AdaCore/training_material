===============================
Panic Strategies and Handlers
===============================

------------------
Panic Strategies
------------------

* **Unwind**

  - A panic may unwind the stack and run destructors
  - Requires unwinding support on the target

* **Abort**

  - No stack unwinding on panic
  - Does not define an application-specific response

* :rust:`std`'s abort handler terminates the process
* Bare-metal handler examples assume the abort strategy

------------------------------
Selecting the Panic Strategy
------------------------------

**Set the strategy in the package or workspace root manifest**

.. code:: toml

  # Cargo.toml
  [profile.dev]
  panic = "abort"

  [profile.release]
  panic = "abort"

* ``cargo build`` normally uses the **dev** profile
* ``cargo build --release`` uses the **release** profile
* Target and linked crates must support the strategy
* This setting does not define the handler

------------------------------
Why Provide a Panic Handler?
------------------------------

* **Crate configuration with** :rust:`#![no_std]`

  - Selects the :rust:`core` prelude
  - Disables automatic linking of :rust:`std` in that crate
  - Does not forbid linking :rust:`std`
  - Does not choose a panic strategy

* **Final executable without** :rust:`std`

  - Needs exactly one panic handler, possibly from a dependency
  - Reusable libraries can leave this choice to the application

.. note::

  Handler examples assume abort and no linked :rust:`std`

-----------------------------
Registering a Panic Handler
-----------------------------

**Crate-root fragment (entry point and linking omitted)**

.. code:: rust

  #![no_std]
  use core::panic::PanicInfo;

  #[panic_handler]
  fn on_panic(_info: &PanicInfo) -> ! { loop {} }

* :rust:`#[panic_handler]` requires :rust:`fn(&PanicInfo) -> !`
* :rust:`PanicInfo` carries diagnostic data borrowed by the handler

.. note::

  Return type :rust:`!` means the function never returns normally

------------------------------
From Failed Check to Handler
------------------------------

**Trace** :rust:`read_limit_direct(3)` **without unwinding**

.. image:: rust_essentials/540_panic_response_paths.svg
   :width: 100%
   :align: center

* A hardware fault need not enter the Rust panic path

.. note::

  Neither handler returns normally to the code that panicked

---------------------------
Cleanup Without Unwinding
---------------------------

.. code:: rust

  struct Cleanup<'a>(&'a mut bool);
  impl<'a> Drop for Cleanup<'a> {
      fn drop(&mut self) { *self.0 = true; }
  }
  fn work(fail: bool, cleaned: &mut bool) {
      let _cleanup = Cleanup(cleaned);
      if fail { panic!("failed"); }
  }

* Normal scope exit calls :rust:`Drop::drop` and sets the flag to :rust:`true`
* With abort, a panic skips this drop and never returns normally
* Normal scope exit in the handler can still drop values
