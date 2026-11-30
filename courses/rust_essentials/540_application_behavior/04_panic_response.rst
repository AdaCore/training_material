========================
From Panic to Response
========================

------------------------------------
Strategy and Response Are Separate
------------------------------------

**Build strategy and handler response are separate choices**

* **Strategy** determines supported panic behaviour at build time
* **Unwinding** leaves call frames and runs cleanup
* :rust:`abort` excludes unwinding across Rust call frames
* :rust:`no_std` does not select a panic strategy
* We choose :rust:`abort` to avoid stack-unwinding support
* With :rust:`std`, the abort handler terminates the process
* Ordinary panics in our bare-metal model invoke our handler
* **Response** is the behaviour implemented by that handler

----------------------------
Selecting the Panic Strategy
----------------------------

**Configure the application build for no stack unwinding**

.. code:: toml

  # Cargo.toml (standalone application package)
  [profile.dev]
  panic = "abort"

  [profile.release]
  panic = "abort"

* ``cargo build`` normally uses the dev profile
* ``cargo build --release`` uses the release profile
* Target and linked crates must support the chosen strategy
* This setting does not define the handler or request a reset

------------------------------
From Failed Check to Handler
------------------------------

**Selected model: no stack unwinding on panic**

.. image:: rust_essentials/540_panic_response_paths.svg
   :width: 92%
   :align: center

* Hardware may reject a memory access and raise a fault
* Such faults may need handlers outside the Rust panic path

-----------------------------
Registering a Panic Handler
-----------------------------

**Application fragment inside a** :rust:`no_std` **crate**

.. code:: rust

  use core::panic::PanicInfo;
  #[panic_handler]
  fn on_panic(_info: &PanicInfo) -> ! {
      loop {}
  }

* :rust:`#[panic_handler]` identifies the panic handler function
* :rust:`PanicInfo` gives access to diagnostic data
* :rust:`!` means this function never returns normally
* Final program's dependency graph needs exactly one handler
* Reusable libraries can leave the choice to the application

----------------------------
Application Entry Contract
----------------------------

**Our executable uses a platform-defined entry function**

* Platform prepares the execution environment
* Crate root uses :rust:`#![no_std]` and :rust:`#![no_main]`

  - :rust:`#![no_main]` suppresses the generated :rust:`main` symbol

* :rust:`extern "C"` selects the target C calling convention

  - Caller and callee must agree on how calls are made

* :rust:`no_mangle` exports the function under its declared name

  - Rust visibility (:rust:`pub`) is not needed for this export
  - For this unsafe attribute, ensure no symbol collision

* Assume the platform reserves :rust:`application_entry` for this function

----------------------------------
Connecting Entry and Panic Handler
----------------------------------

**Integration sketch: target startup and linking omitted**

.. code:: rust

  #[unsafe(no_mangle)] // SAFETY: Unique reserved symbol
  extern "C" fn application_entry() -> ! {
      let _limit = read_limit_direct(3);
      loop {} // Not reached
  }
  #[panic_handler] // Recall the existing handler
  fn on_panic(_info: &PanicInfo) -> ! { loop {} }

* Platform calls this function using the agreed convention
* Reuse the lookup, :rust:`PanicInfo` import and earlier handler
* Index 3 panics: the handler runs instead of the entry loop

-----------------------------------
PanicInfo Carries Diagnostic Data
-----------------------------------

**Diagnostic information is separate from output**

.. code:: rust

  // 'PanicInfo' imported earlier
  fn source_line(info: &PanicInfo) -> Option<u32> {
      match info.location() {
          Some(location) => Some(location.line()),
          None => None,
      }
  }

* :rust:`location()` allows for missing location information
* :rust:`message()` exposes the message for formatting
* Reading diagnostic data does not send any output

-----------------------------------
Stop Loop Has a Limited Guarantee
-----------------------------------

**Looping stops normal progress in this context**

.. code:: rust

  fn stop_here() -> ! { loop {} }

* :rust:`loop {}` does not request a hardware halt
* **Interrupts:** events that can transfer control to handlers

  - Enabled interrupt handlers may still run

* Peripherals (e.g. hardware timers) can keep running
* **Watchdog:** timer that can reset the system on expiry
* Other code may refresh the watchdog to postpone expiry

.. warning::

  Stopping progress does not establish a safe system state

---------------------------------
Reset Needs a Platform Contract
---------------------------------

**Reset is a service the platform must supply**

* Specify reset scope and a deadline for reset or fallback
* Platform must enforce that deadline
* If reset fails, enter a defined non-returning fallback

  - Example: stop loop if outputs remain in a safe state

* Service must be callable from the panic context

  - Do not wait for resources held by interrupted code

* External devices may retain their state
* Persistent fault causes may recur after restart

-----------------------------------
Requesting Reset from the Handler
-----------------------------------

**Alternative handler (platform implementation omitted)**

.. code:: rust

  use core::panic::PanicInfo;
  #[panic_handler]
  fn on_panic(_info: &PanicInfo) -> ! {
      platform::request_reset()
  }

* Use instead of the stop-loop handler
* :rust:`request_reset() -> !` never returns normally
* Never returning does not guarantee a reset
* On success, our target prepares execution and calls the entry again
* Current call never resumes after that reset

----------------------------
Cleanup and External State
----------------------------

**This panic path does not unwind the interrupted stack**

* Live values in abandoned frames are not dropped by the panic
* Normal scope exit in the handler still runs required destructors
* Handler must not depend on interrupted work completing
* Physical outputs may keep their last commanded state
* Required safe states need an explicit system response

------------------------------------
Keep Panic Diagnostics Predictable
------------------------------------

**Diagnostics must not prevent the chosen response**

* Use an output path that is already ready
* Avoid allocation: memory may be unavailable
* Avoid operations that may panic

  - Another panic may prevent the chosen response

* Avoid waiting for resources held by interrupted code
* Bound diagnostic work and waiting time
* Perform required safety action first if it cannot wait
* Do not delay the response if output is unavailable or fails

---------------------------------------
From Panic Information to Diagnostics
---------------------------------------

**Alternative handler: diagnostics before a stop loop**

.. code:: rust

  #[panic_handler]
  fn on_panic(info: &PanicInfo) -> ! {
      let _ = platform::try_report_panic(source_line(info));
      stop_here()
  }

* Omitted service: try a ready :rust:`Write`; :rust:`Err` if unavailable
* Report e.g. ``panic at line 42``, or ``panic`` if unknown
* Return :rust:`fmt::Result` within a bound even on failure
* :rust:`Write` alone does not guarantee this bound
* Either result reaches :rust:`stop_here()`; delay must be acceptable

-----------------------------
Panic While Driving a Motor
-----------------------------

**Example requirement: disable motor drive by a deadline**

* Our controller panics during an internal speed-limit lookup
* Assume the external motor drive is enabled

  - It retains its enable command until explicitly disabled

* Stop loop sends no disable command
* Processor-only reset does not disable this drive
* Platform response must disable it by the deadline
* Motor may coast even when the drive is disabled
* Restart must not re-enable the drive prematurely

----------------------------------
Choosing an Application Response
----------------------------------

**Choose using system requirements and available services**

.. list-table::
  :header-rows: 1
  :widths: 24 36 40

  * - **Response**
    - **Immediate Effect**
    - **Platform Questions**
  * - *Stop loop*
    - No normal progress
    - Interrupts and outputs
  * - *Reset request*
    - Attempt to restart
    - Reset scope and timing

* Define the required physical state on failure
* Check the response with diagnostics unavailable
* Validate the complete response on the actual target
