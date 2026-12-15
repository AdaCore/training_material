================================
Panic Diagnostics and Response
================================

----------------------------
Reading the Panic Location
----------------------------

**Reading panic information does not produce output**

.. code:: rust

  use core::panic::PanicInfo;
  fn source_line(info: &PanicInfo) -> Option<u32> {
      match info.location() {
          Some(location) => Some(location.line()),
          None => None,
      }
  }

* :rust:`location()` returns an :rust:`Option` with source location data
* :rust:`source_line` returns :rust:`Some` with the line number or :rust:`None`

-------------------------------------------
Diagnostics Must Not Prevent the Response
-------------------------------------------

* **Assumptions for the diagnostic service**

  - Use a ready output path or return an error
  - Avoid allocation - memory may be unavailable
  - Do not panic again or wait on held resources
  - Bound all diagnostic work and waiting time

* Perform required safety actions first if they cannot wait
* Optional diagnostics must not block the required response
* Required reporting needs a verified failure and timing contract

---------------------------------------
From Panic Information to Diagnostics
---------------------------------------

**Alternative handler attempts diagnostics before looping**

* Assume :rust:`platform::try_report_panic` is provided

  - Signature :rust:`fn(Option<u32>) -> Result<(), core::fmt::Error>`
  - Meets all prior contracts, even on failure

.. code:: rust

  #[panic_handler]
  fn on_panic(info: &PanicInfo) -> ! {
      let _ = platform::try_report_panic(source_line(info));
      loop {}
  }

* If the service returns :rust:`Ok` or :rust:`Err`, the handler loops
* Discarding the result guarantees neither completion nor timing

--------------------------------
Non-Returning Response Options
--------------------------------

* **Infinite loop**

  - :rust:`loop {}` does not return normally
  - It does not request a hardware halt

* **Reset request (alternative handler)**

  - Assume a platform service :rust:`platform::request_reset() -> !`
  - Must reset or enter a defined non-returning fallback

.. code:: rust

  #[panic_handler]
  fn on_panic(_info: &PanicInfo) -> ! {
      platform::request_reset()
  }

* The return type does not guarantee that reset succeeds
* Reset and restart behaviour are target-defined

---------------------
Response Guarantees
---------------------

* **Handler contract versus physical state**

  - The handler has no normal return path
  - Interrupts or peripherals may still be active
  - An external output may retain its last commanded state

* **Platform and application obligations**

  - Define the required physical state and response deadline
  - Ensure services are callable from the panic context
  - Specify reset scope and the deadline for reset or fallback
  - Enforce the deadline and ensure the fallback meets requirements
  - Validate restart policy and response with diagnostics unavailable

.. warning::

  Neither looping nor resetting alone guarantees a safe state
