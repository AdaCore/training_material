================
Portable Drivers
================

------------------
Why Common Traits?
------------------

**Reuse panel behavior without depending on one HAL**

* :rust:`embedded-hal` 1.0.0 defines common synchronous operations
* Digital pin traits: :rust:`InputPin` (read), :rust:`OutputPin` (drive)
* HAL types implement these traits for their hardware

.. list-table::
  :header-rows: 1
  :widths: 45 55

  * - **Concrete HAL Type**
    - **Generic Parameter and Bound**
  * - :rust:`Pa6Input`
    - :rust:`Button: InputPin`
  * - :rust:`Pa5Output`
    - :rust:`Led: OutputPin`

* Any compatible pin types can satisfy the same bounds
* Trait contracts are not an extra run-time layer

------------------------
Selecting the Dependency
------------------------

**Our driver is a library that does not require** :rust:`std`

.. code:: toml

  [dependencies]
  embedded-hal = "=1.0.0"

.. code:: rust

  #![no_std]
  use embedded_hal::digital::{InputPin, OutputPin};
  use embedded_hal::digital::{ErrorType, ErrorKind};

* Cargo package: :rust:`embedded-hal`; crate path: :rust:`embedded_hal`
* :rust:`#![no_std]` omits the automatic standard library linkage
* Common traits hide target-specific register layouts
* Companion Cargo example includes host tests using real traits

----------------------------
Digital Pin Trait Signatures
----------------------------

**Required methods of the digital pin traits (1.0.0 excerpts)**

.. code:: rust

  pub trait InputPin: ErrorType {
      fn is_high(&mut self) -> Result<bool, Self::Error>;
      fn is_low(&mut self) -> Result<bool, Self::Error>;
  }
  pub trait OutputPin: ErrorType {
      fn set_low(&mut self) -> Result<(), Self::Error>;
      fn set_high(&mut self) -> Result<(), Self::Error>;
  }

* Input tests a level; output returns :rust:`Ok(())` on success
* Exclusive borrowing permits changes to driver state

-----------------------
Choosing the Error Type
-----------------------

**Each pin implementation chooses its associated error type**

.. code:: rust

  // Declaration from embedded-hal 1.0.0
  pub trait ErrorType {
      type Error: Error;
  }

* Both pin traits require :rust:`ErrorType`
* :rust:`Self::Error` denotes the implementing pin type's error type
* Digital :rust:`Error` trait defines :rust:`kind()` returning :rust:`ErrorKind`
* :rust:`ErrorKind::Other` is a general error category
* Button and LED may use different error types

-------------------------
Representing Panel Errors
-------------------------

**Keep the source of a failure and its original error value**

.. code:: rust

  #[derive(Debug, PartialEq)]
  pub enum PanelError<ReadError, WriteError> {
      Read(ReadError),
      Write(WriteError),
  }

* :rust:`Read` wraps an error from sampling the button
* :rust:`Write` wraps an error from driving the LED
* Generic parameters allow different error types
* :rust:`map_err` converts the error without changing a success
* Derives support test comparisons and diagnostic formatting

---------------------
Portable Panel Driver
---------------------

**Driver borrows pins for one update using common traits**

.. code:: rust

  pub fn refresh<Button: InputPin, Led: OutputPin>(
      button: &mut Button, led: &mut Led,
      active_low: bool,
  ) -> Result<(), PanelError<Button::Error, Led::Error>> {
      let high = button.is_high().map_err(PanelError::Read)?;
      let pressed = high != active_low;
      let result = if pressed { led.set_high() }
                   else { led.set_low() };
      result.map_err(PanelError::Write)
  }

* Return type uses the associated error type of each pin

----------------------------------
Representing Infallible Operations
----------------------------------

:rust:`Infallible` **is an enum with no variants**

.. code:: rust

  use core::convert::Infallible;

  impl ErrorType for Pa6Input { type Error = Infallible; }
  impl ErrorType for Pa5Output { type Error = Infallible; }

* Both :rust:`Button::Error` and :rust:`Led::Error` are :rust:`Infallible`
* Return type of :rust:`refresh` for PA6 and PA5:

  - :rust:`Result<(), PanelError<Infallible, Infallible>>`

* Neither :rust:`Read` nor :rust:`Write` can be constructed
* Fictional HAL assumes valid setup and non-faulting access

.. note::

  Infallible does not rule out panics or hardware faults

---------------------
Implementing InputPin
---------------------

**Fictional HAL adapts its input operation to the trait**

.. code:: rust

  impl InputPin for Pa6Input {
      fn is_high(&mut self) -> Result<bool, Self::Error> {
          Ok(self.sample_high())
      }
      fn is_low(&mut self) -> Result<bool, Self::Error> {
          Ok(!self.sample_high())
      }
  }

* :rust:`sample_high()` only needs a shared borrow
* Each predicate samples PA6 once and wraps its result

----------------------
Implementing OutputPin
----------------------

**HAL adapts the OUT update in** :rust:`set_level` **to** :rust:`Ok(())`

.. code:: rust

  impl OutputPin for Pa5Output {
      fn set_high(&mut self) -> Result<(), Self::Error> {
          self.set_level(true);
          Ok(())
      }
      fn set_low(&mut self) -> Result<(), Self::Error> {
          self.set_level(false);
          Ok(())
      }
  }

--------------------------------
Supplying Hardware to the Driver
--------------------------------

**Fictional** :rust:`board::setup_panel()` **returns configured pins**

:rust:`Result<(Pa6Input, Pa5Output), SetupError>`

* :rust:`SetupError`: board-specific error type (definition omitted)

.. code:: rust

  // Application excerpt; helper definitions omitted
  let (mut button, mut led) = match board::setup_panel() {
      Ok(pins) => pins,
      Err(error) => { report_setup(error); return; }
  };

* Setup enables GPIOA, sets modes and ensures a PA6 idle level

-----------------------
Repeating Panel Updates
-----------------------

**Application polls the configured pins from setup**

.. code:: rust

  loop {
      let result = refresh(&mut button, &mut led, false);
      if let Err(error) = result {
          report_update(error); // Reporting omitted
          break;
      }
  }

* Each call samples once before attempting the output
* Error branch is unreachable with our infallible pins
* Stopping updates does not establish a safe state

-------------------
Simulated Input Pin
-------------------

**Simulated input returns the level test without hardware access**

.. code:: rust

  struct SimButton { high: bool }
  impl ErrorType for SimButton { type Error = Infallible; }
  impl InputPin for SimButton {
      fn is_high(&mut self) -> Result<bool, Self::Error> {
          Ok(self.high)
      }
      fn is_low(&mut self) -> Result<bool, Self::Error> {
          Ok(!self.high)
      }
  }


--------------------
Simulated Output Pin
--------------------

**Output field records the command, not physical feedback**

.. code:: rust

  struct SimLed { high: bool }
  impl ErrorType for SimLed { type Error = Infallible; }
  impl OutputPin for SimLed {
      fn set_high(&mut self) -> Result<(), Self::Error> {
          self.high = true; Ok(())
      }
      fn set_low(&mut self) -> Result<(), Self::Error> {
          self.high = false; Ok(())
      }
  }


-----------------------
Reusing the Same Driver
-----------------------

**Change the pin types first, then change only the polarity**

* :rust:`assert_eq!` checks equality; :rust:`assert!` checks a condition

.. code:: rust

  // Excerpt from the companion test body
  let mut button = SimButton { high: true };
  let mut led = SimLed { high: false };
  assert_eq!(refresh(&mut button, &mut led, false), Ok(()));
  assert!(led.high);
  assert_eq!(refresh(&mut button, &mut led, true), Ok(()));
  assert!(!led.high);

* First call retains the target's active-high convention
* Second call interprets the same high sample as released

-------------------
What Can Be Reused?
-------------------

**Concrete pin types select implementations at compile time**

.. image:: rust_essentials/570_portable_panel_backends.svg
   :width: 95%
   :align: center


------------------------
Simulating a Failed Read
------------------------

**Both input predicates return an error instead of a level**

.. code:: rust

  struct FailedButton;
  impl ErrorType for FailedButton { type Error = ErrorKind; }
  impl InputPin for FailedButton {
      fn is_high(&mut self) -> Result<bool, Self::Error> {
          Err(ErrorKind::Other)
      }
      fn is_low(&mut self) -> Result<bool, Self::Error> {
          Err(ErrorKind::Other)
      }
  }

-------------------------
Simulating a Failed Write
-------------------------

:rust:`FailedLed` **records each attempted output operation**

.. code:: rust

  struct FailedLed { attempted: bool }
  impl ErrorType for FailedLed { type Error = ErrorKind; }
  impl OutputPin for FailedLed {
      fn set_high(&mut self) -> Result<(), Self::Error> {
          self.attempted = true; Err(ErrorKind::Other)
      }
      fn set_low(&mut self) -> Result<(), Self::Error> {
          self.attempted = true; Err(ErrorKind::Other)
      }
  }

-------------------
When the Read Fails
-------------------

**A failed button read prevents any output operation**

.. code:: rust

  // Body of read_error_skips_output test
  let mut button = FailedButton;
  let mut led = FailedLed { attempted: false };
  assert_eq!(refresh(&mut button, &mut led, false),
             Err(PanelError::Read(ErrorKind::Other)));
  assert!(!led.attempted);

* :rust:`button.is_high()` returns an error from :rust:`FailedButton`
* :rust:`map_err` wraps the error; :rust:`?` returns before any output call
* :rust:`attempted` stays false: neither output method was called

--------------------
When the Write Fails
--------------------

**A successful read can be followed by a failed output call**

.. code:: rust

  // Body of write_error_is_returned test
  let mut button = SimButton { high: true };
  let mut led = FailedLed { attempted: false };
  assert_eq!(refresh(&mut button, &mut led, false),
             Err(PanelError::Write(ErrorKind::Other)));
  assert!(led.attempted);

* High sample selects :rust:`set_high()`; :rust:`map_err` wraps the error
* :rust:`attempted` is true: the output method was called
* No retry or rollback; physical LED state remains unconfirmed

------------------------------
What Still Needs Verification?
------------------------------

**Portability of source code is not portability of guarantees**

* Verify that each handle preserves its physical pin mapping
* Verify pin modes against the board wiring
* Verify signal polarity against the board wiring
* Active-low LEDs need an additional polarity mapping
* Verify the HAL's access, timing and error behavior
* On failure, choose the response required by the system
* Even a successful output call is not physical LED feedback
* Prevent conflicts from duplicate handles or concurrency

.. warning::

  Trait bounds alone do not establish pin identity or mode
