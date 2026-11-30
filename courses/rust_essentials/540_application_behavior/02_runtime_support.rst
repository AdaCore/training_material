==================
Run-Time Support
==================

-----------------------------
What Run-Time Support Means
-----------------------------

**Run-time support covers code and services used during execution**

* Generated code may call memory-copy routines
* Required helper routines must be linked into the program
* :rust:`core` supplies reusable operations and types
* Platform or application code supplies required services
* **Panic:** interrupts normal control flow
* Panic handling needs support in the final program
* Initialized memory does not make every service ready

--------------------------
Three Sources of Support
--------------------------

**Identify the support required by each operation**

.. image:: rust_essentials/540_application_support.svg
   :width: 100%
   :align: center

* Rows classify **responsibilities**, not execution layers
* Failed bounds checks also need panic support

--------------------
Library Boundaries
--------------------

**Each library layer brings different assumptions**

* :rust:`#![no_std]` disables automatic linking of :rust:`std`

  - Automatically imported names come from the :rust:`core` prelude

* :rust:`core` supplies :rust:`Option`, :rust:`Result` and formatting

  - No default output destination

* :rust:`alloc` adds heap-backed types

  - Allocation needs an allocator and storage

* :rust:`std` adds services on supported platforms
* Our examples use :rust:`core` without linking :rust:`std`

-------------------------------
Checking an Index at Run Time
-------------------------------

**Example: a controller selects a speed limit by index**

.. code:: rust

  #![no_std]
  // Allowed speed limits in revolutions per minute
  const LIMITS: [u16; 3] = [10, 20, 30];
  pub fn read_limit_direct(index: usize) -> u16 {
      LIMITS[index]
  }

* Indexing enforces bounds even without :rust:`std`
* :rust:`read_limit_direct(1)` returns :rust:`20`
* :rust:`read_limit_direct(3)` panics before reading an element
* Compiler may omit a check if the index is proven valid

-------------------------------------
Logging Needs an Output Destination
-------------------------------------

**Text output in a** :rust:`no_std` **function fragment**

.. code:: rust

  use core::fmt::{self, Write};
  fn report(output: &mut impl Write) -> fmt::Result {
      output.write_str("application started")
  }

* :rust:`Write` is a trait for writing text to a destination
* Caller supplies a writer, such as a buffer or a device adapter
* :rust:`Ok(())` means the writer accepted the entire text
* :rust:`Err` may follow a partial write
* Delivery beyond the writer is not guaranteed
* :rust:`Write` specifies no execution-time bound
