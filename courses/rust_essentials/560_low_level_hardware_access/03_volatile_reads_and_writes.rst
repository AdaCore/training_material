===========================
Volatile Reads and Writes
===========================

-----------------------------------
Why Ordinary Access Is Not Enough
-----------------------------------

**Hardware can observe accesses independently of Rust values**

* Ordinary accesses may be optimized if behavior is preserved

  - Reads may reuse a previously loaded value
  - Writes may be removed if later overwritten

* Device state may change between two reads of IN

* Other devices may attach side effects to register accesses

  - Reading a status register may acknowledge an event
  - Writing a command register may start an operation

.. note::

  Even an unused read or repeated write may matter to a device

---------------------------------
What Volatile Access Guarantees
---------------------------------

**Volatile operations are externally observable events**

* :rust:`read_volatile` reads a value through :rust:`*const T`
* :rust:`write_volatile` writes a value through :rust:`*mut T`
* Both are unsafe functions from :rust:`core::ptr`

  - Callers must uphold their documented safety conditions
* **Compiler guarantees**

  - Volatile accesses cannot be eliminated
  - Order relative to other externally observable events is preserved

* **Target-dependent properties**

  - Hardware ordering
  - Number and width of hardware transfers

.. note::

  Our target assumes one 32-bit transfer per volatile access

------------------------------------------
Volatile Access Outside Rust Allocations
------------------------------------------

**Volatile APIs support two distinct kinds of access**

* Within a Rust allocation, such as storage for an array

  - Ordinary Rust memory-access rules still apply

* Outside Rust allocations, as with our MMIO registers

  - Target hardware defines the access semantics
  - Ordinary pointer access is not valid for these registers
  - Device effects must not modify Rust allocations

* **Both cases**

  - Accesses require proper alignment
  - Reads must yield initialized values of the requested type
  - Every initialized 32-bit pattern is valid for :rust:`u32`

.. note::

  Our external-access example assumes no hardware faults

---------------------------------
Reading the Same Register Twice
---------------------------------

**Two reads of IN can return different pin levels**

* Separate fragment: SAFETY comments justify both reads

.. code:: rust

  use core::ptr::read_volatile;
  let input = IN_ADDR as *const u32;
  // SAFETY: IN meets external-read requirements
  let first = unsafe { read_volatile(input) };
  // SAFETY: Same requirements hold for the second read
  let second = unsafe { read_volatile(input) };

* Both reads remain even if their results are unused
* PA6 goes high: possible samples are :rust:`0x00`, then :rust:`0x40`
* IN reads have no side effects on this fictional device

---------------------------------
Volatile Is Not Synchronization
---------------------------------

**Preserving an access is not the same as coordinating access**

* Execution context: flow of execution, such as application code
* Interrupts can suspend one context to run another
* **Atomicity:** an operation appears indivisible to other accesses
* **Synchronization:** coordination between execution contexts
* Volatile operations provide neither guarantee in Rust

.. note::

  Device-specific ordering rules still apply

-------------------------------
Contract for One Panel Update
-------------------------------

**Caller upholds the unsafe function contract throughout the call**

.. code:: rust

  use core::ptr::{read_volatile, write_volatile};

  /// # Safety
  /// Mapped external IN and OUT, aligned for 'u32'
  /// Permitted, ordered, non-faulting 32-bit transfers
  /// Initialized 'u32' reads; Rust allocations unaffected
  /// Register semantics and board setup stay valid
  /// No competing OUT writes during the call
  pub unsafe fn refresh_panel() {
      // Body on following slides
  }


--------------------
Reading the Button
--------------------

**Read IN at offset** :rust:`0x00` **and test bit 6**

.. code:: rust

  let input = IN_ADDR as *const u32;
  // SAFETY: Base + 0x00 selects IN
  // Map permits a 32-bit read
  // Caller ensures external mapping and 'u32' alignment
  // Caller ensures a non-faulting 32-bit read,
  // initialized 'u32' and no effects on Rust allocations
  let levels = unsafe { read_volatile(input) };
  let pressed = (levels & BUTTON_MASK) != 0;

* :rust:`levels & BUTTON_MASK` keeps only bit 6
* Nonzero means pressed, otherwise released

-----------------------
Updating Only the LED
-----------------------

**OUT writes replace the complete eight-bit output latch**

* Writing only :rust:`LED_MASK` would clear other output bits

* **Read-modify-write (RMW):** three-step sequence

  - Read the existing OUT value
  - Change bit 5 according to the button sample
  - Write the resulting value back to OUT

.. note::

  OUT can be read without side effects in this example

----------------------------------------
When Is Read-Modify-Write Appropriate?
----------------------------------------

**Read/write permission alone does not justify RMW**

* **Verify the documented register behavior**

  - Reads must not cause unwanted effects
  - Writing back other bits must preserve their state
  - Reserved bits must receive permitted values

* Exclude competing changes to OUT during our update

* **Counterexample:** write-one-to-clear flags

  - Writing 1 clears the flag
  - Writing back a flag read as 1 may clear it unintentionally

* OUT uses replacement semantics instead

-----------------------
Read the Output Latch
-----------------------

**Read OUT at offset** :rust:`0x04` **before modifying bit 5**

.. code:: rust

  let output = OUT_ADDR as *mut u32;
  // SAFETY: Base + 0x04 selects OUT
  // Map permits a 32-bit read
  // Caller ensures external mapping and 'u32' alignment
  // Caller ensures a non-faulting 32-bit read,
  // initialized 'u32' and no effects on Rust allocations
  let current = unsafe { read_volatile(output) };

* :rust:`output` coerces to :rust:`*const u32` for the read
* OUT returns stored output levels, not pin samples
* Reserved bits read as zero

-------------------------
Modify the Output Value
-------------------------

**Set or clear bit 5 in the value read from OUT**

.. code:: rust

  let next = if pressed {
      current | LED_MASK
  } else {
      current & !LED_MASK
  };

* OR sets bit 5: :rust:`0x03` becomes :rust:`0x23`
* AND with inverted mask clears bit 5: :rust:`0x23` becomes :rust:`0x03`
* Other output bits remain unchanged
* Reserved bits stay zero
* This computation does not access the peripheral

------------------------
Write the Output Latch
------------------------

**Write OUT at offset** :rust:`0x04` **with the computed value**

.. code:: rust

  // SAFETY: Base + 0x04 selects OUT
  // Map permits a 32-bit write
  // Caller ensures external mapping and 'u32' alignment
  // Caller ensures a non-faulting 32-bit write
  // with no effects on Rust allocations
  // Previous read and mask keep reserved bits zero
  unsafe { write_volatile(output, next) };

* Preserving other bits requires no competing OUT writes
* PA5 drives the requested LED level
* This completes one call to :rust:`refresh_panel()`

---------------------------
One Complete Panel Update
---------------------------

**Complete body of** :rust:`refresh_panel()` **under the same contract**

.. code:: rust

  let input = IN_ADDR as *const u32;
  // SAFETY: IN read justified as before
  let levels = unsafe { read_volatile(input) };
  let pressed = (levels & BUTTON_MASK) != 0;
  let output = OUT_ADDR as *mut u32;
  // SAFETY: OUT read justified as before
  let current = unsafe { read_volatile(output) };
  let next = if pressed { current | LED_MASK }
             else { current & !LED_MASK };
  // SAFETY: OUT write justified as before
  unsafe { write_volatile(output, next) };

------------------------
Repeated Panel Updates
------------------------

**Sample the button repeatedly after board setup**

.. code:: rust

  /// # Safety
  /// Uphold the 'refresh_panel' contract for every call
  pub unsafe fn run_panel() -> ! {
      // SAFETY: Caller maintains the update contract
      loop { unsafe { refresh_panel() }; }
  }

* :rust:`!` means the function never returns normally
* Each update requests the LED level from a fresh sample
* Changes between samples may be missed

.. warning::

  Never run this loop with the fictional addresses

----------------------------------------
When Read-Modify-Write Loses an Update
----------------------------------------

**Separate volatile accesses do not form an indivisible update**

.. image:: rust_essentials/560_rmw_lost_update.svg
   :width: 90%
   :align: center

* Our update uses the old OUT value when the button is pressed
* Bit 1 is lost despite individually valid transfers
* This violates our assumption of no competing OUT writes
