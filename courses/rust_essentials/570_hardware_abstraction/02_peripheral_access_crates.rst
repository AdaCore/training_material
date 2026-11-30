==========================
Peripheral Access Crates
==========================

----------------------
Fictional Register Map
----------------------

**Fictional GPIOA (port A) exposes two 32-bit registers**

.. list-table::
  :header-rows: 1
  :widths: 20 35 45

  * - **Register**
    - **Address**
    - **Access and Purpose**
  * - :rust:`IN`
    - :rust:`0x4000_1000`
    - Read sampled levels
  * - :rust:`OUT`
    - :rust:`0x4000_1004`
    - Read/write stored levels

* Both registers require aligned 32-bit accesses
* Bits 7:0 correspond to pins 7:0
* Bits 31:8 are reserved: read as zero, write zero
* OUT writes replace all eight stored output levels

.. warning::

  Never use these fictional addresses on a real target

----------------------------
Reading the Input Register
----------------------------

**Direct access requires a register address and a bit mask**

.. code:: rust

  const IN_ADDR: usize = 0x4000_1000;
  const BUTTON_MASK: u32 = 1 << 6;
  let input = IN_ADDR as *const u32;
  // SAFETY: Assumptions below hold on this target
  let levels = unsafe { core::ptr::read_volatile(input) };
  let high = (levels & BUTTON_MASK) != 0; // PA6 level

* Compiler must not eliminate the volatile read
* Assume GPIOA is enabled and PA6 remains in input mode
* Assume an aligned device address outside Rust allocations
* Assume a non-faulting 32-bit read with no Rust memory effects

------------------------------------
What Is a Peripheral Access Crate?
------------------------------------

**Peripheral access crate (PAC): device-specific register API**

* Peripheral: hardware unit, such as a GPIO port
* Peripheral handle: Rust value granting access to a peripheral
* PAC names registers and fields
* PAC maps operations to device addresses and access widths
* Register API can enforce read-only access
* PACs can be generated from device descriptions
* Safe APIs must uphold their internal safety obligations

.. note::

  Rust safety does not guarantee correct device operation

---------------------------
Reading PA6 Through a PAC
---------------------------

**Given** :rust:`gpioa`**, a handle to the GPIOA registers**

.. code:: rust

  // Fictional PAC API
  let snapshot = gpioa.input().read();
  let high = snapshot.pin6().bit_is_set();

* Named register fields replace addresses and masks
* :rust:`input()` selects the register at :rust:`0x4000_1000`
* :rust:`read()` reads the register once into a value
* :rust:`pin6()` selects bit 6 of that value
* :rust:`bit_is_set()` tests whether that bit is 1
* Caller must know the required register access sequence
* Board wiring determines the meaning of the sampled level
