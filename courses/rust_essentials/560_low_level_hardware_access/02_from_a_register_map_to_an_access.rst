==================================
From a Register Map to an Access
==================================

---------------------
GPIO Pins and Ports
---------------------

**GPIO stands for general-purpose input/output**

* **Pin:** physical connection used to read or drive a signal
* Digital signals have two logic levels: low and high
* **GPIO pin modes**

  - Input: sample the level on the pin
  - Output: drive the requested level on the pin

* **Port:** group of GPIO pins

---------------------
Front Panel Example
---------------------

**Fictional board goal: update the LED from each button sample**

* LED: light-emitting diode

* PA6 and PA5: pins 6 and 5 on port A

* Both signals are active high (high means pressed or on)

.. image:: rust_essentials/560_front_panel_register_access.svg
   :width: 96%
   :align: center

-------------------
Memory-Mapped I/O
-------------------

**Hardware registers expose device state or control to software**

* Peripheral: hardware unit providing a specific function

* RAM: random-access memory

* Memory mapping determines what an address selects

* Memory-mapped input/output (MMIO) assigns addresses to registers

.. image:: rust_essentials/560_mmio_address_space.svg
   :width: 96%
   :align: center

----------------------
Example Register Map
----------------------

**GPIOA (port A) has base address** :rust:`0x4000_1000`

.. list-table::
  :header-rows: 1
  :widths: 20 20 25 35

  * - **Register**
    - **Offset**
    - **Access Width**
    - **Permission**
  * - :rust:`IN`
    - :rust:`0x00`
    - 32 bits
    - Read only
  * - :rust:`OUT`
    - :rust:`0x04`
    - 32 bits
    - Read/write

* Offsets are measured in bytes from the base address
* Each read or write requires one 32-bit transfer
* Both register addresses must be multiples of four (alignment)

.. warning::

  Never use these fictional addresses on a real target

----------------------------
Example Register Semantics
----------------------------

**Bit 0 is the least significant bit**

.. list-table::
  :header-rows: 1
  :widths: 17 17 66

  * - **Register**
    - **Bits**
    - **Meaning**
  * - :rust:`IN`
    - 7:0
    - Sampled pin levels (bit 6: button)
  * - :rust:`OUT`
    - 7:0
    - Output latch (bit 5: LED)
  * - Both
    - 31:8
    - Reserved; read as zero, write zero to OUT

* Output latch: storage holding requested output levels
* IN and OUT reads have no side effects here
* OUT writes replace all eight stored output levels
* Only pins in output mode drive their stored levels

--------------------------------
Before Accessing the Registers
--------------------------------

**Board setup must establish and maintain these conditions**

* **Peripheral setup**

  - GPIOA is powered
  - GPIOA clock is enabled

* **Pin configuration**

  - PA6 is an input with a defined idle-low level
  - PA5 is an output

* Setup remains valid throughout the update
* No other code or device writes OUT during the update

.. note::

  Pin setup and clock configuration are outside this module

----------------------
Platform Assumptions
----------------------

**Our target must satisfy these conditions**

* **Addresses**

  - Fit in :rust:`usize` (pointer-sized unsigned integer)
  - Outside Rust allocations (e.g. array storage)
  - Meet :rust:`u32` alignment requirements

* **Hardware transfers** (read or write transactions)

  - One permitted 32-bit transfer per access
  - No hardware faults
  - Reads yield initialized 32-bit values
  - No effects on Rust-allocated memory
  - Device observes accesses in program order

------------------------------
Computing Register Addresses
------------------------------

**Use the base address and documented byte offsets**

.. code:: rust

  #![no_std]

  const GPIOA_BASE: usize = 0x4000_1000;
  const IN_ADDR: usize = GPIOA_BASE + 0x00;
  const OUT_ADDR: usize = GPIOA_BASE + 0x04;

* :rust:`IN_ADDR` is :rust:`0x4000_1000`

* :rust:`OUT_ADDR` is :rust:`0x4000_1004`

* Both addresses are multiples of four

* :rust:`#![no_std]` disables automatic linkage to :rust:`std`
* :rust:`core` provides fundamental APIs without :rust:`std`

---------------------------
Selecting Bits With Masks
---------------------------

**Bit masks select individual bits in a register value**

.. code:: rust

  const BUTTON_MASK: u32 = 1 << 6; // 0x40
  const LED_MASK: u32 = 1 << 5;    // 0x20

* :rust:`<<` shifts the value left by a number of bit positions

* :rust:`&` (bitwise AND) keeps bits set in both operands

* :rust:`|` (bitwise OR) sets bits set in either operand

* :rust:`!` (bitwise NOT) inverts each bit of an integer

* Masks use :rust:`u32`, matching the register width

------------------------
Testing the Button Bit
------------------------

**Only bit 6 determines whether the button is pressed**

.. image:: rust_essentials/560_button_bit_mask.svg
   :width: 90%
   :align: center

* :rust:`(levels & BUTTON_MASK) != 0` evaluates to :rust:`true`
* With :rust:`0x01` instead, the expression evaluates to :rust:`false`

.. note::

  Only the eight low bits of each :rust:`u32` value are shown

-----------------------------
From Address to Raw Pointer
-----------------------------

**Raw pointers hold register addresses without creating references**

.. code:: rust

  // Raw pointers for the following example
  let input = IN_ADDR as *const u32;
  let output = OUT_ADDR as *mut u32;

* :rust:`*const u32` for read access to IN

* :rust:`*mut u32` for read/write access to OUT

* Casting an address to a raw pointer is safe
* Register accesses here are unsafe operations
* Use an unsafe block and uphold the access conditions

.. warning::

  Pointer creation does not establish access permission
