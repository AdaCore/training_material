================================
Justifying the Unsafe Boundary
================================

-------------------------------
Justify Each Unsafe Operation
-------------------------------

**Three sources of evidence justify each access**

* **Code**

  - Base plus offset selects the specified register
  - Addresses are multiples of four
  - Masks preserve reserved zero bits when writing OUT

* **Register map**

  - Specifies permitted transfers and their width
  - Defines the meaning of returned and written values

* **Platform and caller contract**

  - Establishes external mapping and Rust type alignment
  - Guarantees non-faulting transfers of the required width
  - Guarantees initialized reads
  - Excludes device effects on Rust-allocated memory

-----------------------------------
Rust Safety and Hardware Protocol
-----------------------------------

**Rust safety does not guarantee correct device behavior**

* **Rust safety for external volatile accesses**

  - Well-defined access on the target hardware
  - Proper alignment for the Rust type
  - Initialized read values of the requested type
  - Device effects must not modify Rust allocations

* **Additional requirements for our panel update**

  - Permitted register operations of the required width
  - Correct pin modes and signal polarity
  - No competing OUT writes during the update

.. warning::

  Device rules may also be necessary for Rust safety

---------------------------------------
From Compilation to Target Validation
---------------------------------------

**Compilation cannot validate a fictional register map**

* **Compilation** as a :rust:`#![no_std]` library

  - Checks Rust types and unsafe contexts

* **Target validation**

  - Verify the actual register map
  - Verify the board setup
  - Inspect generated code against transfer requirements
  - Verify peripheral behavior on the board

.. warning::

  Never execute this example using the fictional addresses

--------------------------------------------
Responsibilities of Direct Register Access
--------------------------------------------

**Direct access requires hardware-specific reasoning**

* **Implementation**

  - Selects register addresses and access types
  - Computes values that obey register semantics

* **Caller**

  - Establishes platform mapping
  - Establishes board setup
  - Maintains the contract of the unsafe function

* **Encapsulation**

  - Can centralize register-access logic
  - Does not eliminate platform-specific obligations
