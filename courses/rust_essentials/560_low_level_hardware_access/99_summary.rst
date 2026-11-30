=========
Summary
=========

-----------------
What We Covered
-----------------

* **From a Register Map to an Access**

  - Register map defines addresses and access rules
  - Bit masks select the bits to read or update

* **Volatile Reads and Writes**

  - Volatile APIs support external MMIO
  - Compiler preserves volatile accesses
  - Read-modify-write depends on register semantics
  - Volatile alone does not coordinate competing updates
  - Repeated updates use fresh button samples

* **Justifying the Unsafe Boundary**

  - Justify accesses using code, register map and platform
  - Caller maintains the unsafe function contract
  - Compilation cannot prove correct physical access
