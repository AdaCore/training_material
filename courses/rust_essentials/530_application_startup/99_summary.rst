=========
Summary
=========

-----------------
What We Covered
-----------------

* **From Reset to Entry**

  - Startup prepares the execution environment before entry

* **Execution Environment**

  - Compiler evaluates static initializers at compile time

  - Linker establishes layout; startup prepares the stack

  - In our example, startup copies ``.data`` and zero-fills ``.bss``

* **Application Entry Point**

  - :rust:`#![no_std]` and :rust:`#![no_main]` serve different purposes

  - Match symbol, ABI and signature to the startup contract

  - Verify symbol uniqueness in the linked program

  - Verify startup state and control transfer on the target
