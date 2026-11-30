=====================
From Reset to Entry
=====================

-------------------
Why Startup Code?
-------------------

**Bare-metal applications run without an operating system**

* **Reset** places the processor in a defined initial state

  * Power-on or a reset request can trigger it

* Hardware defines where execution begins after reset

* **Startup code** prepares the execution environment

  * Programs with an OS use system and language startup support

* Bare-metal startup support is *target-specific*

  * May come from a toolchain, platform library, or project

* :rust:`#![no_std]` prevents automatic linking with :rust:`std`

  * It does not provide startup code

----------------
Example Target
----------------

**Consider a fictional bare-metal target**

* Program image: code and data prepared for deployment

* **Nonvolatile memory** retains data without power

  * Stores our program image

* **RAM** (random-access memory) is writable in our example

  * Reset need not establish its initial contents

* No other code or device accesses data being initialized

* Application starts with a single flow of execution

.. note::

  No particular processor or image format is assumed

----------------
Reset Sequence
----------------

**Startup support runs before the application entry function**

.. image:: rust_essentials/530_reset_to_entry.svg
   :width: 100%
   :align: center

* Boot firmware: code that can load or select the program image

-----------------------------
What Startup Must Guarantee
-----------------------------

**Generated code relies on a prepared execution environment**

* **Stack** (storage for calls) must be ready before first use

  * Incorrect stack setup can corrupt unrelated memory

* **Static storage** is reserved for the entire program

  * Initialize it before entry and before any earlier use

* Real targets may require additional processor setup

* Hardware or firmware may establish some of these conditions

  * Rely only on their documented guarantees

* Compiler checks cannot verify the physical memory setup

.. warning::

  Incorrect startup can invalidate Rust's safety guarantees
