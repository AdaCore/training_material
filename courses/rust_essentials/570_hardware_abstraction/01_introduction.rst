==============
Introduction
==============

----------------
Topics Covered
----------------

* **Peripheral Access Crates**

  - From register addresses to named fields

* **Hardware Abstraction Layers**

  - From register fields to pin operations

* **Portable Drivers**

  - :rust:`embedded-hal` traits, integration and errors

---------------------
Front Panel Example
---------------------

**Holding the push-button down lights the status LED**

* GPIO: general-purpose input/output
* PA6: pin 6 of port A, configured as an input

  * High when pressed, low when released

* PA5: pin 5 of port A, configured as a push-pull output

  * Push-pull: actively drives high or low
  * LED (light-emitting diode) lights when driven high

* Assume clocks, pin modes and electrical setup are ready

.. note::

  Assume stable input levels and no competing register access

-------------------------------
Why Separate Hardware Access?
-------------------------------

**Application intent should not depend on register addresses**

When application code reads a button:

* Which layer expresses the intent?
* Which layer accesses the register?
* What lets the same driver work on another target?

.. note::

  Register layouts and board wiring vary across targets
