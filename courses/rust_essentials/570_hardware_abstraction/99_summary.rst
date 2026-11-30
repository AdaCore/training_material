=========
Summary
=========

-----------------
What We Covered
-----------------

**Stable interfaces limit the impact of hardware changes**

* **Peripheral Access Crates**

  - Adapt the PAC for a new address without changing its API
  - Caller still selects the register and field

* **Hardware Abstraction Layers**

  - Adapt the HAL for a new sequence with the same PAC API
  - Reuse driver source if the pin contract stays the same

* **Portable Drivers**

  - Adapt board integration for new compatible pin types
  - Change the polarity argument for a new button polarity
  - Adapt the driver for new panel behavior
  - Driver preserves read and write errors
