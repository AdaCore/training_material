===================
Verifying Startup
===================

--------------------------------------
Build-Time and Run-Time Verification
--------------------------------------

**Successful linking does not prove correct startup**

* Build-time checks

  * Match ABI and signature to the startup contract

  * Verify the entry symbol and linked address

  * Check entry symbol uniqueness across linked inputs

  * Check that panic support is provided

* Checks on the target

  * Verify stack setup before first use

  * Verify static initial values before first use

  * Check other processor state required by the target

  * Verify transfer to the expected entry function

* One successful trace does not cover every reset path

--------------------------
Startup Failure Analysis
--------------------------

**Compilation, linking and execution establish different facts**

.. list-table::
  :header-rows: 1
  :widths: 43 57

  * - **Problem**
    - **Possible Consequence**
  * - *Missing entry symbol*
    - Link failure when startup references it
  * - *Incompatible ABI*
    - Undefined behavior when called
  * - *Incorrect static initialization*
    - Unexpected behavior or undefined behavior
  * - *Invalid stack setup*
    - Memory corruption or failure to reach entry

* A successful build alone cannot exclude run-time failures
