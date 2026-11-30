==============
Introduction
==============

----------------
Topics Covered
----------------

* **Run-Time Support**

  - Identify generated support, library APIs and services

* **Recoverable Errors and Panics**

  - Choose and trace error-return and panic paths

* **From Panic to Response**

  - Relate build strategy, handler and system requirements

-----------------------
Execution Environment
-----------------------

**Assume the platform has prepared application execution**

* Stack is ready for function calls
* Static data has been initialized
* Platform calls :rust:`application_entry()` to start application code
* **Bare metal:** no operating system supplies services
* Examples use fixed-size storage and no external crates
* What support can application code rely on?
* What happens if it panics?
