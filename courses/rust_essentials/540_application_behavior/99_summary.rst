=========
Summary
=========

-----------------
What We Covered
-----------------

* **Runtime Responsibilities**

  - Compiler, library and platform provide distinct support

* **Recoverable Errors and Panics**

  - Returned errors let the caller decide what to do
  - A :rust:`Result` signature does not rule out panics

* **Panic Strategies and Handlers**

  - Strategy and handler response are distinct
  - Abort does not unwind abandoned stack frames

* **Panic Diagnostics and Response**

  - Diagnostic data and output have separate contracts
  - No normal return does not guarantee a safe state
