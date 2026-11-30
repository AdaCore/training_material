=========
Summary
=========

-----------------
What We Covered
-----------------

* **Run-Time Support**

  - Generated code, :rust:`core` and services have distinct roles
  - Indexing enforces bounds even without :rust:`std`
  - Output needs a destination supplied by the caller

* **Recoverable Errors and Panics**

  - Returned errors let the caller decide what to do
  - Panics leave the normal return path
  - :rust:`Result` alone does not rule out panics

* **From Panic to Response**

  - Build strategy and handler response are distinct
  - Panics do not automatically reset the system
  - Neither stopping nor resetting alone guarantees a safe state
