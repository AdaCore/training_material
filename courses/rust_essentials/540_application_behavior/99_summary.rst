=========
Summary
=========

--------------------------
Check Your Understanding
--------------------------

**Trace the two calls and justify the system response**

* External request: :rust:`select_limit(3, 10)`; limit 10 stays acceptable
* Later lookup: :rust:`read_limit_direct(3)`; handler calls :rust:`stop_here()`

* Motor drive stays enabled until a disable command
* An interrupt handler refreshes the watchdog before each expiry
* Requirement: disable the drive by a deadline

#. What does :rust:`select_limit(3, 10)` return?
#. Does :rust:`read_limit_direct(3)` return a value?
#. Does the loop force a watchdog reset or disable the drive?
#. What must the system response guarantee?

------------------------------------
Check Your Understanding - Answers
------------------------------------

**Lookup policy and system response are separate**

#. :rust:`select_limit(3, 10)` returns :rust:`10`

   - Expected input error: retain the previous limit

#. :rust:`read_limit_direct(3)` panics, so no value returns

   - Internal index requirement is violated

#. Watchdog does not expire while timely refresh continues

   - Stop loop sends no disable command

#. Response must disable the drive by the required deadline

   - Prevent unsafe re-enabling on restart
   - Do not delay required safety action for diagnostics

* Verify these guarantees on the actual target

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
