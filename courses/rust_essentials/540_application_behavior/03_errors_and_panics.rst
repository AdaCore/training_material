===============================
Recoverable Errors and Panics
===============================

------------------------
Error-Handling Choices
------------------------

* **Expected failure**

  - Return an error value via :rust:`Result`
  - Caller may handle, propagate or explicitly discard the error

* **Violated application assumption**

  - Choose to panic if normal execution cannot continue
  - :rust:`panic!` triggers a panic explicitly
  - Some operations panic automatically on failure

* A panic interrupts normal control flow

.. note::

  A panic is not undefined behavior

------------------
Checked Indexing
------------------

**Direct indexing assumes a valid index**

.. code:: rust

  const R2D2_LIMITS: [u16; 3] = [10, 20, 30];
  fn read_limit_direct(index: usize) -> u16 {
      R2D2_LIMITS[index]
  }

* Valid indices satisfy :rust:`index < R2D2_LIMITS.len()`
* Compiler inserts bounds checks when needed
* :rust:`read_limit_direct(1)` returns :rust:`20`
* :rust:`read_limit_direct(3)` panics before element access
* No element or error value is returned on the panic path

-------------------------------
Returning a Recoverable Error
-------------------------------

.. code:: rust

  fn read_limit(index: usize) -> Result<u16, usize> {
      // 'R2D2_LIMITS' is [10, 20, 30]
      match R2D2_LIMITS.get(index) {
          Some(value) => Ok(*value), // 'u16' is 'Copy'
          None => Err(index),
      }
  }

* For an external index, :rust:`get(index)` returns :rust:`Option<&u16>`
* An out-of-bounds index produces :rust:`None`
* The error value carries the invalid index
* :rust:`read_limit(1)` returns :rust:`Ok(20)`
* :rust:`read_limit(3)` returns :rust:`Err(3)`

-----------------------------
Caller Chooses the Response
-----------------------------

**Retaining the previous limit is an application policy**

.. code:: rust

  // 'read_limit' returns 'Err' for invalid indices
  fn select_limit(index: usize, previous: u16) -> u16 {
      match read_limit(index) {
          Ok(value) => value,
          Err(_) => previous,
      }
  }

* :rust:`select_limit(1, 10)` returns :rust:`20`
* :rust:`select_limit(3, 10)` returns :rust:`10`
* Assumes the previous limit is valid and still acceptable

-------------------------------
Turning an Error into a Panic
-------------------------------

**An explicit choice to panic on a violated assumption**

.. code:: rust

  fn require_limit(index: usize) -> u16 {
      read_limit(index).unwrap()
  }

* :rust:`require_limit(1)` returns :rust:`20`
* :rust:`require_limit(3)` panics because :rust:`unwrap` sees :rust:`Err`
* Normal return requires a valid index

.. tip::

  Prefer :rust:`read_limit` for unvalidated external requests

--------------------------------
Result Does Not Prevent Panics
--------------------------------

**Counterexample using the same limit table**

.. code:: rust

  fn read_limit_with_panic(index: usize)
      -> Result<u16, usize> {
      Ok(R2D2_LIMITS[index])
  }

* :rust:`read_limit_with_panic(1)` returns :rust:`Ok(20)`
* Index 3 panics before :rust:`Ok` is constructed

.. warning::

  The signature alone does not guarantee a panic-free function
