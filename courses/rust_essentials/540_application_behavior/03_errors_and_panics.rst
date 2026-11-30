===============================
Recoverable Errors and Panics
===============================

-------------------------------
Returning a Recoverable Error
-------------------------------

**Return an error for an invalid external speed-limit index**

.. code:: rust

  fn read_limit(index: usize)
      -> Result<u16, &'static str> {
      match LIMITS.get(index) { // [10, 20, 30]
          Some(value) => Ok(*value), // Copies the 'u16'
          None => Err("unknown limit"),
      }
  }

* :rust:`get(index)`: :rust:`Option<&u16>`, :rust:`None` if out of bounds
* :rust:`read_limit(1)` returns :rust:`Ok(20)`
* :rust:`read_limit(3)` returns :rust:`Err("unknown limit")`

-----------------------------
Caller Chooses the Response
-----------------------------

**On an invalid request, retain the previous valid limit**

.. code:: rust

  // 'read_limit' returns 'Err' for invalid indices
  fn select_limit(index: usize, previous: u16) -> u16 {
      match read_limit(index) {
          Ok(value) => value,
          Err(_) => previous,
      }
  }

* :rust:`select_limit(1, 10)` returns :rust:`20` from the table
* :rust:`select_limit(3, 10)` returns :rust:`10` from :rust:`previous`
* Requires a previous valid limit that remains acceptable

-----------------------
Taking the Panic Path
-----------------------

**Internal selection assumes an in-bounds index**

.. code:: rust

  // Recall: 'LIMITS' contains [10, 20, 30]
  // Function already defined in Run-Time Support
  pub fn read_limit_direct(index: usize) -> u16 {
      LIMITS[index]
  }

* Caller must establish :rust:`index < LIMITS.len()`
* Example: :rust:`0..LIMITS.len()` yields valid indices (0, 1, 2)
* :rust:`read_limit_direct(1)` returns :rust:`20`
* Index 3 violates the contract: indexing panics
* No element or error value is returned on that path

-------------------------------
Turning an Error into a Panic
-------------------------------

**Callers can choose to panic on a violated assumption**

.. code:: rust

  // 'read_limit' returns 'Err' for invalid indices
  fn require_limit(index: usize) -> u16 {
      read_limit(index).unwrap()
  }

* :rust:`require_limit(1)` returns :rust:`20`
* :rust:`require_limit(3)` panics: :rust:`unwrap` is called on :rust:`Err`
* Same caller requirement: :rust:`index < LIMITS.len()`
* Use :rust:`read_limit` for external requests with unknown indices

--------------------------------
Result Does Not Prevent Panics
--------------------------------

**Counterexample: an alternative lookup implementation**

.. code:: rust

  // Same 'LIMITS': [10, 20, 30]
  fn read_limit_with_panic(index: usize)
      -> Result<u16, &'static str> {
      Ok(LIMITS[index])
  }

* :rust:`read_limit_with_panic(1)` returns :rust:`Ok(20)`
* With index 3, indexing panics before :rust:`Ok` is built
* No :rust:`Err` is returned on that path
* Callers must account for returned errors and possible panics
