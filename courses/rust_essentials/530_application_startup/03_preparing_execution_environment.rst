=======================
Execution Environment
=======================

------------------------
Why Code Needs a Stack
------------------------

**Function calls may need stack space**

* Compiled code can store **local values** on the stack

  * For example, local working buffers

* Registers are storage locations inside the processor

  * Calls may save **register values** on the stack

* **Return addresses** may also be saved on the stack

  * They identify where execution resumes after a call

* Actual stack use depends on the compiler and target

-------------------------
Reserving Stack Storage
-------------------------

**Stack storage is reserved at build time in our example**

* **Linker**: tool that combines compiled code and data

* Linker reserves a stack region in writable memory

  * Region must not overlap other allocated storage

  * Size must cover worst-case stack use

* Reserving storage does *not* configure the processor

---------------------
Preparing the Stack
---------------------

**Stack pointer must match the reserved stack region**

* **Stack pointer (SP)**: register tracking the stack position

* Hardware or early startup code sets initial SP

  * Use the target-defined position for that region

* Respect the target's **alignment requirements**

  * SP address must be a multiple of a required byte count

  * Alignment alone does *not* ensure a valid SP

* Complete setup before any code relies on the stack

-----------------------------
Initial Stack Pointer Example
-----------------------------

**Alignment alone does not determine the initial SP**

* Assume 8-byte alignment and downward stack growth

* Initial SP must equal the exclusive upper boundary

.. image:: rust_essentials/530_initial_stack_pointer.svg
   :width: 100%
   :align: center

-----------------------
Static Initial Values
-----------------------

**Static initializers are evaluated at compile time**

.. code:: rust

  static mut RETRY_LIMIT: u32 = 3;
  static mut RETRY_COUNT: u32 = 0;

* Assume both static items are retained in the linked program

* :rust:`static mut` allows changes to stored values

  * Our example places both in writable RAM

* Compile-time evaluation does not initialize RAM at reset

* Startup must establish the **initial values** before entry

---------------------------
Building the Memory Image
---------------------------

**Linking establishes the memory layout of our program**

* **Compiler** emits code and data for linking

* **Sections** group code or data for placement in memory

* **Linker** places sections according to the configured layout

  * Determines section addresses and sizes

* Linked file need not be the deployed image

  * Deployment may convert it to a raw binary image

  * Such an image need not describe its sections

* Linking alone does *not* initialize RAM at reset

--------------------------------
Storage and Run-Time Addresses
--------------------------------

**Our example separates stored bytes from run-time data**

* **Storage address**: location of initial bytes in the image

* **Run-time address**: location of writable static data in RAM

* **Symbol**: name used to refer to a location or a value

  * **Linker-defined symbols** can mark section boundaries

* Startup code can refer to these symbols

  * Linker resolves references to addresses at build time

  * Startup can derive sizes from start and end addresses

* Startup need not read section descriptions from the image

------------------------------
Two Sections for Static Data
------------------------------

**Our example places both sections in writable RAM**

* ``.data``: data with initial bytes stored in the image

  * :rust:`RETRY_LIMIT` starts at 3

  * Copy using storage address, RAM address and size

* ``.bss``: data whose initial representation is all zero bytes

  * :rust:`RETRY_COUNT` starts at 0

  * Linker determines its RAM address and size

  * Zero-fill using these values

  * No initializer bytes need to be stored

.. note::

  Rust does not prescribe these section names or placements

-----------------------------
Initializing Static Storage
-----------------------------

**Startup uses linked addresses and sizes to initialize RAM**

.. image:: rust_essentials/530_static_data_initialization.svg
   :width: 100%
   :align: center

-------------------------------
When Startup Setup Is Missing
-------------------------------

**Assume no other component performs the omitted step**

.. list-table::
  :header-rows: 1
  :widths: 40 60

  * - **Omitted Operation**
    - **Condition Not Guaranteed**
  * - ``.data`` copy
    - :rust:`RETRY_LIMIT` initially equals 3
  * - ``.bss`` zero-fill
    - :rust:`RETRY_COUNT` initially equals 0
  * - *Stack setup*
    - Usable stack before first use

* Even valid but wrong initial values can change behavior

* Invalid stack setup can corrupt unrelated memory

* Incorrect startup can invalidate **Rust's safety guarantees**
