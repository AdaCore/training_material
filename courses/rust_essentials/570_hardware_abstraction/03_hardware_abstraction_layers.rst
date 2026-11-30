=============================
Hardware Abstraction Layers
=============================

---------------------------------------
What Is a Hardware Abstraction Layer?
---------------------------------------

**Hardware abstraction layer (HAL): peripheral operation API**

* HAL hides register details behind higher-level operations

  * Read a pin level
  * Drive an output pin high or low

* Each pin handle identifies a physical pin

  * :rust:`Pa6Input`: configured PA6 input
  * :rust:`Pa5Output`: configured PA5 output
* PA6 and PA5 share the GPIOA registers
* Our HAL uses a PAC
* Other HALs may access registers directly
* HAL can also provide configuration operations

----------------------------------
Using the HAL for One Panel Update
----------------------------------

**Fictional HAL: both pin types provide these methods**

.. code:: rust

  fn refresh_target(button: &Pa6Input,
                    led: &mut Pa5Output) {
      let pressed = button.sample_high();
      led.set_level(pressed);
  }

* Button is high when pressed
* LED lights when driven high
* No register addresses or bit masks appear here
* Parameter types still depend on this device-specific HAL

-------------------------------
Implementing a Pin-Level Read
-------------------------------

**Input method delegates the register read to the PAC**

.. code:: rust

  impl Pa6Input {
      fn sample_high(&self) -> bool {
          self.gpioa.input().read().pin6().bit_is_set()
      }
  }

* :rust:`self.gpioa`: private, non-owning view of GPIOA registers
* HAL chooses the register and field for PA6
* Assume PA6 stays in input mode and the read cannot fail
* Pin struct fields, constructors and coordination are omitted

-------------------------
Updating the Output Latch
-------------------------

**OUT writes replace the entire output latch**

* Read-modify-write (RMW) preserves unrelated output bits

  * Read OUT, change bit 5, write OUT back

* Reserved bits read as zero and must be written as zero
* HAL must exclude other OUT writers during this sequence
* Our fictional PAC masks reserved bits before writing

.. note::

  Real PAC APIs may require unsafe for raw register writes

---------------------------
Driving PA5 Through the HAL
---------------------------

**With no competing OUT writer, only bit 5 can change**

.. code:: rust

  impl Pa5Output {
      fn set_level(&mut self, high: bool) {
          self.gpioa.out().modify(|current| {
              if high { current | (1 << 5) }
              else { current & !(1 << 5) }
          });
      }
  }

* Assume PA5 stays in output mode and access cannot fail
* Fictional :rust:`modify` reads OUT once and writes the result

-------------------------
Following a Button Read
-------------------------

**Follow the calls down and the sampled value back up**

.. image:: rust_essentials/570_button_read_layers.svg
   :width: 100%
   :align: center

---------------------------
Interpreting Board Wiring
---------------------------

**Integration supplies button polarity; our LED is active high**

* Active high: high means pressed (:rust:`active_low = false`)
* Active low: low means pressed (:rust:`active_low = true`)
* Compute :rust:`pressed` from the sampled level :rust:`high`

.. code:: rust

  let pressed = high != active_low;

.. list-table::
  :header-rows: 1
  :widths: 24 38 38

  * - :rust:`high`
    - **Pressed (Active High)**
    - **Pressed (Active Low)**
  * - :rust:`true`
    - :rust:`true`
    - :rust:`false`
  * - :rust:`false`
    - :rust:`false`
    - :rust:`true`

