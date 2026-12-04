=========
Summary
=========

-----------------
What We Covered
-----------------

* **Rust Execution Contract**

  - Rust relies on a valid stack and initialized static items

  - Rust safety depends on these startup guarantees

* **Application Entry Point**

  - :rust:`no_std` and :rust:`no_main` serve separate purposes

  - Match symbol, ABI and signature to the startup contract

  - Ensure exported symbol uniqueness and panic support

* **Verifying Startup**

  - Compilation checks language and type rules

  - Linking resolves required symbols

  - Verify startup state on the target

  - Successful linking does not guarantee correct execution
