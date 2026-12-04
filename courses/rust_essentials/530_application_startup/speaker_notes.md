# Application Startup — Speaker Notes

Instructor-only companion. Essential reasoning is visible in the learner slides.

- Module: 530 Application Startup
- Source selection and order: `530_application_startup.rst` and its five numbered includes
- Mapping basis: matching 01.06 native PDF, physical pages, no overlays
- Historical basis: the 01.05 delivery retained the exact 01.04 PDF and mapping
- Page numbering: physical PDF pages, one-based, including cover, dividers and overlays

## Rust Execution Contract

Source: 02_rust_execution_contract.rst

### Startup Guarantees for Rust

- Physical page(s): 5

Ask participants to identify which guarantees their own platform provides, and which are provided by project startup support. Keep the implementation outside the module's teaching scope.

### Static Initialization in Rust

- Physical page(s): 6

The example is intentionally independent of the entry-function excerpt. The immutable statics do not imply a particular physical section or RAM placement. If the compiler optimizes away storage, the assumed materialized-memory scenario does not apply to that item. Avoid conflating compile-time evaluation with initializing physical writable storage.

### When Startup Guarantees Are Violated

- Physical page(s): 7

Discuss the difference between bytes encoding a valid `u32` but the wrong initial value and an invalid `bool` representation. This is a hypothetical physical-memory fault; no Rust-level observation of the corrupted bytes is guaranteed. The compiler may replace a load of an immutable static with its declared value. Do not execute code with undefined behavior. A type-valid but wrong value can still break application-specific assumptions.

## Application Entry Point

Source: 03_application_entry_point.rst

### no_std and no_main

- Physical page(s): 9

Emphasize that the attributes do different things. A prelude makes names implicitly available in modules; `no_std` selects the `core` standard-library prelude. The explicit assumption covers the current crate and its dependencies. Neither attribute configures hardware or a memory map.

### Entry Point Contract

- Physical page(s): 10

Distinguish the startup's call to the application function from hardware reset and loader entry addresses. The supplied caller is assumed to use the target's C ABI, pass no arguments and provide no normal-return handling. This is one target-independent illustrative contract, not a universal entry symbol.

### Exporting the Entry Symbol

- Physical page(s): 11

Name mangling distinguishes items at the symbol level. The exported name and Rust item visibility are separate concerns. Explain that the final linked image and startup caller still need to agree on the symbol.

### Safety of Exported Symbols

- Physical page(s): 12

A collision may be diagnosed by a particular linker or may result in unintended resolution. Discuss why uniqueness and ABI compatibility are program-level obligations rather than facts established by Rust visibility or type checking alone.

### Declaring the Entry Function

- Physical page(s): 13

The safety comment states an assumption of this example, not a verification result. The infinite loop illustrates a diverging function, not a required application architecture.

### Panic Strategy and Panic Handler

- Physical page(s): 14

The compiler panic strategy (for example abort rather than unwinding) must be supported by the actual target; this is separate from defining the handler. The looping handler is a demonstration, not a production panic policy. The return type `!` excludes normal return, not all abnormal termination. Do not develop unwinding mechanics here.

### From Entry Function to Executable

- Physical page(s): 15

The handler snippet can be appended to the entry excerpt when no other crate provides a panic handler. Panic strategy, startup, target and linker configuration must fit the actual system. Neither displayed excerpt is a complete bootable program on its own.

## Verifying Startup

Source: 04_verifying_startup.rst

### Build-Time and Run-Time Verification

- Physical page(s): 17

Discuss how a debugger or integration test could establish an individual checkpoint without claiming coverage of every reset path. The build-time ABI check requires comparing the caller's documented or actual interface with the Rust declaration. Check symbol uniqueness across the relevant inputs and link-resolution context, not merely the one selected output symbol.

### Startup Failure Analysis

- Physical page(s): 18

Use the table as a diagnostic discussion, not as a deterministic mapping from each fault to a single symptom. Linkers, targets and execution paths differ.
