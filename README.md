# Exception Handling Transformer (via Continuations)

This project demonstrates that exception handling (`raise` / `handle`) is syntactic sugar [cite: 63-64]. It implements a transformer `xcps: xexp -> xexp` that removes this syntax and translates it into a core language using a CPS-like mechanism [cite: 70-71].

The transformed program takes *two* continuations instead of one [cite: 74-76]:
1.  **Success Continuation (κ_s):** The normal "what to do next" function.
2.  **Failure Continuation (κ_f):** The "exception handler" to call if `raise` is encountered.

## Project Context

* **Course:** 4190.310 Programming Languages (Spring 2025)
* **Institution:** Seoul National University
* **Tech Stack:** **OCaml**

---

## Core Implementation

* **Program Transformation:** The `xcps` function traverses the AST and rewrites `raise` and `handle` expressions.
* **`handle e1 handle id e2`:** This expression is transformed to run `e1` with a *new* failure continuation (κ_f) that binds the exception value to `id` and runs `e2`.
* **`raise e`:** This expression is transformed to simply call the *current* failure continuation (κ_f) with the value of `e` [cite: 69-70].
* **Type Transformation:** This transformation changes a program's type to accept two continuations [cite: 73-76].
    * `e: τ`
    * `xcps(e): (τ -> Result) x (τ' -> Result) -> Result` [cite: 74]

## Build & Run

The correctness is verified by running the original program (`xrun(e)`) and comparing it to the transformed program, which is given an initial success continuation and a base-level exception handler [cite: 77-79].