# M roadmap task execution

Use this skill for implementation work selected from `M.org`. The roadmap is
the application migration authority; MonadC's compiler, embed, and QTT
roadmaps remain authoritative for their own semantics.

## Choose one complete task

1. Read the full selected task, its `:DEPENDS:` entries, linked canonical
   upstream work, and the relevant source/test/docs before editing.
2. Follow the first `DOING`, otherwise the first `NEXT`, unless the user
   explicitly selects another task. A user override changes execution order,
   not the status or truth of other tasks.
3. Treat every completion checkbox, proof, performance contract, guardrail,
   and deletion dividend as part of one deliverable. Do not substitute a
   scaffold, wrapper-only port, source move, or one passing test for the task.
4. If a required capability is absent, finish reachable audit/tests and name
   the exact upstream prerequisite. Keep the task `BLOCKED`; do not implement
   an application-specific semantic workaround or claim partial completion.

## Implement and prove

- Preserve observable behavior before changing ownership or dispatch.
- Use compiler/QTT/embed APIs as the semantic authority; do not add a parallel
  type, effect, ownership, or ABI model in M.
- For native-path claims, distinguish typed direct calls from dynamic
  `RuntimeValue`/`monad_value_t` bridges. Inspect the call boundary and measure
  or count the relevant conversion/allocations.
- Add permanent tests only for consumer-visible behavior, boundaries,
  invariants, transitions, or errors. Keep one-off probes temporary and remove
  them after the smoke run.
- Run the changed program/test path, not just compilation. Record exact command
  and observed result; never turn `NOT RUN`, a warning, or an unsupported
  target into a pass.
- Update the task evidence, compatibility/deletion ledger, and docs only after
  the implementation and smoke proof. Leave lifecycle keywords truthful.

## Deliverable boundary

Finish the selected task end-to-end in this cycle when its prerequisites exist.
Otherwise report the exact missing prerequisite and retain all completed
evidence. Do not jump to another task while actionable work remains in the
selected task.
