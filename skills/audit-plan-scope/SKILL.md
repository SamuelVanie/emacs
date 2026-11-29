---
name: audit-plan-scope
description: Audit an implementation plan for unrequested behavior, speculative cases, and avoidable complexity.
disable-model-invocation: true
---

# Audit plan scope

Review before implementation. Return evidence and proposed plan edits; leave the plan and code unchanged.

## 1. Establish the baseline

Use the named plan or the latest unambiguous plan. Recover the original user request, later user decisions and exclusions, and applicable requirements. When a plan continues work from another session, follow supplied references to the original decisions if available. Treat assistant summaries, agent recommendations, and the plan itself as proposals, not approval. A user correction supersedes the earlier assumption. If the plan is missing, ask for it. If part of the baseline is missing, review what you can, mark the gap, and ask for the specific source or decision needed.

Finish this step with a short baseline anchored to user turns or source locations. Distinguish settled outcomes from implementation choices the user delegated.

## 2. Run the removal test

Account for each material plan item: user-visible behavior, branches and fallbacks, abstractions, public contracts, migrations, and the tests that would lock them in. Include existing behavior the plan chooses to retain on a changed surface; distinguish it from newly proposed behavior. Group trivial mechanics. Ask: **If this item disappeared or used the existing path, which agreed outcome or current invariant would fail?** Where the answer depends on current behavior, inspect the closest source, caller, or test. Cite the concrete failure; a possible future use is not evidence that the item is needed now.

Give each item the smallest justified disposition:

- **Keep** — directly requested, required by a binding constraint, or necessary to deliver the request while preserving an applicable invariant. Name the source. Keep necessary safety, data integrity, and compatibility even when the user did not spell them out.
- **Trim** — needed outcome, but a smaller implementation meets it. Prefer reusing an existing mechanism over adding a parallel one. Name both what stays and what goes.
- **Remove** — conflicts with a settled decision, exclusion, or prerequisite. Quote the conflict and state what would have to change before the item belongs in scope.
- **Defer** — no demonstrated need now. Flag speculative modes, fallbacks for unsupported cases, extensions to adjacent workflows, and tests for behavior that would be cut. Name the obligation the addition would create: a new contract, code path, state, dependency, or test surface.
- **Ask** — evidence is missing or the choice changes an unsettled user-visible behavior or contract. State the smallest question or lookup that would resolve it; keep the rest of the audit moving.

A routine implementation choice does not need explicit approval. Judge it by whether it solves today's problem without adding a durable obligation. Finish when every material item has a disposition and any proposed cut has been checked against the baseline.

## 3. Report the scope delta

Start with one sentence on whether the plan fits the request and a short statement of the baseline. Lead with confirmed **Remove** findings, then the most consequential **Trim** and **Defer** findings. For each, cite the plan item and baseline or source evidence, say what removing it would change, and give the exact deletion or replacement. Group **Keep** items briefly so the user can see what the smaller plan still delivers. Put **Ask** items last, with the recommended default and the consequence of choosing it. If no material scope creep was found, say so and name what was checked.
