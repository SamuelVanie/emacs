---
name: discover-change-scope
description: "Trace a proposed change end to end before planning. Use for cross-project discovery, replacing or retiring an integration, or checking an implementation plan for missing repositories, consumers, and cleanup."
---

# Discover change scope

Start with the business outcome, not the repository that was mentioned first. Return a read-only discovery report and a sequenced implementation plan. Search widely; recommend only changes tied to the requested outcome or a verified invariant. A seed repository or draft plan is a lead, not a scope boundary. Honor explicit exclusions and report dependencies that cross them rather than silently expanding the plan.

## 1. Establish the baseline and search boundary

- Extract the trigger, current and desired observable outcomes, behavior that must stay, and confirmed decisions from the request and its linked requirements. Separate facts about the current system from the proposed mechanism. Use the existing plan as a hypothesis if one was supplied.
- Identify the workspace root and read its and the relevant repositories' instructions. Inventory candidate repos, including sibling services, frontends, shared packages and their resolved versions, contracts, deployment and provisioning repos, jobs, and system owners as applicable. Use dependency manifests, service catalogs, and deployment wiring to find neighbors that are not checked out. Record branches/revisions and whether you relied on local changes where that matters; local source is not proof of what is deployed.
- Look up missing facts first. Continue independent discovery while waiting for decisions. Ask only for information you cannot recover that materially changes behavior, scope, ownership, or compatibility. State precisely which plan item it blocks.

**Done when:** record the before/after behavior, constraints, seed identifiers, and the repos or other sources to search, including known access gaps.

## 2. Trace the contract in both directions

- Walk from the user action, API, job, or event through validation and state changes to every relevant external side effect. At each boundary, trace backward to **all known callers/producers** and forward to **all known consumers/handlers** and their effects. For a replacement, trace the old and new paths separately, including where responsibility changes hands and how success/failure is observed. Verify the replacement exists or mark it proposed/unverified.
- Search across the workspace by business terms and aliases, then pivot on **wire identifiers**: route/method, topic/queue and event type or routing discriminator, schema/field, config key and resolved value, dependency coordinates, table/status, or job name. Follow aliases, environment bindings, and shared dispatchers. Confirm links at both ends where accessible: a name match is not a dependency, and a symbol search misses string-based or external wiring.
- For each affected contract, follow the associated tests and fixtures, config and deployment overlays, jobs and replay tools, persisted data, and operational artifacts (provisioning, alerts, dashboards, runbooks) that could change or become obsolete. Look for meaningful evidence in issues, history, and deployed versions when needed and accessible; use only authorized read access. Delegate independent search lanes for broad changes when workers are available; give them roots and identifiers, then verify the evidence behind deletion candidates and blockers.

**Done when:** every material boundary has a cited source-to-destination trace or an explicit open end with the next lookup. For each consequential negative result, record the identifier(s), surfaces and repos searched, and limits (e.g. "no other publishers found in these checkouts", not "no other publishers exist"). Separate code-confirmed facts, deployment-confirmed facts, inferences, and unknowns.

## 3. Decide what changes and what stays

- Give each affected surface a disposition: **change**, **retire**, **keep**, or **gate**. Name its owner and the behavior or invariant that justifies the disposition. Retire only artifacts owned solely by the old path; keep shared listeners, topics, contracts, permissions, and behavior still used by other paths. Separate unrelated cleanup from the requested plan.
- **Retirement gate:** prove two different things: who can still send the old contract, and what can still arrive after sending stops. Check older deployments, independent producers, pending outbox work, retained messages, retries/DLQs, replay or backfills, persisted in-flight state, and rollback as applicable. Assess mixed-version rollout and cutover failure (including dropped or duplicate side effects). Derive ordering from evidence: for example, stop the old producer, allow old work to drain or reach an agreed disposition, then remove the dedicated handler. If compatibility is unknown, name the exact evidence needed and gate only the dependent retirement. Do not prescribe a bridge, toggle, or migration without a demonstrated need.

**Done when:** every confirmed impact has a disposition, shared surfaces have explicit preservation decisions, and each gate has an exit criterion and a verification owner or source.

## 4. Return the plan

1. **Outcome and scope delta:** before/after behavior, what stays unchanged, and the missing work discovered beyond the original request's starting point or draft plan.
2. **Evidence map:** a compact flow or table showing `source → contract → destination → effect`, with `repo/path:line`, versioned config, or source links. Include the replacement path if relevant.
3. **Ordered work by repo:** owner, disposition, expected edits, dependencies or rollout gates, and a focused verification for each step. Cover the original business outcome through its real boundary, preservation of adjacent flows, and (where relevant) old-path non-emission, pending work, and rollout/rollback safety. Use each repo's prescribed checks and runtime. Label proposed checks as not yet run.
4. **Coverage and decisions:** searched scope and meaningful negatives; unverified environments, external dependencies, and open ends; the smallest follow-up check or decision for each blocker. State which steps can proceed independently.

**Example:** Replacing banking mobility request creation after acceptance: start at acceptance and follow the old publication into the orchestrator's routing branch and request-creation side effect. Search by topic binding **and** event discriminator for other producers and consumers; a shared topic alone does not establish ownership. Trace the replacement to the actual request creation and check for duplicate or missing creation at cutover. Add the old orchestrator branch and its dedicated artifacts to the retirement assessment even though the draft only removes publication. Keep the shared listener if it still routes other events. If old deployments, retries, or replay can still deliver that event, gate branch removal on the agreed handling of that work.
