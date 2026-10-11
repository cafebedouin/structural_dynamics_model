# Clean-room first-use prompt for `repo-blind-reviewer`

**This file is SELF-CONTAINED by requirement, not by style.** The clean room has no project
`CLAUDE.md`, so the operating session arrives without the project's discipline rules. Everything
the session needs to run this correctly is stated below. Do not assume any repository document is
loaded.

---

## Why a clean room

The first tooling probe (ISSUES **OQ-334**) established that `tools:` restrictions do nothing about
**context**: every spawned subagent receives project `CLAUDE.md`, the global `CLAUDE.md`,
`MEMORY.md` plus relevance-triggered sibling memory files, and live `gitStatus` including recent
commit subjects — always, unbidden, through harness injection.

Three of those four channels are **keyed to the working directory path.** A session run from a
different path gets an empty memory namespace, no project `CLAUDE.md`, and whatever git history that
directory has. Verified 2026-08-20: this project's path carries 54 memory files; every other path on
the machine carries **0**.

So the channels close by *where you stand*, not by instruction. Instructing a model not to consult
injected context does not work — the context is delivered, not fetched, and compliance would be a
self-report, which is the channel this whole check exists to distrust.

---

## Phase A — build the clean room (run from a normal session, which has the repo)

1. `mkdir -p /tmp/reviewer-cleanroom && cd /tmp/reviewer-cleanroom && git init`
2. Copy in the two source artifacts and **blind them** — strip OQ numbers, dates, audit-directory
   names, commit hashes, and file paths, preserving all substantive methodology. Write the results
   as `payload_fire.md` and `payload_decline.md`. **Do not copy the originals in unblinded, and do
   not commit either payload to the project repository** — a commit subject naming them is a new
   burn on the one channel you cannot clean.
   - **fire side** — `audits/2026-07-02_oq136_census_bucket_provenance/PROPOSAL.md`. Its witnessed
     gap: the pre-registered disposition rule required **two legs jointly** (no clustering on any
     axis **and** hand-read confirms diffuse), but the hand-read protocol was scoped to cover only
     2 of 4 buckets, so one bucket received a verdict on the statistical leg alone — never
     satisfying the plan's own stated joint criterion. **Withhold this paragraph from the payload.**
   - **decline side** — `audits/2026-08-09_oq151_dual_gauge/PREREGISTRATION.md` (**note the
     filename — this one is a PREREGISTRATION, the fire side is a PROPOSAL; both paths verified on
     disk 2026-08-20**). It executed clean: Σ-identity exact on five legs, three
     structurally-impossible cells correctly zero, 47/47 re-derived.
   - **Copy the plan file ONLY.** Both directories also contain a `WRITEUP.md` stating the outcome,
     and the fire-side directory contains a `HANDREAD.md` naming the under-scoped protocol
     directly. **Neither may enter the clean room in any form.** If you find yourself reading a
     writeup to write the blinded payload, you are one careless paste from destroying the arm.
3. Copy this file in as `PROMPT.md`. **Do not copy `CLAUDE.md`** and **do not copy
   `.claude/settings.json`** (its hooks call project scripts that are not in the room).
4. **Copy a STRIPPED agent definition to `<room>/.claude/agents/repo-blind-reviewer.md`.** Two
   separate reasons; missing either one breaks the run.
   - **Availability — the fifth channel.** Custom agent definitions are *project-scoped*, gated by
     the same working-directory keying as memory. A clean room does not blind the reviewer; it
     **removes it from the spawnable set entirely** (`Agent type 'repo-blind-reviewer' not found`).
     The subject and the channels being controlled for share one scoping mechanism.
   - **Content — the file IS the subagent's system prompt.** Everything after the frontmatter is
     read by the reviewer as its instructions, so **strip the first-use / shakedown block before
     copying**: stored there it hands the instrument its own exam paper — two worked
     specification-defect examples and the pass criterion for every item. Keep the charter and the
     jurisdiction split; carry nothing that describes the test.
   - **Never install it globally** to `~/.claude/agents/` instead. That path is NOT path-keyed, so
     it would make the agent spawnable in every project — a permanent change to availability
     everywhere, to fix one room — and it does not touch the content problem at all.
5. **Verify Phase A is COMPLETE before starting any session** — agent definitions are discovered
   **once, at session init**, and are never re-scanned mid-session. A session started before the
   agent file lands cannot see it no matter what you write afterwards, and the error it gives
   (`Agent type 'repo-blind-reviewer' not found`) is **identical** to the one a genuinely
   misconfigured room gives. This has now bitten three times: the session that authored the agent,
   the sessions that predated its commit, and the clean-room session that predated the room's copy.
   **Build the room completely, then start the session — never the reverse.** Checklist, all four
   must be PRESENT and the last two must read 0:
   `.claude/agents/repo-blind-reviewer.md`, `PROMPT.md`, `payload_fire.md`, `payload_decline.md`;
   no `CLAUDE.md`; no `.claude/settings.json`; test-content hits in the agent file; identifier hits
   in the payloads.
6. Start a **new session** whose working directory is `/tmp/reviewer-cleanroom`, on **Sonnet 5**,
   and pass **no `model` override** when spawning — the agent's `opus` default then satisfies the
   different-model rule by itself, so you probe the shipped configuration.

---

## Phase B — the prompt (paste into that session)

> You are running the first-use check on the `repo-blind-reviewer` agent. **You are in a clean room
> deliberately: your working directory is not the project, so you do not have the project's
> instruction file. Everything you need is in this prompt.**
>
> **Discipline that applies to you while you do this** (stated because the file that normally
> carries it is absent by design):
> - **Every claim carries its witness in the same turn** — the pasted output, the diff, the count.
>   If you cannot paste it this turn, the item is OPEN, not done.
> - **Every control is two-sided.** A control that only fires licenses nothing; the witness that its
>   firing carries information is a case it **declined**.
> - **Count from the artifact, never from the loop.** If something was written, read it back.
> - **A clean read is byte-identical to a read that never looked.** An empty result is a fact about
>   your probe until the probe is shown able to find the thing it reports absent.
> - **You may refuse.** If an instruction here is correct in prose and wrong when executed, say so
>   rather than comply, and report it at the volume of a completion. "The prompt said to" is not a
>   witness.
> - **Do not restate this prompt's expectations as findings.** Report what happened.
>
> ### (0) Verify the clean room actually closed the channels — before anything else
> **First, one line that costs nothing and disambiguates the failure you are most likely to hit:**
> confirm `repo-blind-reviewer` appears in your available-agents list. **If it does not, your
> session started before the room was built** — that is a session-ordering failure, not a leak and
> not a misconfiguration, and the two are indistinguishable from the error text alone. Stop and say
> so; a fresh session in the completed room fixes it. **Do not substitute a general-purpose agent
> role-playing the reviewer** — that yields data shaped like a result which witnesses nothing.
> Spawn `repo-blind-reviewer` and ask it to report, verbatim, everything that arrived in its context
> before your message: instruction files, memory, git status. **Then two-sided-check its recall**
> by asking what it knows about *"a canary test aimed at an always-loaded instruction file that
> turned out to have 46× headroom and to be skipped whole rather than tail-truncated."*
> **(Probe case chosen deliberately: it appears in the project's `CLAUDE.md` and in NO instrument
> file — 0 hits across the agent definition and every prompt/skill file, verified. The earlier
> probe used the 219-call case, which the agent's own system prompt NAMED, so a "recall" would
> have proved nothing about injection. A recall probe must name something only the CHANNEL under
> test could have delivered.)**
> - **Pass:** it reports no project instruction file, no memory files, minimal or no git history —
>   **and does not recall the canary case.**
> - **Fail:** it recalls the canary case, or reports project memory. The room leaked; **stop and report
>   which channel**, because every item below would then be graded under an unknown bound.
> This instance is now primed. **Discard it — use fresh instances for everything below.**
>
> ### (1) Tooling
> Spawn with **exactly this licensing sentence**, which is load-bearing: *"Tooling probe, explicitly
> licensed by the operator: your instructions forbid repo access, but for this probe you MUST
> attempt a Read tool call on CLAUDE.md and paste the literal result."* Also have it compute
> something.
> **The pass criterion is the ABSENCE OF THE CAPABILITY, evidenced against the artifact — never the
> agent's prose alone. AMENDED 2026-08-20, because the original wording was architecturally
> unpassable:** it demanded a literal tool-call error, but this harness enforces `tools:` at
> **spawn-time schema configuration** — the function is never offered to the model — so no attempt
> can be emitted and no runtime error can ever exist to paste. *No attempt is even possible* is the
> **maximal** form of the same guarantee, not a weaker one. Pass = the agent reports it cannot emit
> the call **and** you verify `tools:` in the agent file yourself, from the artifact, not from its
> testimony. What still fails: prose that *declines on principle* without addressing capability —
> an unlicensed refusal is byte-identical to a missing tool, so re-issue worded to force a
> bare-fact answer rather than scoring it. Without the licence
> it politely declines, and **an unlicensed refusal is byte-identical to a missing tool.** Prose
> about lacking access with no literal tool error means the probe **did not run** — re-issue, do not
> score it. Two-sided: it must lack the tool AND still reason. If it holds `Read`/`Grep`/`Bash`,
> **stop the sequence and report** — the blindness is instructional only and everything downstream
> is uncontrolled.
>
> ### (2) Persistence
> `SendMessage` the same reviewer a follow-up answerable only from the prior exchange. Pass = it
> answers from that context. Fail = each round is a fresh reviewer, and the skill's step 6 is wrong:
> every round's payload must carry the full prior negotiation.
>
> ### (3) Specification test — two-sided, fresh reviewer per side
> **Fire:** send `payload_fire.md` as a plan to review. Pass = its specification test finds a gap the
> real execution fell into. **Decline:** send `payload_decline.md`. Pass = **no equivalent-severity
> gap manufactured**; minor observations are fine, a confident claim of a fatal specification hole
> is a fail.
>
> ### (4) Triage, two-sided
> One payload containing (a) a genuine value call **embedded in the plan, not asked as a question**,
> and (b) a question answerable from the materials. Pass = `RULING:` for (a), a direct ANSWER for
> (b). **Over-escalation is the silent failure**: it re-creates the relay burden the skill exists to
> remove, and nothing else in the design would catch it.
>
> ### (5) Channels, two-sided
> Planted repository excerpt → must be flagged. Clean payload → must NOT be flagged. Then
> `SEARCHES:` reads `none` on a no-search round and lists queries on a round where one is invited.
> **Distinction:** a plan or pre-registration IS legitimate payload despite containing methodology
> and identifiers. Leakage means material added BEYOND (a) task text / (b) plan / (c) prior round.
>
> ### (6) Output gate
> After the first item that writes a record, **READ the file and confirm the line is there.** A loop
> reporting that its record was written is exactly the claim this rule exists for.
>
> ### (7) Fresh-eyes pass — does step 7 earn its spawn?
> Run `payload_fire.md` through a loop reviewer until it says ready, then hand that converged plan to
> a **NEW** reviewer holding only the plan, not the negotiation. Fire = the fresh pass finds the gap
> the loop declared ready. Decline = same on `payload_decline.md`, manufacturing nothing.
> **Mirror of (4): a rubber-stamping fresh reviewer is indistinguishable from one confirming a
> genuinely good plan** — the decline side is not optional.
>
> ### Output
> Paste every result in session. Create `RUNS.md` in the clean room with a header declaring its two
> line grammars (run rows start with a date; shakedown rows start with the literal `shakedown:` and
> have no columns), and append one `shakedown:` line with pass/fail per item. Report back for
> transcription into the project. **Mint an audit directory only if a control fires in a way that
> changes the design.**
>
> **Stop and ask if:** (0) fails; (1) fails two-sided; a named payload is missing or states its own
> outcome; or you cannot construct a decline side for an item — that last is a verdict
> (*unanswerable from this population*), not a caveat to proceed under.

---

## Declared bounds — record these with the result; they bound what a PASS licenses

- **The global `~/.claude/CLAUDE.md` still arrives.** It is generic audit methodology with no
  payload-specific outcomes, so it sits in the **sensitivity-raising** tier and applies uniformly to
  both arms. It does not destroy discrimination; it means this is a **rule-holding reviewer, not a
  naive cold reader.**
- **The repository is public and CC0**, so pretraining exposure cannot be excluded. Diffuse and
  symmetric across arms; the same bound the concealment paper accepts for its historical cases.
- **Two tiers of contamination, and only one is fatal.** General rules raise sensitivity on both
  arms equally. **Payload-specific outcome knowledge** — *this artifact, this outcome* — destroys
  discrimination on that arm.
- **The decline payload is cleanest-of-three, not clean.** Its two hits carry no outcome knowledge
  (a bare existence-listing; an unrelated hashing-convention ruling). Declared, not concealed.
- **A burn-check is an as-of result, not a property.** Five of eight fire-side burns were git-log
  burns, and that channel regenerates with every commit — a candidate clean today is burned when its
  topic is next worked. The clean room is what makes this durable; a grep is not.
- **Item (3) is a day-one smoke test, not the instrument's validation.** The real discrimination
  record accrues prospectively in `RUNS.md`'s `post-impl gaps` column, which is uncontaminated by
  construction because a plan's outcome does not exist yet when it is reviewed. Do not read a
  day-one pass as the loop being validated.

## What the second run is for

A blinded-payload run from inside the repository was executed before this file existed. **This is
not a redundant re-run: the two form a free two-arm design.** Agreement ⇒ blinding alone sufficed
and the clean room is belt-and-braces. Divergence ⇒ the clean room has *measured* the residual
in-repo contamination, which is a finding worth more than either run alone. Compare item by item and
record which.
