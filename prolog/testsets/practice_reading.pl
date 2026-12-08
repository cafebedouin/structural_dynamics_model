% ============================================================================
% CONSTRAINT STORY: practice_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_practice_reading, []).

:- use_module(constraint_indexing).
:- use_module(domain_priors).
:- use_module(narrative_ontology).

% --- Constraint Identity Rule (DP-001: ε-Invariance) ---
% Each constraint story must have a single, stable base extractiveness (ε).
% If changing the observable used to evaluate this constraint would change ε,
% you are looking at two distinct constraints. Write separate .pl files for
% each, link them with affects_constraint/2, and document the relationship
% in both files' narrative context sections.
%
% The context tuple is CLOSED at arity 4: (P, T, E, S).
% Do not add measurement_basis, beneficiary/victim, or any other arguments.
% Linter Rule 23 enforces context/4.
%
% See: epsilon_invariance_principle.md

% --- Namespace Hooks (Required for loading) ---
:- multifile
    domain_priors:base_extractiveness/2,
    domain_priors:suppression_score/2,
    domain_priors:theater_ratio/2,
    domain_priors:requires_active_enforcement/1,
    narrative_ontology:has_sunset_clause/1,
    narrative_ontology:interval/3,
    narrative_ontology:measurement/5,
    narrative_ontology:constraint_metric/3,
    narrative_ontology:constraint_beneficiary/2,
    narrative_ontology:constraint_victim/2,
    narrative_ontology:constraint_claim/2,
    narrative_ontology:constraint_vindicates/2,
    narrative_ontology:affects_constraint/2,
    narrative_ontology:coordination_type/2,
    narrative_ontology:boltzmann_floor_override/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
    narrative_ontology:cs_interpretation_layer_present/1,
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_reference_frame/2,
    narrative_ontology:cs_drift_state/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: practice_reading
 *   human_readable: Objectivity-as-Practice: The Seat-Visitation Reading
 *   domain: epistemology/standpoint_theory/philosophy_of_social_science
 *
 * SUMMARY:
 *   This constraint is one reading of the contested 'objectivity ideal'
 *   kernel: the claim that inquiry can be, should be, or is in some sense
 *   already, objective. The practice reading holds that objectivity is never
 *   a state achieved but an endless activity of visiting other seats
 *   (standpoints, positions, interests) and checking what moves when you
 *   occupy them; correspondingly, a user of this reading must report which
 *   seats have been visited rather than announce having arrived at the
 *   objective account. This is structurally distinct from the convergentist
 *   reading (objectivity as a limit of inquiry that can in principle be
 *   approached and in some domains reached), the standpoint-emancipatory
 *   reading (certain subjugated standpoints carry superior epistemic access
 *   and the practice terminates, normatively, in centering them), and the
 *   Haackian access reading (objectivity as reliable causal contact with a
 *   mind-independent world, assessed by evidentiary warrant rather than
 *   seat-touring). Each of these is a separate constraint with its own
 *   epsilon; this file authors only the practice reading, as the standing
 *   arrangement under contest from the practice reading's own lights — the
 *   seat-visitation discipline as it is actually enforced in review,
 *   training, and citation practice.
 *
 * KEY AGENTS:
 *   - methodological_reformers: agenda_setter (institutional/arbitrage) - administer and enforce the seat-card norm
 *   - seat_card_auditors: beneficiary (organized/mobile) - gatekeep adequacy of seat-lists, gaining durable authority
 *   - junior_researchers_seeking_rigor_markers: beneficiary/payer (moderate/constrained) - gain cheap rigor signaling, pay in open-ended revision
 *   - researchers_under_publication_deadlines: payer (moderate/constrained) - bear the cost of perpetually undischarged burden of proof
 *   - practitioners_needing_actionable_verdicts: payer (powerless/trapped) - need closure the reading structurally withholds
 *   - policy_audiences_awaiting_closure: payer (powerless/trapped) - receive open ledgers instead of settled claims
 *   - standpoint_theorists_as_authority: excluded (organized/constrained) - object that seat-touring flattens epistemic asymmetry
 *   - philosophers_of_science_observers: observer (analytical/analytical) - track institutional friction against the reading's refusal of terminal verdicts
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(practice_reading, 0.38).
domain_priors:suppression_score(practice_reading, 0.42).
domain_priors:theater_ratio(practice_reading, 0.33).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(practice_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(practice_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(practice_reading, theater_ratio, 0.33).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(practice_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(practice_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(practice_reading, tangled_rope).
narrative_ontology:human_readable(practice_reading, "Objectivity-as-Practice: The Seat-Visitation Reading").
narrative_ontology:topic_domain(practice_reading, "epistemology/standpoint_theory/philosophy_of_social_science").

domain_priors:requires_active_enforcement(practice_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(practice_reading, 'ae2b9015-a51b-4f83-9c21-b7a006835616').
narrative_ontology:cs_kernel_codification('ae2b9015-a51b-4f83-9c21-b7a006835616', distributed).
narrative_ontology:cs_authority_grounding('ae2b9015-a51b-4f83-9c21-b7a006835616', practice).
narrative_ontology:cs_interpretation_layer_present('ae2b9015-a51b-4f83-9c21-b7a006835616').
narrative_ontology:cs_reading_relation('ae2b9015-a51b-4f83-9c21-b7a006835616', practice_reading__convergentist_reading, forecloses).
narrative_ontology:cs_reading_relation('ae2b9015-a51b-4f83-9c21-b7a006835616', practice_reading__standpoint_emancipatory_reading, coexists_with).
narrative_ontology:cs_reading_relation('ae2b9015-a51b-4f83-9c21-b7a006835616', practice_reading__haackian_access_reading, influences).
narrative_ontology:cs_axiom('ae2b9015-a51b-4f83-9c21-b7a006835616', foundational, no_terminal_verdict_ever_licensed).
narrative_ontology:cs_axiom_status(no_terminal_verdict_ever_licensed, holdable).
narrative_ontology:cs_axiom_grounding('ae2b9015-a51b-4f83-9c21-b7a006835616', no_terminal_verdict_ever_licensed, conventional).
narrative_ontology:cs_axiom('ae2b9015-a51b-4f83-9c21-b7a006835616', foundational, burden_of_inquiry_never_fully_discharges).
narrative_ontology:cs_axiom_status(burden_of_inquiry_never_fully_discharges, holdable).
narrative_ontology:cs_axiom_grounding('ae2b9015-a51b-4f83-9c21-b7a006835616', burden_of_inquiry_never_fully_discharges, instrumental).
narrative_ontology:cs_reference_frame('ae2b9015-a51b-4f83-9c21-b7a006835616', view_from_nowhere_default).
narrative_ontology:cs_drift_state('ae2b9015-a51b-4f83-9c21-b7a006835616', post_standpoint_critique_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('ae2b9015-a51b-4f83-9c21-b7a006835616', '').
narrative_ontology:cs_kernel_id(practice_reading, objectivity_ideal).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(practice_reading, methodological_reformers).
narrative_ontology:constraint_beneficiary(practice_reading, seat_card_auditors).
narrative_ontology:constraint_beneficiary(practice_reading, junior_researchers_seeking_rigor_markers).
narrative_ontology:constraint_victim(practice_reading, researchers_under_publication_deadlines).
narrative_ontology:constraint_victim(practice_reading, practitioners_needing_actionable_verdicts).
narrative_ontology:constraint_victim(practice_reading, policy_audiences_awaiting_closure).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(practice_reading, junior_researchers_seeking_rigor_markers).
narrative_ontology:constraint_vindicates(practice_reading, objectivity_as_ongoing_practice_not_achieved_state).
narrative_ontology:constraint_vindicates(practice_reading, perpetual_burden_of_further_inquiry).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Advance the seat-visitation discipline as the correct operational form of objectivity claims within journals, grant panels, and methods courses. They administer the norm: a paper or report that announces 'this is the objective account' without listing which seats were checked is treated as methodologically deficient. They do not personally bear the cost of the endless revisiting requirement; they set and enforce it.
narrative_ontology:constraint_stakeholder(practice_reading, methodological_reformers, agenda_setter,
    institutional, generational, arbitrage, national).

% Peer reviewers, methods editors, and standpoint-theory specialists who adjudicate whether a seat-list is adequate. Their expertise becomes newly indispensable once 'announce arrival' is barred and 'declare visited seats' becomes the required form — they gain a durable gatekeeping role auditing an inherently open-ended practice.
narrative_ontology:constraint_stakeholder(practice_reading, seat_card_auditors, beneficiary,
    organized, biographical, mobile, national).

% Early-career scholars can signal rigor cheaply by performing seat-enumeration rituals (citing more standpoints, listing more checked positions) without needing to resolve a substantive dispute. This helps them pass review, but it also commits them to open-ended revision obligations that never discharge, which can stall dissertations and tenure cases awaiting a 'final' account.
narrative_ontology:constraint_stakeholder(practice_reading, junior_researchers_seeking_rigor_markers, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(practice_reading, junior_researchers_seeking_rigor_markers, payer).

% Must submit findings for publication, funding renewal, or policy briefs, but the practice-reading of objectivity bars them from asserting that an account is complete. Any claim to have 'arrived' can be challenged for not yet having visited seat X, extending the writing and defense cycle indefinitely and making timely closure structurally unavailable.
narrative_ontology:constraint_stakeholder(practice_reading, researchers_under_publication_deadlines, payer,
    moderate, biographical, constrained, national).

% Clinicians, caseworkers, and frontline decision-makers who need a usable determination now (is this diagnosis reliable, is this policy evidence sufficient) rather than a running tally of seats visited. The practice reading offers them no terminal verdict to act on; they absorb the cost of unresolved epistemic status in situations demanding a decision today.
narrative_ontology:constraint_stakeholder(practice_reading, practitioners_needing_actionable_verdicts, payer,
    powerless, immediate, trapped, regional).

% Legislators, juries, and publics who receive expert testimony expecting a settled claim. Under this reading, the honest expert report is a list of checked standpoints with an open burden still outstanding, which can be exploited by bad-faith actors to claim 'the science isn't settled' indefinitely, or can simply fail to deliver the closure the audience needs to act.
narrative_ontology:constraint_stakeholder(practice_reading, policy_audiences_awaiting_closure, payer,
    powerless, immediate, trapped, national).

% Scholars who hold that certain marginalized standpoints carry epistemically privileged access would object that endless seat-visitation treats all seats as interchangeable stops on a tour, flattening the asymmetry they consider central. Their emancipatory framing is a sibling reading, not represented in this constraint's own operation, so their objection is heard, if at all, only in inter-reading dispute, not inside this constraint's enforcement machinery.
narrative_ontology:constraint_stakeholder(practice_reading, standpoint_theorists_as_authority, excluded,
    organized, generational, constrained, national).

% Track how the practice-reading interacts with institutional incentives (tenure clocks, grant cycles, courtroom deadlines) that demand terminal verdicts the reading structurally refuses to supply, and assess whether the seat-card discipline is genuine epistemic humility or a procedural stall.
narrative_ontology:constraint_stakeholder(practice_reading, philosophers_of_science_observers, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(practice_reading, seat_card_auditors).
narrative_ontology:fixing_cost_class(practice_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Genuinely solves the problem of false summit claims in situated, perspective-laden inquiry: by requiring a running declaration of which seats have been checked (rather than a claim to have reached 'the' objective view), it coordinates against premature closure and against any single standpoint silently universalizing itself as neutral.
% TRANSFER_FUNCTION: Moves the burden of proof perpetually onto whoever is making a claim, and moves gatekeeping authority to whoever adjudicates seat-list adequacy (reviewers, methods specialists); it moves usable closure away from practitioners and policy audiences who need a terminal verdict to act, converting what would be a deliverable into an open ledger.
% ABSENT_VOICES: Standpoint-emancipatory readers, who think some seats are epistemically load-bearing in ways that 'keep visiting more seats' flattens; convergentist readers, who think the practice can and does terminate in warranted convergence; practitioners under time pressure, whose need for closure is treated as an epistemic vice (premature arrival) rather than a legitimate constraint on the inquiry.
% DISAPPEARANCE_RATIONALE: If the seat-visitation discipline vanished, methodological reformers and seat-card auditors would lose a gatekeeping practice and a locus of expertise; researchers and policy audiences might gain faster closure but would lose a check against false summits. Whether the world 'rearranges' (gatekeepers lose a role, bad-faith closure claims proliferate) or stays roughly the same (practitioners continue reaching for pragmatic verdicts regardless, as they already informally do) is itself disputed between the reading's defenders and its critics.
% FOUNDING_PROBLEM: Classical objectivity claims ('the view from nowhere,' 'the neutral observer') were repeatedly shown to smuggle in an unmarked standpoint as if it were no standpoint at all, producing false universals that happened to match the position of whoever was already dominant in the inquiry.
% FOUNDING_PROBLEM_CORROBORATION: Historians and sociologists of science outside the methodological-reform community (e.g., documenting cases of unmarked male, Western, or disciplinary defaults presented as neutral) corroborate that the false-universal problem recurs. However, no corroborating source from OUTSIDE the practice-reading's own advocates attests that endless non-terminating revisitation (rather than some terminating correction procedure) is the necessary or even the best solution to that live problem; practitioners and convergentist epistemologists dispute this specific remedy while agreeing the founding problem is real.
narrative_ontology:disappearance_verdict(practice_reading, contested).
narrative_ontology:founding_problem_status(practice_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(practice_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-07',
    'unspecified', 'agent/example_platform_commission.json',
    'claude-sonnet-5', 'unspecified').
narrative_ontology:story_seed(practice_reading, 'none', 1).
narrative_ontology:epsilon_provenance(practice_reading, 0.38, 'claude-sonnet-5', 'seated_skepticism_2026_20261207_230032', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(practice_reading_tests).
:- end_tests(practice_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.38 at interval end) because the practice genuinely coordinates against false-universal claims (a real function), but it also generates a standing toll on anyone needing closure: the toll is not direct rent extraction in a market sense but a structural transfer of epistemic authority to whoever adjudicates seat-list adequacy, which rises over the measured interval as the seat-card discipline becomes institutionalized in review norms (theater_ratio rising from 0.14 to 0.33 reflects increasing performative seat-enumeration — citing standpoints as a rigor ritual rather than as live substantive checks). Suppression is moderate (0.42): the constraint does not forbid alternative readings outright, but it does make 'announcing arrival' a methodologically punishable move within its own institutional footprint, which forecloses the convergentist move of declaring a warranted terminal account from inside venues the reformers control. Accessibility_collapse is low (0.3) and resistance is moderately high (0.55) because sibling readings remain live, contested positions in the wider field — this is not a mountain; alternatives are visibly defended by convergentist and Haackian camps, and practitioners actively push back against open-ended non-closure when it collides with deadline-bound decisions.
 *
 * DIRECTIONALITY LOGIC:
 *   Methodological reformers and seat-card auditors sit near the beneficiary end: they administer and adjudicate a practice whose enforcement mechanism (bar on announcing arrival) is precisely what makes their gatekeeping role durable and non-obsolescing — an endless practice never graduates its auditors. Junior researchers are structurally mixed: the seat-card form is cheap to perform and helps them pass review (beneficiary), but it also binds them to a standard that cannot be satisfied once and for all (payer) — hence the dual role. Researchers under deadline, practitioners needing verdicts, and policy audiences sit near the full-target end: trapped or constrained exit, no capacity to simply opt out of the norm if they want their work taken seriously in the reformers' venues, and the reading's core operational form (declare/list/stake, never announce) is structurally what prevents them from ever discharging the burden.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem — false universals smuggling an unmarked standpoint as neutral — is still live, which blocks a simple 'mandatrophy resolved' verdict; the practice reading cannot be dismissed as pure inertia. But the corroboration record shows contestation precisely on whether endless non-terminating revisitation is the necessary remedy to that live problem, versus a terminating correction procedure (convergentist) or a centering move (emancipatory) solving the same problem with an actual discharge condition. The classification as tangled_rope rather than snare or mountain follows from this: there is a genuine coordination function (blocking false-universal claims) running through the same structure that extracts a standing toll from closure-needing parties (open-ended burden, auditor gatekeeping) — both are present simultaneously, which is exactly what distinguishes a tangled rope from either a pure rope (no victim) or a pure snare (no genuine coordination function).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    practice_reading_kernel_identity,
    'Is ''the objectivity ideal'' kernel genuinely one commitment read four incompatible ways, or are the four readings actually responses to four different founding problems that happen to share a label?',
    'Trace each reading''s own genealogical account of what problem it was built to solve; compare whether the problems are the same problem under different descriptions or genuinely distinct problems (false-universal smuggling vs. warranted-convergence skepticism vs. epistemic-privilege erasure vs. causal-access skepticism).',
    'If the problems are genuinely distinct, ''objectivity ideal'' is not one kernel with four readings but a colloquial label covering four loosely associated kernels, which would require decomposing the network edges differently (siblings rather than readings).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(practice_reading_kernel_identity, conceptual, 'Whether the four-reading kernel structure is genuine or a labeling artifact.').

omega_variable(
    nonterminaton_necessity,
    'Does blocking false-universal claims actually require a non-terminating practice, or would a terminating correction procedure (fix the standpoint, issue a corrected verdict, close the file) solve the same founding problem without the standing toll on closure-needing parties?',
    'Compare domains where the convergentist reading''s terminating-correction model has in fact produced durable, non-regressing objectivity gains (e.g., bias-corrected statistical estimators) against domains where the practice reading''s non-terminating model is actively used; check whether the terminating cases later required re-opening (vindicating practice reading) or held (vindicating convergentist reading).',
    'If terminating corrections hold without later re-opening in a representative set of cases, the practice reading''s core structural claim (no terminal verdict is ever licensed) is falsified as a general necessity and the constraint''s coordination function shrinks to a special-case warning rather than a standing discipline, which would lower its claimed extractiveness-justifying coordination weight substantially.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(nonterminaton_necessity, empirical, 'Whether non-termination is required by the founding problem or is a separable, contestable add-on.').

omega_variable(
    seat_card_capture_risk,
    'Has the seat-card discipline been captured by methodological reformers and auditors as a credentialing gate, independent of whether it still tracks the founding problem well?',
    'Longitudinal study of review outcomes: do papers rejected for inadequate seat-lists differ in actual standpoint-coverage from accepted papers, or does acceptance track citation-count of fashionable seats regardless of substantive coverage?',
    'If seat-card adequacy tracks fashionable citation rather than substantive standpoint coverage, the theater_ratio is understated and the constraint is closer to a performative gatekeeping mechanism (tangled_rope sliding toward snare) than a genuine epistemic safeguard.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(seat_card_capture_risk, empirical, 'Whether seat-card enforcement has drifted from substance to credentialing theater.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(practice_reading, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prac_tr_t0, practice_reading, theater_ratio, 0, 0.14).
narrative_ontology:measurement(prac_tr_t4, practice_reading, theater_ratio, 4, 0.18).
narrative_ontology:measurement(prac_tr_t8, practice_reading, theater_ratio, 8, 0.22).
narrative_ontology:measurement(prac_tr_t12, practice_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(prac_tr_t16, practice_reading, theater_ratio, 16, 0.29).
narrative_ontology:measurement(prac_tr_t20, practice_reading, theater_ratio, 20, 0.31).
narrative_ontology:measurement(prac_tr_t24, practice_reading, theater_ratio, 24, 0.33).

% Extraction over time
narrative_ontology:measurement(prac_be_t0, practice_reading, base_extractiveness, 0, 0.22).
narrative_ontology:measurement(prac_be_t4, practice_reading, base_extractiveness, 4, 0.26).
narrative_ontology:measurement(prac_be_t8, practice_reading, base_extractiveness, 8, 0.3).
narrative_ontology:measurement(prac_be_t12, practice_reading, base_extractiveness, 12, 0.33).
narrative_ontology:measurement(prac_be_t16, practice_reading, base_extractiveness, 16, 0.35).
narrative_ontology:measurement(prac_be_t20, practice_reading, base_extractiveness, 20, 0.37).
narrative_ontology:measurement(prac_be_t24, practice_reading, base_extractiveness, 24, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(prac_su_t0, practice_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(prac_su_t4, practice_reading, suppression_requirement, 4, 0.33).
narrative_ontology:measurement(prac_su_t8, practice_reading, suppression_requirement, 8, 0.35).
narrative_ontology:measurement(prac_su_t12, practice_reading, suppression_requirement, 12, 0.37).
narrative_ontology:measurement(prac_su_t16, practice_reading, suppression_requirement, 16, 0.39).
narrative_ontology:measurement(prac_su_t20, practice_reading, suppression_requirement, 20, 0.41).
narrative_ontology:measurement(prac_su_t24, practice_reading, suppression_requirement, 24, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(practice_reading, identity_coordination).
narrative_ontology:boltzmann_floor_override(practice_reading, 0.1).
narrative_ontology:affects_constraint(practice_reading, convergentist_reading).
narrative_ontology:affects_constraint(practice_reading, standpoint_emancipatory_reading).
narrative_ontology:affects_constraint(practice_reading, haackian_access_reading).

% DUAL FORMULATION NOTE:
% This story is one of four sibling readings of the objectivity_ideal kernel. The convergentist_reading authors a terminating-correction model of objectivity (lower suppression, lower standing toll, but contested on whether convergence genuinely occurs); the standpoint_emancipatory_reading authors centering of epistemically privileged standpoints as the practice's termination condition (different beneficiary/victim structure — centers certain standpoint-holders as beneficiaries rather than auditors); the haackian_access_reading authors warranted evidentiary contact with a mind-independent world, assessed independently of seat-touring. Each sibling carries its own epsilon and stakeholder structure; this file's epsilon (0.38) describes only the practice reading's own enforced seat-card discipline and must not be averaged with or substituted for any sibling's value.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
