% ============================================================================
% CONSTRAINT STORY: supermajority_threshold__minoritarian_veto_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_supermajority_threshold__minoritarian_veto_reading, []).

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
 *   constraint_id: supermajority_threshold__minoritarian_veto_reading
 *   human_readable: Supermajority Amendment Threshold (Minoritarian-Veto Reading)
 *   domain: constitutional/political_economy
 *
 * SUMMARY:
 *   This constraint is the supermajority amendment threshold as the
 *   minoritarian-veto reading reads it: a procedural rule that presents
 *   itself as a consensus test and operates as a veto allocated to
 *   structurally over-represented minorities. The kernel is the text every
 *   reading shares (proposal by a supermajority of the legislature,
 *   ratification by a supermajority of the constituent units); what differs
 *   between readings is what the threshold's operation is FOR. This reading
 *   holds that the operative function is entrenchment: the units needed to
 *   block are far fewer than the units needed to pass, their populations are
 *   far smaller, and the constitutional status quo is therefore protected by
 *   exactly those for whom the status quo is most favorable. The constraint
 *   is CLAIMED as a snare from this seat while the metrics are authored
 *   independently from what the arrangement descriptively does; the engine's
 *   computation, not the claim, adjudicates. Sibling readings:
 *   consensus_safeguard_reading (the threshold verifies deep, persistent
 *   consensus rather than transient passion) and adaptive_gradient_reading
 *   (the threshold is an instrument whose legitimacy depends on calibration
 *   to consensus-formation rates and reversibility costs). All three share
 *   the kernel and the procedure and differ on the function, and therefore on
 *   the beneficiary and victim sets.
 *
 * KEY AGENTS:
 *   - small_state_ratification_bloc: Beneficiary and ratification administrator (organized/arbitrage) - holds a decisive veto at a low single-digit population share.
 *   - status_quo_interest_coalitions: Beneficiary (powerful/mobile) - collects the policy dividends of unamendability without running the process.
 *   - constitutional_interpretive_establishment: Beneficiary (institutional/constrained) - gains final interpretive authority as the amendment route closes.
 *   - contemporary_national_majorities: Primary target (organized/trapped) - bears the blocked reform.
 *   - majority_population_jurisdictions: Target (organized/constrained) - majority of the population, minority of ratification units.
 *   - dc_and_territory_residents: Excluded (powerless/trapped) - governed without ratification standing.
 *   - comparative_constitutional_scholars: Analytical observer (analytical/analytical) - measures rigidity, collects nothing.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(supermajority_threshold__minoritarian_veto_reading, 0.62).
domain_priors:suppression_score(supermajority_threshold__minoritarian_veto_reading, 0.55).
domain_priors:theater_ratio(supermajority_threshold__minoritarian_veto_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(supermajority_threshold__minoritarian_veto_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(supermajority_threshold__minoritarian_veto_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(supermajority_threshold__minoritarian_veto_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(supermajority_threshold__minoritarian_veto_reading, accessibility_collapse, 0.75).
narrative_ontology:constraint_metric(supermajority_threshold__minoritarian_veto_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(supermajority_threshold__minoritarian_veto_reading, snare).
narrative_ontology:human_readable(supermajority_threshold__minoritarian_veto_reading, "Supermajority Amendment Threshold (Minoritarian-Veto Reading)").
narrative_ontology:topic_domain(supermajority_threshold__minoritarian_veto_reading, "constitutional/political_economy").

domain_priors:requires_active_enforcement(supermajority_threshold__minoritarian_veto_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(supermajority_threshold__minoritarian_veto_reading, '9993cc61-0863-4653-816b-b70a7f924d18').
narrative_ontology:cs_kernel_codification('9993cc61-0863-4653-816b-b70a7f924d18', fixed_text).
narrative_ontology:cs_authority_grounding('9993cc61-0863-4653-816b-b70a7f924d18', extraction).
narrative_ontology:cs_interpretation_layer_present('9993cc61-0863-4653-816b-b70a7f924d18').
narrative_ontology:cs_reading_relation('9993cc61-0863-4653-816b-b70a7f924d18', supermajority_threshold__consensus_safeguard_reading, coexists_with).
narrative_ontology:cs_reading_relation('9993cc61-0863-4653-816b-b70a7f924d18', supermajority_threshold__adaptive_gradient_reading, influences).
narrative_ontology:cs_axiom('9993cc61-0863-4653-816b-b70a7f924d18', foundational, supermajority_operates_as_minority_veto_not_consensus_test).
narrative_ontology:cs_axiom_status(supermajority_operates_as_minority_veto_not_consensus_test, holdable).
narrative_ontology:cs_axiom_grounding('9993cc61-0863-4653-816b-b70a7f924d18', supermajority_operates_as_minority_veto_not_consensus_test, empirically_contingent).
narrative_ontology:cs_axiom('9993cc61-0863-4653-816b-b70a7f924d18', foundational, entrenched_historical_privilege_has_no_normative_priority_over_contemporary_majority).
narrative_ontology:cs_axiom_status(entrenched_historical_privilege_has_no_normative_priority_over_contemporary_majority, holdable).
narrative_ontology:cs_axiom_grounding('9993cc61-0863-4653-816b-b70a7f924d18', entrenched_historical_privilege_has_no_normative_priority_over_contemporary_majority, deontological).
narrative_ontology:cs_reference_frame('9993cc61-0863-4653-816b-b70a7f924d18', popular_sovereignty_amendment_framework).
narrative_ontology:cs_drift_state('9993cc61-0863-4653-816b-b70a7f924d18', contemporary_entrenchment, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('9993cc61-0863-4653-816b-b70a7f924d18', '').
narrative_ontology:cs_kernel_id(supermajority_threshold__minoritarian_veto_reading, supermajority_threshold).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(supermajority_threshold__minoritarian_veto_reading, small_state_ratification_bloc).
narrative_ontology:constraint_beneficiary(supermajority_threshold__minoritarian_veto_reading, status_quo_interest_coalitions).
narrative_ontology:constraint_beneficiary(supermajority_threshold__minoritarian_veto_reading, constitutional_interpretive_establishment).
narrative_ontology:constraint_victim(supermajority_threshold__minoritarian_veto_reading, contemporary_national_majorities).
narrative_ontology:constraint_victim(supermajority_threshold__minoritarian_veto_reading, majority_population_jurisdictions).
narrative_ontology:constraint_vindicates(supermajority_threshold__minoritarian_veto_reading, judicial_supremacy_doctrine).
narrative_ontology:constraint_vindicates(supermajority_threshold__minoritarian_veto_reading, article_v_exclusivity_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% A bloc of low-population states whose combined share of the national population is a small single-digit percentage but whose number is sufficient to deny the three-quarters ratification threshold. Their legislatures must consent to any change of the constitutional text, so proposals that would alter their own structural weight are dead on arrival. Exit is cheap for them: they simply decline to ratify, at no material cost to themselves, while the proposing coalition exhausts its political capital.
narrative_ontology:constraint_stakeholder(supermajority_threshold__minoritarian_veto_reading, small_state_ratification_bloc, beneficiary,
    organized, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(supermajority_threshold__minoritarian_veto_reading, small_state_ratification_bloc, agenda_setter).

% Organized interests whose policy wins are locked either into the constitutional text or into the structural arrangements the text protects. They do not administer the process; they fund litigation, legislative strategy, and state-level organizing that all presuppose the barrier holding. They can move between courts, legislatures, and states to defend what is already theirs.
narrative_ontology:constraint_stakeholder(supermajority_threshold__minoritarian_veto_reading, status_quo_interest_coalitions, beneficiary,
    powerful, generational, mobile, national).

% The courts and the constitutional-law practice around them hold the final word on what the text means because amending over them is practically impossible. They are bound by the text and cannot rewrite it openly, but every failed amendment is converted into a judicial question. Their authority grows as the amendment route closes, and they cannot step outside the role that growth depends on.
narrative_ontology:constraint_stakeholder(supermajority_threshold__minoritarian_veto_reading, constitutional_interpretive_establishment, beneficiary,
    institutional, generational, constrained, national).

% Clear or supermajority public support for a policy change does not translate into constitutional change: majorities must clear two-thirds of Congress, a malapportioned Senate, and three-quarters of the states, any subset of which may refuse. The only exit would be leaving the constitutional order entirely. They pay in reforms that command majority support and never become law, and in the knowledge that the arithmetic, not the argument, decides.
narrative_ontology:constraint_stakeholder(supermajority_threshold__minoritarian_veto_reading, contemporary_national_majorities, payer,
    organized, biographical, trapped, national).

% Large-population states and metropolitan governments carry the costs of arrangements they cannot alter: they hold a majority of the population but a minority of the ratification units, so structural reforms touching representation, electoral rules, or federal allocation are blocked by units with far smaller populations. They can pursue litigation, interstate compacts, or convention campaigns; every one of those paths is constrained and none is a substitute for the threshold.
narrative_ontology:constraint_stakeholder(supermajority_threshold__minoritarian_veto_reading, majority_population_jurisdictions, payer,
    organized, generational, constrained, national).

% Residents of the federal district and the territories are governed by a constitutional text they had no role in ratifying and cannot block or amend. Their remedy would require the very amendment process that their lack of representation makes unreachable. They would have a great deal to say about the arrangement; they are not in the conversation.
narrative_ontology:constraint_stakeholder(supermajority_threshold__minoritarian_veto_reading, dc_and_territory_residents, excluded,
    powerless, biographical, trapped, local).

% They count amendment rates across constitutions, index rigidity, and compare blocked proposals against measured public support. They neither collect from the barrier nor pay for it; their evidence is what every other seat cites and contests, and none of them can compel a verdict.
narrative_ontology:constraint_stakeholder(supermajority_threshold__minoritarian_veto_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(supermajority_threshold__minoritarian_veto_reading, small_state_ratification_bloc).
narrative_ontology:fixing_cost_class(supermajority_threshold__minoritarian_veto_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Makes constitutional commitments credible across generations: if a bare majority can rewrite the text whenever it holds power, no bargain, no rights guarantee, and no federal structure can be relied on. The threshold raises the price of revision so that the rules under which everyone plans are stable.
% TRANSFER_FUNCTION: Moves veto power over the constitutional text from national majorities to blocking minorities whose seat weight far exceeds their population share, and through those minorities to whichever status-quo interests are aligned with them. The price is paid in reforms that command majority support and never become law.
% ABSENT_VOICES: Residents of the district and territories, who are governed by the text with no ratification standing; future generations, who inherit the settlement with no seat in the process; and the ordinary popular majority, which has no direct role at all because ratification runs through state legislatures rather than referenda. Each would contest the arrangement; none is in the room.
% DISAPPEARANCE_RATIONALE: The barrier is load-bearing for the settlement rather than incidental: without it, the Senate's composition, the electoral college, entrenched rights provisions, and the federal-state allocation would all be revisable by ordinary majoritarian politics within a decade. The ratification bloc and the aligned interest coalitions would mobilize immediately, and the courts would lose the finality that makes their interpretation worth contesting.
% FOUNDING_PROBLEM: To make the union's constitutional bargain credible among states with wildly unequal populations and divergent interests: to prevent transient majorities from dismantling the settlement, and to secure the consent of small states whose equality in the Senate was itself shielded by the process granted to them.
% FOUNDING_PROBLEM_CORROBORATION: The ratification bloc and the aligned status-quo interests attest that the stability problem is still live, citing rapid swings of majoritarian passion. Outside the beneficiary set, comparative constitutional scholarship on amendment rigidity and the reform coalitions attest that the union-inducement problem was solved long ago and that the barrier now serves entrenchment. The parties do not dispute the text; they dispute what problem it still solves.
narrative_ontology:disappearance_verdict(supermajority_threshold__minoritarian_veto_reading, world_rearranges).
narrative_ontology:founding_problem_status(supermajority_threshold__minoritarian_veto_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(supermajority_threshold__minoritarian_veto_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(supermajority_threshold__minoritarian_veto_reading, 'none', 1).
narrative_ontology:epsilon_provenance(supermajority_threshold__minoritarian_veto_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(supermajority_threshold__minoritarian_veto_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(supermajority_threshold__minoritarian_veto_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(supermajority_threshold__minoritarian_veto_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.62 because the barrier's operation is to defeat reforms that hold majority support: at the interval's end, large popular majorities on several policy questions coexist with no amendment path, and the most recently ratified amendment had been pending for two centuries. Suppression is 0.55 - no one is punished for proposing an amendment, but the legal alternative is foreclosed absolutely, leaving revolution, judicial interpretation, or interstate compact as the only exits. Theater is 0.38: thousands of proposals are introduced and staged for votes with no prospect of adoption, and the discourse of a 'living constitution' absorbs the change the text refuses to admit. Accessibility collapse is 0.75 (alternatives exist but all are constrained) and resistance is 0.50 (convention campaigns, reform coalitions, litigants). The claimed type is authored from the reading's structural diagnosis - snare, because the consensus story is cover for entrenchment - and is deliberately NOT reconciled with the metrics. If the engine computes tangled_rope from the same data, that divergence is the measurement this story exists to record. All three tracked metrics share one time grid so every value is asserted at every examined point rather than backfilled.
 *
 * PERSPECTIVAL GAP:
 *   From the ratification bloc's seat the barrier is a prudential safeguard protecting the federal bargain and the states' corporate existence; from the interest coalitions' seat it is a free option against adverse policy; from the trapped majority's seat it is an unaccountable veto exercised by a few percent of the population. The courts sit between: bound by a text they cannot rewrite, and the beneficiary of the fact that no one can amend over them. The engine computes each seat's type from power and exit; the divergence is not a disagreement about facts but about which seat's experience counts as the constraint's function.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries were declared for the three seats that collect from the barrier: the ratification bloc (arbitrage exit, so nearest the beneficiary end), the status-quo interest coalitions (mobile exit, so low but not extreme), and the interpretive establishment (constrained exit, so a middling value that reflects being bound by the text it benefits from). Victims were declared for the seats that pay: contemporary national majorities (trapped, so nearest the target end) and majority-population jurisdictions (constrained, so high but not maximal). District and territory residents and the scholars are not in the beneficiary or victim declarations; the former read as target-side on any derivation, the latter as analytical. No directionality overrides are authored: the beneficiary/victim declarations plus exit modulation already separate the seats, and an override would substitute an assertion for structural data.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the barrier is an inert survival (piton) or an actively used extraction (snare). It is not a piton: the cost-asymmetry test fails, because concentrated beneficiaries - the ratification bloc and the interests aligned with it - profit enough to defend the arrangement, and they do defend it. Nor does the consensus-verification account suffice to make it a rope: the units that block are not the units that must agree, and their populations are far smaller. The mandatrophy question is whether the founding mandate - inducing small states into a union whose stability required entrenchment - has outlived its function. This reading says the union-inducement mandate is dead and the stability mandate is contested; the consensus-safeguard reading says the stability mandate is live. Because the beneficiaries actively maintain the arrangement, the dead-mandate reading yields snare rather than piton.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This story is one reading of the supermajority_threshold kernel. What would the sibling readings change structurally?',
    'Compare against consensus_safeguard_reading (threshold as verification of deep, persistent consensus) and adaptive_gradient_reading (threshold as a calibratable instrument tuned to consensus-formation rates and reversibility costs). All three readings share the kernel and the procedural facts and differ on what the barrier''s operation is for.',
    'If the consensus-safeguard reading is correct, the same threshold is a coordination device with negligible extraction; if the adaptive-gradient reading is correct, the extraction is a calibration error rather than a structural feature. The beneficiary and victim sets differ across all three.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer structure for the supermajority_threshold kernel reading.').

omega_variable(
    minimal_blocking_coalition_population_share,
    'What population share does the smallest blocking coalition represent at each veto point?',
    'Census arithmetic: the number of smallest states needed to deny three-quarters ratification, the number of senators needed to deny two-thirds, and the corresponding shares at state-constitutional level.',
    'If the minimal blocker is a low single-digit share of the population, the consensus-verification reading is empirically untenable and the snare classification is supported; if the blocker is a large share, the minoritarian-veto diagnosis weakens substantially.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(minimal_blocking_coalition_population_share, empirical, 'Population weight of the smallest blocking coalition.').

omega_variable(
    coordination_extraction_separability,
    'Is the stability function separable from the entrenchment function, or is entrenchment the price of stability?',
    'Comparative evidence from constitutions with different amendment thresholds and different entrenchment profiles - for example lower thresholds paired with strong bicameral or judicial safeguards. If stability survives while entrenchment falls, the functions are separable.',
    'If separable, the barrier is a snare riding on a coordination story; if inseparable, it is a tangled rope with genuine asymmetric extraction. The claimed type and the engine''s computed type diverge exactly on this question.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the barrier''s stability function and entrenchment function are structurally separable.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(supermajority_threshold__minoritarian_veto_reading, 0, 235).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(supe_tr_t0, supermajority_threshold__minoritarian_veto_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(supe_tr_t47, supermajority_threshold__minoritarian_veto_reading, theater_ratio, 47, 0.12).
narrative_ontology:measurement(supe_tr_t94, supermajority_threshold__minoritarian_veto_reading, theater_ratio, 94, 0.18).
narrative_ontology:measurement(supe_tr_t141, supermajority_threshold__minoritarian_veto_reading, theater_ratio, 141, 0.26).
narrative_ontology:measurement(supe_tr_t188, supermajority_threshold__minoritarian_veto_reading, theater_ratio, 188, 0.33).
narrative_ontology:measurement(supe_tr_t235, supermajority_threshold__minoritarian_veto_reading, theater_ratio, 235, 0.38).

% Extraction over time
narrative_ontology:measurement(supe_be_t0, supermajority_threshold__minoritarian_veto_reading, base_extractiveness, 0, 0.12).
narrative_ontology:measurement(supe_be_t47, supermajority_threshold__minoritarian_veto_reading, base_extractiveness, 47, 0.22).
narrative_ontology:measurement(supe_be_t94, supermajority_threshold__minoritarian_veto_reading, base_extractiveness, 94, 0.25).
narrative_ontology:measurement(supe_be_t141, supermajority_threshold__minoritarian_veto_reading, base_extractiveness, 141, 0.33).
narrative_ontology:measurement(supe_be_t188, supermajority_threshold__minoritarian_veto_reading, base_extractiveness, 188, 0.52).
narrative_ontology:measurement(supe_be_t235, supermajority_threshold__minoritarian_veto_reading, base_extractiveness, 235, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(supe_su_t0, supermajority_threshold__minoritarian_veto_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(supe_su_t47, supermajority_threshold__minoritarian_veto_reading, suppression_requirement, 47, 0.26).
narrative_ontology:measurement(supe_su_t94, supermajority_threshold__minoritarian_veto_reading, suppression_requirement, 94, 0.34).
narrative_ontology:measurement(supe_su_t141, supermajority_threshold__minoritarian_veto_reading, suppression_requirement, 141, 0.42).
narrative_ontology:measurement(supe_su_t188, supermajority_threshold__minoritarian_veto_reading, suppression_requirement, 188, 0.48).
narrative_ontology:measurement(supe_su_t235, supermajority_threshold__minoritarian_veto_reading, suppression_requirement, 235, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(supermajority_threshold__minoritarian_veto_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(supermajority_threshold__minoritarian_veto_reading, supermajority_threshold__consensus_safeguard_reading).
narrative_ontology:affects_constraint(supermajority_threshold__minoritarian_veto_reading, supermajority_threshold__adaptive_gradient_reading).

% DUAL FORMULATION NOTE:
% Constraint family: supermajority_threshold. The three readings are one kernel decomposed by the epsilon-invariance principle - each has its own extraction value, beneficiary set, and type. The consensus-safeguard reading supplies the legitimating account this reading contests; the adaptive-gradient reading consumes the entrenchment diagnosis as input to calibration. The schema carries only outgoing edges, so both siblings are recorded here as affected by this reading's legitimacy pressure, while the family coupling is genuinely mutual.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
