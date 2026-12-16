% ============================================================================
% CONSTRAINT STORY: montevideo_statehood_criteria__hybrid_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_montevideo_statehood_criteria__hybrid_reading, []).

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
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: montevideo_statehood_criteria__hybrid_reading
 *   human_readable: Legitimacy-Conditioned Statehood (Hybrid Montevideo Reading)
 *   domain: international_law/political_philosophy
 *
 * SUMMARY:
 *   This story is one reading of the montevideo_statehood_criteria kernel:
 *   the hybrid_reading, on which the four objective criteria (population,
 *   territory, government, capacity for foreign relations) are necessary but
 *   not sufficient, because normative legitimacy (democratic governance,
 *   human rights, non-aggression) is also required. The standing arrangement
 *   the story assesses is the international recognition system as it actually
 *   operates; the reading's own view is that the arrangement falls short of
 *   its legitimacy standard, which is why extractiveness is authored
 *   substantially above zero even though the reading is normatively
 *   attractive. The constraint is claimed as tangled rope: a genuine
 *   coordination grammar for statehood that also carries asymmetric
 *   extraction, since the legitimacy test is administered by the states that
 *   benefit from it and applied selectively. The metrics are authored
 *   descriptively and are not tuned to the claim.
 *
 * KEY AGENTS:
 *   - liberal_democratic_states: agenda setters and beneficiaries (institutional/arbitrage) - author the legitimacy standard and gain justification for recognition denial
 *   - un_security_council_veto_holders: legal gatekeepers (institutional/arbitrage) - UN membership recommendation and strategic trading of recognition
 *   - non_liberal_secessionists: primary targets (organized/trapped) - meet objective criteria, fail the legitimacy test
 *   - democratic_unrecognized_entities: targets and empirical check (organized/constrained) - meet the legitimacy test, still excluded
 *   - populations_subject_to_regime_change: targets (powerless/trapped) - bear intervention justified by legitimacy deficits
 *   - stateless_peoples_without_territorial_control: excluded voices (powerless/trapped) - no standing in recognition proceedings
 *   - international_law_scholars: analytical observers (analytical/analytical) - argue the competing readings
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(montevideo_statehood_criteria__hybrid_reading, 0.62).
domain_priors:suppression_score(montevideo_statehood_criteria__hybrid_reading, 0.72).
domain_priors:theater_ratio(montevideo_statehood_criteria__hybrid_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(montevideo_statehood_criteria__hybrid_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(montevideo_statehood_criteria__hybrid_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(montevideo_statehood_criteria__hybrid_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(montevideo_statehood_criteria__hybrid_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(montevideo_statehood_criteria__hybrid_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(montevideo_statehood_criteria__hybrid_reading, tangled_rope).
narrative_ontology:human_readable(montevideo_statehood_criteria__hybrid_reading, "Legitimacy-Conditioned Statehood (Hybrid Montevideo Reading)").
narrative_ontology:topic_domain(montevideo_statehood_criteria__hybrid_reading, "international_law/political_philosophy").

domain_priors:requires_active_enforcement(montevideo_statehood_criteria__hybrid_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(montevideo_statehood_criteria__hybrid_reading, 'dc76da5c-98db-40a4-b8e7-96b54492e3d2').
narrative_ontology:cs_kernel_codification('dc76da5c-98db-40a4-b8e7-96b54492e3d2', distributed).
narrative_ontology:cs_authority_grounding('dc76da5c-98db-40a4-b8e7-96b54492e3d2', distributed).
narrative_ontology:cs_reading_relation('dc76da5c-98db-40a4-b8e7-96b54492e3d2', montevideo_statehood_criteria__declaratory_reading, forecloses).
narrative_ontology:cs_reading_relation('dc76da5c-98db-40a4-b8e7-96b54492e3d2', montevideo_statehood_criteria__constitutive_reading, influences).
narrative_ontology:cs_axiom('dc76da5c-98db-40a4-b8e7-96b54492e3d2', foundational, normative_legitimacy_is_necessary_for_statehood).
narrative_ontology:cs_axiom_status(normative_legitimacy_is_necessary_for_statehood, holdable).
narrative_ontology:cs_axiom_grounding('dc76da5c-98db-40a4-b8e7-96b54492e3d2', normative_legitimacy_is_necessary_for_statehood, deontological).
narrative_ontology:cs_axiom('dc76da5c-98db-40a4-b8e7-96b54492e3d2', secondary, legitimacy_deficit_licenses_recognition_denial).
narrative_ontology:cs_axiom_status(legitimacy_deficit_licenses_recognition_denial, holdable).
narrative_ontology:cs_axiom_grounding('dc76da5c-98db-40a4-b8e7-96b54492e3d2', legitimacy_deficit_licenses_recognition_denial, instrumental).
narrative_ontology:cs_created_at('dc76da5c-98db-40a4-b8e7-96b54492e3d2', '').
narrative_ontology:cs_kernel_id(montevideo_statehood_criteria__hybrid_reading, montevideo_statehood_criteria).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(montevideo_statehood_criteria__hybrid_reading, liberal_democratic_states).
narrative_ontology:constraint_victim(montevideo_statehood_criteria__hybrid_reading, non_liberal_secessionists).
narrative_ontology:constraint_victim(montevideo_statehood_criteria__hybrid_reading, democratic_unrecognized_entities).
narrative_ontology:constraint_victim(montevideo_statehood_criteria__hybrid_reading, populations_subject_to_regime_change).
narrative_ontology:constraint_vindicates(montevideo_statehood_criteria__hybrid_reading, democratic_entitlement_theory).
narrative_ontology:constraint_vindicates(montevideo_statehood_criteria__hybrid_reading, responsibility_to_protect).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Author and administer the legitimacy standard: their own regime type is the template for 'democratic governance', and their diplomats, courts, and aid agencies write and audit recognition decisions. They gain normative justification for withholding recognition from governments they oppose, and standing to intervene in the name of legitimacy. Because they can defect from the standard when strategy demands, the rule binds them least.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__hybrid_reading, liberal_democratic_states, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(montevideo_statehood_criteria__hybrid_reading, liberal_democratic_states, beneficiary).

% Hold the legal gate: UN membership requires a Security Council recommendation that any one of the five can block. They trade recognition for strategic concessions and shelter client entities. Several of them reject the legitimacy criterion in their own doctrine, invoking the objective criteria to defend allies and the legitimacy language to criticize rivals. Their exposure to the rule is low; their control over others' status is high. Several members of this seat also occupy the liberal-democratic seat.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__hybrid_reading, un_security_council_veto_holders, agenda_setter,
    institutional, generational, arbitrage, global).

% Win de facto control of territory and government, often satisfying the four objective criteria, but fail the legitimacy test as applied by the states that would recognize them: their governments are not democratic, their rights records are poor, or they are labeled proxies. They stay outside treaty systems, borrowing markets, and UN membership, sometimes for decades, and their populations carry the cost. Exit would require a political transformation that recognition would itself help produce, so the door is circular.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__hybrid_reading, non_liberal_secessionists, payer,
    organized, generational, trapped, regional).

% Govern democratically, respect rights, and control territory, yet remain unrecognized because the states that could recognize them have strategic reasons not to: alliance obligations to the parent state, great-power alignment, or fear of precedent. They meet the legitimacy criterion and are still excluded, which is the empirical check on whether legitimacy is the operative rule. They survive through informal trade and partial recognition; exit is constrained rather than closed.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__hybrid_reading, democratic_unrecognized_entities, payer,
    organized, generational, constrained, regional).

% Live inside states whose governments are declared illegitimate, and bear the consequences of both the repression and the intervention, sanctions, or alternative-government recognition justified by that declaration. They have no seat where the legitimacy determination is made. Their horizon is biographical: they live with the outcome, and they cannot leave.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__hybrid_reading, populations_subject_to_regime_change, payer,
    powerless, biographical, trapped, national).

% Claim peoplehood and self-determination but control no territory or government that the criteria can recognize, so they are not parties to recognition proceedings at all. They would argue that the criteria track state capacity and liberal conformity rather than popular sovereignty, but they have no standing to raise it.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__hybrid_reading, stateless_peoples_without_territorial_control, excluded,
    powerless, generational, trapped, regional).

% Analyze the criteria, defend competing readings, and supply the doctrinal vocabulary states use. They neither collect the gains nor bear the costs; they move between readings as argumentative commitments rather than as situations.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__hybrid_reading, international_law_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(montevideo_statehood_criteria__hybrid_reading, liberal_democratic_states).
narrative_ontology:fixing_cost_class(montevideo_statehood_criteria__hybrid_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Gives the international system a shared answer to which entities count as states, so that treaties, UN membership, sovereign borrowing, diplomatic relations, and immunity can be transacted without relitigating status case by case. The legitimacy layer adds a second coordination aim: aligning recognition with the domestic quality of governments so that the status system does not reward conquest or repression.
% TRANSFER_FUNCTION: Moves recognition, and with it treaty capacity, UN membership, borrowing access, and immunity, toward or away from candidate entities. It also moves normative authority and strategic discretion toward the established states that apply the criteria, and moves the costs of exclusion onto entities that fail the legitimacy test and onto populations targeted by interventions justified under it.
% ABSENT_VOICES: The people living in unrecognized entities and in states subjected to legitimacy-based intervention have no seat where recognition and enforcement are decided; stateless peoples without territorial control are not parties to the proceedings at all; non-liberal secessionists appear only as the object of the test. They would object that the criteria measure capacity and liberal conformity rather than peoplehood, and that the legitimacy language is applied to them but not to the states that recognize each other.
% DISAPPEARANCE_RATIONALE: Recognition is load-bearing for treaties, membership, borrowing, and immunity. If the criteria vanished overnight, entities in de facto control would be treated as states within weeks, the UN membership roll would fracture into bilateral recognitions, and the legal vocabulary for intervention would lose its anchor (though not its motives). Some arrangement would be rebuilt because the underlying coordination problem is real; the specific legitimacy layer would not necessarily return.
% FOUNDING_PROBLEM: Interwar and wartime experience: the system needed a common minimum for statehood so that sovereignty could be organized without every contested claim becoming a war, and so that entities created by aggression could not be legitimized by recognition alone. The legitimacy layer was added later so that the criteria would not ratify effective control won by conquest or sustained by repression.
% FOUNDING_PROBLEM_CORROBORATION: International law scholarship and the ICJ's 2010 Kosovo advisory opinion attest the coordination problem from outside the benefiting states: the Court held that a declaration of independence is not illegal while declining to decide whether Kosovo is a state, noting that recognition is understood by some as constitutive and by others as merely evidentiary. Democratic-but-unrecognized entities corroborate that the problem persists while contesting that the legitimacy layer is what solves it: they satisfy it and remain excluded. Non-liberal secessionists attest the problem differently: they claim the legitimacy layer has replaced the original question (who is a state?) with a different one (who deserves recognition?), answered by the powerful.
narrative_ontology:disappearance_verdict(montevideo_statehood_criteria__hybrid_reading, world_rearranges).
narrative_ontology:founding_problem_status(montevideo_statehood_criteria__hybrid_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(montevideo_statehood_criteria__hybrid_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(montevideo_statehood_criteria__hybrid_reading, 'none', 1).
narrative_ontology:epsilon_provenance(montevideo_statehood_criteria__hybrid_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(montevideo_statehood_criteria__hybrid_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(montevideo_statehood_criteria__hybrid_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(montevideo_statehood_criteria__hybrid_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction (0.62) is high because non-recognition is not symbolic: it withholds treaty capacity, borrowing access, UN membership, and immunity from entities that control territory and populations, and it furnishes legal vocabulary for interventions. Suppression (0.72) is higher because persistence rests on an enforced gate (Security Council recommendation, bilateral non-recognition policies, sanctions), not on the consent of the entities governed. Theater (0.52) is substantial: the legitimacy language decides some cases and justifies others, so roughly half the normative activity reads as post-hoc justification rather than decision. Accessibility collapse (0.48) is moderate: unrecognized entities survive and trade informally, so alternatives to recognition are costly but not closed. Resistance (0.58): non-liberal states and unrecognized entities actively contest the legitimacy criterion, most visibly by insisting on the objective criteria alone. All three series run on one shared grid (0, 16, 32, 48, 64, 80 over 1945-2025) so every metric is authored at every examined time point.
 *
 * PERSPECTIVAL GAP:
 *   From the liberal-democratic seat the legitimacy criterion is a moral improvement: it prevents recognition from ratifying repression. From the non-liberal secessionist or regime-change population seat the same criterion is the instrument of exclusion and intervention. The veto holder sees discretion; the scholar sees doctrine. The engine computes per-seat classifications from power and exit, so the arbitrage seats and the trapped seats should compute differently from the same structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary/target split is structural, not rhetorical. Liberal democratic states sit near the beneficiary end: the standard names their regime type as the criterion, they administer the decisions, and they can defect (arbitrage) when strategy requires, so the rule binds them least. Veto holders are structurally similar, though their gain is discretionary rather than normative. Non-liberal secessionists, democratic unrecognized entities, and populations under regime change sit near the target end: they bear the status costs and cannot exit the relationship (trapped or constrained). Populations under regime change are the extreme case: powerless, no exit, biographical horizon. Stateless peoples are excluded rather than coordinated.
 *
 * MANDATROPHY ANALYSIS:
 *   The R5 interview asks whether the arrangement has outlived its founding problem. Founding problem status is authored live and the disappearance verdict is world_rearranges, so no capture/zombie mismatch is claimed. The legitimacy layer's own mandate is more doubtful than the coordination core's: it is applied selectively (democratic unrecognized entities excluded, non-democratic recognized states retained), which is why the theater ratio is authored at 0.52 rather than near zero. mandatrophy_resolved is not declared, since the mandate has partially drifted from its function but has not clearly outlived it. Reading the legitimacy layer as pure cover would discard the cases where it constrained (for example the 1991 EC recognition guidelines conditioning recognition on human rights guarantees); reading it as pure principle would discard the selectivity evidence.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is this reading''s disagreement with its sibling readings located, and what would a sibling reading change structurally?',
    'Generate the sibling readings from the same kernel context and compare their structural data: the declaratory_reading removes the legitimacy condition (recognition follows facts), the constitutive_reading makes recognition by existing states the whole test.',
    'The victim set moves with the reading: declaratory shrinks it (non-liberal secessionists would be states), constitutive expands it (discretion all the way down), hybrid keeps non-liberal secessionists in it while adding populations exposed to legitimacy-based intervention.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This story is the hybrid_reading of the montevideo_statehood_criteria kernel; the readings differ on the locus of the statehood decision (facts, recognition, or facts plus legitimacy).').

omega_variable(
    legitimacy_criterion_determinacy,
    'Is ''democratic governance, human rights, non-aggression'' determinate enough to be applied consistently, or does its indeterminacy move decision power to the states that apply it?',
    'Compare recognition outcomes across cases matched on the objective criteria but differing in strategic value to the recognizing powers, and examine the reasoning given in recognition statements.',
    'If indeterminate, the legitimacy layer authorizes discretion rather than constraining it, the theater ratio is higher than authored, and the payer seats sit closer to the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(legitimacy_criterion_determinacy, empirical, 'Whether the legitimacy condition constrains recognition or licenses it.').

omega_variable(
    selectivity_vs_principle,
    'Do recognition outcomes track the legitimacy criteria or the strategic interests of the states that administer them?',
    'Systematic comparison of democratic unrecognized entities that meet all criteria against recognized non-democracies; review of veto-driven membership cases; analysis of recognition timing relative to patron interests.',
    'If outcomes track strategic interest, the normative criterion is largely justificatory and the extraction is better attributed to great-power discretion than to the legitimacy standard.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(selectivity_vs_principle, empirical, 'Whether the operative rule is legitimacy or great-power consent.').

omega_variable(
    intervention_cover_causality,
    'Does the legitimacy criterion causally enable intervention and regime change, or does it only supply post-hoc legal language for decisions taken for other reasons?',
    'Compare interventions where legitimacy arguments were made with those where they were not; check whether the argument constrained target selection or methods, or merely followed the decision.',
    'If merely post-hoc, less extraction should be attributed to the constraint and more to the great powers invoking it; the victim seat''s cost would then not be caused by the legitimacy reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(intervention_cover_causality, conceptual, 'Whether the legitimacy layer causes enforcement or narrates it.').

omega_variable(
    sovereignty_priority,
    'Is sovereignty prior to rights, or rights prior to sovereignty?',
    'Normative argument rather than data: a choice between protecting existing states from intervention and protecting people from their states.',
    'Would move the claimed type between rope (legitimacy improves coordination) and tangled rope (legitimacy is the mechanism of asymmetric cost-bearing).',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sovereignty_priority, preference, 'The unresolved normative choice underneath the legitimacy criterion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(montevideo_statehood_criteria__hybrid_reading, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mont_tr_t0, montevideo_statehood_criteria__hybrid_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(mont_tr_t16, montevideo_statehood_criteria__hybrid_reading, theater_ratio, 16, 0.27).
narrative_ontology:measurement(mont_tr_t32, montevideo_statehood_criteria__hybrid_reading, theater_ratio, 32, 0.33).
narrative_ontology:measurement(mont_tr_t48, montevideo_statehood_criteria__hybrid_reading, theater_ratio, 48, 0.4).
narrative_ontology:measurement(mont_tr_t64, montevideo_statehood_criteria__hybrid_reading, theater_ratio, 64, 0.47).
narrative_ontology:measurement(mont_tr_t80, montevideo_statehood_criteria__hybrid_reading, theater_ratio, 80, 0.52).

% Extraction over time
narrative_ontology:measurement(mont_be_t0, montevideo_statehood_criteria__hybrid_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(mont_be_t16, montevideo_statehood_criteria__hybrid_reading, base_extractiveness, 16, 0.43).
narrative_ontology:measurement(mont_be_t32, montevideo_statehood_criteria__hybrid_reading, base_extractiveness, 32, 0.48).
narrative_ontology:measurement(mont_be_t48, montevideo_statehood_criteria__hybrid_reading, base_extractiveness, 48, 0.53).
narrative_ontology:measurement(mont_be_t64, montevideo_statehood_criteria__hybrid_reading, base_extractiveness, 64, 0.58).
narrative_ontology:measurement(mont_be_t80, montevideo_statehood_criteria__hybrid_reading, base_extractiveness, 80, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(mont_su_t0, montevideo_statehood_criteria__hybrid_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(mont_su_t16, montevideo_statehood_criteria__hybrid_reading, suppression_requirement, 16, 0.46).
narrative_ontology:measurement(mont_su_t32, montevideo_statehood_criteria__hybrid_reading, suppression_requirement, 32, 0.53).
narrative_ontology:measurement(mont_su_t48, montevideo_statehood_criteria__hybrid_reading, suppression_requirement, 48, 0.6).
narrative_ontology:measurement(mont_su_t64, montevideo_statehood_criteria__hybrid_reading, suppression_requirement, 64, 0.67).
narrative_ontology:measurement(mont_su_t80, montevideo_statehood_criteria__hybrid_reading, suppression_requirement, 80, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(montevideo_statehood_criteria__hybrid_reading, identity_coordination).
narrative_ontology:affects_constraint(montevideo_statehood_criteria__hybrid_reading, montevideo_statehood_criteria__declaratory_reading).
narrative_ontology:affects_constraint(montevideo_statehood_criteria__hybrid_reading, montevideo_statehood_criteria__constitutive_reading).

% DUAL FORMULATION NOTE:
% Constraint family: montevideo_statehood_criteria. Three readings of one kernel, each invariant on its own extraction value: declaratory (statehood follows the objective facts), constitutive (statehood follows recognition by existing states), hybrid (statehood follows facts plus normative legitimacy). The hybrid reading cites the declaratory criteria as necessary and the constitutive act as the enforcement mechanism, so it is downstream of both in genealogy while pressuring both in practice: it changes the legitimacy environment in which the declaratory claim is asserted and in which recognition is exercised.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
