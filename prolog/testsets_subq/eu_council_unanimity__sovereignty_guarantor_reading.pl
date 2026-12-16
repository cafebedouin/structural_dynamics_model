% ============================================================================
% CONSTRAINT STORY: eu_council_unanimity__sovereignty_guarantor_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_eu_council_unanimity__sovereignty_guarantor_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
 *   constraint_id: eu_council_unanimity__sovereignty_guarantor_reading
 *   human_readable: Council Unanimity as Sovereignty Guarantee
 *   domain: institutional/political/legal
 *
 * SUMMARY:
 *   The Council of the EU decides a set of sovereignty-implicating questions
 *   by unanimity: treaty change, taxation, common foreign and security
 *   policy, accession, and parts of the budget and own resources. This is the
 *   sovereignty-guarantor reading of that rule: consent is the constitutional
 *   guarantee that no member state can be bound against its will on matters
 *   that touch its sovereignty, and a veto is the exercise of a right rather
 *   than extraction. On this reading the beneficiaries are the states
 *   protected against majoritarian coercion, small states most of all, while
 *   the costs are coordination costs (delay, package deals, policy foregone)
 *   that fall unevenly on states seeking collective action. The metrics are
 *   authored independently of the claim: extractiveness is moderate and rises
 *   over the interval as membership grew and the veto became politicized;
 *   suppression stays low because no state is coerced; theater is moderate
 *   because consensus is often declared over real bargaining. The interval
 *   runs from 0 (2004, the largest enlargement, when unanimity had to work
 *   with 25 and then 27 governments) to 30 (2024, after a decade of contested
 *   vetoes on rule of law conditionality, aid to Ukraine, and accession).
 *
 * KEY AGENTS:
 *   - small_member_states: primary beneficiary (moderate/constrained) - protected against majoritarian coercion, but rarely able to use the veto without cost
 *   - large_member_states: cost-bearer and secondary beneficiary (powerful/mobile) - blocked in unanimity areas, yet protected on their own red lines
 *   - veto_holding_member_states: beneficiary and de facto agenda-setter (moderate/constrained) - exercises the treaty right to withhold consent
 *   - council_presidency: administrator (institutional/constrained) - brokers consensus and absorbs the coordination cost
 *   - european_parliament: excluded (institutional/constrained) - affected without a seat in unanimity decisions
 *   - accession_candidate_states: cost-bearer and excluded (moderate/constrained) - subject to unanimous decisions without a vote
 *   - eu_citizens: beneficiary and secondary cost-bearer (organized/constrained) - protected from majoritarian imposition, pay in delayed policy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(eu_council_unanimity__sovereignty_guarantor_reading, 0.34).
domain_priors:suppression_score(eu_council_unanimity__sovereignty_guarantor_reading, 0.18).
domain_priors:theater_ratio(eu_council_unanimity__sovereignty_guarantor_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(eu_council_unanimity__sovereignty_guarantor_reading, extractiveness, 0.34).
narrative_ontology:constraint_metric(eu_council_unanimity__sovereignty_guarantor_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(eu_council_unanimity__sovereignty_guarantor_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(eu_council_unanimity__sovereignty_guarantor_reading, accessibility_collapse, 0.32).
narrative_ontology:constraint_metric(eu_council_unanimity__sovereignty_guarantor_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(eu_council_unanimity__sovereignty_guarantor_reading, rope).
narrative_ontology:human_readable(eu_council_unanimity__sovereignty_guarantor_reading, "Council Unanimity as Sovereignty Guarantee").
narrative_ontology:topic_domain(eu_council_unanimity__sovereignty_guarantor_reading, "institutional/political/legal").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(eu_council_unanimity__sovereignty_guarantor_reading, 'e4f9ea1a-a532-4e15-a0c9-00ac67f00dd2').
narrative_ontology:cs_kernel_codification('e4f9ea1a-a532-4e15-a0c9-00ac67f00dd2', formalized).
narrative_ontology:cs_authority_grounding('e4f9ea1a-a532-4e15-a0c9-00ac67f00dd2', lineage).
narrative_ontology:cs_interpretation_layer_present('e4f9ea1a-a532-4e15-a0c9-00ac67f00dd2').
narrative_ontology:cs_reading_relation('e4f9ea1a-a532-4e15-a0c9-00ac67f00dd2', eu_council_unanimity__veto_trap_reading, coexists_with).
narrative_ontology:cs_reading_relation('e4f9ea1a-a532-4e15-a0c9-00ac67f00dd2', eu_council_unanimity__diplomatic_capital_reading, coexists_with).
narrative_ontology:cs_axiom('e4f9ea1a-a532-4e15-a0c9-00ac67f00dd2', foundational, state_consent_required_for_sovereignty_implicating_action).
narrative_ontology:cs_axiom_status(state_consent_required_for_sovereignty_implicating_action, holdable).
narrative_ontology:cs_axiom_grounding('e4f9ea1a-a532-4e15-a0c9-00ac67f00dd2', state_consent_required_for_sovereignty_implicating_action, deontological).
narrative_ontology:cs_axiom('e4f9ea1a-a532-4e15-a0c9-00ac67f00dd2', foundational, blocking_is_rights_exercise_not_extraction).
narrative_ontology:cs_axiom_status(blocking_is_rights_exercise_not_extraction, holdable).
narrative_ontology:cs_axiom_grounding('e4f9ea1a-a532-4e15-a0c9-00ac67f00dd2', blocking_is_rights_exercise_not_extraction, deontological).
narrative_ontology:cs_reference_frame('e4f9ea1a-a532-4e15-a0c9-00ac67f00dd2', treaty_sovereign_equality_framework).
narrative_ontology:cs_drift_state('e4f9ea1a-a532-4e15-a0c9-00ac67f00dd2', post_enlargement_contemporary_council, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e4f9ea1a-a532-4e15-a0c9-00ac67f00dd2', '').
narrative_ontology:cs_kernel_id(eu_council_unanimity__sovereignty_guarantor_reading, eu_council_unanimity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(eu_council_unanimity__sovereignty_guarantor_reading, small_member_states).
narrative_ontology:constraint_beneficiary(eu_council_unanimity__sovereignty_guarantor_reading, veto_holding_member_states).
narrative_ontology:constraint_beneficiary(eu_council_unanimity__sovereignty_guarantor_reading, eu_citizens).
narrative_ontology:constraint_victim(eu_council_unanimity__sovereignty_guarantor_reading, large_member_states).
narrative_ontology:constraint_victim(eu_council_unanimity__sovereignty_guarantor_reading, accession_candidate_states).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(eu_council_unanimity__sovereignty_guarantor_reading, large_member_states).
narrative_ontology:constraint_victim(eu_council_unanimity__sovereignty_guarantor_reading, eu_citizens).
narrative_ontology:constraint_vindicates(eu_council_unanimity__sovereignty_guarantor_reading, sovereign_equality_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% States with small populations and thin bargaining leverage. Unanimity is their strongest formal guarantee: no treaty change, tax rule, sanctions decision, or accession step can bind them without their government's consent. They rarely use the veto openly, because retaliation in portfolios, funding, and bilateral goodwill is credible, so their protection is mostly latent. Leaving the Union is legally possible under Article 50 but economically and politically costly, which is why exit is constrained rather than available.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__sovereignty_guarantor_reading, small_member_states, beneficiary,
    moderate, generational, constrained, continental).

% Large states whose votes and resources shape most legislation, yet in unanimity areas a single government can stop them. They carry the delay, the package deals, and the side-payments that unblock decisions, and they can often pursue the same goals outside the Council (intergovernmental agreements, enhanced cooperation, bilateral deals), which is why their exit from this specific constraint is mobile. They also rely on unanimity when their own red lines, such as tax competence, own resources, or treaty change, are at stake.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__sovereignty_guarantor_reading, large_member_states, payer,
    powerful, generational, mobile, continental).
narrative_ontology:stakeholder_secondary_role(eu_council_unanimity__sovereignty_guarantor_reading, large_member_states, beneficiary).

% Governments that use or threaten the veto. In this reading they are exercising a treaty right: withholding consent from decisions that implicate sovereignty. Their capacity to block also sets what the Council can put on the agenda. Use is stratified in practice: strategically important governments veto at little cost, while others invite retaliation. When a veto is lifted it is often exchanged for funds, opt-outs, or wording, which is the fact that divides the readings.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__sovereignty_guarantor_reading, veto_holding_member_states, beneficiary,
    moderate, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(eu_council_unanimity__sovereignty_guarantor_reading, veto_holding_member_states, agenda_setter).

% Runs the Council's negotiations, decides when a file is ripe for decision, brokers package deals across files, and often declares consensus rather than calling a formal vote. Its success is measured by how many agreements it delivers, so it absorbs the coordination cost of unanimity and is the actor that converts a veto into a workable compromise or a postponement.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__sovereignty_guarantor_reading, council_presidency, agenda_setter,
    institutional, biographical, constrained, continental).

% Co-legislator in most policy areas, but in unanimity-governed areas such as taxation, foreign policy, and treaty change it is consulted or merely informed. It has repeatedly called for qualified majority voting in the Council, and the unanimity rule keeps those questions outside its reach. It can speak, but it cannot decide, and it cannot exit the arrangement.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__sovereignty_guarantor_reading, european_parliament, excluded,
    institutional, generational, constrained, continental).

% States outside the Union whose accession steps require a unanimous Council decision. A single member state can pause clusters or chapters, as happened with Ukraine and North Macedonia. They bear the cost of the rule without holding a vote in the room; their leverage is diplomatic and public, not formal voice.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__sovereignty_guarantor_reading, accession_candidate_states, payer,
    moderate, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(eu_council_unanimity__sovereignty_guarantor_reading, accession_candidate_states, excluded).

% Citizens of member states receive the protection that policies touching their state's sovereignty cannot be imposed over its government's refusal, but they also carry the cost of decisions delayed or blocked, such as sanctions packages, aid, and tax coordination. Their political voice is national, their economic horizon is continental, and changing nationality to escape the arrangement is not a realistic option.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__sovereignty_guarantor_reading, eu_citizens, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(eu_council_unanimity__sovereignty_guarantor_reading, eu_citizens, payer).

narrative_ontology:fixing_cost_class(eu_council_unanimity__sovereignty_guarantor_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a decision procedure for sovereignty-implicating questions (treaty change, taxation, foreign and security policy, accession, own resources) that no state can be bound by without consent. It solves the credible-commitment problem of states joining a supranational Union: each state knows its core competences cannot be overridden by a majority of the others.
% TRANSFER_FUNCTION: Moves decision rights: veto power over sovereignty-implicating measures is transferred from majorities to every single member state. In exchange it moves delay, side-payments, and policy foregone from the Union as a whole to the states and parties that would have benefited from the blocked action.
% ABSENT_VOICES: Accession candidate states are subject to unanimity decisions without a seat; the European Parliament is excluded from the areas where unanimity governs; citizens of states whose governments block are represented only indirectly. They would argue for extending qualified majority voting, and their absence is structural rather than accidental.
% DISAPPEARANCE_RATIONALE: If unanimity vanished overnight, a large set of treaty provisions would need a new voting rule; tax coordination, foreign policy sanctions, and accession steps would move to majority decisions; small states would lose their strongest formal guarantee; presidencies would stop brokering package deals around blockers; and the Union's constitutional equilibrium would reorganize around durable majority coalitions. The arrangements clearly depend on it.
% FOUNDING_PROBLEM: The founding problem was to make supranational delegation credible to sovereign states: states had to join a Union with real decision-making power while retaining a guarantee that their core sovereign competences could not be overridden by the others.
% FOUNDING_PROBLEM_CORROBORATION: Small member states, constitutional lawyers, and the Council's own legal service attest the problem as live. The European Parliament and several large governments attest that it is substantially solved by other safeguards (judicial review, the Article 4(2) TEU national identity clause, subsidiarity) and that unanimity now protects governments rather than sovereignty. No external adjudicator has resolved the dispute.
narrative_ontology:disappearance_verdict(eu_council_unanimity__sovereignty_guarantor_reading, world_rearranges).
narrative_ontology:founding_problem_status(eu_council_unanimity__sovereignty_guarantor_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(eu_council_unanimity__sovereignty_guarantor_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(eu_council_unanimity__sovereignty_guarantor_reading, 'none', 1).
narrative_ontology:epsilon_provenance(eu_council_unanimity__sovereignty_guarantor_reading, 0.34, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(eu_council_unanimity__sovereignty_guarantor_reading_tests).
:- end_tests(eu_council_unanimity__sovereignty_guarantor_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.34) is moderate: the rule imposes real coordination costs and produces episodic side-payments, but it does not systematically transfer one class's surplus to another, and every state can invoke it in principle. Suppression (0.18) is low: no state is coerced into membership or compliance by this rule, though it forecloses majority decision in its areas and consensus norms exert social pressure. Theater (0.30) is moderate: presidencies routinely declare consensus while the substance was bargained bilaterally, but the protection is operative, not merely ceremonial. Accessibility collapse (0.32) is low-to-moderate because alternatives remain available: qualified majority voting in adjacent areas, enhanced cooperation, passerelle clauses, intergovernmental agreements, and Article 50. Resistance (0.42) is substantial: the European Parliament, several governments, and treaty-reform reports have repeatedly proposed extending majority voting. The two time series share one grid (0, 6, 12, 18, 24, 30), so every tracked metric is authored at every point, and the final values equal the base_properties scores. Claim and metrics are independent authored facts: the reading asserts a coordination structure with no systematic extraction, while the measurements record the coordination cost and holdout leverage that have grown with enlargement and politicization.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently from the same structure. From small_member_states the arrangement is protective: it is the only formal guarantee that their core competences cannot be outvoted. From large_member_states the same rule is a hold-up: one government can price its consent on a file the rest want, and the cost is paid in delay and side-payments. From accession_candidate_states it is an unaccountable gate they cannot vote on. From veto_holding_member_states it is a right being exercised, though the price of exercising it is stratified by how much the others need that state. council_presidency sits in between, measuring its own success by agreements delivered. The reading claims the protective function is primary; the structural data record all of these seats rather than adjudicating between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (small_member_states, veto_holding_member_states, eu_citizens) are declared as the parties the rule protects, which derives directionality toward the beneficiary end. Cost-bearers (large_member_states, accession_candidate_states) are declared as victims, which derives directionality toward the target end, though large_member_states' mobile exit pulls them back toward symmetric: they can pursue their goals in other fora and benefit from the rule when their own red lines are at stake. council_presidency is the administrator, whose interest is in delivering agreements rather than in either protection or extraction. european_parliament is excluded: affected without a seat in the decision.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is not whether unanimity is slow, which it is, but whether the protective function still governs its operation or has become cover for holdout rents. This reading resists a mandatrophy verdict: the founding problem, credible commitment that sovereign states will not be outvoted on core competences, is live, and the rule is defended rather than merely maintained by inertia. The distinction matters because the classifications are one step apart: a rope is a net coordination gain with low extraction, a tangled_rope is the same structure carrying asymmetric extraction, and a snare would be extraction with the coordination story as cover. If the veto were shown to be systematically traded for concessions, this reading's rope claim would become the cover story and the arrangement should compute as tangled_rope; if blocking is rights-exercise with only coordination costs, it should compute as rope. The omegas name the evidence that would decide it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    holdout_concession_extraction,
    'When a veto is lifted in exchange for funds, opt-outs, or wording, is that extraction from the other member states, or the ordinary price of consensus?',
    'A systematic record of veto threats and the concessions that followed (for example the 2023-2024 fund deals with Hungary, the 2008 guarantees to Ireland, Denmark''s 1992 opt-out), compared with a counterfactual qualified-majority baseline.',
    'If concession grants are systematic and exceed the blocker''s legitimate protection interest, this reading''s no-extraction claim fails and the arrangement should compute as tangled_rope rather than rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(holdout_concession_extraction, empirical, 'Whether veto-lifting side payments are extraction or consensus cost.').

omega_variable(
    small_state_voice_asymmetry,
    'Does the protection actually accrue to small states, or do they avoid the veto because retaliation is credible while strategically important states use it freely?',
    'Compare veto and veto-threat incidence, and the retaliation that follows (funding, portfolios, bilateral costs), across state sizes and across states with different exit options.',
    'If the guarantee is formal for small states and real only for states with credible exit, the beneficiary set is not all small states and the rights-exercise reading describes a stratified privilege rather than an equal protection.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(small_state_voice_asymmetry, empirical, 'Whether the sovereignty guarantee is symmetric across member states.').

omega_variable(
    kernel_reading_location,
    'Where is the disagreement with the sibling readings located: in the empirical effects of blocking, or in the normative characterization of blocking itself?',
    'Compare this reading with the veto-trap and diplomatic-capital readings of the same kernel: they share the referent (Council unanimity) and differ on whether blocking is rights-exercise, leverage, or deliberation. Evidence on concession extraction bears on the empirical part; the normative part is not settled by data.',
    'If the disagreement is mostly normative, the readings are coexisting interpretations rather than rival empirical hypotheses; if empirical, the veto-trap reading could displace this one.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading of kernel eu_council_unanimity; the location of the disagreement is unresolved.').

omega_variable(
    qmv_alternative_legitimacy,
    'Is unanimity protective because it prevents coercion, or does it suppress the legitimate alternative of majority decision that most member states may prefer?',
    'Compare outcomes in qualified-majority areas, where states are routinely outvoted and generally accept the result, with unanimity areas; and survey whether outvoted minorities would accept majority outcomes on sovereignty-adjacent questions.',
    'If majority decision produces legitimate outcomes for outvoted states, part of the measured extractiveness is suppression of a workable alternative rather than protection against coercion.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(qmv_alternative_legitimacy, preference, 'Whether unanimity protects from coercion or forecloses a legitimate alternative.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(eu_council_unanimity__sovereignty_guarantor_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(eu_c_tr_t0, eu_council_unanimity__sovereignty_guarantor_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(eu_c_tr_t6, eu_council_unanimity__sovereignty_guarantor_reading, theater_ratio, 6, 0.16).
narrative_ontology:measurement(eu_c_tr_t12, eu_council_unanimity__sovereignty_guarantor_reading, theater_ratio, 12, 0.2).
narrative_ontology:measurement(eu_c_tr_t18, eu_council_unanimity__sovereignty_guarantor_reading, theater_ratio, 18, 0.24).
narrative_ontology:measurement(eu_c_tr_t24, eu_council_unanimity__sovereignty_guarantor_reading, theater_ratio, 24, 0.27).
narrative_ontology:measurement(eu_c_tr_t30, eu_council_unanimity__sovereignty_guarantor_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(eu_c_be_t0, eu_council_unanimity__sovereignty_guarantor_reading, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(eu_c_be_t6, eu_council_unanimity__sovereignty_guarantor_reading, base_extractiveness, 6, 0.21).
narrative_ontology:measurement(eu_c_be_t12, eu_council_unanimity__sovereignty_guarantor_reading, base_extractiveness, 12, 0.24).
narrative_ontology:measurement(eu_c_be_t18, eu_council_unanimity__sovereignty_guarantor_reading, base_extractiveness, 18, 0.27).
narrative_ontology:measurement(eu_c_be_t24, eu_council_unanimity__sovereignty_guarantor_reading, base_extractiveness, 24, 0.31).
narrative_ontology:measurement(eu_c_be_t30, eu_council_unanimity__sovereignty_guarantor_reading, base_extractiveness, 30, 0.34).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(eu_council_unanimity__sovereignty_guarantor_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(eu_council_unanimity__sovereignty_guarantor_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(eu_council_unanimity__sovereignty_guarantor_reading, eu_council_unanimity__veto_trap_reading).
narrative_ontology:affects_constraint(eu_council_unanimity__sovereignty_guarantor_reading, eu_council_unanimity__diplomatic_capital_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the kernel eu_council_unanimity: the Council's unanimity rule supports structurally distinct claims. This story is the sovereignty_guarantor reading (blocking as rights-exercise; beneficiaries are protected states; moderate coordination cost, no systematic extraction). The veto-trap reading assesses the same practice as minoritarian extraction; the diplomatic-capital reading assesses it as consensus-forcing deliberation. Each reading carries its own epsilon because each is a different structural claim about the same rule.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
