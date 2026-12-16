% ============================================================================
% CONSTRAINT STORY: ai_alignment_priority__nearterm_harms_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_alignment_priority__nearterm_harms_reading, []).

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
    narrative_ontology:affects_constraint/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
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
 *   constraint_id: ai_alignment_priority__nearterm_harms_reading
 *   human_readable: AI Alignment Priority Allocation (near-term harms reading)
 *   domain: AI governance / technology ethics
 *
 * SUMMARY:
 *   This constraint is one reading of the ai_alignment_priority kernel: the
 *   allocation of the AI alignment field's attention, funding, and legitimacy
 *   across risk models, together with the definitional gate that decides what
 *   counts as alignment work. The near-term harms reading assesses the
 *   standing arrangement as one in which alignment is defined around
 *   long-horizon control of advanced systems, so that present discriminatory
 *   and extractive harms from deployed models are filed as ethics or policy
 *   rather than alignment, and the populations bearing those harms by race,
 *   disability, and age are structurally absent from agenda-setting. The
 *   reading holds that sociotechnical audit methodology, not capability
 *   evaluation alone, is the correct instrument, and that resource should
 *   flow to bias mitigation and participation by affected communities. The
 *   endorsed alternative is not the referent of the extractiveness value:
 *   extractiveness is authored for the standing arrangement as the reading
 *   sees it, which is why it is high even though a reallocated arrangement
 *   would be nearly non-extractive.
 *
 * KEY AGENTS:
 *   - frontier_ai_developers: agenda setter (institutional/arbitrage) - define the vocabulary and fund the agenda
 *   - long_horizon_alignment_researchers: primary beneficiary (powerful/mobile) - receive funding and definitional authority
 *   - algorithmic_decision_deployers: agenda setter (institutional/constrained) - operate the systems that allocate harm
 *   - racially_marginalized_ai_subjects: payer (powerless/constrained) - bear direct error costs
 *   - disabled_ai_users: payer (powerless/constrained) - depend on automated eligibility and accessibility systems
 *   - older_adults_automated_decisions: payer (powerless/constrained) - misclassified by fraud and triage automation
 *   - near_term_harms_researchers: payer (moderate/constrained) - credentialing and funding penalty inside the field
 *   - civil_rights_advocacy_organizations: excluded (organized/constrained) - no seat at standard-setting
 *   - ai_safety_institutes_and_regulators: analytical observer (institutional/analytical) - consume the field's definitions
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_alignment_priority__nearterm_harms_reading, 0.72).
domain_priors:suppression_score(ai_alignment_priority__nearterm_harms_reading, 0.6).
domain_priors:theater_ratio(ai_alignment_priority__nearterm_harms_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_alignment_priority__nearterm_harms_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(ai_alignment_priority__nearterm_harms_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(ai_alignment_priority__nearterm_harms_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_alignment_priority__nearterm_harms_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(ai_alignment_priority__nearterm_harms_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_alignment_priority__nearterm_harms_reading, tangled_rope).
narrative_ontology:human_readable(ai_alignment_priority__nearterm_harms_reading, "AI Alignment Priority Allocation (near-term harms reading)").
narrative_ontology:topic_domain(ai_alignment_priority__nearterm_harms_reading, "AI governance / technology ethics").

domain_priors:requires_active_enforcement(ai_alignment_priority__nearterm_harms_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_alignment_priority__nearterm_harms_reading, '32b81e51-f67d-47d9-9378-20e06f1f800c').
narrative_ontology:cs_kernel_codification('32b81e51-f67d-47d9-9378-20e06f1f800c', distributed).
narrative_ontology:cs_authority_grounding('32b81e51-f67d-47d9-9378-20e06f1f800c', extraction).
narrative_ontology:cs_interpretation_layer_present('32b81e51-f67d-47d9-9378-20e06f1f800c').
narrative_ontology:cs_reading_relation('32b81e51-f67d-47d9-9378-20e06f1f800c', ai_alignment_priority__existential_risk_reading, coexists_with).
narrative_ontology:cs_reading_relation('32b81e51-f67d-47d9-9378-20e06f1f800c', ai_alignment_priority__integrated_reading, influences).
narrative_ontology:cs_axiom('32b81e51-f67d-47d9-9378-20e06f1f800c', foundational, deployed_system_harms_are_alignment_failures).
narrative_ontology:cs_axiom_status(deployed_system_harms_are_alignment_failures, holdable).
narrative_ontology:cs_axiom_grounding('32b81e51-f67d-47d9-9378-20e06f1f800c', deployed_system_harms_are_alignment_failures, empirically_contingent).
narrative_ontology:cs_axiom('32b81e51-f67d-47d9-9378-20e06f1f800c', foundational, affected_population_justice_is_the_alignment_priority).
narrative_ontology:cs_axiom_status(affected_population_justice_is_the_alignment_priority, holdable).
narrative_ontology:cs_axiom_grounding('32b81e51-f67d-47d9-9378-20e06f1f800c', affected_population_justice_is_the_alignment_priority, deontological).
narrative_ontology:cs_reference_frame('32b81e51-f67d-47d9-9378-20e06f1f800c', alignment_as_deployed_harm_accountability).
narrative_ontology:cs_drift_state('32b81e51-f67d-47d9-9378-20e06f1f800c', contemporary_frontier_scaling, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('32b81e51-f67d-47d9-9378-20e06f1f800c', '').
narrative_ontology:cs_kernel_id(ai_alignment_priority__nearterm_harms_reading, ai_alignment_priority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_alignment_priority__nearterm_harms_reading, frontier_ai_developers).
narrative_ontology:constraint_beneficiary(ai_alignment_priority__nearterm_harms_reading, long_horizon_alignment_researchers).
narrative_ontology:constraint_victim(ai_alignment_priority__nearterm_harms_reading, racially_marginalized_ai_subjects).
narrative_ontology:constraint_victim(ai_alignment_priority__nearterm_harms_reading, disabled_ai_users).
narrative_ontology:constraint_victim(ai_alignment_priority__nearterm_harms_reading, older_adults_automated_decisions).
narrative_ontology:constraint_victim(ai_alignment_priority__nearterm_harms_reading, near_term_harms_researchers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Train and deploy frontier models and fund the largest share of safety research. They supply the vocabulary in which 'alignment' is defined for regulators and the public, and their framing decides which failure modes get benchmarked and which get filed under policy or ethics. Their exit is real: they can relocate research, reframe the agenda, or shift investment across jurisdictions, while the people harmed by their deployed systems have no comparable option.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__nearterm_harms_reading, frontier_ai_developers, agenda_setter,
    institutional, generational, arbitrage, global).

% Work on control, interpretability, and catastrophic-risk problems at labs and universities. They receive the field's prestige, tenure lines, and most of the safety funding, and their technical agenda becomes the reference definition of the discipline. Their skills travel across institutions and they bear little of the cost of the systems they study.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__nearterm_harms_reading, long_horizon_alignment_researchers, beneficiary,
    powerful, biographical, mobile, global).

% Buy and operate automated systems for hiring, benefits eligibility, credit, insurance, and clinical triage. They gain from an alignment vocabulary that locates risk in future model capability rather than in their procurement and use decisions, and they face vendor opacity and procurement lock-in that make switching costly even when they wanted to.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__nearterm_harms_reading, algorithmic_decision_deployers, agenda_setter,
    institutional, generational, constrained, national).

% Are scored, screened, or flagged by deployed systems in benefits, credit, hiring, and policing. They bear the error costs directly and have no access to evaluation data, no standing to contest design, and no practical exit from the institutions that use the systems.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__nearterm_harms_reading, racially_marginalized_ai_subjects, payer,
    powerless, biographical, constrained, national).

% Depend on automated systems for benefits, accessibility services, and healthcare triage, and are disproportionately harmed by interfaces, speech recognition, and eligibility models that do not represent them. Contesting a denial requires time, documentation, and energy that the system already assumes they lack.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__nearterm_harms_reading, disabled_ai_users, payer,
    powerless, biographical, constrained, national).

% Are subject to fraud detection, medical triage, and benefits automation that misclassify them, while also being the target population for generative-AI impersonation fraud. They are routinely cast as the intended beneficiaries of safety tooling whose costs they actually carry.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__nearterm_harms_reading, older_adults_automated_decisions, payer,
    powerless, biographical, constrained, national).

% Study bias, accessibility, labor, and surveillance harms in deployed systems, often with affected communities. They receive a small fraction of safety funding, are frequently categorized as ethics rather than alignment, and work inside a credentialing structure that treats their research as adjacent to the field's core.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__nearterm_harms_reading, near_term_harms_researchers, payer,
    moderate, biographical, constrained, global).

% Bring discrimination claims and would take part in audit design and standard-setting if admitted, but hold no seats on the technical committees, benchmark boards, or funding panels that set alignment priorities. Their objections arrive as litigation after deployment rather than as design input.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__nearterm_harms_reading, civil_rights_advocacy_organizations, excluded,
    organized, biographical, constrained, national).

% Assess frontier models and draft standards. They depend on the technical vocabulary the field supplies, so the alignment definition they receive shapes what they evaluate; they have no independent measurement of disparate harm in deployed systems unless the field builds the instruments.
narrative_ontology:constraint_stakeholder(ai_alignment_priority__nearterm_harms_reading, ai_safety_institutes_and_regulators, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_alignment_priority__nearterm_harms_reading, frontier_ai_developers).
narrative_ontology:fixing_cost_class(ai_alignment_priority__nearterm_harms_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates a shared technical agenda and common evaluation standards for making AI systems behave as intended, so that safety investment, benchmarking, and policy advice are produced once and shared across developers, researchers, and regulators instead of being re-derived by each party.
% TRANSFER_FUNCTION: Moves research funding, prestige, institutional authority, and regulatory deference toward long-horizon control work and the developers who host it, while shifting the residual risk of deployed systems onto the people subject to automated decisions in benefits, credit, hiring, healthcare, and policing, and onto the researchers who study those harms.
% ABSENT_VOICES: People subject to automated decisions, and the organizations that would represent them, are largely absent from alignment agenda-setting. They would argue that a deployed model's disparate error rates are alignment failures, but they hold no seats on funding committees, benchmark design, or safety review. Civil rights organizations and disability advocates are excluded from most technical standard-setting bodies; deployers of discriminatory systems are absent from the accountability conversation in a different sense, since their procurement decisions are never named as the object of alignment work.
% DISAPPEARANCE_RATIONALE: If the alignment agenda's priority framing vanished overnight, safety funding would redistribute toward deployed-system audit and remediation, benchmark suites would be rebuilt around disaggregated harm metrics, the labs' safety narratives would lose their primary legitimating vocabulary, and standards bodies would have to source their definitions elsewhere. The technical workforce, the funding pipelines, and the regulatory deference all depend on the arrangement rather than on a natural fact about what AI safety is.
narrative_ontology:disappearance_verdict(ai_alignment_priority__nearterm_harms_reading, world_rearranges).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_alignment_priority__nearterm_harms_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_alignment_priority__nearterm_harms_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_alignment_priority__nearterm_harms_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_alignment_priority__nearterm_harms_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_alignment_priority__nearterm_harms_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_alignment_priority__nearterm_harms_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics were authored independently of the claim, and the claim (tangled_rope) was authored from structural analysis rather than from the metric profile. Extractiveness 0.72 at the interval end: the arrangement routes most safety resources to long-horizon control work while populations subject to deployed systems absorb those systems' error costs, and it classifies their harms as adjacent to the field. Suppression 0.60: not primarily state coercion but access control - procurement opacity, vendor trade secrecy, absent audit standing for affected parties, and an internal credentialing gate that treats harm research as ethics. Theater 0.52: voluntary responsible-AI commitments, ethics boards without budget authority, and self-assessed safety pledges coexist with real technical work, so the ratio rises across the interval without dominating it. Accessibility collapse 0.45: alternatives genuinely persist - civil rights litigation, community auditing, disability advocacy, adversarial and open-weight evaluation - which is why the arrangement is not claimed as pure extraction. Resistance 0.55: the priority framing is actively contested by sociotechnical researchers, civil rights organizations, and disability advocates. All tracked metrics sit on one shared grid (t = 0, 6, 12, 18, 24, 30; interval units are quarters spanning early 2018 to mid-2025) so that every metric is authored at every examined time point; the drift is monotone rather than cyclical, so no oscillation is documented.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter and beneficiary seats experience the arrangement as coordination: a shared technical problem, common benchmarks, and a safety culture that did not exist a decade ago. The payer seats experience the same structure as a priority system that names their harms out of scope - they are governed by systems whose evaluation data they cannot see and whose designers they cannot reach. Same-level asymmetry appears among the payers: near_term_harms_researchers hold moderate power and a credentialed voice, yet their exit is constrained by the same funding structure that leaves the three marginalized groups with no exit at all. The engine computes these per-seat divergences from the authored power and exit data; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   frontier_ai_developers and long_horizon_alignment_researchers are declared beneficiaries: the first collects regulatory deference and deployment legitimacy, the second collects funding, prestige, and the definitional authority that comes with being the field's core. Both sit near the beneficiary end. The four payer groups are declared victims: the three marginalized populations bear direct error costs with constrained or absent exit, and near_term_harms_researchers bear career and funding costs inside the field - high on the target side as well, though lower than the marginalized groups because their power and mobility are greater. algorithmic_decision_deployers are agenda setters whose benefit is derivative of the developers' definitional power rather than an independent seat at the receipt, and ai_safety_institutes_and_regulators sit analytically, dependent on the vocabulary the field supplies. civil_rights_advocacy_organizations are excluded rather than coordinated: their exclusion from standard-setting is part of what the enforcement machinery maintains.
 *
 * MANDATROPHY ANALYSIS:
 *   The live classification question is whether the arrangement has atrophied into theatrical maintenance or whether a genuine coordination function is being run for asymmetric extraction. The atrophy reading fails on both sides: the priority framing is actively maintained by concentrated beneficiaries with real resources, and the payers are hurt enough to mount documented resistance - the arrangement is defended, not merely inertial. The opposite error is collapsing coordination into extraction: capability evaluation, interpretability, and control research address a genuine problem, and the tangled_rope characterization preserves that function while recording the asymmetric extraction riding on it. The reading's own preferred outcome - resource flow to bias mitigation - is not the referent of the extractiveness value, so a high extractiveness here is consistent with a reading whose implemented alternative would score near zero.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    alignment_referent_underdetermination,
    'Is the referent of ''alignment'' the deployed system''s present behavior toward affected populations, or the advanced system''s future behavior toward its operators?',
    'Track how funding, benchmark design, and regulatory standards partition across the two referents over time; a coding study of what is counted as alignment work in grant databases, conference tracks, and corporate safety disclosures.',
    'If the referent is genuinely shared rather than contested, the measured extraction is coordination cost rather than priority capture. If the referents are distinct, this constraint and its siblings are separate constraints with separate extractiveness and must remain separate stories linked by network edges.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(alignment_referent_underdetermination, conceptual, 'Kernel ai_alignment_priority: this constraint is one reading; the readings disagree on what ''alignment'' refers to.').

omega_variable(
    victim_set_temporal_scope,
    'Does the victim set include future persons and all of humanity, present marginalized populations only, or both?',
    'Normative analysis of the moral status of future persons combined with empirical estimates of present harm magnitude; the question is partly a matter of values and cannot be settled by data alone.',
    'A wider victim set dilutes present-population priority; a narrower one concentrates it. The answer changes which agents are payers and changes the directionality of present populations relative to future ones.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_temporal_scope, conceptual, 'Kernel ai_alignment_priority: the scope of the victim set differs across readings.').

omega_variable(
    resource_share_attribution,
    'What share of AI safety and alignment funding actually goes to deployed-system harm work rather than long-horizon control work, and how should alignment versus ethics funding be classified?',
    'Grant and corporate budget disclosure, or systematic coding of published funding announcements and paper topics by risk model.',
    'If the near-term share is larger than the reading''s narrative suggests, extractiveness should fall and the constraint may be closer to pure coordination. If smaller, the priority capture is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(resource_share_attribution, empirical, 'Measures the priority allocation that the reading alleges.').

omega_variable(
    counterfactual_harm_without_alignment_work,
    'Would deployed-system harms to marginalized populations be materially worse if the alignment field did not exist at all?',
    'Comparative study of jurisdictions and vendors with and without formal safety evaluation, and of specific systems before and after evaluation regimes.',
    'If harms would be substantially worse, part of the measured extraction is the price of real coordination and the constraint moves toward pure coordination. If not, the coordination story functions as cover.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(counterfactual_harm_without_alignment_work, empirical, 'Counterfactual value of the field''s coordination function.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_alignment_priority__nearterm_harms_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_a_tr_t0, ai_alignment_priority__nearterm_harms_reading, theater_ratio, 0, 0.35).
narrative_ontology:measurement(ai_a_tr_t6, ai_alignment_priority__nearterm_harms_reading, theater_ratio, 6, 0.38).
narrative_ontology:measurement(ai_a_tr_t12, ai_alignment_priority__nearterm_harms_reading, theater_ratio, 12, 0.42).
narrative_ontology:measurement(ai_a_tr_t18, ai_alignment_priority__nearterm_harms_reading, theater_ratio, 18, 0.46).
narrative_ontology:measurement(ai_a_tr_t24, ai_alignment_priority__nearterm_harms_reading, theater_ratio, 24, 0.49).
narrative_ontology:measurement(ai_a_tr_t30, ai_alignment_priority__nearterm_harms_reading, theater_ratio, 30, 0.52).

% Extraction over time
narrative_ontology:measurement(ai_a_be_t0, ai_alignment_priority__nearterm_harms_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(ai_a_be_t6, ai_alignment_priority__nearterm_harms_reading, base_extractiveness, 6, 0.58).
narrative_ontology:measurement(ai_a_be_t12, ai_alignment_priority__nearterm_harms_reading, base_extractiveness, 12, 0.62).
narrative_ontology:measurement(ai_a_be_t18, ai_alignment_priority__nearterm_harms_reading, base_extractiveness, 18, 0.66).
narrative_ontology:measurement(ai_a_be_t24, ai_alignment_priority__nearterm_harms_reading, base_extractiveness, 24, 0.69).
narrative_ontology:measurement(ai_a_be_t30, ai_alignment_priority__nearterm_harms_reading, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(ai_a_su_t0, ai_alignment_priority__nearterm_harms_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(ai_a_su_t6, ai_alignment_priority__nearterm_harms_reading, suppression_requirement, 6, 0.48).
narrative_ontology:measurement(ai_a_su_t12, ai_alignment_priority__nearterm_harms_reading, suppression_requirement, 12, 0.52).
narrative_ontology:measurement(ai_a_su_t18, ai_alignment_priority__nearterm_harms_reading, suppression_requirement, 18, 0.55).
narrative_ontology:measurement(ai_a_su_t24, ai_alignment_priority__nearterm_harms_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(ai_a_su_t30, ai_alignment_priority__nearterm_harms_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_alignment_priority__nearterm_harms_reading, resource_allocation).
narrative_ontology:affects_constraint(ai_alignment_priority__nearterm_harms_reading, ai_alignment_priority__existential_risk_reading).
narrative_ontology:affects_constraint(ai_alignment_priority__nearterm_harms_reading, ai_alignment_priority__integrated_reading).

% DUAL FORMULATION NOTE:
% The ai_alignment_priority kernel decomposes into three readings of what 'alignment' names and how priority is ordered: existential_risk_reading (catastrophic loss of control first), nearterm_harms_reading (present discriminatory and extractive harms first), and integrated_reading (both as complementary). Each reading is a separate constraint with its own extractiveness, beneficiary and victim structure, and stakeholder set; they are not one constraint viewed from three angles. This story is the nearterm_harms_reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
