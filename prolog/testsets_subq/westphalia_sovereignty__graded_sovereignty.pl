% ============================================================================
% CONSTRAINT STORY: westphalia_sovereignty__graded_sovereignty
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_westphalia_sovereignty__graded_sovereignty, []).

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
 *   constraint_id: westphalia_sovereignty__graded_sovereignty
 *   human_readable: Graded Sovereignty: Capacity-Calibrated Intervention Legitimacy
 *   domain: international_law/political_theory/state_systems
 *
 * SUMMARY:
 *   Sovereignty in the post-1945 order is formally equal: every recognized
 *   state holds the same charter rights regardless of size or wealth. This
 *   constraint captures a competing reading under which sovereignty is really
 *   a scalar capacity, measured by indices, fragility assessments, and
 *   governance benchmarks, and under which the legitimacy of external
 *   intervention, conditionality, and oversight is calibrated to a state's
 *   capacity deficit. The reading is not merely academic: aid allocation, IMF
 *   program design, peacekeeping mandates, and humanitarian intervention
 *   doctrine all cite capacity assessments. Its own justification is
 *   protective: a state that cannot govern cannot shield its population, and
 *   the international system needs a scale to decide when to act. Its critics
 *   reply that the scale is produced by the powerful, applied only downward,
 *   and converts the old trusteeship into a technical hierarchy. The story is
 *   authored as a tangled rope: a genuine coordination problem (what to do
 *   about nominal states) is solved through a structure that also extracts
 *   authority and legitimacy from those it grades.
 *
 * KEY AGENTS:
 *   - capacity_evaluation_institutions: Primary agenda setter (institutional/mobile) â produces the metrics that define capacity
 *   - western_creditor_states: Primary beneficiary (institutional/mobile) â never graded, gains leverage from the tiering
 *   - p5_security_council_members: Agenda setter and beneficiary (institutional/mobile) â adjudicates intervention and holds veto over application to themselves
 *   - weak_state_governments: Primary target (moderate/constrained) â bears the oversight and conditionality
 *   - populations_of_graded_states: Target (powerless/trapped) â bears both weak governance and paternalistic oversight
 *   - global_south_sovereignty_coalition: Excluded from metric-setting (organized/constrained) â contests the tiering as neocolonial
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(westphalia_sovereignty__graded_sovereignty, 0.55).
domain_priors:suppression_score(westphalia_sovereignty__graded_sovereignty, 0.62).
domain_priors:theater_ratio(westphalia_sovereignty__graded_sovereignty, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(westphalia_sovereignty__graded_sovereignty, extractiveness, 0.55).
narrative_ontology:constraint_metric(westphalia_sovereignty__graded_sovereignty, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(westphalia_sovereignty__graded_sovereignty, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(westphalia_sovereignty__graded_sovereignty, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(westphalia_sovereignty__graded_sovereignty, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(westphalia_sovereignty__graded_sovereignty, tangled_rope).
narrative_ontology:human_readable(westphalia_sovereignty__graded_sovereignty, "Graded Sovereignty: Capacity-Calibrated Intervention Legitimacy").
narrative_ontology:topic_domain(westphalia_sovereignty__graded_sovereignty, "international_law/political_theory/state_systems").

domain_priors:requires_active_enforcement(westphalia_sovereignty__graded_sovereignty).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(westphalia_sovereignty__graded_sovereignty, 'b333e5a1-e266-4fe2-978d-b3ecbd02dd24').
narrative_ontology:cs_kernel_codification('b333e5a1-e266-4fe2-978d-b3ecbd02dd24', formalized).
narrative_ontology:cs_authority_grounding('b333e5a1-e266-4fe2-978d-b3ecbd02dd24', expertise).
narrative_ontology:cs_interpretation_layer_present('b333e5a1-e266-4fe2-978d-b3ecbd02dd24').
narrative_ontology:cs_reading_relation('b333e5a1-e266-4fe2-978d-b3ecbd02dd24', westphalia_sovereignty__absolute_non_intervention, forecloses).
narrative_ontology:cs_reading_relation('b333e5a1-e266-4fe2-978d-b3ecbd02dd24', westphalia_sovereignty__conditional_responsibility, influences).
narrative_ontology:cs_axiom('b333e5a1-e266-4fe2-978d-b3ecbd02dd24', foundational, sovereignty_scalar_by_capacity).
narrative_ontology:cs_axiom_status(sovereignty_scalar_by_capacity, holdable).
narrative_ontology:cs_axiom_grounding('b333e5a1-e266-4fe2-978d-b3ecbd02dd24', sovereignty_scalar_by_capacity, instrumental).
narrative_ontology:cs_axiom('b333e5a1-e266-4fe2-978d-b3ecbd02dd24', secondary, external_capacity_assessment_authoritative).
narrative_ontology:cs_axiom_status(external_capacity_assessment_authoritative, holdable).
narrative_ontology:cs_axiom_grounding('b333e5a1-e266-4fe2-978d-b3ecbd02dd24', external_capacity_assessment_authoritative, conventional).
narrative_ontology:cs_reference_frame('b333e5a1-e266-4fe2-978d-b3ecbd02dd24', capacity_contingent_authority).
narrative_ontology:cs_drift_state('b333e5a1-e266-4fe2-978d-b3ecbd02dd24', contemporary_metric_governance, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b333e5a1-e266-4fe2-978d-b3ecbd02dd24', '').
narrative_ontology:cs_kernel_id(westphalia_sovereignty__graded_sovereignty, westphalia_sovereignty).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(westphalia_sovereignty__graded_sovereignty, capacity_evaluation_institutions).
narrative_ontology:constraint_beneficiary(westphalia_sovereignty__graded_sovereignty, western_creditor_states).
narrative_ontology:constraint_victim(westphalia_sovereignty__graded_sovereignty, weak_state_governments).
narrative_ontology:constraint_victim(westphalia_sovereignty__graded_sovereignty, populations_of_graded_states).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(westphalia_sovereignty__graded_sovereignty, p5_security_council_members).
narrative_ontology:constraint_vindicates(westphalia_sovereignty__graded_sovereignty, effective_control_statehood_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Produce the indices, fragility assessments, and governance benchmarks that turn a state's condition into a comparable score. They define what counts as capacity, set the thresholds that trigger concessional finance, oversight, or intervention planning, and are funded by the states and institutions whose own scores are never in question. Their standing rests on a claim of methodological neutrality, and their outputs are cited by everyone from the Security Council to bond markets.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__graded_sovereignty, capacity_evaluation_institutions, agenda_setter,
    institutional, generational, mobile, global).

% Fund and house the evaluation apparatus and sit on the boards that apply its outputs. Their own sovereignty is never graded: no capacity assessment conditions their voting rights, their immunity, or their access to credit markets. They gain strategic leverage, market access, and security benefits from the tiering while the costs of oversight fall on the graded states. They can walk away from the arrangement's obligations simply by declining to fund it.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__graded_sovereignty, western_creditor_states, beneficiary,
    institutional, generational, mobile, global).

% Adjudicate when capacity deficits license sanctions, peacekeeping, trusteeship mandates, or humanitarian intervention, and hold veto power over any application of the scale to themselves or to their clients. They are the only actors whose nominal score cannot be acted upon against their will. The metrics do not record this exemption, which makes the grading selective in a way the scores themselves cannot show.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__graded_sovereignty, p5_security_council_members, agenda_setter,
    institutional, civilizational, mobile, global).
narrative_ontology:stakeholder_secondary_role(westphalia_sovereignty__graded_sovereignty, p5_security_council_members, beneficiary).

% Govern through externally scored capacity. Budget support, debt relief, and even the legitimacy of their credentials depend on assessments they do not control. They can contest the scores, accept technical assistance that places external advisers inside ministries, or refuse and lose finance; there is no exit from being rated while remaining a recognized state. Their formal sovereignty is equal in the General Assembly and graded everywhere else.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__graded_sovereignty, weak_state_governments, payer,
    moderate, biographical, constrained, national).

% Live under weak domestic institutions and external oversight at once. Humanitarian and development resources arrive, but the priorities attached to them are set in capitals and technical bodies they do not sit in. When their state is graded as failing they may gain protective attention and lose self-government in the same motion. Emigration is the only personal exit, and it is costly and often closed.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__graded_sovereignty, populations_of_graded_states, payer,
    powerless, biographical, trapped, local).

% A bloc of postcolonial and non-aligned states organized through the African Union, the G77, and General Assembly caucuses, contesting the grading framework as a renewal of trusteeship. They argue that the metrics encode Western institutional templates and that no comparable assessment is ever applied to the permanent members. They have voice in the Assembly but no control over the technical bodies that produce the scores, which is the sense in which they are excluded from this constraint rather than from the debate around it.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__graded_sovereignty, global_south_sovereignty_coalition, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(westphalia_sovereignty__graded_sovereignty, capacity_evaluation_institutions).
narrative_ontology:fixing_cost_class(westphalia_sovereignty__graded_sovereignty, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates a shared, comparable scale of state capacity so that aid, security assistance, peacekeeping, recognition, and intervention can be allocated and justified across radically unequal states. Without some such scale the system has only formal equality and no way to distinguish a state that can govern from one that cannot, or to coordinate who acts when a state collapses.
% TRANSFER_FUNCTION: Moves authority and resources in opposite directions: finance, humanitarian relief, and security assistance flow into graded states, while agenda control, policy authority, and legitimacy flow out to evaluation institutions, creditor states, and the Security Council. The graded state's policy agenda is set against benchmarks it did not write.
% ABSENT_VOICES: Populations of graded states have no seat in the technical bodies that produce their country's scores, and customary, religious, and non-state authorities are not counted as capacity at all. Stateless and unrecognized communities sit outside the grading entirely. Were they present, they would contest who defines capacity, who bears the consequences of a rating, and why no comparable assessment is ever applied upward to the permanent members.
% DISAPPEARANCE_RATIONALE: If capacity grading vanished overnight, aid allocation, IMF conditionality, peacekeeping mandates, and intervention justification would have to be re-founded on either formal sovereign equality or open great-power discretion. The hierarchy would not disappear, but its technical legitimation would, and the protective functions that ride on capacity assessment would have to find another coordinating device.
% FOUNDING_PROBLEM: The post-1945 order recognized dozens of new states with limited administrative reach. The system needed a way to handle states that could not maintain internal order without either treating them as fully equal (risking anarchy and humanitarian disaster) or returning to colonial administration (illegitimate after decolonization).
% FOUNDING_PROBLEM_CORROBORATION: Capacity-evaluation institutions and donor governments attest that the problem is live, citing fragility assessments and episodes of state collapse. Weak-state governments, the African Union, and postcolonial legal scholars attest the problem is real but that the grading remedy has become a hierarchy reproducing the trusteeship logic it replaced. Independent historians of the mandate and trusteeship systems corroborate the continuity from outside the benefiting parties.
narrative_ontology:disappearance_verdict(westphalia_sovereignty__graded_sovereignty, world_rearranges).
narrative_ontology:founding_problem_status(westphalia_sovereignty__graded_sovereignty, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(westphalia_sovereignty__graded_sovereignty, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(westphalia_sovereignty__graded_sovereignty, 'none', 1).
narrative_ontology:epsilon_provenance(westphalia_sovereignty__graded_sovereignty, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(westphalia_sovereignty__graded_sovereignty_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(westphalia_sovereignty__graded_sovereignty, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(westphalia_sovereignty__graded_sovereignty_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate-high (0.55) rather than maximal because the arrangement genuinely delivers protection and resources to places with no alternative provider; what it extracts is authority, not only material value. Suppression (0.62) is higher than extraction because persistence depends on active enforcement: sanctions, conditionality, peacekeeping, the veto, and the standing threat of intervention. Theater (0.45) is substantial: capacity indices are proxies that reproduce their own institutional templates, and capacity-building programs routinely produce reports faster than capabilities. Accessibility collapse (0.48) and resistance (0.55) are both mid-range: weak states cannot escape being scored while remaining recognized states, but they can refuse aid, align with rival patrons, and contest the doctrine, and they do. The measurement grid runs from 1945 (t=0) to 2025 (t=80) at 16-year intervals; all three series share the same six time points so the engine's temporal sampling never substitutes an end-state scalar for an earlier value. Extractiveness and suppression rise as the apparatus moves from trusteeship to technical assessment and then to responsibility-to-protect doctrine and state-building; theater rises faster than either as the metrics become an industry.
 *
 * PERSPECTIVAL GAP:
 *   The same arrangement computes differently by seat. From the evaluation institutions it is an information standard: a neutral scale that improves allocation. From creditor states it is leverage that costs them little. From the permanent members it is a discretionary instrument whose application to the principals is unthinkable. From weak-state governments it is a legitimacy discount applied by parties who never submit to it. From populations it is protection and paternalism at once: more aid, less self-government. From the sovereignty coalition it is trusteeship with a spreadsheet. The engine computes each seat's type from the authored structural data; the divergence is the expected measurement, not a defect.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary seats are institutional and mobile: capacity-evaluation institutions can change methodology or funding streams, creditor states can decline to fund, and the permanent members hold vetoes, so their directionality sits near the beneficiary end (roughly 0.1-0.2) and effective extraction is damped or inverted into subsidy. The target seats are structurally held: weak-state governments are moderate in power but constrained in exit (they cannot leave the state system), giving directionality around 0.75-0.85, and populations are powerless and trapped, giving roughly 0.9. The global-south coalition is organized but constrained, and it is excluded from metric-setting rather than from debate, so it sits nearer the middle (roughly 0.6). No overrides are authored because the beneficiary/victim declarations plus exit options already differentiate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was protective: prevent vacuums and coordinate help for states that cannot govern. Two mislabelings are possible. If the protective function were read as pure cover, the arrangement would be classified as a snare, but that ignores real coordination: aid, security, and recognition genuinely depend on some capacity scale. If the coordination function were read as sufficient, it would be classified as a rope, but that ignores the asymmetric authority transfer and the fact that the scale is produced and applied only downward. Tangled rope names the hybrid, and the 0.45 theater ratio flags substantial drift toward performance without crossing into piton: the scores still allocate real money and mandates, so the function has not atrophied. The mandate is contested: the founding problem is live in some places and dead in others, which is why the genealogy status is contested rather than dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the westphalia_sovereignty kernel: graded_sovereignty, in which sovereignty is scalar capacity and intervention legitimacy is calibrated to capacity deficits. Sibling readings are absolute_non_intervention (categorical inviolability) and conditional_responsibility (forfeiture on failure to protect). Where is the disagreement located, and what changes if a sibling reading is adopted?',
    'Hold the standing arrangement fixed and compare the three readings'' structural data: the disagreement is at the inviolability premise (categorical equality vs. conduct vs. capacity), which changes the beneficiary set (who may adjudicate) and the extraction profile, not merely the evaluation of one constraint.',
    'If the kernel is settled at categorical equality, the grading apparatus is an extraction structure measured against a norm it violates; if capacity-calibration is operative, part of the measured extraction is the cost of coordination. Each reading emits its own constraint and its own epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Which reading of the sovereignty kernel governs, and where the readings structurally diverge.').

omega_variable(
    capacity_metric_construct_validity,
    'Do capacity scores measure effective governance, or conformity to a Western institutional template?',
    'Compare scores for states with effective order but non-liberal institutions; decompose indices into outcome components (security, service delivery) versus form components (electoral and legal templates).',
    'If the metrics encode template conformity, extraction rises and the coordination justification weakens; if they track outcomes, the grading scale is a more genuine information standard.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capacity_metric_construct_validity, empirical, 'Whether capacity metrics measure governance outcomes or institutional conformity.').

omega_variable(
    grading_gain_incidence,
    'Do the gains from capacity grading accrue to evaluation institutions and creditor states, or to the populations of graded states through improved protection and services?',
    'Trace aid, contracts, and intervention outcomes against the scores; compare beneficiary incidence across seats.',
    'If gains concentrate with evaluators and creditors, the arrangement is extraction with a coordination cover; if they reach graded populations, the extraction is closer to the cost of coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(grading_gain_incidence, empirical, 'Who actually receives what the grading produces.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(westphalia_sovereignty__graded_sovereignty, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(west_tr_t0, westphalia_sovereignty__graded_sovereignty, theater_ratio, 0, 0.18).
narrative_ontology:measurement(west_tr_t16, westphalia_sovereignty__graded_sovereignty, theater_ratio, 16, 0.22).
narrative_ontology:measurement(west_tr_t32, westphalia_sovereignty__graded_sovereignty, theater_ratio, 32, 0.27).
narrative_ontology:measurement(west_tr_t48, westphalia_sovereignty__graded_sovereignty, theater_ratio, 48, 0.32).
narrative_ontology:measurement(west_tr_t64, westphalia_sovereignty__graded_sovereignty, theater_ratio, 64, 0.39).
narrative_ontology:measurement(west_tr_t80, westphalia_sovereignty__graded_sovereignty, theater_ratio, 80, 0.45).

% Extraction over time
narrative_ontology:measurement(west_be_t0, westphalia_sovereignty__graded_sovereignty, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(west_be_t16, westphalia_sovereignty__graded_sovereignty, base_extractiveness, 16, 0.42).
narrative_ontology:measurement(west_be_t32, westphalia_sovereignty__graded_sovereignty, base_extractiveness, 32, 0.46).
narrative_ontology:measurement(west_be_t48, westphalia_sovereignty__graded_sovereignty, base_extractiveness, 48, 0.5).
narrative_ontology:measurement(west_be_t64, westphalia_sovereignty__graded_sovereignty, base_extractiveness, 64, 0.54).
narrative_ontology:measurement(west_be_t80, westphalia_sovereignty__graded_sovereignty, base_extractiveness, 80, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(west_su_t0, westphalia_sovereignty__graded_sovereignty, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(west_su_t16, westphalia_sovereignty__graded_sovereignty, suppression_requirement, 16, 0.34).
narrative_ontology:measurement(west_su_t32, westphalia_sovereignty__graded_sovereignty, suppression_requirement, 32, 0.4).
narrative_ontology:measurement(west_su_t48, westphalia_sovereignty__graded_sovereignty, suppression_requirement, 48, 0.47).
narrative_ontology:measurement(west_su_t64, westphalia_sovereignty__graded_sovereignty, suppression_requirement, 64, 0.55).
narrative_ontology:measurement(west_su_t80, westphalia_sovereignty__graded_sovereignty, suppression_requirement, 80, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(westphalia_sovereignty__graded_sovereignty, enforcement_mechanism).
narrative_ontology:affects_constraint(westphalia_sovereignty__graded_sovereignty, westphalia_sovereignty__absolute_non_intervention).
narrative_ontology:affects_constraint(westphalia_sovereignty__graded_sovereignty, westphalia_sovereignty__conditional_responsibility).

% DUAL FORMULATION NOTE:
% The sovereignty kernel decomposes into three readings that share the standing arrangement but differ in what grounds inviolability: categorical equality (absolute_non_intervention), conduct-based forfeiture (conditional_responsibility), and capacity-calibrated legitimacy (this reading). The readings are linked because each is cited as evidence for the others: capacity assessments supply the factual basis for responsibility-to-protect determinations of inability, while the absolute reading is the legal baseline against which both are measured.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
