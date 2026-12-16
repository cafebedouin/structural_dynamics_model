% ============================================================================
% CONSTRAINT STORY: ai_safety_commitment__dual_priority_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_safety_commitment__dual_priority_reading, []).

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
 *   constraint_id: ai_safety_commitment__dual_priority_reading
 *   human_readable: AI Safety Dual-Priority Mandate (Existential Risk and Near-Term Harms as Non-Competing)
 *   domain: technology governance / risk assessment
 *
 * SUMMARY:
 *   The ai_safety_commitment kernel is the field's shared commitment that AI
 *   systems must be developed safely; it is contested because 'safely' has no
 *   single reading. This story is the dual_priority_reading: safety requires
 *   addressing existential risk and documented near-term harms as
 *   non-competing priorities. Its siblings are the existential_risk_reading
 *   and the near_term_harms_reading. The dual reading is the synthesis that
 *   claims the union of both victim populations and promises a portfolio
 *   rather than a priority ordering. Claim and metrics are authored
 *   independently: the constraint is claimed as tangled_rope because it
 *   combines a genuine coordination function (one field, shared taxonomy,
 *   stable coalition) with asymmetric extraction (the union victim set is
 *   counted but thinly protected while the safety establishment and deploying
 *   labs collect legitimacy). The metrics describe what currently operates:
 *   moderate extraction, low suppression, substantial theater as parity
 *   rhetoric outruns the budget reality, and real resistance from both
 *   single-focus camps.
 *
 * KEY AGENTS:
 *   - frontier_ai_labs: agenda setter and beneficiary (institutional/mobile) - sets internal safety budgets and collects legitimacy from the comprehensive framing
 *   - ai_safety_research_field: beneficiary (organized/constrained) - collects funding and standing across both tracks
 *   - safety_funders_and_standards_bodies: agenda setter (institutional/constrained) - administers the split and bears reallocation costs
 *   - communities_bearing_near_term_harms: primary payer (powerless/trapped) - bears documented present harms while protection is split
 *   - populations_exposed_to_existential_risk: primary payer (powerless/trapped) - cannot consent, monitor, or exit; protection depends on long-horizon work competing for the same budgets
 *   - near_term_harms_advocacy_groups: excluded (organized/constrained) - speaks publicly but is absent from the budget table
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_safety_commitment__dual_priority_reading, 0.45).
domain_priors:suppression_score(ai_safety_commitment__dual_priority_reading, 0.35).
domain_priors:theater_ratio(ai_safety_commitment__dual_priority_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_safety_commitment__dual_priority_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(ai_safety_commitment__dual_priority_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(ai_safety_commitment__dual_priority_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_safety_commitment__dual_priority_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(ai_safety_commitment__dual_priority_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_safety_commitment__dual_priority_reading, tangled_rope).
narrative_ontology:human_readable(ai_safety_commitment__dual_priority_reading, "AI Safety Dual-Priority Mandate (Existential Risk and Near-Term Harms as Non-Competing)").
narrative_ontology:topic_domain(ai_safety_commitment__dual_priority_reading, "technology governance / risk assessment").

domain_priors:requires_active_enforcement(ai_safety_commitment__dual_priority_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_safety_commitment__dual_priority_reading, '2c615a1b-d2d9-431b-becd-cd72e7f8749d').
narrative_ontology:cs_kernel_codification('2c615a1b-d2d9-431b-becd-cd72e7f8749d', distributed).
narrative_ontology:cs_authority_grounding('2c615a1b-d2d9-431b-becd-cd72e7f8749d', distributed).
narrative_ontology:cs_reading_relation('2c615a1b-d2d9-431b-becd-cd72e7f8749d', ai_safety_commitment__existential_risk_reading, influences).
narrative_ontology:cs_reading_relation('2c615a1b-d2d9-431b-becd-cd72e7f8749d', ai_safety_commitment__near_term_harms_reading, influences).
narrative_ontology:cs_axiom('2c615a1b-d2d9-431b-becd-cd72e7f8749d', foundational, equal_standing_present_and_future_harm).
narrative_ontology:cs_axiom_status(equal_standing_present_and_future_harm, holdable).
narrative_ontology:cs_axiom_grounding('2c615a1b-d2d9-431b-becd-cd72e7f8749d', equal_standing_present_and_future_harm, deontological).
narrative_ontology:cs_axiom('2c615a1b-d2d9-431b-becd-cd72e7f8749d', foundational, non_competing_priority_structure).
narrative_ontology:cs_axiom_status(non_competing_priority_structure, holdable).
narrative_ontology:cs_axiom_grounding('2c615a1b-d2d9-431b-becd-cd72e7f8749d', non_competing_priority_structure, empirically_contingent).
narrative_ontology:cs_reference_frame('2c615a1b-d2d9-431b-becd-cd72e7f8749d', dual_track_parity_framework).
narrative_ontology:cs_drift_state('2c615a1b-d2d9-431b-becd-cd72e7f8749d', contemporary_capability_scaling_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('2c615a1b-d2d9-431b-becd-cd72e7f8749d', '').
narrative_ontology:cs_kernel_id(ai_safety_commitment__dual_priority_reading, ai_safety_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_safety_commitment__dual_priority_reading, frontier_ai_labs).
narrative_ontology:constraint_beneficiary(ai_safety_commitment__dual_priority_reading, ai_safety_research_field).
narrative_ontology:constraint_victim(ai_safety_commitment__dual_priority_reading, communities_bearing_near_term_harms).
narrative_ontology:constraint_victim(ai_safety_commitment__dual_priority_reading, populations_exposed_to_existential_risk).
narrative_ontology:constraint_vindicates(ai_safety_commitment__dual_priority_reading, comprehensive_risk_taxonomy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Develop and deploy frontier models while publishing safety frameworks that commit to work on both misuse and long-horizon risk. They set internal budgets across alignment, interpretability, and trust-and-safety teams, and they answer to regulators and investors. The dual mandate gives them a comprehensive-sounding safety story that is compatible with continued deployment, and they can relocate across jurisdictions when the pressure rises.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__dual_priority_reading, frontier_ai_labs, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(ai_safety_commitment__dual_priority_reading, frontier_ai_labs, beneficiary).

% Researchers across alignment, existential-risk, fairness, and governance subfields. The dual mandate keeps both tracks fundable and institutionally legible; individual researchers depend on the shared vocabulary for grants, jobs, and conference standing, and switching tracks costs them accumulated reputation. The field collects the mandate's legitimacy but does not set its budget.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__dual_priority_reading, ai_safety_research_field, beneficiary,
    organized, biographical, constrained, global).

% Government AI safety institutes, standards organizations, and philanthropic funders who allocate money and write guidance across both risk classes. They administer the split and would bear the cost of any reallocation decision; their standing depends on not being seen to abandon a camp. They could change the split, but doing so invites the excluded camp's opposition.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__dual_priority_reading, safety_funders_and_standards_bodies, agenda_setter,
    institutional, generational, constrained, national).

% People affected now by deployed systems: workers whose jobs and pay are shaped by algorithmic management, people targeted by biased decision systems, communities exposed to synthetic misinformation. They bear documented harms while protective resources are split with long-horizon work that will not help them soon. Recourse runs through slow complaint processes and litigation, and leaving the affected environment is rarely possible.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__dual_priority_reading, communities_bearing_near_term_harms, payer,
    powerless, immediate, trapped, local).

% Everyone living now and in the future who would be harmed by a catastrophic or extinction-level failure. They cannot consent, cannot exit, and cannot monitor the work done on their behalf. Protection depends on long-horizon technical and governance work that competes for the same budgets and attention as present-day harms.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__dual_priority_reading, populations_exposed_to_existential_risk, payer,
    powerless, civilizational, trapped, global).

% Civil society organizations documenting present harms and demanding accountability. They have standing in public discourse but not at the table where the budget split is decided; if seated they would argue that near-term protection is underfunded, and they are routinely told their concerns are already included in the dual mandate.
narrative_ontology:constraint_stakeholder(ai_safety_commitment__dual_priority_reading, near_term_harms_advocacy_groups, excluded,
    organized, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_safety_commitment__dual_priority_reading, frontier_ai_labs).
narrative_ontology:fixing_cost_class(ai_safety_commitment__dual_priority_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps one safety field with a shared risk taxonomy: protective effort against present and future harm is organized under common institutions, standards, and vocabulary instead of splitting into rival camps that each deny the other's legitimacy. It lets funders, labs, and regulators coordinate on a single portfolio and lets either risk class draw on the other's institutional infrastructure.
% TRANSFER_FUNCTION: Moves money, research attention, regulatory legitimacy, and protective capacity. From the public and affected populations toward the safety establishment and the labs that administer the mandate; across the two risk classes in whatever split the institutions choose; and from both victim populations toward maintenance of the dual-track structure itself.
% ABSENT_VOICES: Those who reject parity as a category are absent from the allocation table: prioritarians on both sides who argue scarce protective resources must concentrate where marginal returns are highest. Also absent are affected communities outside the policy core, data and content workers in supply chains, and future generations. Near-term harms advocates speak in public but are excluded from budget decisions, and the affected communities themselves rarely appear at all.
% DISAPPEARANCE_RATIONALE: If the dual-priority norm vanished overnight, budgets, institutes, and standards would reorganize toward whichever track survives: separate ethics and alignment institutions would merge under one camp or split into distinct fields, funders would have to pick, and the union victim set's nominal representation would disappear. Whether that helps or hurts either population is precisely what the readings dispute; the rearrangement itself is not in doubt.
% FOUNDING_PROBLEM: Early AI safety discourse was split between existential-risk and ethics/fairness communities, each treating the other's concern as a distraction. The dual-priority norm was built to keep both in view, prevent the field from fragmenting, and give funders and regulators a defensible portfolio that could not be accused of ignoring either present harm or catastrophic risk.
% FOUNDING_PROBLEM_CORROBORATION: No party outside the benefiting institutions attests that the dual mandate is working as intended. Both research camps attest the split remains and each argues it is under-resourced; civil-society groups and independent policy analysts document the 'AI safety versus AI ethics' gap and the skewed resource record; nothing outside the safety establishment corroborates that the two priorities are actually non-competing at the margin.
narrative_ontology:disappearance_verdict(ai_safety_commitment__dual_priority_reading, world_rearranges).
narrative_ontology:founding_problem_status(ai_safety_commitment__dual_priority_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_safety_commitment__dual_priority_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_safety_commitment__dual_priority_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_safety_commitment__dual_priority_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_safety_commitment__dual_priority_reading_tests).
:- end_tests(ai_safety_commitment__dual_priority_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction 0.45: the mandate distributes protective resources across two classes under scarcity, so each population's protection is traded against the other's and against institutional maintenance. Suppression 0.35: low coercion; the mandate disciplines discourse by labeling prioritarians as 'competing' rather than by force. Theater 0.40: a large share of dual-priority activity is portfolio signaling while actual budgets remain track-specific. Accessibility collapse 0.35: single-focus strategies remain thinkable and are actively advocated. Resistance 0.55: both camps push back, which is why the mandate needs active institutional enforcement. The measurement series share one time grid (0,2,4,6,8,10,12); every metric is authored at every point so no end-state scalar is substituted into earlier rows. Suppression_requirement rises modestly because the mandate's institutionalization (institutes, standards, funding structures) hardened over the interval.
 *
 * PERSPECTIVAL GAP:
 *   From the funder's seat the mandate is a coordination device that keeps a fragmented field legible and fundable. From the lab's seat it is a low-cost legitimacy asset. From the near-term affected community's seat it is a promise that spreads protection thin and defers present harm. From the existential-risk seat it is a dilution of the only risk that is irreversible. The engine computes these divergences from power, exit, and role; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Frontier labs and the safety research field are the beneficiaries: labs collect regulatory and reputational cover, the field collects funding and standing across both tracks. Both sit nearer the beneficiary end, with labs most damped because they can relocate and the mandate costs them little. Communities bearing near-term harms and populations exposed to existential risk are the targets: powerless, trapped, unable to consent or exit, so their effective extraction sits nearest the full-target end. Funders and standards bodies administer the mandate and are neither full beneficiary nor target; they bear the reallocation cost. Near-term advocacy groups are excluded: they would object but do not sit where the split is decided.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the dual mandate is coordination (rope), coordination plus extraction (tangled rope), or pure cover (snare). It is not a rope because the union victim set pays and the beneficiaries concentrate. It is not a snare because the coordination function is real: the shared taxonomy and institutions genuinely serve both risk classes, and the mandate does not suppress exits the way a snare does (researchers and advocates move and speak freely). The tangled-rope classification keeps both facts visible under one structure. If the non-zero-sum premise fails under scarcity (omega non_competing_under_scarcity), the extraction half dominates and the classification drifts toward snare; if the premise holds, it drifts toward rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_dual_priority,
    'Which reading of the ai_safety_commitment kernel correctly characterizes the standing arrangement: the dual-priority synthesis, the existential-risk reading, or the near-term harms reading?',
    'Compare the resource-allocation record (funded intervention classes), victim-set coverage (which populations are actually protected), and marginal-return evidence across the three readings; a sibling reading wins if either single-focus account predicts protection outcomes better than the union account.',
    'If a sibling reading is correct, this reading''s union victim set overstates coverage and its epsilon is misattributed: the dual mandate would be a legitimizing frame over a single-track arrangement rather than a description of it. Classification would shift toward the sibling''s structure (the existential-risk reading''s narrow beneficiary set or the near-term reading''s documented victim set).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_dual_priority, conceptual, 'This constraint is one reading (dual_priority_reading) of the ai_safety_commitment kernel; the disagreement with siblings is located in the victim set and the marginal-return assumption.').

omega_variable(
    non_competing_under_scarcity,
    'Are existential-risk and near-term harms interventions actually non-competing under resource scarcity, or do they trade off at the margin?',
    'Marginal-return estimates per intervention class and budget natural experiments (funding shifts between alignment and trust-and-safety work) measuring whether gains in one class come at the other''s expense.',
    'If competing, the dual mandate''s parity claim hides a distributive choice inside a coordination frame, raising effective extraction from the union victim set; if complementary, the coordination function dominates and epsilon falls toward rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(non_competing_under_scarcity, empirical, 'The non-zero-sum premise that distinguishes this reading from both siblings.').

omega_variable(
    union_victim_set_protection,
    'Does the union victim set receive actual protection, or only nominal representation in the dual mandate''s portfolio?',
    'Outcome measures for both populations under dual-track budgets: whether near-term harm rates fall and existential-risk preparedness rises when both tracks are funded, versus when one is.',
    'If nominal, the constraint is closer to a snare whose coordination story covers extraction; if real, closer to a rope. The theater_ratio measurement is the leading indicator either way.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(union_victim_set_protection, empirical, 'Whether the union victim set is protected or merely counted.').

omega_variable(
    cs_authority_framing,
    'Is the dual-priority reading''s authority grounded in distributed contestation among safety communities, or in the professional practice and expertise of an accredited safety field with an interpretation layer?',
    'Check whether any credentialed body (safety institutes, standards bodies, peer review) actually adjudicates the mandate, or whether only competing parties produce readings with no adjudicator.',
    'Under the distributed framing the kernel is under-specified and no interpretation layer absorbs drift; under practice or expertise the same facts yield a stable authority with an interpretation layer, changing the commitment-system classification rather than the constraint''s epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cs_authority_framing, conceptual, 'Framing under-determination for cs_structure: distributed contestation versus professional-practice authority.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_safety_commitment__dual_priority_reading, 0, 12).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_s_tr_t0, ai_safety_commitment__dual_priority_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(ai_s_tr_t2, ai_safety_commitment__dual_priority_reading, theater_ratio, 2, 0.18).
narrative_ontology:measurement(ai_s_tr_t4, ai_safety_commitment__dual_priority_reading, theater_ratio, 4, 0.22).
narrative_ontology:measurement(ai_s_tr_t6, ai_safety_commitment__dual_priority_reading, theater_ratio, 6, 0.27).
narrative_ontology:measurement(ai_s_tr_t8, ai_safety_commitment__dual_priority_reading, theater_ratio, 8, 0.31).
narrative_ontology:measurement(ai_s_tr_t10, ai_safety_commitment__dual_priority_reading, theater_ratio, 10, 0.36).
narrative_ontology:measurement(ai_s_tr_t12, ai_safety_commitment__dual_priority_reading, theater_ratio, 12, 0.4).

% Extraction over time
narrative_ontology:measurement(ai_s_be_t0, ai_safety_commitment__dual_priority_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(ai_s_be_t2, ai_safety_commitment__dual_priority_reading, base_extractiveness, 2, 0.33).
narrative_ontology:measurement(ai_s_be_t4, ai_safety_commitment__dual_priority_reading, base_extractiveness, 4, 0.36).
narrative_ontology:measurement(ai_s_be_t6, ai_safety_commitment__dual_priority_reading, base_extractiveness, 6, 0.38).
narrative_ontology:measurement(ai_s_be_t8, ai_safety_commitment__dual_priority_reading, base_extractiveness, 8, 0.4).
narrative_ontology:measurement(ai_s_be_t10, ai_safety_commitment__dual_priority_reading, base_extractiveness, 10, 0.43).
narrative_ontology:measurement(ai_s_be_t12, ai_safety_commitment__dual_priority_reading, base_extractiveness, 12, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(ai_s_su_t0, ai_safety_commitment__dual_priority_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(ai_s_su_t2, ai_safety_commitment__dual_priority_reading, suppression_requirement, 2, 0.23).
narrative_ontology:measurement(ai_s_su_t4, ai_safety_commitment__dual_priority_reading, suppression_requirement, 4, 0.25).
narrative_ontology:measurement(ai_s_su_t6, ai_safety_commitment__dual_priority_reading, suppression_requirement, 6, 0.28).
narrative_ontology:measurement(ai_s_su_t8, ai_safety_commitment__dual_priority_reading, suppression_requirement, 8, 0.3).
narrative_ontology:measurement(ai_s_su_t10, ai_safety_commitment__dual_priority_reading, suppression_requirement, 10, 0.33).
narrative_ontology:measurement(ai_s_su_t12, ai_safety_commitment__dual_priority_reading, suppression_requirement, 12, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_safety_commitment__dual_priority_reading, resource_allocation).
narrative_ontology:affects_constraint(ai_safety_commitment__dual_priority_reading, ai_safety_commitment__existential_risk_reading).
narrative_ontology:affects_constraint(ai_safety_commitment__dual_priority_reading, ai_safety_commitment__near_term_harms_reading).

% DUAL FORMULATION NOTE:
% The ai_safety_commitment kernel decomposes into three readings (dual_priority_reading, existential_risk_reading, near_term_harms_reading), each its own constraint with its own epsilon. The dual reading is the synthesis that claims the union victim set and presses both siblings symmetrically on resource allocation; the siblings each claim one population and treat the other as subordinate or out of scope. The decomposition follows the epsilon-invariance principle: the label 'AI safety' covers structurally distinct claims whose extractiveness, victim sets, and failure modes differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
