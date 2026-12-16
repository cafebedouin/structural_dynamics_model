% ============================================================================
% CONSTRAINT STORY: westphalian_sovereignty__graduated_sovereignty
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_westphalian_sovereignty__graduated_sovereignty, []).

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
 *   constraint_id: westphalian_sovereignty__graduated_sovereignty
 *   human_readable: Graduated Sovereignty: Sovereign Standing Graded by State Capacity and Governance Legitimacy
 *   domain: international_law/political_philosophy/global_governance
 *
 * SUMMARY:
 *   A reading of the Westphalian sovereignty kernel in which sovereign
 *   standing is a position on a spectrum set by external assessments of state
 *   capacity and governance legitimacy. The arrangement coordinates something
 *   real: some gradation of authority and responsibility is how the
 *   international system responds proportionally to collapse and atrocity
 *   instead of oscillating between categorical non-interference and unbounded
 *   intervention. The arrangement also concentrates gains: the assessors
 *   (great powers, financial institutions, index producers, creditors) are
 *   never assessed, the assessed states are never assessors, and 'legitimacy'
 *   is defined and applied by those who already hold power. The decomposition
 *   manifest hypothesizes a snare with epsilon in the 0.50-0.70 band; I
 *   author epsilon = 0.64 but claim tangled_rope because I judge the
 *   coordination function thin yet genuine and the asymmetry asymmetric
 *   rather than the coordination being pure cover. The engine computes
 *   per-seat types from the structural data; the claim and the metrics are
 *   authored independently and may diverge.
 *
 * KEY AGENTS:
 *   - great_power_classifiers: agenda setter and beneficiary (institutional/arbitrage) - apply the grades and are exempt from them
 *   - international_financial_institutions: agenda setter (institutional/mobile) - convert grades into credit terms
 *   - governance_index_producers: beneficiary (organized/mobile) - manufacture the comparative measures
 *   - multinational_creditors: beneficiary (powerful/arbitrage) - price risk and allocate capital by grade
 *   - reclassified_weak_states: payer (powerless/constrained) - assessed, never assessing
 *   - populations_of_graded_states: payer (powerless/trapped) - bear the consequences without a seat
 *   - governing_elites_of_graded_states: beneficiary and payer (moderate/mobile) - broker compliance
 *   - sovereignty_equality_coalition: excluded (organized/constrained) - contest the criteria without access
 *   - international_law_academy: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(westphalian_sovereignty__graduated_sovereignty, 0.64).
domain_priors:suppression_score(westphalian_sovereignty__graduated_sovereignty, 0.72).
domain_priors:theater_ratio(westphalian_sovereignty__graduated_sovereignty, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(westphalian_sovereignty__graduated_sovereignty, extractiveness, 0.64).
narrative_ontology:constraint_metric(westphalian_sovereignty__graduated_sovereignty, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(westphalian_sovereignty__graduated_sovereignty, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(westphalian_sovereignty__graduated_sovereignty, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(westphalian_sovereignty__graduated_sovereignty, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(westphalian_sovereignty__graduated_sovereignty, tangled_rope).
narrative_ontology:human_readable(westphalian_sovereignty__graduated_sovereignty, "Graduated Sovereignty: Sovereign Standing Graded by State Capacity and Governance Legitimacy").
narrative_ontology:topic_domain(westphalian_sovereignty__graduated_sovereignty, "international_law/political_philosophy/global_governance").

domain_priors:requires_active_enforcement(westphalian_sovereignty__graduated_sovereignty).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(westphalian_sovereignty__graduated_sovereignty, 'c8a7448d-eedb-42e4-9002-0394928eba14').
narrative_ontology:cs_kernel_codification('c8a7448d-eedb-42e4-9002-0394928eba14', fixed_text).
narrative_ontology:cs_authority_grounding('c8a7448d-eedb-42e4-9002-0394928eba14', practice).
narrative_ontology:cs_interpretation_layer_present('c8a7448d-eedb-42e4-9002-0394928eba14').
narrative_ontology:cs_reading_relation('c8a7448d-eedb-42e4-9002-0394928eba14', westphalian_sovereignty__absolute_sovereignty, forecloses).
narrative_ontology:cs_reading_relation('c8a7448d-eedb-42e4-9002-0394928eba14', westphalian_sovereignty__conditional_sovereignty, influences).
narrative_ontology:cs_axiom('c8a7448d-eedb-42e4-9002-0394928eba14', foundational, sovereign_standing_varies_with_capacity_and_legitimacy).
narrative_ontology:cs_axiom_status(sovereign_standing_varies_with_capacity_and_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('c8a7448d-eedb-42e4-9002-0394928eba14', sovereign_standing_varies_with_capacity_and_legitimacy, empirically_contingent).
narrative_ontology:cs_axiom('c8a7448d-eedb-42e4-9002-0394928eba14', foundational, external_assessment_lawfully_conditions_sovereign_standing).
narrative_ontology:cs_axiom_status(external_assessment_lawfully_conditions_sovereign_standing, holdable).
narrative_ontology:cs_axiom_grounding('c8a7448d-eedb-42e4-9002-0394928eba14', external_assessment_lawfully_conditions_sovereign_standing, instrumental).
narrative_ontology:cs_axiom('c8a7448d-eedb-42e4-9002-0394928eba14', secondary, formal_trusteeship_is_a_legitimate_sovereign_grade).
narrative_ontology:cs_axiom_status(formal_trusteeship_is_a_legitimate_sovereign_grade, overridden).
narrative_ontology:cs_axiom_grounding('c8a7448d-eedb-42e4-9002-0394928eba14', formal_trusteeship_is_a_legitimate_sovereign_grade, conventional).
narrative_ontology:cs_reference_frame('c8a7448d-eedb-42e4-9002-0394928eba14', capacity_graded_sovereign_standing).
narrative_ontology:cs_drift_state('c8a7448d-eedb-42e4-9002-0394928eba14', contemporary_global_order, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('c8a7448d-eedb-42e4-9002-0394928eba14', '').
narrative_ontology:cs_kernel_id(westphalian_sovereignty__graduated_sovereignty, westphalian_sovereignty).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(westphalian_sovereignty__graduated_sovereignty, great_power_classifiers).
narrative_ontology:constraint_beneficiary(westphalian_sovereignty__graduated_sovereignty, international_financial_institutions).
narrative_ontology:constraint_beneficiary(westphalian_sovereignty__graduated_sovereignty, governance_index_producers).
narrative_ontology:constraint_beneficiary(westphalian_sovereignty__graduated_sovereignty, multinational_creditors).
narrative_ontology:constraint_beneficiary(westphalian_sovereignty__graduated_sovereignty, governing_elites_of_graded_states).
narrative_ontology:constraint_victim(westphalian_sovereignty__graduated_sovereignty, reclassified_weak_states).
narrative_ontology:constraint_victim(westphalian_sovereignty__graduated_sovereignty, populations_of_graded_states).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(westphalian_sovereignty__graduated_sovereignty, governing_elites_of_graded_states).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sit on the Security Council and the boards of the major financial institutions, and hold the military and economic capacity to act on their assessments. They decide which states are described as fragile, failing, or illegitimate, and they are themselves exempt from the assessments they apply to others. Exit from the consequences of the system is available to them through the veto and through their own ungraded standing.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__graduated_sovereignty, great_power_classifiers, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(westphalian_sovereignty__graduated_sovereignty, great_power_classifiers, beneficiary).

% Produce the governance assessments and attach the loan conditions that translate a state's standing into borrowing terms, budget rules, and market access. Their lending decisions are reviewed against internal performance criteria, but their own authority is not subject to the external assessment they perform. They can decline to lend to a state; a state that needs credit cannot decline to be assessed.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__graduated_sovereignty, international_financial_institutions, agenda_setter,
    institutional, generational, mobile, global).

% NGOs, think tanks, and ratings agencies convert judgments about capacity and legitimacy into comparative indices and credit grades. Their products are consumed by donors, lenders, and investors, and their standing depends on those consumers treating the indices as authoritative. They can change methodology or client; the states they rate cannot change who rates them.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__graduated_sovereignty, governance_index_producers, beneficiary,
    organized, biographical, mobile, global).

% Use the graded assessments to price risk, allocate capital across jurisdictions, and require reforms as a condition of investment. Capital moves where the grade is favorable and leaves where it is not, so the grade becomes a price the state must pay. They bear little of the adjustment cost that the grade triggers.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__graduated_sovereignty, multinational_creditors, beneficiary,
    powerful, biographical, arbitrage, global).

% Their standing is assessed from outside on capacity and legitimacy measures they do not set. The assessment determines aid, credit, debt relief, recognition, and the legal exposure of their officials. They can appeal, but only through the institutions doing the assessing; leaving the system would mean ceasing to be recognized as a state.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__graduated_sovereignty, reclassified_weak_states, payer,
    powerless, generational, constrained, national).

% Bear the sanctions, fiscal consolidation, and intervention that their state's grade justifies. The legitimacy score is nominally about their governance, but they hold no seat in the assessment and no route to contest it. Emigration is the only exit, and it is available to few.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__graduated_sovereignty, populations_of_graded_states, payer,
    powerless, biographical, trapped, national).

% Convert compliance with the external assessment into aid, credit, and recognition that sustain their position, while bearing the political cost when the grade falls. A good grade strengthens them against domestic rivals; a bad grade can trigger the intervention that removes them. Their personal exit (foreign assets, exile, employment abroad) is easier than their population's.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__graduated_sovereignty, governing_elites_of_graded_states, beneficiary,
    moderate, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(westphalian_sovereignty__graduated_sovereignty, governing_elites_of_graded_states, payer).

% Delegations, legal scholars, and regional organizations arguing that equal sovereignty is the only protection weak states have, and that the grading criteria reproduce colonial hierarchy under a new name. They speak in the General Assembly and in academic venues, where their resolutions are advisory and their objections do not reach the assessment bodies.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__graduated_sovereignty, sovereignty_equality_coalition, excluded,
    organized, generational, constrained, global).

% Studies the legal architecture as a whole: recognition doctrine, the Charter's sovereignty provisions, the practice of international administration, and the empirical record of conditionality. It neither collects the gains nor bears the costs; its product is interpretation, and its influence runs through how the other seats describe what they are doing.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__graduated_sovereignty, international_law_academy, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(westphalian_sovereignty__graduated_sovereignty, great_power_classifiers).
narrative_ontology:fixing_cost_class(westphalian_sovereignty__graduated_sovereignty, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared vocabulary and set of procedures for allocating sovereign authority and international responsibility when states differ radically in effective capacity, so that the system can act proportionally on collapsed or abusive states instead of choosing between total non-interference and unbounded intervention.
% TRANSFER_FUNCTION: Moves discretion over recognition, aid, credit, sanctions, and intervention from assessed states to assessing states, institutions, and creditors, and converts a state's assessed governance performance into material consequences: borrowing costs, market access, aid levels, legal exposure, and the terms on which its sovereignty is respected.
% ABSENT_VOICES: The populations of graded states, who are the nominal subjects of the legitimacy score but have no seat in the bodies that compute it; and the coalition arguing for equal sovereignty, which is heard in the General Assembly but not in the Security Council, the IMF board, or the rating agencies. Their absence is structural: the assessment is designed to be made from outside.
% DISAPPEARANCE_RATIONALE: If the grading apparatus vanished overnight, aid allocation, credit pricing, sanctions justification, recognition practice, and intervention authority would all lose their coordinating machinery, and the great powers and creditors who rely on it would have to reconstruct an alternative basis for their decisions (as they would, quickly, in a different form). The arrangement is not a natural fact: many parties organize their plans around it.
% FOUNDING_PROBLEM: After decolonization the international system was populated by states with formally equal sovereignty and radically unequal effective control, leaving no principled way to handle civil war, collapse, or abusive government without either abdicating responsibility or returning to colonial trusteeship.
% FOUNDING_PROBLEM_CORROBORATION: Classical international lawyers and the institutions that administer the system attest that the problem is still live, citing state failure and atrocity. Post-colonial legal scholarship, General Assembly statements by the sovereignty-equality coalition, and the historical record of the trusteeship system's abolition (UNGA 1514, and the suspension of the Trusteeship Council in 1994) attest that the capacity problem has served as a continuing warrant for external control. No source outside the benefiting parties supports the claim that the grading machinery currently tracks governance legitimacy rather than geopolitical alignment.
narrative_ontology:disappearance_verdict(westphalian_sovereignty__graduated_sovereignty, world_rearranges).
narrative_ontology:founding_problem_status(westphalian_sovereignty__graduated_sovereignty, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(westphalian_sovereignty__graduated_sovereignty, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(westphalian_sovereignty__graduated_sovereignty, 'none', 1).
narrative_ontology:epsilon_provenance(westphalian_sovereignty__graduated_sovereignty, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(westphalian_sovereignty__graduated_sovereignty_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(westphalian_sovereignty__graduated_sovereignty, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(westphalian_sovereignty__graduated_sovereignty_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Epsilon is authored at 0.64 (endpoint) because the arrangement's material consequences for assessed states are large and decoupled from any service rendered: grades move aid, credit, sanctions, and legal exposure. Suppression is 0.72: the arrangement persists not by participant preference but because the alternatives (opting out of recognition, credit, and aid) are closed to assessed states, and because the assessment apparatus is backed by the coercive capacity of the classifiers. Theater is 0.48: a substantial share of assessment activity is ritual (index production, reporting, compliance theater) rather than functional, though the capacity measures are not pure performance. Accessibility collapse is 0.50 and resistance 0.58: the absolute-sovereignty alternative remains rhetorically available in the General Assembly and regional bodies, and assessed states do resist, but neither exit nor resistance changes the grading institutions. The temporal series runs on one shared grid (t = 0, 16, 32, 48, 64, 80, i.e. 1945-2025): extraction accumulates as the apparatus expands from formal trusteeship through structural adjustment to sanctions and responsibility-to-protect doctrine; the suppression series is authored because the story specifically tracks enforcement-capacity change, from colonial coercion to normalized conditionality and global sanctions reach; theater rises with the growth of the measurement industry. Every metric is authored at every shared time point.
 *
 * PERSPECTIVAL GAP:
 *   From the classifiers' seat the arrangement is genuine coordination: a system for responding proportionally to failure and atrocity. From the assessed states' seat it is discretionary authority exercised over them with no reciprocality. From the populations' seat it is coercion experienced as policy. From the creditors' seat it is risk pricing. From the index producers' seat it is expertise. The engine computes each seat's type from power, exit, and declared position; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: great_power_classifiers (set and apply the grades, exempt from them), international_financial_institutions (administer credit terms), governance_index_producers (sell the measures), multinational_creditors (price and allocate by grade), governing_elites_of_graded_states (convert compliance into support). Victims: reclassified_weak_states (assessed, never assessing, constrained exit) and populations_of_graded_states (trapped, no seat). The classifiers' d should sit near the beneficiary end despite bearing maintenance costs, because the arrangement's gains and discretion accrue to them; the weak states' d should sit near the target end despite being states, because their formal power does not reach the assessing institutions. The elites sit mid-range: they both collect and pay.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was to manage the problem of nominally equal, substantively unequal states. Formal trusteeship was discarded as colonial (UNGA 1514; the Trusteeship Council was suspended in 1994), but the function migrated into governance assessment, conditionality, and intervention doctrine, where the same asymmetry persists in a more respectable form. The R5 interview records the founding problem as contested and names corroboration outside the benefiting parties (post-colonial scholarship, General Assembly statements, the decolonization record). Classifying by metrics rather than by intent keeps both errors visible: claiming rope would erase the asymmetry (assessors never assessed), claiming snare would erase the genuine coordination problem that any response to failure must solve. The measured profile is the corpus's answer, not mine.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is the graduated_sovereignty reading of the westphalian_sovereignty kernel: how much of the measured extraction belongs to the kernel itself and how much to this reading''s external-assessment structure?',
    'Compare against the sibling readings (absolute_sovereignty, conditional_sovereignty) generated on the same kernel with the same metric conventions; extraction that survives across all readings is kernel-level, extraction that varies with the reading is attributable to it.',
    'If most extraction is kernel-level, classifying this reading as extractive says little about graduated sovereignty specifically; if it varies, the reading''s classification discretion is the locus.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Attribution of extraction between the kernel and this reading.').

omega_variable(
    sibling_reading_structural_delta,
    'What would change structurally if this reading were replaced by absolute_sovereignty or conditional_sovereignty?',
    'Paired comparison of the compiled stories: absolute_sovereignty removes external classification authority and with it the reclassification victims; conditional_sovereignty keeps intervention but keys it to a human-rights threshold rather than to capacity and legitimacy, changing who is classified and on what evidence.',
    'Under absolute_sovereignty the suppression and extraction metrics should fall for weak states while rising for populations left without recourse; under conditional_sovereignty the beneficiary set narrows toward human-rights institutions and the classification criterion becomes more justiciable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural difference between this reading and its siblings.').

omega_variable(
    classification_criteria_independence,
    'Are ''state capacity'' and ''governance legitimacy'' operationalized independently of geopolitical alignment?',
    'Correlate index scores and intervention decisions against alliance, trade, and basing relationships for matched pairs of states with similar capacity and different alignment.',
    'If the correlation is strong, the legitimacy criterion is substantially alignment and the reading is better classified as a snare (coordination story as cover) with higher effective extraction; if weak, the coordination function is genuine and the tangled-rope claim stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(classification_criteria_independence, empirical, 'Whether the grading criteria track governance or alignment.').

omega_variable(
    coordination_extraction_separability,
    'Can the coordination function (proportional response to state failure) be separated from the grading hierarchy (external discretion over sovereign standing)?',
    'Natural experiments in regional organizations and multilateral capacity-building arrangements that respond to failure without a sovereignty grade; observe whether protection, recovery, and representation outcomes are worse.',
    'If separable, the extraction is not the price of coordination and the constraint is closer to a snare; if inseparable, part of the measured extraction is coordination cost.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether coordination and extraction are structurally separable.').

omega_variable(
    gain_incidence,
    'Do the material gains of reclassification accrue to the classifying states, the creditors, or the index producers?',
    'Trace procurement, debt service, market access terms, and institutional funding attributable to reclassification episodes.',
    'Determines the gain_flow seat and whether the arrangement is better described as great-power discretion or financial extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_incidence, empirical, 'Where the extraction actually lands.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(westphalian_sovereignty__graduated_sovereignty, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(west_tr_t0, westphalian_sovereignty__graduated_sovereignty, theater_ratio, 0, 0.3).
narrative_ontology:measurement(west_tr_t16, westphalian_sovereignty__graduated_sovereignty, theater_ratio, 16, 0.34).
narrative_ontology:measurement(west_tr_t32, westphalian_sovereignty__graduated_sovereignty, theater_ratio, 32, 0.37).
narrative_ontology:measurement(west_tr_t48, westphalian_sovereignty__graduated_sovereignty, theater_ratio, 48, 0.41).
narrative_ontology:measurement(west_tr_t64, westphalian_sovereignty__graduated_sovereignty, theater_ratio, 64, 0.45).
narrative_ontology:measurement(west_tr_t80, westphalian_sovereignty__graduated_sovereignty, theater_ratio, 80, 0.48).

% Extraction over time
narrative_ontology:measurement(west_be_t0, westphalian_sovereignty__graduated_sovereignty, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(west_be_t16, westphalian_sovereignty__graduated_sovereignty, base_extractiveness, 16, 0.42).
narrative_ontology:measurement(west_be_t32, westphalian_sovereignty__graduated_sovereignty, base_extractiveness, 32, 0.48).
narrative_ontology:measurement(west_be_t48, westphalian_sovereignty__graduated_sovereignty, base_extractiveness, 48, 0.55).
narrative_ontology:measurement(west_be_t64, westphalian_sovereignty__graduated_sovereignty, base_extractiveness, 64, 0.6).
narrative_ontology:measurement(west_be_t80, westphalian_sovereignty__graduated_sovereignty, base_extractiveness, 80, 0.64).

% Suppression requirement over time
narrative_ontology:measurement(west_su_t0, westphalian_sovereignty__graduated_sovereignty, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(west_su_t16, westphalian_sovereignty__graduated_sovereignty, suppression_requirement, 16, 0.6).
narrative_ontology:measurement(west_su_t32, westphalian_sovereignty__graduated_sovereignty, suppression_requirement, 32, 0.65).
narrative_ontology:measurement(west_su_t48, westphalian_sovereignty__graduated_sovereignty, suppression_requirement, 48, 0.68).
narrative_ontology:measurement(west_su_t64, westphalian_sovereignty__graduated_sovereignty, suppression_requirement, 64, 0.7).
narrative_ontology:measurement(west_su_t80, westphalian_sovereignty__graduated_sovereignty, suppression_requirement, 80, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(westphalian_sovereignty__graduated_sovereignty, identity_coordination).
narrative_ontology:affects_constraint(westphalian_sovereignty__graduated_sovereignty, westphalian_sovereignty__conditional_sovereignty).
narrative_ontology:affects_constraint(westphalian_sovereignty__graduated_sovereignty, westphalian_sovereignty__absolute_sovereignty).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the westphalian_sovereignty kernel: this reading (graduated) supplies the scalar assessment apparatus that the conditional reading uses to trigger intervention and that the absolute reading rejects; all three are readings of one kernel and are linked as a family, not as one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
