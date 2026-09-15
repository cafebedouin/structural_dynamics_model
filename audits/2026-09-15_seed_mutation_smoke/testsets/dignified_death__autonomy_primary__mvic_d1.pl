% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__mvic_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__mvic_d1, []).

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
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: dignified_death__autonomy_primary__mvic_d1
 *   human_readable: Dignified Death via Self-Determination (Autonomy-Primary Reading)
 *   domain: bioethics/medical_law/political_philosophy
 *
 * SUMMARY:
 *   This constraint story represents the autonomy-primary reading of the
 *   dignified death kernel, where dignity is grounded in self-determination
 *   and the suffering individual holds final authority over the timing and
 *   method of death. The constraint operates through medical gatekeeping and
 *   eligibility criteria that coordinate access to assisted dying while
 *   extracting compliance from those denied exit. The autonomous individual
 *   benefits from recognized self-determination, while the denied exit
 *   individual bears the cost of prolonged suffering against their will. The
 *   Ossary Ferrymen's Guild performs the facilitation role under an
 *   identity-locked exit condition, deriving no material benefit but bound by
 *   professional identity.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__mvic_d1, 0.55).
domain_priors:suppression_score(dignified_death__autonomy_primary__mvic_d1, 0.7).
domain_priors:theater_ratio(dignified_death__autonomy_primary__mvic_d1, 0.2).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d1, extractiveness, 0.55).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d1, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d1, theater_ratio, 0.2).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d1, accessibility_collapse, 0.8).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d1, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__mvic_d1, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__mvic_d1, "Dignified Death via Self-Determination (Autonomy-Primary Reading)").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__mvic_d1, "bioethics/medical_law/political_philosophy").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__mvic_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__mvic_d1, 'c2642e85-9f30-465c-8430-b3c803e067df').
narrative_ontology:cs_kernel_codification('c2642e85-9f30-465c-8430-b3c803e067df', formalized).
narrative_ontology:cs_authority_grounding('c2642e85-9f30-465c-8430-b3c803e067df', extraction).
narrative_ontology:cs_interpretation_layer_present('c2642e85-9f30-465c-8430-b3c803e067df').
narrative_ontology:cs_reading_relation('c2642e85-9f30-465c-8430-b3c803e067df', dignified_death__sanctity_primary__mvic_d1, forecloses).
narrative_ontology:cs_reading_relation('c2642e85-9f30-465c-8430-b3c803e067df', dignified_death__relational_autonomy__mvic_d1, coexists_with).
narrative_ontology:cs_axiom('c2642e85-9f30-465c-8430-b3c803e067df', foundational, self_determination_is_inviolable_in_suffering).
narrative_ontology:cs_axiom_status(self_determination_is_inviolable_in_suffering, holdable).
narrative_ontology:cs_axiom_grounding('c2642e85-9f30-465c-8430-b3c803e067df', self_determination_is_inviolable_in_suffering, deontological).
narrative_ontology:cs_axiom('c2642e85-9f30-465c-8430-b3c803e067df', secondary, state_may_regulate_but_not_veto_autonomous_death).
narrative_ontology:cs_axiom_status(state_may_regulate_but_not_veto_autonomous_death, holdable).
narrative_ontology:cs_axiom_grounding('c2642e85-9f30-465c-8430-b3c803e067df', state_may_regulate_but_not_veto_autonomous_death, instrumental).
narrative_ontology:cs_created_at('c2642e85-9f30-465c-8430-b3c803e067df', '').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__mvic_d1, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__mvic_d1, autonomous_suffering_individual).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mvic_d1, denied_exit_individual).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mvic_d1, ossary_ferrymen_guild).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mvic_d1, bodily_integrity_principle).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mvic_d1, informed_consent_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Experiences suffering and seeks control over timing and method of death; benefits from legal recognition of self-determination in end-of-life decisions when permitted by jurisdiction.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d1, autonomous_suffering_individual, beneficiary,
    moderate, biographical, mobile, national).

% Endures prolonged suffering against their will due to legal or institutional barriers to assisted dying; bears the cost of the constraint through unwanted continuation of life.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d1, denied_exit_individual, payer,
    powerless, biographical, trapped, national).

% Determines eligibility for assisted dying through clinical judgment and institutional protocols; administers the constraint by enforcing gatekeeping criteria while deriving professional authority and institutional stability from its role.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d1, medical_gatekeeper, agenda_setter,
    institutional, generational, constrained, national).

% Performs the act of facilitating dying under legal frameworks where permitted; bears burdens such as legal risk, emotional labor, and social stigma without receiving material benefits from the constraint's operation; exit is blocked by professional identity fusion with the role.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d1, ossary_ferrymen_guild, payer,
    organized, biographical, identity_locked, national).

% Opposes assisted dying on moral or religious grounds; seeks to maintain prohibitions but is not directly involved in administering the constraint where it exists.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d1, pro_life_advocacy_coalition, excluded,
    organized, generational, constrained, national).

% Analyzes the ethical, legal, and social implications of assisted dying frameworks; observes structural dynamics without participating in the constraint's operation.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d1, bioethics_observer, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a legally and medically supervised pathway for individuals to end their suffering with dignity, reducing chaotic or traumatic unassisted attempts.
% TRANSFER_FUNCTION: Moves authority over the timing and method of death from medical institutions and state prohibitions to the suffering individual, conditional on meeting eligibility criteria.
% ABSENT_VOICES: Individuals with advanced dementia or severe cognitive impairments who cannot contemporaneously consent but may have previously expressed wishes; they are excluded from current eligibility frameworks in most jurisdictions.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, assisted dying would either disappear entirely where prohibited or become unregulated where permitted, leading to potential increases in traumatic suicides, unassisted suffering, or underground practices; the suffering individual would lose the final authority over death timing and method, and medical gatekeepers would lose their adjudicatory role.
% FOUNDING_PROBLEM: Untreated suffering at the end of life, including painful, prolonged dying processes and lack of patient control over medical interventions near death.
% FOUNDING_PROBLEM_CORROBORATION: Palliative care associations and patient rights organizations outside the autonomous individual beneficiary set attest that uncontrolled suffering and lack of end-of-life autonomy remain widespread problems in healthcare systems globally.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__mvic_d1, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__mvic_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__mvic_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__mvic_d1, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__mvic_d1, 0.55, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__mvic_d1_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__mvic_d1, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__mvic_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is set at 0.55 to reflect substantial but not total extraction from denied exit individuals, who bear the burden of unwanted life prolongation. Suppression is 0.70 due to legal and institutional barriers that severely limit exit options for those seeking assisted dying. Theater ratio is low at 0.20, indicating the constraint's function is largely genuine coordination (reducing traumatic death) with minimal performative overhead. Accessibility collapse is high at 0.80, as the legal framework leaves few workable alternatives for those denied exit. Resistance is 0.60, reflecting active opposition from pro-life coalitions and cautious institutional stances. The claimed type is tangled_rope because the structure combines genuine coordination (providing a supervised end-of-life pathway) with asymmetric extraction (benefiting the autonomous individual while harming the denied exit individual), requiring active enforcement to maintain the gatekeeping function.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary seat (autonomous individual), the constraint appears as enabling coordination that respects dignity. From the victim seat (denied exit individual), it operates as enforced extraction that prolongs suffering against will. The medical gatekeeper experiences mixed effects: professional authority and stability versus the emotional labor of gatekeeping. This divergence arises from the structural data — beneficiaries gain, victims lose, and agenda_setters manage the flow — which the engine uses to compute per-seat classifications independently of the claimed type.
 *
 * DIRECTIONALITY LOGIC:
 *   The autonomous suffering individual is a beneficiary (d near 0.0) as the constraint subsidizes their self-determination when access is granted. The denied exit individual is a full target (d near 1.0) as they bear the cost of unwanted life prolongation with no viable exit. The medical gatekeeper has moderate directionality (d ~0.40) due to professional benefits and institutional stability, though they administer extraction. The Ossary Ferrymen's Guild is identity-locked (d ~0.80) — they bear burdens without benefits and cannot exit due to identity fusion with the facilitator role. Pro-life advocacy coalitions are excluded, seeking to suppress the constraint entirely.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint avoids pure extraction labeling because it provides a genuine coordination function: reducing traumatic, unassisted deaths and offering a supervised pathway. However, it is entangled with extraction because access is restricted to those meeting strict criteria, leaving many suffering individuals without relief. The coordination function is not a cover — it is real and valued — but the extraction occurs through the same gatekeeping mechanism that enables coordination, making it a tangled rope. Were the coordination function absent, it would be a snare; were the extraction absent, it would be a rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    exit_identity_fusion_in_ferrymen,
    'Is the Ossary Ferrymen''s Guild''s inability to exit the constraint due to structural barriers (e.g., licensing, legal liability) or internalized identity fusion where the role constitutes their self-concept?',
    'Longitudinal exit studies tracking former facilitators post-role transition, measuring persistence of distress, stigma, and role attachment after leaving the function.',
    'If identity fusion is primary, the suppression metric underestimates the psychological cost borne by facilitators, and the constraint''s effective suppression is higher than structural measures suggest.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exit_identity_fusion_in_ferrymen, empirical, 'Structural vs. internalized suppression in the Ossary Ferrymen''s Guild').

omega_variable(
    eligibility_criteria_as_extraction_mechanism,
    'Do the eligibility criteria for assisted dying primarily serve to coordinate safe access or to extract compliance by excluding broad suffering populations?',
    'Comparative analysis of eligibility frameworks across jurisdictions, correlating stringency with rates of assisted dying versus untreated suffering in terminal populations.',
    'If criteria are primarily extractive, the constraint trends toward snare dynamics; if primarily coordinative, it remains a tangled rope with improvable access.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(eligibility_criteria_as_extraction_mechanism, empirical, 'Whether eligibility criteria coordinate access or extract compliance').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__mvic_d1, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignified_death__autonomy_primary__mvic_d1, theater_ratio, 0, 0.1).
narrative_ontology:measurement(dign_tr_t10, dignified_death__autonomy_primary__mvic_d1, theater_ratio, 10, 0.12).
narrative_ontology:measurement(dign_tr_t20, dignified_death__autonomy_primary__mvic_d1, theater_ratio, 20, 0.15).
narrative_ontology:measurement(dign_tr_t30, dignified_death__autonomy_primary__mvic_d1, theater_ratio, 30, 0.17).
narrative_ontology:measurement(dign_tr_t40, dignified_death__autonomy_primary__mvic_d1, theater_ratio, 40, 0.18).
narrative_ontology:measurement(dign_tr_t50, dignified_death__autonomy_primary__mvic_d1, theater_ratio, 50, 0.2).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignified_death__autonomy_primary__mvic_d1, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(dign_be_t10, dignified_death__autonomy_primary__mvic_d1, base_extractiveness, 10, 0.45).
narrative_ontology:measurement(dign_be_t20, dignified_death__autonomy_primary__mvic_d1, base_extractiveness, 20, 0.5).
narrative_ontology:measurement(dign_be_t30, dignified_death__autonomy_primary__mvic_d1, base_extractiveness, 30, 0.53).
narrative_ontology:measurement(dign_be_t40, dignified_death__autonomy_primary__mvic_d1, base_extractiveness, 40, 0.54).
narrative_ontology:measurement(dign_be_t50, dignified_death__autonomy_primary__mvic_d1, base_extractiveness, 50, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignified_death__autonomy_primary__mvic_d1, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(dign_su_t10, dignified_death__autonomy_primary__mvic_d1, suppression_requirement, 10, 0.55).
narrative_ontology:measurement(dign_su_t20, dignified_death__autonomy_primary__mvic_d1, suppression_requirement, 20, 0.6).
narrative_ontology:measurement(dign_su_t30, dignified_death__autonomy_primary__mvic_d1, suppression_requirement, 30, 0.63).
narrative_ontology:measurement(dign_su_t40, dignified_death__autonomy_primary__mvic_d1, suppression_requirement, 40, 0.67).
narrative_ontology:measurement(dign_su_t50, dignified_death__autonomy_primary__mvic_d1, suppression_requirement, 50, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
