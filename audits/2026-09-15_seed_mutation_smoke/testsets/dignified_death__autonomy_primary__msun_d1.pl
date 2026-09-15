% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__msun_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__msun_d1, []).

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
 *   constraint_id: dignified_death__autonomy_primary__msun_d1
 *   human_readable: Autonomy-Primary Dignified Death Framework
 *   domain: bioethics/medical_law/political_philosophy
 *
 * SUMMARY:
 *   This constraint story represents the autonomy-primary reading of the
 *   dignified_death kernel, where dignity is grounded in self-determination
 *   and the suffering individual holds final authority over the timing and
 *   method of death. The framework operates as a tangled rope: it coordinates
 *   access to a dignified death process while extracting through medical
 *   gatekeeping and state prohibitions that deny exit to eligible
 *   individuals. The sunset clause reflects the documented expiry of the
 *   arrangement under its own terms, terminating on 31 December 2031 unless
 *   renewed. The claimed type is tangled_rope, asserting that the
 *   coordination function (structured end-of-life autonomy) is entangled with
 *   asymmetric extraction (denial of exit to suffering individuals). The
 *   metrics reflect descriptive operation: moderate extractiveness (0.52–0.60
 *   range), significant suppression (0.68–0.75), and low-to-moderate theater
 *   ratio (0.10–0.35), indicating that while gatekeeping has real function, a
 *   growing share serves to maintain exclusion rather than ensure safety.
 *
 * KEY AGENTS:
 *   - autonomous_patient: Primary target (powerless/identity_locked) — bears extraction through denied exit
 *   - denied_exit_patient: Primary victim (powerless/trapped) — bears extraction through prolonged suffering against will
 *   - medical_gatekeeper: Agenda-setter (organized/constrained) — sets eligibility criteria and enforces gatekeeping
 *   - prohibitive_state: Agenda-setter (institutional/trapped) — maintains constraint via blanket prohibitions
 *   - bioethics_observer: Analytical seat — sees full structure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__msun_d1, 0.52).
domain_priors:suppression_score(dignified_death__autonomy_primary__msun_d1, 0.68).
domain_priors:theater_ratio(dignified_death__autonomy_primary__msun_d1, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d1, extractiveness, 0.52).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d1, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d1, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d1, accessibility_collapse, 0.75).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__msun_d1, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__msun_d1, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__msun_d1, "Autonomy-Primary Dignified Death Framework").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__msun_d1, "bioethics/medical_law/political_philosophy").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__msun_d1).
narrative_ontology:has_sunset_clause(dignified_death__autonomy_primary__msun_d1).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__msun_d1, '3c547e78-2093-4a24-8358-8df94b65eaec').
narrative_ontology:cs_kernel_codification('3c547e78-2093-4a24-8358-8df94b65eaec', formalized).
narrative_ontology:cs_authority_grounding('3c547e78-2093-4a24-8358-8df94b65eaec', extraction).
narrative_ontology:cs_interpretation_layer_present('3c547e78-2093-4a24-8358-8df94b65eaec').
narrative_ontology:cs_reading_relation('3c547e78-2093-4a24-8358-8df94b65eaec', dignified_death__sanctity_primary__msun_d1, forecloses).
narrative_ontology:cs_reading_relation('3c547e78-2093-4a24-8358-8df94b65eaec', dignified_death__relational_autonomy__msun_d1, influences).
narrative_ontology:cs_axiom('3c547e78-2093-4a24-8358-8df94b65eaec', foundational, suffering_individual_final_authority).
narrative_ontology:cs_axiom_status(suffering_individual_final_authority, holdable).
narrative_ontology:cs_axiom_grounding('3c547e78-2093-4a24-8358-8df94b65eaec', suffering_individual_final_authority, deontological).
narrative_ontology:cs_axiom('3c547e78-2093-4a24-8358-8df94b65eaec', foundational, self_determination_as_dignity).
narrative_ontology:cs_axiom_status(self_determination_as_dignity, holdable).
narrative_ontology:cs_axiom_grounding('3c547e78-2093-4a24-8358-8df94b65eaec', self_determination_as_dignity, deontological).
narrative_ontology:cs_reference_frame('3c547e78-2093-4a24-8358-8df94b65eaec', autonomy_as_end_of_life_right).
narrative_ontology:cs_drift_state('3c547e78-2093-4a24-8358-8df94b65eaec', contemporary_bioethics_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('3c547e78-2093-4a24-8358-8df94b65eaec', '2026-06-12T10:30:00Z').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__msun_d1, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__msun_d1, autonomous_patient).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__msun_d1, denied_exit_patient).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__msun_d1, self_determination_principle).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__msun_d1, bodily_integrity_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% An individual experiencing irreversible suffering who seeks control over the timing and manner of their death. They benefit from the legal recognition of their authority to decide, but are often blocked by medical gatekeeping and eligibility criteria that deny their self-determination.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d1, autonomous_patient, beneficiary,
    powerless, biographical, identity_locked, national).

% A suffering individual whose request for assisted dying is denied due to stringent eligibility criteria, jurisdictional prohibitions, or institutional refusal. They bear the cost of prolonged suffering against their will, with no legal exit to the desired outcome.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d1, denied_exit_patient, payer,
    powerless, biographical, trapped, national).

% Physicians, ethics boards, or regulatory bodies that administer eligibility assessments and enforce legal boundaries around assisted dying. They set the agenda by determining who qualifies, maintain the constraint through gatekeeping functions, and may benefit professionally or institutionally from their gatekeeping role.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d1, medical_gatekeeper, agenda_setter,
    organized, generational, constrained, national).

% State entities that enforce blanket prohibitions on assisted dying, maintaining the constraint through criminal penalties and institutional refusal to provide services. They bear no direct cost but uphold the constraint as a matter of policy, benefiting from ideological or political alignment with sanctity-of-life frameworks.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d1, prohibitive_state, agenda_setter,
    institutional, civilizational, trapped, national).

% Academics, commentators, or policy analysts who study the ethical, legal, and social dimensions of dying and autonomy. They observe the constraint without direct beneficiary or payer status, contributing to discourse but not shaping its enforcement.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__msun_d1, bioethics_observer, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a structured, socially recognized pathway for individuals to exercise self-determination over their death, reducing chaotic or traumatic end-of-life experiences through procedural safeguards and medical oversight.
% TRANSFER_FUNCTION: Moves the legal and medical authority to sanction death from the state and medical establishment to the suffering individual, contingent on meeting eligibility criteria that gatekeep access to the transfer.
% ABSENT_VOICES: Those denied exit due to restrictive criteria would object if present; they are excluded from conversations about eligibility reform and are often absent from policy debates due to their condition, institutional isolation, or lack of legal standing.
% DISAPPEARANCE_RATIONALE: If the autonomy-primary framework vanished overnight, individuals seeking control over their death would lose legal protection, potentially resorting to violent or isolated means, while prohibitive states and medical gatekeepers would regain full authority to deny assisted dying, leading to a reversion to blanket prohibitions or unregulated practices.
% FOUNDING_PROBLEM: End-of-life suffering without recourse: individuals experiencing intolerable, irreversible conditions lack legal and medical pathways to die on their own terms, leading to prolonged agony, traumatic suicides, or forced dependence on unwanted interventions.
% FOUNDING_PROBLEM_CORROBORATION: Disability rights advocates and palliative care specialists outside the autonomous patient set attest that unrelieved suffering remains a live problem, citing cases of refractory suffering and inadequate palliative access in jurisdictions without assisted dying laws.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__msun_d1, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__msun_d1, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__msun_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__msun_d1, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__msun_d1, 0.52, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__msun_d1_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__msun_d1, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__msun_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is in the 0.45–0.60 range for state prohibition because while the framework enables autonomy for some, it denies exit to others through stringent criteria, creating a transfer function that benefits the autonomous patient role while imposing costs on the denied exit role. Suppression is high (0.68–0.75) due to active enforcement of eligibility criteria and state prohibitions, which require ongoing institutional effort to maintain. Theater ratio remains below 0.35 because the coordination function (structured end-of-life pathways) retains real substance, though gatekeeping activities increasingly serve exclusionary purposes. The shared time grid ensures measurements are comparable across the interval, showing a trajectory of increasing extraction and suppression as eligibility debates intensify and more jurisdictions implement or refine assisted dying laws.
 *
 * PERSPECTIVAL GAP:
 *   The autonomous_patient experiences the constraint as a coordination mechanism when access is granted, but as an extractive snare when exit is denied. The denied_exit_patient experiences only extraction. Medical gatekeepers see themselves as coordinators of a dignified process, but their gatekeeping function extracts by determining who lives and who suffers. The prohibitive_state sees the constraint as a moral order, but its enforcement extracts by imposing suffering on those denied exit. The engine computes these divergent perceptions from the structural data — beneficiary/victim declarations and exit options — without requiring the claim to align with metrics.
 *
 * DIRECTIONALITY LOGIC:
 *   The autonomous_patient is structurally a beneficiary (seeks to collect the right to self-determine death, d near 0.0) but often experiences target-like effects when denied exit (d shifts toward 1.0 in practice). The denied_exit_patient is a full target (d = 1.0), bearing the cost of prohibited exit. Medical gatekeepers and prohibitive states are agenda_setters with mixed directionality: they benefit from maintaining the constraint's authority (d ~0.2–0.4) but do not directly collect the extraction (which flows to the autonomous patient when exit is granted). Identity-locked exit for autonomous_patient reflects how the self-determination norm can become fused with identity, making exit to a non-autonomous framework unthinkable even when suffering is absent.
 *
 * MANDATROPHY ANALYSIS:
 *   The framework risks mandatrophy as medical gatekeeping and state prohibitions persist beyond their coordinating function, becoming theatrical performances of control rather than pathways to autonomy. The sunset clause (2031 expiry) is a critical safeguard against mandatrophy, forcing re-evaluation of whether the constraint still solves the founding problem of unrelieved suffering. If not renewed, the constraint would lapse, preventing the atrophy of its coordination function into pure extraction. The analysis distinguishes coordination (providing structured end-of-life pathways) from extraction (denying exit based on criteria unrelated to suffering), ensuring the classification does not mislabel coordination as pure extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    exit_denial_mechanism,
    'Is denial of exit primarily due to medical gatekeeping (clinical eligibility criteria) or state-level prohibitions (criminal law, institutional refusal)?',
    'Comparative analysis of jurisdictions: in regions with permissive laws but high denial rates, gatekeeping is the primary mechanism; in regions with blanket prohibitions, state law dominates.',
    'If gatekeeping is primary, reform should target clinical guidelines and conscience protections; if state prohibitions are primary, legalization efforts are necessary. Misidentifying the mechanism leads to ineffective policy interventions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exit_denial_mechanism, empirical, 'Whether extraction flows from medical gatekeeping or state prohibitions').

omega_variable(
    identity_locked_autonomy_norm,
    'Does the autonomous_patient''s identity become fused with the self-determination norm, making exit to a non-autonomous framework unthinkable even when suffering is absent?',
    'Longitudinal studies of individuals who have accessed assisted dying: if they express inability to conceive of a death not self-determined, identity lock is present; if they view self-determination as one option among many, it is not.',
    'If identity-locked, the constraint''s beneficiary role exhibits target-like resistance to change, increasing effective extraction even when the coordination function is met. This would shift classification toward snare-like behavior for the beneficiary seat.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(identity_locked_autonomy_norm, conceptual, 'Whether the autonomy norm creates identity-locked exit for the beneficiary').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__msun_d1, 2020, 2031).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_tr_t2020, dignified_death__autonomy_primary__msun_d1, theater_ratio, 2020, 0.1).
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_tr_t2023, dignified_death__autonomy_primary__msun_d1, theater_ratio, 2023, 0.15).
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_tr_t2026, dignified_death__autonomy_primary__msun_d1, theater_ratio, 2026, 0.25).
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_tr_t2029, dignified_death__autonomy_primary__msun_d1, theater_ratio, 2029, 0.3).
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_tr_t2031, dignified_death__autonomy_primary__msun_d1, theater_ratio, 2031, 0.35).

% Extraction over time
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_be_t2020, dignified_death__autonomy_primary__msun_d1, base_extractiveness, 2020, 0.35).
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_be_t2023, dignified_death__autonomy_primary__msun_d1, base_extractiveness, 2023, 0.42).
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_be_t2026, dignified_death__autonomy_primary__msun_d1, base_extractiveness, 2026, 0.52).
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_be_t2029, dignified_death__autonomy_primary__msun_d1, base_extractiveness, 2029, 0.58).
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_be_t2031, dignified_death__autonomy_primary__msun_d1, base_extractiveness, 2031, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_su_t2020, dignified_death__autonomy_primary__msun_d1, suppression_requirement, 2020, 0.45).
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_su_t2023, dignified_death__autonomy_primary__msun_d1, suppression_requirement, 2023, 0.52).
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_su_t2026, dignified_death__autonomy_primary__msun_d1, suppression_requirement, 2026, 0.68).
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_su_t2029, dignified_death__autonomy_primary__msun_d1, suppression_requirement, 2029, 0.72).
narrative_ontology:measurement(dignified_death__autonomy_primary__msun_d1_su_t2031, dignified_death__autonomy_primary__msun_d1, suppression_requirement, 2031, 0.75).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dignified_death__autonomy_primary__msun_d1, identity_coordination).
narrative_ontology:boltzmann_floor_override(dignified_death__autonomy_primary__msun_d1, 0.08).
narrative_ontology:affects_constraint(dignified_death__autonomy_primary__msun_d1, dignified_death__sanctity_primary__msun_d1).
narrative_ontology:affects_constraint(dignified_death__autonomy_primary__msun_d1, dignified_death__relational_autonomy__msun_d1).

% DUAL FORMULATION NOTE:
% The dignified_death kernel decomposes into three structurally distinct constraint stories: autonomy_primary (self-determination as final authority), sanctity_primary (life's intrinsic value as non-negotiable), and relational_autonomy (decision authority in patient-family-clinician triad). These are not measurement variants of a single claim but distinct constraints with different beneficiary/victim structures, extraction profiles, and legitimacy grounds. The autonomy_primary reading forecloses the sanctity_primary reading within any single framework due to contradictory grounds of dignity (self-determination vs. intrinsic life value). It influences the relational_autonomy reading by shifting the locus of decision authority, creating structural pressure for triadic models even where they are not adopted.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
