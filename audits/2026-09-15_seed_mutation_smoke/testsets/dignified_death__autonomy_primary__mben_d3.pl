% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__mben_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__mben_d3, []).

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
 *   constraint_id: dignified_death__autonomy_primary__mben_d3
 *   human_readable: Autonomy-Primary Dignified Death Constraint
 *   domain: bioethics/medical_law/political_philosophy
 *
 * SUMMARY:
 *   This constraint story models the autonomy-primary reading of dignified
 *   death, where dignity resides in self-determination and the suffering
 *   individual holds final authority over timing and method of death. The
 *   arrangement features a beneficiary (Vetterlein Custodial Trust) that
 *   extracts surplus without bearing costs, and victims (suffering
 *   individuals denied exit) who bear the full burden of prolonged suffering
 *   against their will. Medical gatekeeping institutions coordinate access
 *   while enforcing eligibility criteria that create delays and exclusions.
 *   The autonomy-primary reading positions the autonomous agent as a
 *   beneficiary when access is granted, but the structural design ensures
 *   that extraction flows to the trust and costs fall on those denied exit.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__mben_d3, 0.55).
domain_priors:suppression_score(dignified_death__autonomy_primary__mben_d3, 0.75).
domain_priors:theater_ratio(dignified_death__autonomy_primary__mben_d3, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d3, extractiveness, 0.55).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d3, suppression_requirement, 0.75).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d3, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d3, accessibility_collapse, 0.8).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mben_d3, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__mben_d3, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__mben_d3, "Autonomy-Primary Dignified Death Constraint").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__mben_d3, "bioethics/medical_law/political_philosophy").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__mben_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__mben_d3, 'd7d158c6-470c-4e62-a7df-0c8f429944dc').
narrative_ontology:cs_kernel_codification('d7d158c6-470c-4e62-a7df-0c8f429944dc', formalized).
narrative_ontology:cs_authority_grounding('d7d158c6-470c-4e62-a7df-0c8f429944dc', extraction).
narrative_ontology:cs_interpretation_layer_present('d7d158c6-470c-4e62-a7df-0c8f429944dc').
narrative_ontology:cs_reading_relation('d7d158c6-470c-4e62-a7df-0c8f429944dc', dignified_death__sanctity_primary__mben_d3, influences).
narrative_ontology:cs_reading_relation('d7d158c6-470c-4e62-a7df-0c8f429944dc', dignified_death__relational_autonomy__mben_d3, influences).
narrative_ontology:cs_axiom('d7d158c6-470c-4e62-a7df-0c8f429944dc', foundational, individual_final_authority_over_timing_and_method).
narrative_ontology:cs_axiom_status(individual_final_authority_over_timing_and_method, holdable).
narrative_ontology:cs_axiom_grounding('d7d158c6-470c-4e62-a7df-0c8f429944dc', individual_final_authority_over_timing_and_method, deontological).
narrative_ontology:cs_axiom('d7d158c6-470c-4e62-a7df-0c8f429944dc', foundational, dignity_derives_from_self_determination_alone).
narrative_ontology:cs_axiom_status(dignity_derives_from_self_determination_alone, holdable).
narrative_ontology:cs_axiom_grounding('d7d158c6-470c-4e62-a7df-0c8f429944dc', dignity_derives_from_self_determination_alone, deontological).
narrative_ontology:cs_created_at('d7d158c6-470c-4e62-a7df-0c8f429944dc', '').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__mben_d3, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__mben_d3, vetterlein_custodial_trust).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mben_d3, suffering_individual_denied_exit).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__mben_d3, autonomous_agent_seeking_exit).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mben_d3, self_determination_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Collects surplus from the arrangement without bearing its costs; acts as a financial intermediary for assisted dying services where legal, extracting value from the constraint's operation while remaining insulated from its burdens.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d3, vetterlein_custodial_trust, beneficiary,
    organized, generational, arbitrage, national).

% Endures prolonged suffering against their will due to legal or institutional barriers to assisted dying; bears the full psychological and physical cost of the constraint's enforcement without recourse to timely exit.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d3, suffering_individual_denied_exit, payer,
    powerless, immediate, trapped, national).

% Seeks to exercise self-determination over timing and method of death; benefits when the constraint permits access to assisted dying but bears procedural and eligibility costs when restricted.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d3, autonomous_agent_seeking_exit, beneficiary,
    moderate, biographical, mobile, national).

% Sets and enforces eligibility criteria for assisted dying (e.g., terminal prognosis, psychological evaluation, waiting periods); coordinates access to the service while extracting procedural control and potential delay.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d3, medical_gatekeeping_institution, agenda_setter,
    institutional, generational, constrained, national).

% Argues that dignity emerges from relational context and decision authority should be distributed across patient-family-clinician triad; excluded from influence when autonomy is framed as purely individual.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d3, relational_autonomy_advocate, excluded,
    organized, generational, arbitrage, national).

% Maintains that dignity resides in life's intrinsic value and intentional life-termination violates transcendent moral law; excluded from deliberations when autonomy is prioritized over sanctity.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d3, sanctity_primary_advocate, excluded,
    organized, generational, arbitrage, national).

% Analyzes the structural tensions between autonomy, sanctity, and relational frameworks in end-of-life decision-making; observes the constraint's operation without direct stake in its outcome.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mben_d3, bioethics_observer, observer,
    analytical, civilizational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a procedural framework for assisted dying that balances safety, legal compliance, and access to end-of-life options.
% TRANSFER_FUNCTION: Moves procedural authority, eligibility assessment, and potential delay from the suffering individual to medical and legal gatekeepers, while channeling financial surplus to the Vetterlein Custodial Trust where assisted dying is permitted.
% ABSENT_VOICES: The relational autonomy advocate and sanctity primary advocate are excluded from decisive influence when the autonomy-primary reading dominates; they would argue for distributed decision-making or inviolability of life but are structurally marginalized in this framing.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, suffering individuals would gain immediate access to assisted dying per their self-determination, the Vetterlein Custodial Trust would lose its surplus stream, medical gatekeeping would lose its eligibility authority, and end-of-life decisions would revert to immediate patient sovereignty or familial-clinician negotiation depending on context.
% FOUNDING_PROBLEM: Early assisted dying debates were marked by uncontrolled, unsafe practices and legal ambiguity, necessitating a framework to prevent harm while respecting end-of-life wishes.
% FOUNDING_PROBLEM_CORROBORATION: The bioethics observer attests the founding problem is substantially addressed in jurisdictions with mature assisted dying laws, but the suffering individual denied exit and relational autonomy advocate contend the problem persists due to excessive gatekeeping and exclusion of relational context.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__mben_d3, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__mben_d3, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__mben_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__mben_d3, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__mben_d3, 0.55, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__mben_d3_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__mben_d3, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__mben_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-high (0.55) due to the financial surplus captured by the Vetterlein Custodial Trust and the procedural costs imposed on access seekers. Suppression is high (0.75) because legal and institutional barriers actively prevent exit for suffering individuals, with limited alternatives and strong enforcement of eligibility criteria. Theater ratio is low (0.25) as the coordination function (procedural framework for assisted dying) retains genuine utility, though gatekeeping activities increasingly serve extraction. Accessibility collapse is high (0.8) as legal prohibitions and strict criteria leave few viable alternatives for those seeking exit. Resistance is moderate (0.55) reflecting active advocacy from autonomy and relational camps, but constrained by institutional power of gatekeepers and sanctity perspectives. The measurements show a gradual increase in extractiveness and suppression over the interval, reflecting the maturation of assisted dying systems where gatekeeping becomes more entrenched and financial intermediation more pronounced.
 *
 * PERSPECTIVAL GAP:
 *   From the suffering individual denied exit, the constraint is pure extraction — their will is overridden, they bear suffering, and no benefit accrues. From the Vetterlein Custodial Trust, it is pure benefit — they collect surplus without cost. From the medical gatekeeper, it is tangled rope: they coordinate access but extract procedural control and delay. From the autonomous agent seeking exit in permissive jurisdictions, it trends toward rope or beneficiary; in restrictive ones, toward target. The engine computes these divergent experiences from the structural data — the autonomy-primary reading does not erase this asymmetry.
 *
 * DIRECTIONALITY LOGIC:
 *   The Vetterlein Custodial Trust is a structural beneficiary (collects surplus, no costs — d near 0.0). The suffering individual denied exit is a structural target (bears costs of prolonged suffering, trapped exit — d near 1.0). The autonomous agent seeking exit is a conditional beneficiary (benefits when access granted, bears costs when restricted — d ~0.3-0.7 depending on jurisdiction). Medical gatekeeping institutions are agenda-setters with constrained exit (d ~0.6) as they administer the system but face limits in altering eligibility due to legal and political constraints. Relational and sanctity advocates are excluded (d ~0.5) as they lack influence in the autonomy-primacy framework but retain exit via discourse and advocacy.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement began as a genuine attempt to coordinate safe access to assisted dying while preventing harm (rope-like). Over time, it has become entangled: medical gatekeeping retains coordination function but also extracts via delay and eligibility barriers, while the Vetterlein Custodial Trust captures surplus without contributing to coordination. This makes it a tangled rope — coordination and extraction are fused in the same structure, requiring active enforcement to persist. Labeling it pure snare would ignore the real safety and legal coordination function; labeling it pure rope would ignore the asymmetric extraction and victimization of those denied exit.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    vetterlein_trust_extraction_ambiguity,
    'Is the Vetterlein Custodial Trust''s surplus collection a necessary cost of administering assisted dying services, or does it represent extractive intermediation absent in direct patient-provider models?',
    'Comparative financial analysis of assisted dying systems with and without third-party trustees, isolating administrative costs from surplus flows.',
    'If the surplus is unnecessary intermediation, the constraint''s effective extraction is higher than measured; if necessary, it represents coordination cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(vetterlein_trust_extraction_ambiguity, empirical, 'Whether the trust''s surplus reflects administrative necessity or extractive intermediation').

omega_variable(
    autonomy_vs_relational_authority,
    'Does decision authority in assisted dying reside solely in the individual, or is it constitutionally shared with relational context in a way the autonomy_primary reading obscures?',
    'Cross-jurisdictional study of legal models: comparing pure autonomy models (e.g., some U.S. states) with shared-decision models (e.g., some European frameworks with family consultation requirements).',
    'If authority is constitutively relational, the autonomy_primary reading mislocates the beneficiary and victim sets, overstating individual exit options and understating relational cost-bearing.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(autonomy_vs_relational_authority, conceptual, 'Whether the autonomy_primary reading correctly locates decision authority in the individual alone').

omega_variable(
    sanctity_override_plausibility,
    'To what extent does the sanctity_primary reading''s moral constraint on life-termination operate as a structural barrier in jurisdictions that formally adopt autonomy_primary frameworks?',
    'Institutional trace analysis: tracking how sanctity-based objections influence eligibility criteria, waiting periods, or conscientious objection rates in autonomy-primacy regimes.',
    'If sanctity views substantially shape operational barriers despite formal autonomy primacy, the constraint''s suppression is partly driven by excluded moral frameworks, making the victim set larger than the autonomy_primary model assumes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sanctity_override_plausibility, empirical, 'Whether excluded sanctity views structurally shape the constraint''s operation in autonomy-primacy jurisdictions').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__mben_d3, 0, 20).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignified_death__autonomy_primary__mben_d3, theater_ratio, 0, 0.2).
narrative_ontology:measurement(dign_tr_t5, dignified_death__autonomy_primary__mben_d3, theater_ratio, 5, 0.21).
narrative_ontology:measurement(dign_tr_t10, dignified_death__autonomy_primary__mben_d3, theater_ratio, 10, 0.22).
narrative_ontology:measurement(dign_tr_t15, dignified_death__autonomy_primary__mben_d3, theater_ratio, 15, 0.24).
narrative_ontology:measurement(dign_tr_t20, dignified_death__autonomy_primary__mben_d3, theater_ratio, 20, 0.25).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignified_death__autonomy_primary__mben_d3, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(dign_be_t5, dignified_death__autonomy_primary__mben_d3, base_extractiveness, 5, 0.48).
narrative_ontology:measurement(dign_be_t10, dignified_death__autonomy_primary__mben_d3, base_extractiveness, 10, 0.51).
narrative_ontology:measurement(dign_be_t15, dignified_death__autonomy_primary__mben_d3, base_extractiveness, 15, 0.53).
narrative_ontology:measurement(dign_be_t20, dignified_death__autonomy_primary__mben_d3, base_extractiveness, 20, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignified_death__autonomy_primary__mben_d3, suppression_requirement, 0, 0.65).
narrative_ontology:measurement(dign_su_t5, dignified_death__autonomy_primary__mben_d3, suppression_requirement, 5, 0.68).
narrative_ontology:measurement(dign_su_t10, dignified_death__autonomy_primary__mben_d3, suppression_requirement, 10, 0.7).
narrative_ontology:measurement(dign_su_t15, dignified_death__autonomy_primary__mben_d3, suppression_requirement, 15, 0.73).
narrative_ontology:measurement(dign_su_t20, dignified_death__autonomy_primary__mben_d3, suppression_requirement, 20, 0.75).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
