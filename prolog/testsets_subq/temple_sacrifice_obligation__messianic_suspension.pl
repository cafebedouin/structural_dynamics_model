% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_obligation__messianic_suspension
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_obligation__messianic_suspension, []).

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
 *   constraint_id: temple_sacrifice_obligation__messianic_suspension
 *   human_readable: Suspended Sacrificial Obligation Pending Messianic Restoration
 *   domain: religious_studies/halakhic_authority/commitment_systems
 *
 * SUMMARY:
 *   This story reads the temple_sacrifice_obligation kernel through the
 *   messianic-suspension reading: after the Temple's destruction, the
 *   sacrificial commandments are held to be neither fulfilled nor violated;
 *   their performance is deferred until messianic restoration. The arranging
 *   authority is the rabbinic legal tradition, which administers the
 *   suspended status, preserves the categories, and declines to treat the
 *   absence as abolition or as ongoing transgression. The reading is
 *   deliberately distinguished from sibling readings that treat study as
 *   occupation of the obligation or as archiving for future restoration: here
 *   study is custodial maintenance of knowledge-in-waiting, neither
 *   compliance nor preparation. The claimed type is scaffold because the
 *   arrangement is justified by the transition it awaits, not by its
 *   steady-state operation; the metrics record very low extractiveness and no
 *   victim set.
 *
 * KEY AGENTS:
 *   - rabbinic_authorities: institutional agenda-setter; administers the suspension and defers adjudication to restoration
 *   - covenant_community: organized beneficiary; lives under the suspended obligation and receives relief from transgression plus continuity of identity
 *   - temple_priesthood: excluded seat; hereditary service is in abeyance and its resumption is not adjudicated by the priests themselves
 *   - sacrifice_law_scholars: observer seat; maintain the legal knowledge in waiting
 *   - temple_restoration_movements: excluded seat; press for reconstruction and resumption
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_obligation__messianic_suspension, 0.08).
domain_priors:suppression_score(temple_sacrifice_obligation__messianic_suspension, 0.22).
domain_priors:theater_ratio(temple_sacrifice_obligation__messianic_suspension, 0.18).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension, extractiveness, 0.08).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension, theater_ratio, 0.18).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__messianic_suspension, resistance, 0.15).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_obligation__messianic_suspension, scaffold).
narrative_ontology:human_readable(temple_sacrifice_obligation__messianic_suspension, "Suspended Sacrificial Obligation Pending Messianic Restoration").
narrative_ontology:topic_domain(temple_sacrifice_obligation__messianic_suspension, "religious_studies/halakhic_authority/commitment_systems").

domain_priors:requires_active_enforcement(temple_sacrifice_obligation__messianic_suspension).
narrative_ontology:has_sunset_clause(temple_sacrifice_obligation__messianic_suspension).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_obligation__messianic_suspension, '6c53bdc9-df7e-414d-a31c-4738ca29271f').
narrative_ontology:cs_kernel_codification('6c53bdc9-df7e-414d-a31c-4738ca29271f', fixed_text).
narrative_ontology:cs_authority_grounding('6c53bdc9-df7e-414d-a31c-4738ca29271f', lineage).
narrative_ontology:cs_interpretation_layer_present('6c53bdc9-df7e-414d-a31c-4738ca29271f').
narrative_ontology:cs_reading_relation('6c53bdc9-df7e-414d-a31c-4738ca29271f', temple_sacrifice_obligation__study_as_occupation, influences).
narrative_ontology:cs_reading_relation('6c53bdc9-df7e-414d-a31c-4738ca29271f', temple_sacrifice_obligation__study_as_archiving, coexists_with).
narrative_ontology:cs_axiom('6c53bdc9-df7e-414d-a31c-4738ca29271f', foundational, obligation_neither_fulfilled_nor_violated).
narrative_ontology:cs_axiom_status(obligation_neither_fulfilled_nor_violated, holdable).
narrative_ontology:cs_axiom_grounding('6c53bdc9-df7e-414d-a31c-4738ca29271f', obligation_neither_fulfilled_nor_violated, deontological).
narrative_ontology:cs_axiom('6c53bdc9-df7e-414d-a31c-4738ca29271f', foundational, study_maintains_without_discharge).
narrative_ontology:cs_axiom_status(study_maintains_without_discharge, holdable).
narrative_ontology:cs_axiom_grounding('6c53bdc9-df7e-414d-a31c-4738ca29271f', study_maintains_without_discharge, conventional).
narrative_ontology:cs_reference_frame('6c53bdc9-df7e-414d-a31c-4738ca29271f', obligation_in_abeyance_until_restoration).
narrative_ontology:cs_drift_state('6c53bdc9-df7e-414d-a31c-4738ca29271f', contemporary, gap(stable, minor, true)).
narrative_ontology:cs_created_at('6c53bdc9-df7e-414d-a31c-4738ca29271f', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_obligation__messianic_suspension, temple_sacrifice_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(temple_sacrifice_obligation__messianic_suspension, covenant_community).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__messianic_suspension, covenant_permanence).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the suspended status: they rule that sacrificial obligations are neither discharged nor violated while the Temple is absent, interpret what restoration would require, and prohibit sacrifice outside the authorized place. Their authority rests on lineage and on keeping the covenant's legal order coherent; they cannot unilaterally declare the obligation fulfilled or abolished.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension, rabbinic_authorities, agenda_setter,
    institutional, generational, constrained, global).

% Lives under the suspension. The arrangement relieves them of an impossible performance and of the status of transgression while preserving the covenant's claim on them. Exit means adopting another reading (abolition, study as occupation, restoration activism), each of which changes their legal identity and practice.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension, covenant_community, beneficiary,
    organized, generational, constrained, global).

% The hereditary priesthood whose service the obligation concerns. In this reading their function is neither required nor forbidden while the Temple is absent; they preserve genealogical and legal readiness. Their voice about resumption is not the seat that adjudicates the suspension.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension, temple_priesthood, excluded,
    organized, generational, constrained, global).

% Study the laws of sacrifice. In this reading their study is custodial: it maintains the knowledge in waiting rather than discharging or preparing the obligation. They are the human infrastructure that keeps the suspended categories legible for a future restoration.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension, sacrifice_law_scholars, observer,
    organized, biographical, mobile, global).

% Advocate reconstruction and resumption. The suspension treats their program as premature because restoration is messianic rather than a human project; they would object that an obligation should not be left suspended if it can be performed. Their exclusion is part of what keeps adjudication deferred.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__messianic_suspension, temple_restoration_movements, excluded,
    moderate, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(temple_sacrifice_obligation__messianic_suspension, diffuse).
narrative_ontology:fixing_cost_class(temple_sacrifice_obligation__messianic_suspension, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains one normative status for a community whose central ritual cannot be performed: the obligation is held neither discharged nor violated, so the legal order stays coherent and adjudication can be deferred to a future restoration.
% TRANSFER_FUNCTION: Moves the burden of an unperformable obligation into a shared legal suspension. No material transfer flows to any seat; interpretive authority over the status flows to the rabbinic authorities, while relief from transgression and continuity of covenant identity flow to the community.
% ABSENT_VOICES: The hereditary priesthood, whose service is in abeyance, and restoration movements, who would resume sacrifice, are outside the adjudicating seat; so are those who would declare the obligation abolished. They would object that the suspension is either too passive or too permanent.
% DISAPPEARANCE_RATIONALE: If the suspension vanished overnight, the obligation would either be reinstated (demanding performance or driving reconstruction) or declared void (severing a covenant element). Either outcome would reorganize communal law, liturgy, and identity, so arrangements depend on the suspension.
% FOUNDING_PROBLEM: The sacrificial commandments remained in force after the Temple's destruction while performance became impossible; the community needed a status that avoided both declaring the covenant void and treating the people as permanently guilty.
% FOUNDING_PROBLEM_CORROBORATION: The rabbinic legal record attests the founding problem: the sacrificial commandments remained while performance became impossible. The hereditary priesthood and temple restoration movements, neither of which is the adjudicating beneficiary, attest that the problem is still live; they dispute the suspension rather than confirm it.
narrative_ontology:disappearance_verdict(temple_sacrifice_obligation__messianic_suspension, world_rearranges).
narrative_ontology:founding_problem_status(temple_sacrifice_obligation__messianic_suspension, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_obligation__messianic_suspension, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(temple_sacrifice_obligation__messianic_suspension, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_obligation__messianic_suspension, 0.08, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_obligation__messianic_suspension_tests).
:- end_tests(temple_sacrifice_obligation__messianic_suspension_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored very low (0.08) because the suspension relieves rather than transfers; suppression is moderate-low (0.22) because the authority still prohibits unauthorized sacrifice but does not coercively enforce performance; theater is low (0.18) because study and litigation are functional maintenance, not merely display; accessibility collapse is low-moderate (0.30) because rival readings remain available; resistance is low (0.15). The claimed type is scaffold because the arrangement's justification is the transition to restoration. Claim and metrics are authored independently; the engine decides the seat-level types. The temporal series share one grid so no metric is sampled at a time point another metric lacks.
 *
 * PERSPECTIVAL GAP:
 *   From the rabbinic seat the suspension is a principled legal status that preserves the covenant; from the community seat it is relief plus waiting; from the priesthood and restoration movements it looks like deferral or deprivation. The engine computes these seats separately from the declared structural data; this reading claims only that no seat is currently a target of extraction.
 *
 * DIRECTIONALITY LOGIC:
 *   The covenant community is the declared beneficiary: it receives relief from an impossible obligation and continuity of legal identity, so its directionality sits near the beneficiary end. No victim group is declared because the reading treats the arrangement as non-extractive; the priesthood and restoration movements are excluded seats, not targets. Rabbinic authorities are agenda setters: they bear maintenance costs and gain interpretive standing, but they do not capture a material transfer. If a future analysis identifies concentrated cost in the priesthood, the directionality structure would move toward a target seat and the reading toward tangled rope.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is not dead but suspended: the reading refuses both the piton verdict (the obligation is merely vestigial) and the snare verdict (the authority extracts through the suspension). The scaffold classification keeps the transition constitutive. If restoration is indefinitely deferred and the arrangement persists only by inertia, the same structure would drift toward piton; the suspension-versus-abolition omega records that risk.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_messianic_suspension,
    'This constraint is one reading of the temple_sacrifice_obligation kernel. What structural element separates the messianic-suspension reading from study_as_occupation and study_as_archiving?',
    'Compare the compiled sibling constraints: the readings disagree on whether study discharges, occupies, archives, or merely maintains the obligation.',
    'If the readings collapse to the same structure, the kernel decomposition is invalid; if distinct, the kernel is genuinely contested.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_messianic_suspension, conceptual, 'Committer structure: location of this reading within the temple_sacrifice_obligation kernel.').

omega_variable(
    suspension_versus_abolition,
    'Is the sacrificial obligation genuinely suspended (normatively persistent) or functionally abolished?',
    'Examine whether halakhic authorities treat the obligation as reinstatable and whether restoration movements can appeal to it; compare with readings that treat study as discharge.',
    'If abolished, the arrangement is a settled coordination device rather than a transitional scaffold; the sunset clause is nominal and the reading drifts toward piton.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suspension_versus_abolition, conceptual, 'Whether suspension preserves the obligation or merely retains its vocabulary.').

omega_variable(
    unmeasured_cost_to_priesthood,
    'Does the suspension impose a cost on the hereditary priesthood or on pious waiters that the no-victim reading underestimates?',
    'Assess priestly and communal testimony about the loss of service and atonement; distinguish shared deprivation from extraction by an identifiable beneficiary.',
    'If an identifiable seat bears concentrated cost, the reading becomes tangled_rope rather than scaffold and the victim set must be authored.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(unmeasured_cost_to_priesthood, empirical, 'Whether the no-victim structural delta is honest.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_obligation__messianic_suspension, 70, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temp_tr_t70, temple_sacrifice_obligation__messianic_suspension, theater_ratio, 70, 0.05).
narrative_ontology:measurement(temp_tr_t300, temple_sacrifice_obligation__messianic_suspension, theater_ratio, 300, 0.08).
narrative_ontology:measurement(temp_tr_t700, temple_sacrifice_obligation__messianic_suspension, theater_ratio, 700, 0.11).
narrative_ontology:measurement(temp_tr_t1100, temple_sacrifice_obligation__messianic_suspension, theater_ratio, 1100, 0.14).
narrative_ontology:measurement(temp_tr_t1500, temple_sacrifice_obligation__messianic_suspension, theater_ratio, 1500, 0.16).
narrative_ontology:measurement(temp_tr_t2020, temple_sacrifice_obligation__messianic_suspension, theater_ratio, 2020, 0.18).

% Extraction over time
narrative_ontology:measurement(temp_be_t70, temple_sacrifice_obligation__messianic_suspension, base_extractiveness, 70, 0.12).
narrative_ontology:measurement(temp_be_t300, temple_sacrifice_obligation__messianic_suspension, base_extractiveness, 300, 0.09).
narrative_ontology:measurement(temp_be_t700, temple_sacrifice_obligation__messianic_suspension, base_extractiveness, 700, 0.08).
narrative_ontology:measurement(temp_be_t1100, temple_sacrifice_obligation__messianic_suspension, base_extractiveness, 1100, 0.08).
narrative_ontology:measurement(temp_be_t1500, temple_sacrifice_obligation__messianic_suspension, base_extractiveness, 1500, 0.08).
narrative_ontology:measurement(temp_be_t2020, temple_sacrifice_obligation__messianic_suspension, base_extractiveness, 2020, 0.07).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(temple_sacrifice_obligation__messianic_suspension, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(temple_sacrifice_obligation__messianic_suspension, identity_coordination).
narrative_ontology:affects_constraint(temple_sacrifice_obligation__messianic_suspension, temple_sacrifice_obligation__study_as_occupation).
narrative_ontology:affects_constraint(temple_sacrifice_obligation__messianic_suspension, temple_sacrifice_obligation__study_as_archiving).

% DUAL FORMULATION NOTE:
% The temple_sacrifice_obligation kernel decomposes into three readings: messianic_suspension (this story), study_as_occupation, and study_as_archiving. They share the kernel but differ in what study does while the Temple is absent: maintain knowledge in waiting, occupy the obligation, or archive it for restoration. Their extractiveness and victim structures differ; this reading has very low extractiveness and no victim set.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
