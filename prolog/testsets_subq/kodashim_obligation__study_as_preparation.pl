% ============================================================================
% CONSTRAINT STORY: kodashim_obligation__study_as_preparation
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kodashim_obligation__study_as_preparation, []).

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
 *   constraint_id: kodashim_obligation__study_as_preparation
 *   human_readable: Sacrificial Law Held Binding Through Study, Pending Restoration
 *   domain: religious/legal/textual
 *
 * SUMMARY:
 *   After the destruction of the Temple, the sacrificial laws of Kodashim
 *   remained binding while becoming unperformable. This constraint is the
 *   regime that answers that gap through study: the corpus of sacrificial
 *   procedure, purity rules, and Temple service is studied and transmitted so
 *   that the technical competence to perform survives the interval in which
 *   performance is impossible. Under this reading study is instrumental: its
 *   value derives from the performance it preserves the capacity for, and the
 *   restoration is the terminus that makes the study intelligible. The
 *   interval runs from the destruction to the present; the measurements trace
 *   the shift from an acute crisis of unatoned loss to a stable,
 *   institutionalized study regime whose extractiveness is low but whose
 *   deferral is permanent within the interval.
 *
 * KEY AGENTS:
 *   - rabbinic_authorities: agenda setter and beneficiary (institutional/constrained) - determine that the law remains binding, set the curriculum, hold and interpret the corpus
 *   - diaspora_observant_households: primary payer (organized/constrained) - bear the unperformable obligation and fund the transmission
 *   - kohanim_priestly_lineage: payer (moderate/constrained) - hereditary performers without a performance
 *   - future_restored_temple_generation: beneficiary (powerless/constrained) - the intended inheritor of the preserved corpus
 *   - sacrificial_animals: excluded (powerless/trapped) - the material the restored service would consume, with no voice
 *   - women_of_the_community: excluded (organized/constrained) - payers of the obligation outside the custodial study roles
 *   - academic_talmud_scholar: analytical observer (analytical/analytical) - can see the transmission structure from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kodashim_obligation__study_as_preparation, 0.34).
domain_priors:suppression_score(kodashim_obligation__study_as_preparation, 0.45).
domain_priors:theater_ratio(kodashim_obligation__study_as_preparation, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kodashim_obligation__study_as_preparation, extractiveness, 0.34).
narrative_ontology:constraint_metric(kodashim_obligation__study_as_preparation, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(kodashim_obligation__study_as_preparation, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kodashim_obligation__study_as_preparation, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(kodashim_obligation__study_as_preparation, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kodashim_obligation__study_as_preparation, scaffold).
narrative_ontology:human_readable(kodashim_obligation__study_as_preparation, "Sacrificial Law Held Binding Through Study, Pending Restoration").
narrative_ontology:topic_domain(kodashim_obligation__study_as_preparation, "religious/legal/textual").

domain_priors:requires_active_enforcement(kodashim_obligation__study_as_preparation).
narrative_ontology:has_sunset_clause(kodashim_obligation__study_as_preparation).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kodashim_obligation__study_as_preparation, '2d0ae287-e590-48a2-b141-bc14dc31ae47').
narrative_ontology:cs_kernel_codification('2d0ae287-e590-48a2-b141-bc14dc31ae47', fixed_text).
narrative_ontology:cs_authority_grounding('2d0ae287-e590-48a2-b141-bc14dc31ae47', lineage).
narrative_ontology:cs_interpretation_layer_present('2d0ae287-e590-48a2-b141-bc14dc31ae47').
narrative_ontology:cs_reading_relation('2d0ae287-e590-48a2-b141-bc14dc31ae47', kodashim_obligation__study_as_archive, forecloses).
narrative_ontology:cs_reading_relation('2d0ae287-e590-48a2-b141-bc14dc31ae47', kodashim_obligation__study_as_performance, coexists_with).
narrative_ontology:cs_axiom('2d0ae287-e590-48a2-b141-bc14dc31ae47', foundational, sacrificial_obligation_remains_binding_without_performance).
narrative_ontology:cs_axiom_status(sacrificial_obligation_remains_binding_without_performance, holdable).
narrative_ontology:cs_axiom_grounding('2d0ae287-e590-48a2-b141-bc14dc31ae47', sacrificial_obligation_remains_binding_without_performance, deontological).
narrative_ontology:cs_axiom('2d0ae287-e590-48a2-b141-bc14dc31ae47', foundational, study_is_instrumental_to_future_performance).
narrative_ontology:cs_axiom_status(study_is_instrumental_to_future_performance, holdable).
narrative_ontology:cs_axiom_grounding('2d0ae287-e590-48a2-b141-bc14dc31ae47', study_is_instrumental_to_future_performance, instrumental).
narrative_ontology:cs_axiom('2d0ae287-e590-48a2-b141-bc14dc31ae47', secondary, restoration_is_the_declared_terminus_of_study).
narrative_ontology:cs_axiom_status(restoration_is_the_declared_terminus_of_study, holdable).
narrative_ontology:cs_axiom_grounding('2d0ae287-e590-48a2-b141-bc14dc31ae47', restoration_is_the_declared_terminus_of_study, theological).
narrative_ontology:cs_reference_frame('2d0ae287-e590-48a2-b141-bc14dc31ae47', binding_deferred_service).
narrative_ontology:cs_drift_state('2d0ae287-e590-48a2-b141-bc14dc31ae47', post_emancipation_modernity, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('2d0ae287-e590-48a2-b141-bc14dc31ae47', '').
narrative_ontology:cs_kernel_id(kodashim_obligation__study_as_preparation, kodashim_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kodashim_obligation__study_as_preparation, future_restored_temple_generation).
narrative_ontology:constraint_beneficiary(kodashim_obligation__study_as_preparation, rabbinic_authorities).
narrative_ontology:constraint_victim(kodashim_obligation__study_as_preparation, diaspora_observant_households).
narrative_ontology:constraint_victim(kodashim_obligation__study_as_preparation, kohanim_priestly_lineage).
narrative_ontology:constraint_vindicates(kodashim_obligation__study_as_preparation, restoration_continuity_of_the_service).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Determine that the sacrificial laws remain binding despite having no venue, set the curriculum that keeps Kodashim in the study cycle, license interpreters, and hold the authority that makes the corpus normative. Standing and material support flow to them as custodians; they are also bound by the same unperformable obligation and cannot declare it void without severing the tradition they administer.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_preparation, rabbinic_authorities, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(kodashim_obligation__study_as_preparation, rabbinic_authorities, beneficiary).

% Carry a binding obligation they cannot discharge: they study, fund the academies, recite the Temple service in prayer, keep purity and festival rules oriented to a building that does not exist, and live with unatoned transgression. Exit into the surrounding society is available but costs family, community, and identity, so most stay and pay.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_preparation, diaspora_observant_households, payer,
    organized, biographical, constrained, global).

% Hereditarily designated to perform a service that cannot be performed. They preserve genealogical records, observe impurity restrictions, receive priestly honors and gifts, and study the service order in detail. Their function is defined by an act they are forbidden to do, and the honor they receive is compensation for a suspended role rather than the role itself.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_preparation, kohanim_priestly_lineage, payer,
    moderate, generational, constrained, global).

% Will inherit the preserved corpus and, if this reading is right, the capacity to perform. They cannot be consulted, have consented to nothing, and their benefit depends entirely on the fidelity of the transmission. They are the declared beneficiary of a transfer they cannot refuse and did not request.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_preparation, future_restored_temple_generation, beneficiary,
    powerless, generational, constrained, global).

% Have no voice in the arrangement, but the restoration it prepares is one in which they are killed and burned. Their bodies are the medium of the repair the study anticipates. Nothing in the transmission consults them, and their exclusion is not a gap in the record but the structure of the service.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_preparation, sacrificial_animals, excluded,
    powerless, immediate, trapped, local).

% Carry the obligation and much of the household cost of the study regime, but are largely outside the teaching and interpretive roles that decide what of the corpus is preserved and how. Their inclusion in study has grown, while the service roles the corpus describes remain male and priestly.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_preparation, women_of_the_community, excluded,
    organized, generational, constrained, global).

% Studies the same corpus historically and philologically without being bound by it. They can trace what was preserved, what was reconstructed, and what was lost, and can attest the transmission function without sharing its premise. Their analysis is available to all seats and authoritative to none within the community.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_preparation, academic_talmud_scholar, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kodashim_obligation__study_as_preparation, rabbinic_authorities).
narrative_ontology:fixing_cost_class(kodashim_obligation__study_as_preparation, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves and transmits a technically precise corpus (the modes of sacrifice, the service order, purity and disqualification rules) so that the competence to perform survives a period in which performance is impossible, and keeps a dispersed community oriented toward a shared future event.
% TRANSFER_FUNCTION: Moves study time, funding, and normative burden from contemporary households into the maintenance of the corpus and the institutions that teach it, holding the accumulated knowledge in trust for a generation that will perform it; standing and interpretive authority flow to the custodians.
% ABSENT_VOICES: The generation the corpus is held for cannot be consulted and has consented to nothing. The animals the restored service would kill have no voice in whether the service resumes. The priestly line's claim to perform is held in suspension rather than represented. Women carry the obligation but are largely outside the study and teaching roles that decide what is preserved.
% DISAPPEARANCE_RATIONALE: If the bindingness and the study regime vanished overnight, the study curriculum, the liturgy of the Temple service, the priestly purity discipline, and the community's shared orientation toward restoration would all reorganize; the corpus would not be maintained and the capacity to perform would be lost within a generation. The world outside the community would barely notice, which is part of the structure: the rearrangement is concentrated on the payers and the custodians.
% FOUNDING_PROBLEM: The destruction left an operative body of sacrificial law without a venue, and a community carrying unatoned transgression with no mechanism to discharge it and no way to transmit the competence to do so when the venue returns.
% FOUNDING_PROBLEM_CORROBORATION: The custodians attest it, but so do sources outside the beneficiary set: the corpus itself (Mishnah Kodashim, the Talmuds, the Sifra) is an artifact of transmission; the priestly genealogical lists and the preserved service order are independent records; the liturgy recited by households attests the deferred-restoration frame; historians of Judaism document the preservation function as a real historical mechanism independent of its theological justification; and the inaccessibility of the Temple site corroborates that the founding problem is not solved.
narrative_ontology:disappearance_verdict(kodashim_obligation__study_as_preparation, world_rearranges).
narrative_ontology:founding_problem_status(kodashim_obligation__study_as_preparation, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kodashim_obligation__study_as_preparation, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kodashim_obligation__study_as_preparation, 'none', 1).
narrative_ontology:epsilon_provenance(kodashim_obligation__study_as_preparation, 0.34, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kodashim_obligation__study_as_preparation_tests).
:- end_tests(kodashim_obligation__study_as_preparation_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.34) because the regime's demands are largely absorbed as a way of life and its product is a genuine inheritance; it is not zero, because the obligation is unperformable and the reparation it promises is deferred indefinitely. Suppression (0.45) is moderate: the community cannot sacrifice elsewhere and is socially held to the study regime, though in modernity exit is available at a price. Theater (0.28) is low but rising across the whole interval: the corpus is operationally studied (the service order is real technical content) while a growing share of the activity maintains an institution whose restoration horizon has receded. Accessibility collapse (0.45) records that the performative alternative is closed while the exit alternative is not. Resistance (0.30) records the pressure of would-be performers and of those who reject the bindingness. The claim is scaffold because the arrangement's own justification is the transition to restoration and it declares that terminus. The metrics are authored independently of the claim: a computed verdict of hybrid coordination/extraction would be a real measurement, not a contradiction.
 *
 * PERSPECTIVAL GAP:
 *   From the custodial seat the arrangement is faithful transmission: an obligation honored under impossible conditions, with study as the only available form of fidelity. From the household seat the same arrangement is an unending bill: an obligation that cannot be paid, a loss that cannot be repaired, and a study regime that absorbs resources while deferring the reparation. From the future seat, which cannot speak, it is either an inheritance or a debt. From the animals' seat it is a preparation for their deaths. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The households are the structural targets: they carry a binding obligation they cannot discharge, and their exit is constrained by family, community, and identity, so they sit near the target end. The future generation is a pure beneficiary but has no present agency. The rabbinic authorities are beneficiaries in receipt of standing and support and are simultaneously bound by the corpus they administer, so they sit nearer the beneficiary end than the household but not at zero. The kohanim sit between: they lose a function and receive honor in its place. The animals are excluded rather than coordinated; their directionality is at the target end because the restored service the chain prepares consumes them.
 *
 * MANDATROPHY ANALYSIS:
 *   The key risk in this family is mislabeling. If the regime were pure extraction, the corpus would be maintained theatrically and the payers would get nothing; the record shows the opposite, since the corpus is technically elaborated and the community's orientation is sustained, so the snare label would be wrong. If it were pure coordination, no seat would collect and the deferral would cost nothing; but custodial institutions do collect standing and support while households bear the unperformable obligation, so the rope label would be too generous. The scaffold label records that the arrangement justifies itself by a transition it has not completed. The mandatrophy question is whether the preparation mandate has outlived its function: the founding problem (no venue) is still live, so the mandate has not outlived it, but the practice has drifted toward autonomous study. That drift is drift within the mandate, not its death, and the theater ratio rather than the classification is the honest instrument for it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the kodashim obligation does the structure actually instantiate: study as preparation for restoration, study as the performance itself, or study as archive?',
    'Compare the operational content of the transmitted corpus against the requirements of actual performance, and observe how the custodians treat the obligation: if procedure is preserved in executable detail and the obligation is treated as binding, preparation; if study is treated as discharging the obligation, performance; if the corpus is maintained as heritage without bindingness, archive.',
    'Under performance the extractiveness falls and the victim set shrinks because the present generation is already discharging the obligation; under archive the obligation is not binding, the beneficiary becomes the present identity-community, and the restoration premise disappears; under preparation the present generation is a victim of deferral and the future generation is the beneficiary.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Which reading of the kodashim obligation the structure instantiates.').

omega_variable(
    unperformability_source,
    'Is the current unperformability a cultic-theological condition (no standing Temple, no red heifer, no consecrated priesthood, no Sanhedrin) or a political one (the site''s custodial and sovereignty arrangement would prevent the rites even if the cultic prerequisites were met)?',
    'Halakhic prerequisite analysis set against the political-access record: identify which prerequisites are actually missing and which are blocked externally.',
    'If political, the suppression is partly exogenous, the preparation is a holding pattern maintained by outside actors, and the cost borne by payers is not of their own making; if cultic, the terminus lies in no human party''s hands and the sunset is entirely beyond present control.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(unperformability_source, empirical, 'Whether the unperformability is cultic or political.').

omega_variable(
    transmission_fidelity,
    'Does the transmitted corpus preserve operative knowledge, or an idealized reconstruction that would require substantial re-derivation when performance resumes?',
    'Comparative analysis of Talmudic and midrashic sacrificial material against Second Temple practice as attested externally, plus the internal range of disagreement on procedure.',
    'If the corpus is not operationally sufficient, the preparation justification weakens, the study''s function drifts toward identity maintenance, and the sunset clause becomes less credible as a justification for the present burden.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transmission_fidelity, empirical, 'Whether the preserved knowledge is operational or reconstructive.').

omega_variable(
    exit_and_identity_lock,
    'Is the contemporary household''s exit from the obligation an external constraint or an identity lock?',
    'Post-exit observation: whether individuals who leave the community continue to experience the obligation as binding or report it as released.',
    'If identity-locked, effective extraction is higher than the base measure and suppression is partly internalized; if merely constrained, the payment is more voluntary and directionality toward the beneficiary end is stronger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exit_and_identity_lock, empirical, 'Whether the payers'' exit is external constraint or identity lock.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kodashim_obligation__study_as_preparation, 0, 1955).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(koda_tr_t0, kodashim_obligation__study_as_preparation, theater_ratio, 0, 0.1).
narrative_ontology:measurement(koda_tr_t200, kodashim_obligation__study_as_preparation, theater_ratio, 200, 0.14).
narrative_ontology:measurement(koda_tr_t500, kodashim_obligation__study_as_preparation, theater_ratio, 500, 0.18).
narrative_ontology:measurement(koda_tr_t1000, kodashim_obligation__study_as_preparation, theater_ratio, 1000, 0.22).
narrative_ontology:measurement(koda_tr_t1500, kodashim_obligation__study_as_preparation, theater_ratio, 1500, 0.24).
narrative_ontology:measurement(koda_tr_t1800, kodashim_obligation__study_as_preparation, theater_ratio, 1800, 0.26).
narrative_ontology:measurement(koda_tr_t1955, kodashim_obligation__study_as_preparation, theater_ratio, 1955, 0.28).

% Extraction over time
narrative_ontology:measurement(koda_be_t0, kodashim_obligation__study_as_preparation, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(koda_be_t200, kodashim_obligation__study_as_preparation, base_extractiveness, 200, 0.46).
narrative_ontology:measurement(koda_be_t500, kodashim_obligation__study_as_preparation, base_extractiveness, 500, 0.42).
narrative_ontology:measurement(koda_be_t1000, kodashim_obligation__study_as_preparation, base_extractiveness, 1000, 0.38).
narrative_ontology:measurement(koda_be_t1500, kodashim_obligation__study_as_preparation, base_extractiveness, 1500, 0.36).
narrative_ontology:measurement(koda_be_t1800, kodashim_obligation__study_as_preparation, base_extractiveness, 1800, 0.35).
narrative_ontology:measurement(koda_be_t1955, kodashim_obligation__study_as_preparation, base_extractiveness, 1955, 0.34).

% Suppression requirement over time
narrative_ontology:measurement(koda_su_t0, kodashim_obligation__study_as_preparation, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(koda_su_t200, kodashim_obligation__study_as_preparation, suppression_requirement, 200, 0.65).
narrative_ontology:measurement(koda_su_t500, kodashim_obligation__study_as_preparation, suppression_requirement, 500, 0.62).
narrative_ontology:measurement(koda_su_t1000, kodashim_obligation__study_as_preparation, suppression_requirement, 1000, 0.58).
narrative_ontology:measurement(koda_su_t1500, kodashim_obligation__study_as_preparation, suppression_requirement, 1500, 0.55).
narrative_ontology:measurement(koda_su_t1800, kodashim_obligation__study_as_preparation, suppression_requirement, 1800, 0.5).
narrative_ontology:measurement(koda_su_t1955, kodashim_obligation__study_as_preparation, suppression_requirement, 1955, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kodashim_obligation__study_as_preparation, information_standard).
narrative_ontology:affects_constraint(kodashim_obligation__study_as_preparation, kodashim_obligation__study_as_archive).
narrative_ontology:affects_constraint(kodashim_obligation__study_as_preparation, kodashim_obligation__study_as_performance).

% DUAL FORMULATION NOTE:
% This constraint is one reading of the kodashim_obligation kernel. The readings share a corpus and a community but differ in what the study is doing: preparation holds the law binding and the performance deferred; performance treats study as enacting the service; archive treats the system as defunct heritage. They are separate constraints because their extractiveness and victim sets differ: preparation defers the benefit to a future generation and makes the present one a payer, performance discharges the obligation now, archive removes the obligation. The corpus and the community are the same objects across readings, so the coupling between them is structural rather than lexical.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
