% ============================================================================
% CONSTRAINT STORY: vaccine_mandate_balance__proportionality_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vaccine_mandate_balance__proportionality_reading, []).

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
 *   constraint_id: vaccine_mandate_balance__proportionality_reading
 *   human_readable: Vaccine Mandate Proportionality Threshold Regime
 *   domain: public_health_ethics/constitutional_law/political_philosophy
 *
 * SUMMARY:
 *   A public health authority conditions vaccination mandates on a three-part
 *   test: disease severity, transmission risk, and product safety must each
 *   clear a proportionality threshold, and the exemption process must stay
 *   robust enough that the burden of proving eligibility does not fall on the
 *   person seeking it. This reading treats mandate legitimacy as a continuous
 *   question rather than a categorical one, so the same statute can be
 *   justified for one pathogen and unjustified for another. This story
 *   assesses the arrangement as it actually runs: a mandate apparatus with a
 *   real protective function for people who cannot be vaccinated,
 *   discretionary exemption review, and coercive employment and school
 *   consequences for those who refuse. The authored claim is tangled_rope,
 *   coordination together with asymmetric burden, while the authored metrics
 *   describe substantially extractive, heavily enforced operation with a
 *   moderate performative component. The two are authored independently; the
 *   engine, not the author, decides what the metrics imply.
 *
 * KEY AGENTS:
 *   - public_health_authorities: agenda setter (institutional/constrained) â issues, enforces, and writes the exemption criteria
 *   - immunocompromised_populations: primary beneficiary (powerless/constrained) â protected by others' uptake, exposed by others' refusal
 *   - vaccine_manufacturers: secondary beneficiary (institutional/arbitrage) â guaranteed demand and liability protection without compliance burden
 *   - mandated_healthcare_workers: primary target (organized/identity_locked) â bears the product or the career
 *   - mandated_general_public: target (moderate/constrained) â bears exclusion from school, work, and services
 *   - contraindicated_individuals: target (powerless/constrained) â exemption-dependent, medically exposed either way
 *   - conscientious_objectors: target (moderate/constrained) â least protected grounds, no medical standing
 *   - children_and_wards: excluded (powerless/trapped) â subject to mandates decided by adults
 *   - constitutional_courts: analytical observer (institutional/analytical) â sets the scrutiny standard the authority then applies
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vaccine_mandate_balance__proportionality_reading, 0.58).
domain_priors:suppression_score(vaccine_mandate_balance__proportionality_reading, 0.72).
domain_priors:theater_ratio(vaccine_mandate_balance__proportionality_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vaccine_mandate_balance__proportionality_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(vaccine_mandate_balance__proportionality_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(vaccine_mandate_balance__proportionality_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vaccine_mandate_balance__proportionality_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(vaccine_mandate_balance__proportionality_reading, resistance, 0.68).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vaccine_mandate_balance__proportionality_reading, tangled_rope).
narrative_ontology:human_readable(vaccine_mandate_balance__proportionality_reading, "Vaccine Mandate Proportionality Threshold Regime").
narrative_ontology:topic_domain(vaccine_mandate_balance__proportionality_reading, "public_health_ethics/constitutional_law/political_philosophy").

domain_priors:requires_active_enforcement(vaccine_mandate_balance__proportionality_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vaccine_mandate_balance__proportionality_reading, '8c9de66e-99bb-4bf1-a32c-c5503e3a7151').
narrative_ontology:cs_kernel_codification('8c9de66e-99bb-4bf1-a32c-c5503e3a7151', fixed_text).
narrative_ontology:cs_authority_grounding('8c9de66e-99bb-4bf1-a32c-c5503e3a7151', distributed).
narrative_ontology:cs_reading_relation('8c9de66e-99bb-4bf1-a32c-c5503e3a7151', vaccine_mandate_balance__bodily_autonomy_primary, coexists_with).
narrative_ontology:cs_reading_relation('8c9de66e-99bb-4bf1-a32c-c5503e3a7151', vaccine_mandate_balance__public_health_primary, influences).
narrative_ontology:cs_axiom('8c9de66e-99bb-4bf1-a32c-c5503e3a7151', foundational, mandate_legitimacy_conditioned_on_measured_threat_ratio).
narrative_ontology:cs_axiom_status(mandate_legitimacy_conditioned_on_measured_threat_ratio, holdable).
narrative_ontology:cs_axiom_grounding('8c9de66e-99bb-4bf1-a32c-c5503e3a7151', mandate_legitimacy_conditioned_on_measured_threat_ratio, instrumental).
narrative_ontology:cs_axiom('8c9de66e-99bb-4bf1-a32c-c5503e3a7151', foundational, robust_exemptions_preserve_conscience_and_contraindication).
narrative_ontology:cs_axiom_status(robust_exemptions_preserve_conscience_and_contraindication, holdable).
narrative_ontology:cs_axiom_grounding('8c9de66e-99bb-4bf1-a32c-c5503e3a7151', robust_exemptions_preserve_conscience_and_contraindication, deontological).
narrative_ontology:cs_reference_frame('8c9de66e-99bb-4bf1-a32c-c5503e3a7151', proportionality_scrutiny_standard).
narrative_ontology:cs_drift_state('8c9de66e-99bb-4bf1-a32c-c5503e3a7151', contemporary_emergency_powers_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('8c9de66e-99bb-4bf1-a32c-c5503e3a7151', '').
narrative_ontology:cs_kernel_id(vaccine_mandate_balance__proportionality_reading, vaccine_mandate_balance).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vaccine_mandate_balance__proportionality_reading, immunocompromised_populations).
narrative_ontology:constraint_beneficiary(vaccine_mandate_balance__proportionality_reading, vaccine_manufacturers).
narrative_ontology:constraint_victim(vaccine_mandate_balance__proportionality_reading, mandated_healthcare_workers).
narrative_ontology:constraint_victim(vaccine_mandate_balance__proportionality_reading, mandated_general_public).
narrative_ontology:constraint_victim(vaccine_mandate_balance__proportionality_reading, contraindicated_individuals).
narrative_ontology:constraint_victim(vaccine_mandate_balance__proportionality_reading, conscientious_objectors).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issue and enforce the mandate, decide which products are covered, and write the exemption criteria. They argue the thresholds are met during declared emergencies and that exemption review must stay discretionary to prevent fraud. They carry the political cost of an outbreak and the litigation risk of an overreach, but they bear neither the injection nor the employment consequences.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__proportionality_reading, public_health_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Cannot mount an immune response to many products and depend on the uptake of the people around them. The mandate's protection lands on them when the thresholds are genuinely met, and a mandate for a product that is unsafe for their condition puts them at risk instead. Their only exit from exposure is isolation.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__proportionality_reading, immunocompromised_populations, beneficiary,
    powerless, biographical, constrained, national).

% Receive guaranteed demand and often liability protection when a product enters the mandated schedule. They administer nothing and bear none of the compliance burden; their commercial position improves each time a pathogen is added to the schedule.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__proportionality_reading, vaccine_manufacturers, beneficiary,
    institutional, generational, arbitrage, global).

% Must accept the product or lose the license and the career their training constitutes. They have professional representation and some bargaining power, but the exemption decision usually rests with the employer and the authority, and leaving the profession is not a live option for most of them.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__proportionality_reading, mandated_healthcare_workers, payer,
    organized, biographical, identity_locked, national).

% Face exclusion from school, work, or services if unvaccinated, directly or through their children. Most comply without evaluating the thresholds; what they bear is the medical risk of the product, the time and paperwork of compliance, and the loss of the option to refuse.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__proportionality_reading, mandated_general_public, payer,
    moderate, biographical, constrained, national).

% Have documented conditions that make a product risky, yet must still navigate an exemption process that can be slow, discretionary, and mediated by an employer. A denial leaves them choosing between a medical risk and exclusion.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__proportionality_reading, contraindicated_individuals, payer,
    powerless, biographical, constrained, national).

% Decline for moral or religious reasons. Their grounds are usually the least protected by exemption criteria, and they bear exclusion without the medical documentation that gives other claims standing.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__proportionality_reading, conscientious_objectors, payer,
    moderate, biographical, constrained, national).

% Are subject to school mandates decided by adults, with no voice in the proceeding and no independent exit. Their interests are argued over by parents, agencies, and courts, each with different priorities.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__proportionality_reading, children_and_wards, excluded,
    powerless, biographical, trapped, national).

% Review whether a mandate survives proportionality scrutiny. They receive briefs from every side, can stay enforcement, and set the doctrinal standard that the authorities then apply. Their own deference doctrine decides whether the thresholds are examined seriously or accepted on agency say-so.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__proportionality_reading, constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vaccine_mandate_balance__proportionality_reading, immunocompromised_populations).
narrative_ontology:fixing_cost_class(vaccine_mandate_balance__proportionality_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Reduces transmission of pathogens for which a product is safe and effective, sheltering people who cannot become immune themselves, at times when voluntary uptake is insufficient to do that.
% TRANSFER_FUNCTION: Moves bodily exposure, employment security, and school access from the people subject to the mandate toward the protected population and toward the institutions that administer the program; in the arrangement as run, the exemption process also moves discretionary power over an objector's livelihood into the hands of the authority and the employer.
% ABSENT_VOICES: Children subject to school mandates have no seat in the proceeding. Contraindicated individuals and objectors appear only through a discretionary process, and the immunocompromised who cannot be vaccinated are usually represented by advocates rather than speaking directly. Each would argue for a presumption of exemption and for published threshold evidence.
% DISAPPEARANCE_RATIONALE: If the mandate apparatus and its exemption machinery vanished overnight, school and healthcare employment requirements would lapse within a season, exemption litigation would end, manufacturers would lose guaranteed demand, and the protective burden would shift entirely onto voluntary uptake and onto people who cannot be vaccinated. The doctrinal test would survive only as dicta.
% FOUNDING_PROBLEM: Transmissible disease that can kill, against which a subset of the population cannot protect itself, raising the question of when collective coercion of the body is justified.
% FOUNDING_PROBLEM_CORROBORATION: Infectious-disease epidemiologists and patient advocates for the immunocompromised, both outside the mandate-administrating apparatus, attest the problem is live for severe pathogens. Legal scholars and objector coalitions outside the benefiting set attest that for low-severity pathogens the problem is no longer live and the arrangement persists on institutional inertia. The authorities themselves attest that it is always live, which is the self-interested position and is not counted as corroboration.
narrative_ontology:disappearance_verdict(vaccine_mandate_balance__proportionality_reading, world_rearranges).
narrative_ontology:founding_problem_status(vaccine_mandate_balance__proportionality_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vaccine_mandate_balance__proportionality_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vaccine_mandate_balance__proportionality_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vaccine_mandate_balance__proportionality_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vaccine_mandate_balance__proportionality_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vaccine_mandate_balance__proportionality_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vaccine_mandate_balance__proportionality_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.58 for the arrangement as run: the protective function is real, since people who cannot be vaccinated depend on uptake, but the compliance burden is not calibrated to an individual's risk and exemption review concentrates discretion in the authority. Suppression is higher at 0.72 because persistence depends on employment and school exclusion rather than on voluntary participation. Theater is moderate at 0.40: proportionality review exists as doctrine and paperwork but is frequently satisfied by agency affidavits rather than by measured threshold evidence, so part of the review activity is performative. Accessibility collapse at 0.52 and resistance at 0.68 reflect that refusal stays practically possible at high cost and is actively contested. The temporal series share one grid (0, 6, 12, 18, 24, 30) so every metric is authored at every point; the emergency-period peak at 24 followed by partial retrenchment at 30 tracks an enforcement cycle rather than a monotone trend, and the suppression series is included because the enforcement-capacity change, not only the extraction, is what the interval records.
 *
 * PERSPECTIVAL GAP:
 *   From the authority's seat the mandate is a protective instrument whose exemption process must remain discretionary. From the mandated worker's seat the same process is a condition of continued employment. From the manufacturer's seat it is guaranteed demand. From the immunocompromised person's seat it is the only protection available. The engine computes each seat's classification from the structural data: the payer seats with constrained or identity-locked exit sit nearest the target end, the beneficiaries nearest the beneficiary end, and the authority sits between them because it controls the rules and bears litigation risk while collecting no bodily cost.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the immunocompromised populations, who receive protection without any control over the rules, and the manufacturers, who receive demand without any compliance burden. Targets are the mandated healthcare workers, the general public, contraindicated individuals, and conscientious objectors, each of whom bears the compliance cost with limited exit. The authority sets and enforces the rules and is neither pure beneficiary nor target: its derived directionality should land near symmetric, since enforcement cost and political risk offset its control. Children are excluded rather than positioned, since they neither pay directly nor set anything.
 *
 * MANDATROPHY ANALYSIS:
 *   The open question is whether the mandate's founding protective function still governs its operation or has been subordinated to administrative maintenance. Exemption processes that require the objector to prove a negative, and proportionality findings that rest on agency say-so, are the markers of an arrangement running on inertia rather than on its stated justification. Claiming tangled_rope rather than rope preserves the distinction: a rope would show burdens calibrated to benefit, while a pure extraction story would deny the protective function altogether. The R5 interview records the founding problem as contested, corroborated from outside the beneficiary set by epidemiologists for severe pathogens and by legal scholars for low-severity ones.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    pathogen_severity_dependence,
    'Does the constraint''s extractiveness vary so strongly by pathogen that smallpox-era and seasonal-influenza-era mandates are structurally different constraints?',
    'Stratify mandate episodes by pathogen severity and transmission, then compare exemption volume, uptake, and outcome data across strata.',
    'If extractiveness spans a wide range by pathogen, the regime should be decomposed into pathogen-specific constraints rather than modeled as one, and the single scalar authored here is only a mid-range summary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(pathogen_severity_dependence, empirical, 'Whether the constraint''s extractiveness is pathogen-specific.').

omega_variable(
    exemption_robustness_threshold,
    'What counts as a robust exemption: a published criterion, an independent reviewer, a low evidentiary burden, or a presumption in favor of the objector?',
    'Compare denial rates and time-to-decision across jurisdictions with different exemption designs, holding pathogen severity fixed.',
    'If robustness is mainly procedural, a mandate with narrow criteria but an independent reviewer could still satisfy the reading; if it is substantive, the criterion itself must widen.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(exemption_robustness_threshold, conceptual, 'Which design feature carries exemption robustness.').

omega_variable(
    reading_framing_ambiguity,
    'Which element of the kernel does this reading locate authority in, and where would a sibling reading locate it differently?',
    'Compare this reading against the sibling readings of the same kernel: public_health_primary locates authority in collective protection, bodily_autonomy_primary in consent, and this reading in calibrated thresholds plus robust exemptions.',
    'If the kernel is read as a single commitment, the disagreement is located at whose burden enters the proportionality calculus and whether mandates are categorically available at all; a different framing could change which structural element is treated as the constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_framing_ambiguity, conceptual, 'Where the disagreement among readings of the kernel is located.').

omega_variable(
    gain_receipt_ambiguity,
    'Do the gains of the mandate accrue to the protected population, to the manufacturers, or to the administrative authority?',
    'Trace the flows separately: protective benefit to the immunocompromised, revenue to manufacturers, discretionary authority to the agencies. The receipt surface can name only one seat.',
    'If the protective receipt is dominant, the story stays coordination-leaning; if administrative or commercial receipt dominates, the same structure reads as capture.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_receipt_ambiguity, empirical, 'Which seat actually receives the mandate''s gains.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vaccine_mandate_balance__proportionality_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vacc_tr_t0, vaccine_mandate_balance__proportionality_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(vacc_tr_t6, vaccine_mandate_balance__proportionality_reading, theater_ratio, 6, 0.22).
narrative_ontology:measurement(vacc_tr_t12, vaccine_mandate_balance__proportionality_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement(vacc_tr_t18, vaccine_mandate_balance__proportionality_reading, theater_ratio, 18, 0.33).
narrative_ontology:measurement(vacc_tr_t24, vaccine_mandate_balance__proportionality_reading, theater_ratio, 24, 0.47).
narrative_ontology:measurement(vacc_tr_t30, vaccine_mandate_balance__proportionality_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(vacc_be_t0, vaccine_mandate_balance__proportionality_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(vacc_be_t6, vaccine_mandate_balance__proportionality_reading, base_extractiveness, 6, 0.38).
narrative_ontology:measurement(vacc_be_t12, vaccine_mandate_balance__proportionality_reading, base_extractiveness, 12, 0.45).
narrative_ontology:measurement(vacc_be_t18, vaccine_mandate_balance__proportionality_reading, base_extractiveness, 18, 0.52).
narrative_ontology:measurement(vacc_be_t24, vaccine_mandate_balance__proportionality_reading, base_extractiveness, 24, 0.72).
narrative_ontology:measurement(vacc_be_t30, vaccine_mandate_balance__proportionality_reading, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(vacc_su_t0, vaccine_mandate_balance__proportionality_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(vacc_su_t6, vaccine_mandate_balance__proportionality_reading, suppression_requirement, 6, 0.48).
narrative_ontology:measurement(vacc_su_t12, vaccine_mandate_balance__proportionality_reading, suppression_requirement, 12, 0.55).
narrative_ontology:measurement(vacc_su_t18, vaccine_mandate_balance__proportionality_reading, suppression_requirement, 18, 0.62).
narrative_ontology:measurement(vacc_su_t24, vaccine_mandate_balance__proportionality_reading, suppression_requirement, 24, 0.8).
narrative_ontology:measurement(vacc_su_t30, vaccine_mandate_balance__proportionality_reading, suppression_requirement, 30, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vaccine_mandate_balance__proportionality_reading, enforcement_mechanism).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
