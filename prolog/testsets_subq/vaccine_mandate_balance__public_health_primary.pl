% ============================================================================
% CONSTRAINT STORY: vaccine_mandate_balance__public_health_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vaccine_mandate_balance__public_health_primary, []).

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
 *   constraint_id: vaccine_mandate_balance__public_health_primary
 *   human_readable: Public-Health Primacy Reading of the Vaccine Mandate Balance
 *   domain: public_health/constitutional_law/bioethics
 *
 * SUMMARY:
 *   This story is one reading of the vaccine_mandate_balance kernel: the
 *   public-health-primary reading, which holds that collective protection
 *   supersedes individual consent when voluntary uptake fails to reach herd
 *   immunity and vulnerable populations face lethal exposure. The constraint
 *   it instantiates is the operational mandate regime (school entry,
 *   healthcare employment, exemption review), not the abstract principle. Its
 *   distinctive structural commitment is conditional: consent is defeasible,
 *   but only under an empirically testable trigger (herd-threshold failure)
 *   and for the sake of those who cannot protect themselves. Per the
 *   epsilon-invariance principle this file authors one reading with one
 *   extractiveness value; the kernel's other readings are separate
 *   constraints linked through the network section. Note that the reading's
 *   own account differs from the structural accounting: the reading denies
 *   that the coerced are wronged (the burden is a duty of reciprocity), while
 *   the framework records them as payers because they bear costs. Victim
 *   status here tracks cost-bearing, not moral wrong.
 *
 * KEY AGENTS:
 *   - public_health_authorities: agenda setter (institutional/constrained) - administers the mandate and exemption machinery
 *   - immunocompromised_populations: primary beneficiary (powerless/trapped) - receives protection it cannot produce
 *   - vaccine_manufacturers: beneficiary (powerful/mobile) - expanded demand and statutory liability shield
 *   - unvaccinated_employees: payer (moderate/constrained) - vaccination as condition of employment
 *   - vaccine_injured_recipients: payer (powerless/trapped) - concentrated, under-compensated burden
 *   - religious_and_conscientious_objectors: payer (moderate/constrained) - exemptions narrowed or eliminated
 *   - unvaccinated_children_and_families: payer (powerless/trapped) - school-entry requirements on minors
 *   - pregnant_patients_excluded_from_trials: excluded (powerless/constrained) - outside the evidence base, inside the requirement
 *   - courts_and_legislatures: analytical observer (institutional/analytical) - adjudicates the balance
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vaccine_mandate_balance__public_health_primary, 0.66).
domain_priors:suppression_score(vaccine_mandate_balance__public_health_primary, 0.62).
domain_priors:theater_ratio(vaccine_mandate_balance__public_health_primary, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vaccine_mandate_balance__public_health_primary, extractiveness, 0.66).
narrative_ontology:constraint_metric(vaccine_mandate_balance__public_health_primary, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(vaccine_mandate_balance__public_health_primary, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vaccine_mandate_balance__public_health_primary, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(vaccine_mandate_balance__public_health_primary, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vaccine_mandate_balance__public_health_primary, tangled_rope).
narrative_ontology:human_readable(vaccine_mandate_balance__public_health_primary, "Public-Health Primacy Reading of the Vaccine Mandate Balance").
narrative_ontology:topic_domain(vaccine_mandate_balance__public_health_primary, "public_health/constitutional_law/bioethics").

domain_priors:requires_active_enforcement(vaccine_mandate_balance__public_health_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vaccine_mandate_balance__public_health_primary, '755a1603-c9ae-4e0d-a1c2-f4cb711df4e7').
narrative_ontology:cs_kernel_codification('755a1603-c9ae-4e0d-a1c2-f4cb711df4e7', formalized).
narrative_ontology:cs_authority_grounding('755a1603-c9ae-4e0d-a1c2-f4cb711df4e7', lineage).
narrative_ontology:cs_interpretation_layer_present('755a1603-c9ae-4e0d-a1c2-f4cb711df4e7').
narrative_ontology:cs_reading_relation('755a1603-c9ae-4e0d-a1c2-f4cb711df4e7', vaccine_mandate_balance__bodily_autonomy_primary, forecloses).
narrative_ontology:cs_reading_relation('755a1603-c9ae-4e0d-a1c2-f4cb711df4e7', vaccine_mandate_balance__proportionality_reading, influences).
narrative_ontology:cs_axiom('755a1603-c9ae-4e0d-a1c2-f4cb711df4e7', foundational, consent_defeasible_under_lethal_collective_risk).
narrative_ontology:cs_axiom_status(consent_defeasible_under_lethal_collective_risk, holdable).
narrative_ontology:cs_axiom_grounding('755a1603-c9ae-4e0d-a1c2-f4cb711df4e7', consent_defeasible_under_lethal_collective_risk, deontological).
narrative_ontology:cs_axiom('755a1603-c9ae-4e0d-a1c2-f4cb711df4e7', secondary, herd_threshold_failure_is_the_operative_trigger).
narrative_ontology:cs_axiom_status(herd_threshold_failure_is_the_operative_trigger, holdable).
narrative_ontology:cs_axiom_grounding('755a1603-c9ae-4e0d-a1c2-f4cb711df4e7', herd_threshold_failure_is_the_operative_trigger, empirically_contingent).
narrative_ontology:cs_reference_frame('755a1603-c9ae-4e0d-a1c2-f4cb711df4e7', jacobson_police_power_framework).
narrative_ontology:cs_drift_state('755a1603-c9ae-4e0d-a1c2-f4cb711df4e7', post_covid_mandate_litigation, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('755a1603-c9ae-4e0d-a1c2-f4cb711df4e7', '').
narrative_ontology:cs_kernel_id(vaccine_mandate_balance__public_health_primary, vaccine_mandate_balance).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vaccine_mandate_balance__public_health_primary, immunocompromised_populations).
narrative_ontology:constraint_beneficiary(vaccine_mandate_balance__public_health_primary, vaccine_manufacturers).
narrative_ontology:constraint_victim(vaccine_mandate_balance__public_health_primary, unvaccinated_employees).
narrative_ontology:constraint_victim(vaccine_mandate_balance__public_health_primary, vaccine_injured_recipients).
narrative_ontology:constraint_victim(vaccine_mandate_balance__public_health_primary, religious_and_conscientious_objectors).
narrative_ontology:constraint_victim(vaccine_mandate_balance__public_health_primary, unvaccinated_children_and_families).
narrative_ontology:constraint_vindicates(vaccine_mandate_balance__public_health_primary, herd_immunity_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% State and federal health agencies and school health boards that set the immunization schedule, define the coverage threshold, grant or deny exemptions, and enforce school-entry and healthcare-employment requirements. They justify the rules by the exposure risk to people who cannot be vaccinated, and they absorb political pressure when the rules are contested. Their exit from administering them is constrained by statutory duty: they cannot simply stop without transferring the exposure burden to the populations they are charged with protecting.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__public_health_primary, public_health_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Transplant recipients, people in active cancer treatment, and others whose immune response to vaccination is weak or absent. They cannot manufacture their own protection; they depend on the coverage of the people around them and on the hygiene of shared clinical spaces. They cannot exit the shared airspace, and a single exposure can be lethal. When mandates are enforced they receive protection they cannot produce; when mandates lapse they bear the lethal exposure risk the arrangement was meant to prevent.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__public_health_primary, immunocompromised_populations, beneficiary,
    powerless, biographical, trapped, national).

% Produce and sell the vaccines the mandates require, and hold a statutory liability shield for most injury claims in the United States. They benefit from expanded, guaranteed demand and from the public legitimacy mandates confer on their products, but the mandate regime also exposes them to backlash when mandates are contested. Their exit is mobile: they can withdraw a product or shift markets.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__public_health_primary, vaccine_manufacturers, beneficiary,
    powerful, biographical, mobile, global).

% Workers in healthcare, long-term care, and other covered settings who face vaccination as a condition of employment. They bear injection risk and the possibility of job loss, and they have limited alternatives when the requirement covers their entire profession. Some have documented prior adverse reactions; others object on grounds the legal system recognizes unevenly.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__public_health_primary, unvaccinated_employees, payer,
    moderate, biographical, constrained, national).

% The small number of people who suffer serious adverse events after a mandated vaccine. They face a compensation system with capped damages, long processing, and near-absolute manufacturer immunity. This is the seat where the burden is most concentrated and least compensated, and exit is effectively nil: the injury has already happened.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__public_health_primary, vaccine_injured_recipients, payer,
    powerless, biographical, trapped, national).

% People who refuse vaccination on religious or conscientious grounds. Several states have eliminated non-medical exemptions, so they face a choice between vaccination, schooling loss, or relocation. Their exit is constrained but real for those with the resources to move or to homeschool.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__public_health_primary, religious_and_conscientious_objectors, payer,
    moderate, biographical, constrained, national).

% Children subject to school-entry requirements, and their parents, who bear the decision but not the injection. The child's exit options are minimal: attendance is compulsory in most states and exemptions have narrowed. They bear the injection risk while the protective benefit accrues to classmates and the herd.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__public_health_primary, unvaccinated_children_and_families, payer,
    powerless, biographical, trapped, local).

% Pregnant people were routinely excluded from vaccine efficacy and safety trials, yet are often included in the populations to which mandates and recommendations apply. They would have something to say about the evidentiary basis of the requirement, but trial design keeps them outside the conversation. Their exit is constrained: they cannot opt out of pregnancy and often cannot opt out of the employment condition.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__public_health_primary, pregnant_patients_excluded_from_trials, excluded,
    powerless, biographical, constrained, national).

% State legislatures, the Supreme Court, and lower federal courts that adjudicate the balance. Their seat is analytical: they read the record, hear the parties, and can narrow or expand the mandate. Jacobson (1905) sustained a smallpox fine; Roman Catholic Diocese v. Cuomo (2020) narrowed emergency powers; Biden v. Missouri (2022) sustained the healthcare-worker requirement. They neither collect nor pay.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__public_health_primary, courts_and_legislatures, observer,
    institutional, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the assurance and free-rider problems of herd immunity: individual uptake decisions do not internalize the protection of those who cannot be vaccinated, so a coverage threshold is a public good that voluntary choice under-provides in pockets of low uptake.
% TRANSFER_FUNCTION: Moves risk and cost: the vaccinated and the excluded-from-work bear injection risk, lost employment, and lost schooling, while protection against lethal exposure flows to immunocompromised populations and the herd; a market share flows to manufacturers.
% ABSENT_VOICES: Pregnant patients excluded from vaccine trials but included in mandate populations; immunocompromised people, whose stake is largest but whose presence in the legislative process is not proportional to it; and people in low-coverage communities who bear access barriers rather than refusal.
% DISAPPEARANCE_RATIONALE: Without the mandates, coverage in low-uptake communities would fall, measles and pertussis transmission would rise, and immunocompromised and infant populations would bear the resulting exposure; school and healthcare employment rules would revert to voluntary uptake with outbreak-driven closures.
% FOUNDING_PROBLEM: Recurrent epidemics of vaccine-preventable disease (smallpox, then measles, pertussis, polio) in populations where voluntary uptake did not reach protective coverage, with lethal burden concentrated on those who could not be vaccinated.
% FOUNDING_PROBLEM_CORROBORATION: WHO and CDC surveillance attest continued measles and pertussis burden in under-vaccinated clusters, corroborating the problem from outside the benefiting parties. The claim that the problem is sufficiently solved that mandates are no longer necessary is attested by autonomy-primary litigants and some epidemiologists; the claim that it is live is attested by pediatric infectious disease societies, which have disclosed industry relationships that complicate their attestation.
narrative_ontology:disappearance_verdict(vaccine_mandate_balance__public_health_primary, world_rearranges).
narrative_ontology:founding_problem_status(vaccine_mandate_balance__public_health_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vaccine_mandate_balance__public_health_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vaccine_mandate_balance__public_health_primary, 'none', 1).
narrative_ontology:epsilon_provenance(vaccine_mandate_balance__public_health_primary, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vaccine_mandate_balance__public_health_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vaccine_mandate_balance__public_health_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vaccine_mandate_balance__public_health_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.66: the regime reaches employment, schooling, and medical access, and its burdens are concentrated on the coerced and the injured. Suppression is 0.62: exclusion from work and school is the enforcement mechanism - no physical force, but real material consequence. Theater is 0.38: exemption review, consultation, and safety-review justifications are partly functional and partly performative, and the performative share has grown with the exemption bureaucracy. Accessibility collapse is 0.55: exemptions and relocation remain available to some, so alternatives are not fully closed. Resistance is 0.62, reflecting sustained opposition since 2020 plus older anti-vaccination movements. The measurement series runs on one shared grid (0, 20, 40, 60, 80, 100, 120), mapping roughly to 1905-2025. The trajectory is not monotone drift but a long oscillation: high coercion in the early police-power era, mid-century normalization (low point in the 1980s), and a post-2020 spike. The oscillation tracks epidemic salience rather than secular accumulation; theater rises monotonically because the administrative apparatus around mandates only grows.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the immunocompromised seat the arrangement is close to a lifeline: no exit, no ability to self-protect, and the mandate is what stands between them and lethal exposure. From the unvaccinated employee seat the same arrangement is a condition of livelihood: constrained exit, real medical risk, and a benefit that accrues to someone else. From the manufacturer seat it is a guaranteed market with a liability shield. From the authorities' seat it is a statutory duty with contested legitimacy. The reading's own claim (the coerced are not wronged) and the structural record (the coerced bear costs) diverge exactly here; the engine computes from the structure, and that divergence is the measurement.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: immunocompromised populations (they receive protection they cannot produce) and manufacturers (they receive expanded demand). Payers: unvaccinated employees, vaccine-injured recipients, conscientious objectors, and school children with their families (they bear injection risk, exclusion, and compensation asymmetry). Under the derivation, trapped beneficiaries with no exit sit nearest the beneficiary end while constrained payers sit toward the target end. No overrides are declared, because the beneficiary/victim declarations plus exit options already distinguish the seats. Note the expected structural delta for this reading: the immunocompromised-exposed enter the victim set only in the counterfactual where mandates are absent; in this story, where the mandate is the constraint, they are beneficiaries. The reading also stipulates that the coerced are not victims; the structural accounting disagrees, and the disagreement is recorded rather than resolved by authorial fiat.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is a rope (genuine coordination) or a snare (extraction with a coordination cover story). Calling it a pure rope would erase the coercion, the injury burden, and the compensation asymmetry; calling it a pure snare would erase the immunocompromised beneficiary, who is not a fiction and who dies when coverage falls. Tangled rope is the honest classification: genuine coordination and asymmetric extraction in the same structure, requiring active enforcement. The mandatrophy question is pathogen-specific: for smallpox the founding problem is dead (eradicated in 1980) while the school-entry architecture persists - the piton signature; for measles the problem is live, since outbreaks continue in under-vaccinated clusters. The contested status declared in six_questions reflects that pathogen-dependence rather than an unwillingness to judge.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its siblings structurally located?',
    'Field-by-field comparison of the kernel''s three stories: the consent axiom, the trigger condition, and the exemption structure.',
    'If the disagreement sits at the trigger threshold, the readings are closer than they appear and a compromise framework could hold both; if it sits at the consent axiom, this reading forecloses the autonomy reading within any single framework.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement across readings').

omega_variable(
    sibling_reading_structural_delta,
    'What would change structurally if this story were authored as bodily_autonomy_primary or proportionality_reading?',
    'Diff the sibling stories'' beneficiary and victim sets and their extractiveness values against this file.',
    'The autonomy reading moves the coerced into the victim set and makes the immunocompromised benefit contingent on consent; the proportionality reading keeps both seats in play and makes exemptions and evidentiary thresholds load-bearing. This reading''s own delta is that the immunocompromised-exposed enter the victim set only when mandates are absent, and the coerced are not counted as victims at all.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural delta between the kernel''s readings').

omega_variable(
    herd_threshold_estimability,
    'Is the herd-immunity threshold a stable, estimable quantity for each pathogen, given waning immunity, variants, and heterogeneous mixing?',
    'Pathogen-specific reproduction-number estimates, serosurveillance, and outbreak modeling.',
    'If the threshold is not estimable in real time, the reading''s trigger condition is not administrable and the mandate becomes discretionary enforcement rather than a conditional rule.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(herd_threshold_estimability, empirical, 'Whether the reading''s trigger condition is measurable').

omega_variable(
    coercion_intensity_classification,
    'Do employment and school-entry conditions count as coercion or as priced choices?',
    'Compare jurisdictions with and without non-medical exemptions, and assess whether unvaccinated people retain viable alternatives (remote work, homeschooling, medical exemption).',
    'If these conditions are coercive, the payer seats move toward the full-target end; if they are priced choices, part of the measured suppression is voluntarily assumed cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_intensity_classification, conceptual, 'Whether conditional exclusions are coercion').

omega_variable(
    vaccine_injury_compensation_adequacy,
    'Is compensation for vaccine injury adequate relative to the burden mandates impose?',
    'Claims data from the injury compensation system: award rates, processing times, and the effect of the near-absolute manufacturer liability shield.',
    'If compensation is inadequate, the extraction is not internalized by the benefiting side and the classification shifts toward snare for the injured seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(vaccine_injury_compensation_adequacy, empirical, 'Adequacy of injury compensation').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vaccine_mandate_balance__public_health_primary, 0, 120).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vacc_tr_t0, vaccine_mandate_balance__public_health_primary, theater_ratio, 0, 0.1).
narrative_ontology:measurement(vacc_tr_t20, vaccine_mandate_balance__public_health_primary, theater_ratio, 20, 0.15).
narrative_ontology:measurement(vacc_tr_t40, vaccine_mandate_balance__public_health_primary, theater_ratio, 40, 0.22).
narrative_ontology:measurement(vacc_tr_t60, vaccine_mandate_balance__public_health_primary, theater_ratio, 60, 0.26).
narrative_ontology:measurement(vacc_tr_t80, vaccine_mandate_balance__public_health_primary, theater_ratio, 80, 0.3).
narrative_ontology:measurement(vacc_tr_t100, vaccine_mandate_balance__public_health_primary, theater_ratio, 100, 0.34).
narrative_ontology:measurement(vacc_tr_t120, vaccine_mandate_balance__public_health_primary, theater_ratio, 120, 0.38).

% Extraction over time
narrative_ontology:measurement(vacc_be_t0, vaccine_mandate_balance__public_health_primary, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(vacc_be_t20, vaccine_mandate_balance__public_health_primary, base_extractiveness, 20, 0.56).
narrative_ontology:measurement(vacc_be_t40, vaccine_mandate_balance__public_health_primary, base_extractiveness, 40, 0.48).
narrative_ontology:measurement(vacc_be_t60, vaccine_mandate_balance__public_health_primary, base_extractiveness, 60, 0.38).
narrative_ontology:measurement(vacc_be_t80, vaccine_mandate_balance__public_health_primary, base_extractiveness, 80, 0.34).
narrative_ontology:measurement(vacc_be_t100, vaccine_mandate_balance__public_health_primary, base_extractiveness, 100, 0.46).
narrative_ontology:measurement(vacc_be_t120, vaccine_mandate_balance__public_health_primary, base_extractiveness, 120, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(vacc_su_t0, vaccine_mandate_balance__public_health_primary, suppression_requirement, 0, 0.72).
narrative_ontology:measurement(vacc_su_t20, vaccine_mandate_balance__public_health_primary, suppression_requirement, 20, 0.76).
narrative_ontology:measurement(vacc_su_t40, vaccine_mandate_balance__public_health_primary, suppression_requirement, 40, 0.6).
narrative_ontology:measurement(vacc_su_t60, vaccine_mandate_balance__public_health_primary, suppression_requirement, 60, 0.42).
narrative_ontology:measurement(vacc_su_t80, vaccine_mandate_balance__public_health_primary, suppression_requirement, 80, 0.38).
narrative_ontology:measurement(vacc_su_t100, vaccine_mandate_balance__public_health_primary, suppression_requirement, 100, 0.5).
narrative_ontology:measurement(vacc_su_t120, vaccine_mandate_balance__public_health_primary, suppression_requirement, 120, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vaccine_mandate_balance__public_health_primary, enforcement_mechanism).
narrative_ontology:affects_constraint(vaccine_mandate_balance__public_health_primary, vaccine_mandate_balance__bodily_autonomy_primary).
narrative_ontology:affects_constraint(vaccine_mandate_balance__public_health_primary, vaccine_mandate_balance__proportionality_reading).

% DUAL FORMULATION NOTE:
% The vaccine_mandate_balance kernel decomposes into three readings that share a referent (the mandate regime) but author different extractiveness values and different victim sets. This reading places immunocompromised populations in the beneficiary set and treats coerced costs as justified; the autonomy reading reverses that; the proportionality reading makes exemptions and evidentiary thresholds load-bearing. Each is a separate constraint per the epsilon-invariance principle, linked here for contamination propagation.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
