% ============================================================================
% CONSTRAINT STORY: licensing_statute_mandate__public_safety_coordination
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_licensing_statute_mandate__public_safety_coordination, []).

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
 *   constraint_id: licensing_statute_mandate__public_safety_coordination
 *   human_readable: Statutory Minimum-Competence Credential for Medical Practice
 *   domain: labor_economics/regulatory_policy/public_administration
 *
 * SUMMARY:
 *   A national statute reserves the practice of medicine to holders of a
 *   state-issued credential, administered by a licensing authority that
 *   verifies training, examines candidates, and disciplines holders. The
 *   arrangement's stated function is a minimum competence floor: because a
 *   patient cannot inspect a clinician's skill, the credential stands in for
 *   that inspection, and the state backs it with the force of law. This story
 *   instantiates the public-safety reading of the credential mandate.
 *   Patients are the beneficiaries of the assurance; the class excluded by
 *   the bar bears its cost; the licensing authority administers it; employers
 *   and courts rely on it. The claimed type is rope and the metrics are
 *   authored independently of that claim.
 *
 * KEY AGENTS:
 *   - national_medical_licensing_authority: agenda setter (institutional/constrained) â administers the standard
 *   - patients_and_consumers: primary beneficiary (organized/constrained) â receives the assurance
 *   - licensed_physicians: beneficiary and payer (powerful/constrained) â collects the trust signal, pays compliance costs
 *   - uncredentialed_practitioners: primary target (moderate/constrained) â bears the exclusion
 *   - credentialing_dependent_employers: beneficiary (institutional/constrained) â relies on the shared screening standard
 *   - consumer_advocacy_and_policy_researchers: analytical observer (analytical/analytical)
 *   - underserved_patients: excluded (powerless/constrained) â would object but is not in the room
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(licensing_statute_mandate__public_safety_coordination, 0.24).
domain_priors:suppression_score(licensing_statute_mandate__public_safety_coordination, 0.38).
domain_priors:theater_ratio(licensing_statute_mandate__public_safety_coordination, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(licensing_statute_mandate__public_safety_coordination, extractiveness, 0.24).
narrative_ontology:constraint_metric(licensing_statute_mandate__public_safety_coordination, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(licensing_statute_mandate__public_safety_coordination, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(licensing_statute_mandate__public_safety_coordination, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(licensing_statute_mandate__public_safety_coordination, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(licensing_statute_mandate__public_safety_coordination, rope).
narrative_ontology:human_readable(licensing_statute_mandate__public_safety_coordination, "Statutory Minimum-Competence Credential for Medical Practice").
narrative_ontology:topic_domain(licensing_statute_mandate__public_safety_coordination, "labor_economics/regulatory_policy/public_administration").

domain_priors:requires_active_enforcement(licensing_statute_mandate__public_safety_coordination).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(licensing_statute_mandate__public_safety_coordination, 'dc1621bc-51b9-48f8-a348-ea5ea9697021').
narrative_ontology:cs_kernel_codification('dc1621bc-51b9-48f8-a348-ea5ea9697021', formalized).
narrative_ontology:cs_authority_grounding('dc1621bc-51b9-48f8-a348-ea5ea9697021', expertise).
narrative_ontology:cs_interpretation_layer_present('dc1621bc-51b9-48f8-a348-ea5ea9697021').
narrative_ontology:cs_reading_relation('dc1621bc-51b9-48f8-a348-ea5ea9697021', licensing_statute_mandate__rent_seeking_suppression, coexists_with).
narrative_ontology:cs_reading_relation('dc1621bc-51b9-48f8-a348-ea5ea9697021', licensing_statute_mandate__graduated_access_filter, influences).
narrative_ontology:cs_axiom('dc1621bc-51b9-48f8-a348-ea5ea9697021', foundational, minimum_competence_protects_consumers).
narrative_ontology:cs_axiom_status(minimum_competence_protects_consumers, holdable).
narrative_ontology:cs_axiom_grounding('dc1621bc-51b9-48f8-a348-ea5ea9697021', minimum_competence_protects_consumers, empirically_contingent).
narrative_ontology:cs_axiom('dc1621bc-51b9-48f8-a348-ea5ea9697021', secondary, credential_remedies_consumer_information_asymmetry).
narrative_ontology:cs_axiom_status(credential_remedies_consumer_information_asymmetry, holdable).
narrative_ontology:cs_axiom_grounding('dc1621bc-51b9-48f8-a348-ea5ea9697021', credential_remedies_consumer_information_asymmetry, instrumental).
narrative_ontology:cs_created_at('dc1621bc-51b9-48f8-a348-ea5ea9697021', '').
narrative_ontology:cs_kernel_id(licensing_statute_mandate__public_safety_coordination, licensing_statute_mandate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(licensing_statute_mandate__public_safety_coordination, patients_and_consumers).
narrative_ontology:constraint_beneficiary(licensing_statute_mandate__public_safety_coordination, licensed_physicians).
narrative_ontology:constraint_beneficiary(licensing_statute_mandate__public_safety_coordination, credentialing_dependent_employers).
narrative_ontology:constraint_victim(licensing_statute_mandate__public_safety_coordination, uncredentialed_practitioners).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(licensing_statute_mandate__public_safety_coordination, licensed_physicians).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% A statutory body of appointed practitioners and public members that sets the minimum competence standard, verifies training, administers examinations, investigates complaints, and can suspend or revoke the right to practice. It collects licensing fees and defends its standard as the mechanism by which a patient can trust an unknown clinician. Its room to maneuver is bounded by the statute that created it and by the profession it regulates.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__public_safety_coordination, national_medical_licensing_authority, agenda_setter,
    institutional, generational, constrained, national).

% People seeking care who cannot directly observe a clinician's competence. The credential is the assurance they rely on, whether or not they can evaluate what it certifies. They may choose among licensed providers and complain to the board, but for covered services they have no lawful alternative to a licensed provider.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__public_safety_coordination, patients_and_consumers, beneficiary,
    organized, biographical, constrained, national).

% Hold the credential and the legal right to practice. They receive the trust it confers and the market position that comes with it, and they pay fees, continuing-education costs, and the discipline of board oversight. Leaving the credential means leaving the profession as legally defined; few have a way to practice outside it.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__public_safety_coordination, licensed_physicians, beneficiary,
    powerful, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(licensing_statute_mandate__public_safety_coordination, licensed_physicians, payer).

% Would practice but cannot meet the statutory threshold, or practice without authorization. The class is heterogeneous: some are genuinely unsafe, which is the harm the statute prevents; others are competent but lack the credential, the training slot, or the examination pass, and bear the exclusion without the assurance being better for it. They face injunction, fines, and loss of livelihood if they continue.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__public_safety_coordination, uncredentialed_practitioners, payer,
    moderate, biographical, constrained, national).

% Hospitals, clinics, and payers that cannot themselves assess every clinician and rely on the license as a screening and liability standard. They benefit from a shared, state-backed threshold, and their own accreditation, insurance, and exposure keep them hiring within it.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__public_safety_coordination, credentialing_dependent_employers, beneficiary,
    institutional, biographical, constrained, national).

% Economists, patient-safety researchers, and consumer advocates who study whether the credential improves outcomes, what the entry restriction costs, and who bears those costs. They take testimony and publish evidence; they neither set the standard nor bear its direct costs.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__public_safety_coordination, consumer_advocacy_and_policy_researchers, observer,
    analytical, generational, analytical, national).

% Live where licensed clinicians are scarce and the uniform threshold limits who may serve them. They have a stake in a calibrated scope of practice that permits more providers, but they hold no seat on the board and their interest is voiced only indirectly by advocates.
narrative_ontology:constraint_stakeholder(licensing_statute_mandate__public_safety_coordination, underserved_patients, excluded,
    powerless, biographical, constrained, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, verifiable minimum competence standard where patients cannot assess a practitioner's skill directly: training is verified, an examination is administered, and a complaint process exists, so that strangers can transact care on trust rather than on personal inspection.
% TRANSFER_FUNCTION: Moves the cost of assurance (training years, examination fees, continuing education, board supervision) onto practitioners, and moves the legal right to practice from anyone who can find customers to those who hold the credential. In exchange it transfers a competence guarantee to patients, employers, and courts, which can rely on the license as a screening standard.
% ABSENT_VOICES: Uncredentialed practitioners, including competent people who could not obtain a training slot or pass the examination, have no seat on the board that sets the standard. So do patients in underserved areas, who bear the access cost of a uniform threshold. They would argue that the standard's costs are concentrated on them while its assurance is delivered to credential holders and their employers.
% DISAPPEARANCE_RATIONALE: If the statutory credential vanished overnight, hospitals, insurers, and courts would have to reconstruct assurance through privileging, certification, liability, and reputation, and patients would fall back on institutional brands rather than individual credentials. The competence problem would not disappear; the machinery addressing it would. Access for excluded practitioners would open immediately, and some of the harm the statute prevents would likely follow.
% FOUNDING_PROBLEM: Medical practice open to anyone in the nineteenth century, with no reliable way for a patient to distinguish a trained clinician from an untrained one, and substantial preventable harm from unskilled treatment.
% FOUNDING_PROBLEM_CORROBORATION: Patient-safety research and adverse-event data, produced outside the licensed profession's boards, corroborate that practitioner competence varies and is hard for laypeople to observe. Economists studying licensing corroborate the founding problem's persistence but dispute whether the statutory credential is the remedy that addresses it rather than an entry restriction; no beneficiary-independent evidence establishes that the current threshold, rather than a less restrictive alternative, is what reduces harm.
narrative_ontology:disappearance_verdict(licensing_statute_mandate__public_safety_coordination, world_rearranges).
narrative_ontology:founding_problem_status(licensing_statute_mandate__public_safety_coordination, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(licensing_statute_mandate__public_safety_coordination, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(licensing_statute_mandate__public_safety_coordination, 'none', 1).
narrative_ontology:epsilon_provenance(licensing_statute_mandate__public_safety_coordination, 0.24, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(licensing_statute_mandate__public_safety_coordination_tests).
:- end_tests(licensing_statute_mandate__public_safety_coordination_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.24) is moderate-low: the transfer is real (fees, examination costs, continuing education, and the entry restriction) but most of what practitioners spend is the cost of acquiring competence rather than a payment to a beneficiary. Suppression (0.38) is moderate: unlicensed practice is legally barred and consumers have no lawful alternative for covered services, yet compliance is largely voluntary because the credential is valuable. Theater (0.25) is low-moderate: continuing education and renewal are partly ritual and board discipline is slow and uneven, but the examination and complaint process do real work. Accessibility collapse (0.45) and resistance (0.30) reflect that alternatives exist at the margins (other providers, other jurisdictions, institutional privileging) but not within the licensed service. The temporal series run on one shared grid of seven points from 1900 to 2020 and end at the authored base values; the rising suppression series records the growth of enforcement capacity, not a change in the statute's purpose.
 *
 * PERSPECTIVAL GAP:
 *   From the board's seat the arrangement is coordination: a shared standard that lets strangers trust a clinician. From the excluded practitioner's seat the same arrangement is a state-backed entry barrier whose justification is evaluated on someone else's competence. From the patient's seat it is an assurance they cannot verify and must take on faith. The engine computes these seats separately from the structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   Patients, licensed physicians, and employers benefit from the assurance and sit near the beneficiary end (low d). The licensing authority administers the constraint and is neither a target nor a collector of its extraction; its d sits near the middle. Uncredentialed practitioners bear the exclusion and sit near the target end (high d): they lose the right to practice and face penalties, with constrained exit because the only lawful route back is the credential itself. Underserved patients are excluded from the standard-setting conversation but are not direct targets.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is live: laypeople still cannot assess competence directly. The classification question is whether the standard answers that problem proportionally. Reading the arrangement as rope keeps a genuine assurance function from being mislabeled as pure extraction; the moderate suppression and the real excluded class keep it from being mislabeled as pure coordination. The mandate has not outlived its function, so no mandatrophy declaration is warranted.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_function_location,
    'Is the statutory credential''s operative function the competence assurance it claims, or the supply restriction it also produces?',
    'Cross-jurisdiction comparison of scope-of-practice stringency against measured outcomes; decomposition of the practitioner wage premium into competence signal versus entry restriction; natural experiments where a credential was removed or relaxed.',
    'If the assurance effect dominates, this reading''s rope classification holds and extractiveness is mostly coordination cost. If the restriction dominates, extractiveness rises materially for the excluded class and the constraint reads as tangled_rope or snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_function_location, empirical, 'Where the kernel''s function actually lies.').

omega_variable(
    harm_reduction_attribution,
    'Does the statutory threshold reduce consumer harm relative to available alternatives such as institutional privileging, certification, and liability?',
    'Difference-in-differences across jurisdictions that changed licensing stringency; comparison with professions relying on certification rather than licensure; adverse-event rates before and after scope changes.',
    'If the credential adds no harm reduction over less restrictive alternatives, the coordination function is weaker than the reading claims and the suppression is harder to justify. If it does add harm reduction, the excluded class''s cost is the price of a real good.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(harm_reduction_attribution, empirical, 'Whether the credential, rather than alternatives, produces the safety gain.').

omega_variable(
    competence_bar_validity,
    'Does the examination and training requirement measure competence, or preparation resources?',
    'Analysis of examination pass rates against training expenditure; outcomes of practitioners from under-resourced programs; predictive validity of the examination for later adverse events.',
    'If the bar mostly tracks resources, the excluded class is sorted by prior access rather than by competence, extractiveness rises for them, and the graduated-access structure appears inside this reading''s own mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(competence_bar_validity, conceptual, 'Whether the bar tracks competence or resources.').

omega_variable(
    continuing_education_function,
    'How much of the continuing-education requirement maintains competence and how much is ritual?',
    'Evaluation of continuing-education formats against measured practice change and patient outcomes; comparison with jurisdictions that removed mandatory hours.',
    'If most continuing education is ritual, theater_ratio is understated and the arrangement''s maintenance looks more inertial than assuring.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(continuing_education_function, empirical, 'Whether continuing education is functional or ritual.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(licensing_statute_mandate__public_safety_coordination, 1900, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lice_tr_t1900, licensing_statute_mandate__public_safety_coordination, theater_ratio, 1900, 0.08).
narrative_ontology:measurement(lice_tr_t1920, licensing_statute_mandate__public_safety_coordination, theater_ratio, 1920, 0.1).
narrative_ontology:measurement(lice_tr_t1940, licensing_statute_mandate__public_safety_coordination, theater_ratio, 1940, 0.13).
narrative_ontology:measurement(lice_tr_t1960, licensing_statute_mandate__public_safety_coordination, theater_ratio, 1960, 0.16).
narrative_ontology:measurement(lice_tr_t1980, licensing_statute_mandate__public_safety_coordination, theater_ratio, 1980, 0.19).
narrative_ontology:measurement(lice_tr_t2000, licensing_statute_mandate__public_safety_coordination, theater_ratio, 2000, 0.22).
narrative_ontology:measurement(lice_tr_t2020, licensing_statute_mandate__public_safety_coordination, theater_ratio, 2020, 0.25).

% Extraction over time
narrative_ontology:measurement(lice_be_t1900, licensing_statute_mandate__public_safety_coordination, base_extractiveness, 1900, 0.14).
narrative_ontology:measurement(lice_be_t1920, licensing_statute_mandate__public_safety_coordination, base_extractiveness, 1920, 0.17).
narrative_ontology:measurement(lice_be_t1940, licensing_statute_mandate__public_safety_coordination, base_extractiveness, 1940, 0.19).
narrative_ontology:measurement(lice_be_t1960, licensing_statute_mandate__public_safety_coordination, base_extractiveness, 1960, 0.21).
narrative_ontology:measurement(lice_be_t1980, licensing_statute_mandate__public_safety_coordination, base_extractiveness, 1980, 0.22).
narrative_ontology:measurement(lice_be_t2000, licensing_statute_mandate__public_safety_coordination, base_extractiveness, 2000, 0.23).
narrative_ontology:measurement(lice_be_t2020, licensing_statute_mandate__public_safety_coordination, base_extractiveness, 2020, 0.24).

% Suppression requirement over time
narrative_ontology:measurement(lice_su_t1900, licensing_statute_mandate__public_safety_coordination, suppression_requirement, 1900, 0.12).
narrative_ontology:measurement(lice_su_t1920, licensing_statute_mandate__public_safety_coordination, suppression_requirement, 1920, 0.19).
narrative_ontology:measurement(lice_su_t1940, licensing_statute_mandate__public_safety_coordination, suppression_requirement, 1940, 0.26).
narrative_ontology:measurement(lice_su_t1960, licensing_statute_mandate__public_safety_coordination, suppression_requirement, 1960, 0.3).
narrative_ontology:measurement(lice_su_t1980, licensing_statute_mandate__public_safety_coordination, suppression_requirement, 1980, 0.33).
narrative_ontology:measurement(lice_su_t2000, licensing_statute_mandate__public_safety_coordination, suppression_requirement, 2000, 0.36).
narrative_ontology:measurement(lice_su_t2020, licensing_statute_mandate__public_safety_coordination, suppression_requirement, 2020, 0.38).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(licensing_statute_mandate__public_safety_coordination, identity_coordination).
narrative_ontology:affects_constraint(licensing_statute_mandate__public_safety_coordination, licensing_statute_mandate__rent_seeking_suppression).
narrative_ontology:affects_constraint(licensing_statute_mandate__public_safety_coordination, licensing_statute_mandate__graduated_access_filter).

% DUAL FORMULATION NOTE:
% Kernel family: licensing_statute_mandate. This story is the public_safety_coordination reading. It shares the kernel (the statutory credential requirement) with rent_seeking_suppression and graduated_access_filter; each reading instantiates a separate constraint with its own extractiveness, beneficiaries, and victims, and none is a measurement setting of another.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
