% ============================================================================
% CONSTRAINT STORY: public_health_mandate_authority__proportionality_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_public_health_mandate_authority__proportionality_reading, []).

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
 *   constraint_id: public_health_mandate_authority__proportionality_reading
 *   human_readable: Public Health Mandate Authority under Proportionality Review
 *   domain: public_health_law/constitutional_rights/bioethics
 *
 * SUMMARY:
 *   Public health mandate authority is the standing legal arrangement by
 *   which a state compels protective measures against a transmissible hazard,
 *   and by which courts decide whether a given exercise of that authority is
 *   legitimate. This story instantiates the proportionality reading: a
 *   mandate is neither categorically impermissible nor automatically
 *   obligatory, and its legitimacy is assessed on a sliding scale with four
 *   arguments, namely the severity of the threat, the availability of less
 *   restrictive alternatives, the magnitude of the coercion imposed, and the
 *   duration of the imposition. Under this reading the standing arrangement
 *   is a hybrid: it performs a real coordination function, aligning
 *   individual conduct with a common defense of the immunocompromised and of
 *   healthcare capacity while coordinating agencies and courts around a
 *   shared standard, and it also distributes costs asymmetrically, since the
 *   mandated bear the coercion and the review meant to calibrate it is
 *   frequently deferential. The victim boundary is dynamic rather than fixed:
 *   when the assessment permits coercion exceeding the threat, the mandated
 *   are the ones bearing the cost; when it permits the hazard to run because
 *   the coercion is inconvenient, the immunocompromised are.
 *
 * KEY AGENTS:
 *   - public_health_agency: agenda-setter (institutional/constrained) â issues and defends mandates
 *   - reviewing_courts: agenda-setter and final arbiter (institutional/constrained) â sets the legitimacy threshold
 *   - unvaccinated_individuals: primary target (moderate/constrained) â bears the coercion
 *   - healthcare_workers: target (organized/constrained) â mandated as a condition of practice
 *   - low_income_essential_workers: target (powerless/trapped) â highest relative cost of compliance
 *   - immunocompromised_population: beneficiary (powerless/constrained) â receives the protection
 *   - healthcare_institutions: beneficiary (institutional/constrained) â implements and benefits
 *   - incarcerated_population: excluded (powerless/trapped) â subject without a seat
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(public_health_mandate_authority__proportionality_reading, 0.55).
domain_priors:suppression_score(public_health_mandate_authority__proportionality_reading, 0.5).
domain_priors:theater_ratio(public_health_mandate_authority__proportionality_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(public_health_mandate_authority__proportionality_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(public_health_mandate_authority__proportionality_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(public_health_mandate_authority__proportionality_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(public_health_mandate_authority__proportionality_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(public_health_mandate_authority__proportionality_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(public_health_mandate_authority__proportionality_reading, tangled_rope).
narrative_ontology:human_readable(public_health_mandate_authority__proportionality_reading, "Public Health Mandate Authority under Proportionality Review").
narrative_ontology:topic_domain(public_health_mandate_authority__proportionality_reading, "public_health_law/constitutional_rights/bioethics").

domain_priors:requires_active_enforcement(public_health_mandate_authority__proportionality_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(public_health_mandate_authority__proportionality_reading, '81f1a9e0-c3aa-48d9-9e47-8b67621d1389').
narrative_ontology:cs_kernel_codification('81f1a9e0-c3aa-48d9-9e47-8b67621d1389', formalized).
narrative_ontology:cs_authority_grounding('81f1a9e0-c3aa-48d9-9e47-8b67621d1389', lineage).
narrative_ontology:cs_interpretation_layer_present('81f1a9e0-c3aa-48d9-9e47-8b67621d1389').
narrative_ontology:cs_reading_relation('81f1a9e0-c3aa-48d9-9e47-8b67621d1389', public_health_mandate_authority__bodily_autonomy_primary, forecloses).
narrative_ontology:cs_reading_relation('81f1a9e0-c3aa-48d9-9e47-8b67621d1389', public_health_mandate_authority__public_health_primary, influences).
narrative_ontology:cs_axiom('81f1a9e0-c3aa-48d9-9e47-8b67621d1389', foundational, coercion_requires_calibrated_justification).
narrative_ontology:cs_axiom_status(coercion_requires_calibrated_justification, holdable).
narrative_ontology:cs_axiom_grounding('81f1a9e0-c3aa-48d9-9e47-8b67621d1389', coercion_requires_calibrated_justification, deontological).
narrative_ontology:cs_axiom('81f1a9e0-c3aa-48d9-9e47-8b67621d1389', foundational, least_restrictive_alternative_constrains_mandate_design).
narrative_ontology:cs_axiom_status(least_restrictive_alternative_constrains_mandate_design, holdable).
narrative_ontology:cs_axiom_grounding('81f1a9e0-c3aa-48d9-9e47-8b67621d1389', least_restrictive_alternative_constrains_mandate_design, instrumental).
narrative_ontology:cs_reference_frame('81f1a9e0-c3aa-48d9-9e47-8b67621d1389', sliding_scale_conditional_authority).
narrative_ontology:cs_drift_state('81f1a9e0-c3aa-48d9-9e47-8b67621d1389', post_emergency_litigation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('81f1a9e0-c3aa-48d9-9e47-8b67621d1389', '').
narrative_ontology:cs_kernel_id(public_health_mandate_authority__proportionality_reading, public_health_mandate_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(public_health_mandate_authority__proportionality_reading, immunocompromised_population).
narrative_ontology:constraint_beneficiary(public_health_mandate_authority__proportionality_reading, healthcare_institutions).
narrative_ontology:constraint_victim(public_health_mandate_authority__proportionality_reading, unvaccinated_individuals).
narrative_ontology:constraint_victim(public_health_mandate_authority__proportionality_reading, healthcare_workers).
narrative_ontology:constraint_victim(public_health_mandate_authority__proportionality_reading, low_income_essential_workers).
narrative_ontology:constraint_vindicates(public_health_mandate_authority__proportionality_reading, proportionality_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues isolation, testing, masking, and vaccination orders under emergency and general statutory authority, and defends them in court. Justifies each order by the severity of the hazard and by the absence of a workable alternative, and bears political cost whether it acts or waits. It does not leave the arrangement: the statutory duty to act is not something the agency can resign from, and its authority is enlarged by every mandate it successfully defends.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__proportionality_reading, public_health_agency, agenda_setter,
    institutional, generational, constrained, national).

% Hear challenges to agency orders and decide whether a mandate's coercion is justified by the threat, the alternatives available, and its duration. They collect nothing from the mandate, but their rulings set the legitimacy threshold that every agency and every objector must live with. Historically they have deferred heavily to the agency's threat assessment; they cannot exit the arrangement, only choose how strictly to apply the standard.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__proportionality_reading, reviewing_courts, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(public_health_mandate_authority__proportionality_reading, reviewing_courts, observer).

% Subject to mandates as a condition of employment, schooling, or access to services, and sometimes to fines. They can refuse, but refusal costs a job, a school place, or a benefit, and the cost falls hardest on those without savings. Their objection is usually a mixture of bodily autonomy, disputed risk assessment, and distrust of the agency producing the evidence; they bear the coercion whichever way the assessment comes out.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__proportionality_reading, unvaccinated_individuals, payer,
    moderate, biographical, constrained, national).

% Cannot mount an effective immune response to the hazard and depend on others' protective behavior for their own safety. The mandate's protection flows to them, and it is withdrawn when the coercion becomes politically expensive, so their position is worst exactly when the assessment relaxes. They are rarely parties to the litigation that decides this; their interest is usually voiced by the state or by advocacy groups rather than by themselves.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__proportionality_reading, immunocompromised_population, beneficiary,
    powerless, biographical, constrained, national).

% Often the most heavily mandated group, since employers require vaccination, testing, or masking as a condition of practice, and they are the people who saw the clinical reality that feeds the severity estimate. They bear the coercion and also the exposure the mandate is meant to reduce. Leaving clinical work means losing a career-specific investment; staying means accepting an employer's terms.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__proportionality_reading, healthcare_workers, payer,
    organized, biographical, constrained, regional).

% Work in settings where remote work is impossible and where both the hazard and the mandate reach them. They cannot absorb a job loss, cannot easily relocate, and cannot often afford the legal challenge that wealthier objectors bring. The same mandate that protects them at work also threatens the income they depend on, and they have the least capacity to bear either outcome.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__proportionality_reading, low_income_essential_workers, payer,
    powerless, biographical, trapped, local).

% Employers who implement mandates on their staff and who carry legal exposure whether or not they do. They benefit from lower transmission inside facilities and from a clear standard of care, and they have far more capacity than any individual to lobby, litigate, or adjust operations. They neither set the legal standard nor bear the coercion themselves.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__proportionality_reading, healthcare_institutions, beneficiary,
    institutional, generational, constrained, regional).

% Subject to isolation, testing, and vaccination policies inside facilities where the practical authority is the administration and the courts give it wide latitude. Their living conditions make both exposure and coercion extreme, and they are not parties to the proceedings that set the standard. They would object to the absence of individualized assessment, but they have the least access of any group to the conversation.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__proportionality_reading, incarcerated_population, excluded,
    powerless, biographical, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(public_health_mandate_authority__proportionality_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates a collective defense against a transmissible hazard: individual risk reduction depends on others' conduct, the vulnerable cannot protect themselves by their own action, and hospital capacity is a shared resource that fails for everyone at once. The proportionality norm also coordinates the authority itself, giving agencies, courts, and jurisdictions a common standard so that similarly situated people are treated similarly.
% TRANSFER_FUNCTION: Moves protection and liberty in opposite directions: the mandated population gives up a portion of bodily and economic liberty, and the immunocompromised and the health system receive reduced transmission risk. Authority moves as well, from legislatures to agencies by delegation, and from agencies to courts by review.
% ABSENT_VOICES: The incarcerated bear mandates inside institutions where they are not parties to the review, and the immunocompromised are usually represented by the state's own argument rather than by themselves. The sibling positions are also absent from any given proceeding by design: a court hears the mandate's defenders and one objector, not a categorical autonomy claim or an automatic-deference claim as such.
% DISAPPEARANCE_RATIONALE: Without mandate authority, isolation and quarantine would lose their legal basis, hospitals would lose an enforceable staff-protection lever, and the risk would shift immediately onto the immunocompromised and onto the capacity of the health system. The litigation apparatus that constrains agencies would lose its object as well. Whether the resulting world is better is exactly what the readings dispute, but it would be a different arrangement.
% FOUNDING_PROBLEM: Contagion is a collective-action problem that individual choice does not solve: spreaders can be asymptomatic, those at lowest risk have least reason to bear costs, and the vulnerable cannot protect themselves alone. The arrangement was built to give one authority the power to compel protective measures quickly, and to give courts a standard for checking that power.
% FOUNDING_PROBLEM_CORROBORATION: Public health historians and epidemiologists outside the agencies attest that the contagion problem is live and that the statutory form was built for short, severe events. Civil-liberties litigants and the plaintiffs in post-emergency challenges attest that the emergency powers were exercised against a hazard far milder than the ones they were designed for, so the arrangement's fit to its founding problem is disputed. No source outside the agencies attests that current delegation is calibrated to the hazards it now handles.
narrative_ontology:disappearance_verdict(public_health_mandate_authority__proportionality_reading, world_rearranges).
narrative_ontology:founding_problem_status(public_health_mandate_authority__proportionality_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(public_health_mandate_authority__proportionality_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(public_health_mandate_authority__proportionality_reading, 'none', 1).
narrative_ontology:epsilon_provenance(public_health_mandate_authority__proportionality_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(public_health_mandate_authority__proportionality_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(public_health_mandate_authority__proportionality_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(public_health_mandate_authority__proportionality_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.55: the coercion is real (employment exclusion, fines, school exclusion, detention in some settings) but it is bounded by a review standard that is not purely nominal, and in high-severity events much of the burden buys a real reduction in transmission. Suppression 0.50: compliance is produced by legal compulsion and by the material consequences of refusal rather than by physical force; refusal stays legally available at a cost. Theater 0.35: proportionality review performs a justification ritual in which courts recite the factors and then defer to the agency's threat assessment, but the ritual is not empty, since injunctions against the most coercive mandates came out of it. Accessibility collapse 0.45: alternatives to compliance exist (medical exemption, testing, relocation, litigation) but are costly and unevenly distributed. Resistance 0.55: mandates meet sustained political, legal, and religious resistance, and also resistance from those who regard them as too weak. The temporal series shows extractiveness rising with emergency expansion and partially retreating after litigation, ending above its pre-emergency baseline; theater rises faster than extractiveness at the peak, the signature of justification ritual lagging behind coercion; suppression requirement tracks the same arc as enforcement machinery hardened and then partially relaxed. All three series share one time grid so each metric is authored at every examined point. Gain flow is authored as diffuse: I checked each seat and none privately captures the mandate's coercive gains, since the protection is non-excludable and the beneficiaries collect protection rather than the coercion. Fixing cost is omitted because under a sliding scale the cost class is threat-conditional, cheap at mild severity and prohibitive at severe, and a single class would misstate the reading.
 *
 * PERSPECTIVAL GAP:
 *   From the agency's seat the arrangement looks like a coordination mechanism carrying a burden of proof. From the mandated individual's seat it looks like a unilateral imposition whose justification is produced by the same actor that benefits from it. From the immunocompromised seat it looks like a thin and revocable protection withdrawn as soon as the coercion becomes politically expensive. From the court's seat it looks like a standard that must be applied without the capacity to evaluate the epidemiology. The engine should compute different types for these seats from the same structural data: agency and courts near the agenda-setting pole, the mandated near the target pole, the immunocompromised near the beneficiary pole with constrained exit.
 *
 * DIRECTIONALITY LOGIC:
 *   The public health agency and the reviewing courts are agenda-setters with institutional power and constrained exit: they cannot leave the arrangement, and the arrangement subsidizes their authority. The unvaccinated, healthcare workers, and low-income essential workers are targets: they bear the coercion, their exit is constrained or trapped, and d sits near the target end. The immunocompromised are beneficiaries: protection flows to them and their constraint is biological rather than imposed by the mandate, placing them near the beneficiary end. The incarcerated are excluded: they bear the coercion with no seat at the review. No directionality overrides are declared, because the beneficiary and victim declarations plus exit options already separate the seats; the only pair the derivation could confuse is the immunocompromised and the unvaccinated, and their opposing placement in the arrays distinguishes them.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question this reading poses is whether the emergency apparatus has outlived its mandate. The R5 status is contested: the contagion problem is not dead, but the emergency statutory form was built for short severe events and now functions as a standing administrative capacity. The theater ratio, 0.35 and rising to 0.45 at the peak, is the drift indicator: the justification ritual grows while the calibration it is meant to perform lags. What keeps this from being a piton is that the extraction is not purely inertial, since the coordination function is exercised in real events and the payers are organized enough to resist. What keeps it from being a rope is the asymmetry: the coercion lands on the seats with the least exit while the protection is non-excludable.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the readings of the public_health_mandate_authority kernel located, and what would the sibling readings change structurally?',
    'Compare the three readings'' axioms and seat declarations: the primacy reading moves the immunocompromised into the beneficiary core and treats the objector''s refusal as the cost driver; the autonomy reading moves the mandated individual into the victim core and denies that protective benefit justifies the intervention; this reading keeps both seats conditional on the four-factor assessment.',
    'If the disagreement were only in balancing weights the three would be one constraint with different parameters; because the autonomy reading denies the balancing itself, they are structurally distinct constraints with different epsilon and different victim boundaries.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of the public_health_mandate_authority kernel; sibling readings would relocate the victim boundary.').

omega_variable(
    dynamic_victim_boundary,
    'Who is in the victim set: the mandated population or the immunocompromised?',
    'Compare outcomes under mandates later held disproportionate with outcomes where mandates were withheld during severe transmission; the seat bearing uncompensated cost in each case identifies the victim.',
    'If the assessment is calibrated, neither seat is strongly victimized and the arrangement is closer to coordination; if it is not, one seat bears the cost the other''s protection depends on, and which one it is changes the beneficiary and victim declarations.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dynamic_victim_boundary, empirical, 'The victim boundary moves with the proportionality assessment.').

omega_variable(
    threat_severity_metric,
    'How is threat severity measured: case fatality, transmission rate, hospital capacity, or years of life lost?',
    'Pre-registered comparison of severity metrics against the coercion imposed across events, from Ebola-level pathogens to seasonal respiratory viruses, checking whether the chosen metric changes the proportionality verdict.',
    'A higher severity measure supports stronger mandates and lowers measured extraction; a lower one does the reverse. The choice can flip the verdict for the same event.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(threat_severity_metric, empirical, 'Severity metric selection.').

omega_variable(
    least_restrictive_alternative_equivalence,
    'Do less restrictive alternatives such as testing, masking, targeted protection, or treatment achieve protection equivalent to a mandate?',
    'Natural experiments across jurisdictions with different mandates and comparable outcomes, plus randomized studies of alternative measures.',
    'If equivalence holds, the mandate''s extraction is unnecessary and rises toward the extraction end; if no alternative works, more of the coercion is the price of the coordination itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(least_restrictive_alternative_equivalence, empirical, 'Whether the necessity prong is satisfied.').

omega_variable(
    coercion_magnitude_scale,
    'How is the magnitude of coercion compared across a fine, a job loss, school exclusion, and detention?',
    'A stated cardinal scale, income-equivalent or capability-based, applied consistently to each mandate type, with the verdict checked for rank reversal under alternative scales.',
    'Different scales rank the same mandate differently, so the proportionality verdict depends on a choice that is usually left implicit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_magnitude_scale, conceptual, 'The coercion axis lacks a canonical unit.').

omega_variable(
    cs_authority_framing,
    'Is the authority grounding of this commitment system lineage (constitutional continuity) or expertise (epidemiological competence)?',
    'Read the reviewing courts'' opinions for which warrant they actually invoke: precedent and constitutional text, or the agency''s expert assessment.',
    'Under a lineage framing the kernel is interpreted by courts and the drift is doctrinal; under an expertise framing the interpreter is the agency and the drift is in the evidence base. The classification of the interpretation layer changes with the framing.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cs_authority_framing, conceptual, 'CS framing under-determination: lineage versus expertise.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(public_health_mandate_authority__proportionality_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(publ_tr_t0, public_health_mandate_authority__proportionality_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(publ_tr_t6, public_health_mandate_authority__proportionality_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement(publ_tr_t12, public_health_mandate_authority__proportionality_reading, theater_ratio, 12, 0.32).
narrative_ontology:measurement(publ_tr_t18, public_health_mandate_authority__proportionality_reading, theater_ratio, 18, 0.45).
narrative_ontology:measurement(publ_tr_t24, public_health_mandate_authority__proportionality_reading, theater_ratio, 24, 0.4).
narrative_ontology:measurement(publ_tr_t30, public_health_mandate_authority__proportionality_reading, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(publ_be_t0, public_health_mandate_authority__proportionality_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(publ_be_t6, public_health_mandate_authority__proportionality_reading, base_extractiveness, 6, 0.42).
narrative_ontology:measurement(publ_be_t12, public_health_mandate_authority__proportionality_reading, base_extractiveness, 12, 0.55).
narrative_ontology:measurement(publ_be_t18, public_health_mandate_authority__proportionality_reading, base_extractiveness, 18, 0.68).
narrative_ontology:measurement(publ_be_t24, public_health_mandate_authority__proportionality_reading, base_extractiveness, 24, 0.62).
narrative_ontology:measurement(publ_be_t30, public_health_mandate_authority__proportionality_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(publ_su_t0, public_health_mandate_authority__proportionality_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(publ_su_t6, public_health_mandate_authority__proportionality_reading, suppression_requirement, 6, 0.35).
narrative_ontology:measurement(publ_su_t12, public_health_mandate_authority__proportionality_reading, suppression_requirement, 12, 0.5).
narrative_ontology:measurement(publ_su_t18, public_health_mandate_authority__proportionality_reading, suppression_requirement, 18, 0.65).
narrative_ontology:measurement(publ_su_t24, public_health_mandate_authority__proportionality_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(publ_su_t30, public_health_mandate_authority__proportionality_reading, suppression_requirement, 30, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(public_health_mandate_authority__proportionality_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(public_health_mandate_authority__proportionality_reading, public_health_mandate_authority__public_health_primary).
narrative_ontology:affects_constraint(public_health_mandate_authority__proportionality_reading, public_health_mandate_authority__bodily_autonomy_primary).

% DUAL FORMULATION NOTE:
% The public_health_mandate_authority kernel is decomposed into three readings, each a separate constraint with its own epsilon and victim boundary, because the same mandate can be measured as near-zero extraction (a duty to protect) or as categorical violation (a rights breach). Per the epsilon-invariance principle the label 'mandate authority' is disambiguated into structurally distinct claims rather than one story with a measurement parameter. This reading is the conditional middle: it shares the mandate's coordination function with public_health_primary and the concern for the coerced individual with bodily_autonomy_primary, but its premise, that legitimacy is a function of threat, alternatives, coercion, and duration, is neither of theirs.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
