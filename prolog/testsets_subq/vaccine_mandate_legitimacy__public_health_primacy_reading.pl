% ============================================================================
% CONSTRAINT STORY: vaccine_mandate_legitimacy__public_health_primacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vaccine_mandate_legitimacy__public_health_primacy_reading, []).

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
 *   constraint_id: vaccine_mandate_legitimacy__public_health_primacy_reading
 *   human_readable: State Compulsory Vaccination Authority under Public Health Primacy
 *   domain: public_health/constitutional_law/bioethics
 *
 * SUMMARY:
 *   A state public health authority conditions school entry, employment, and
 *   access to public accommodation on vaccination status, and defends the
 *   order as the discharge of the state's duty to prevent collective harm:
 *   because an unvaccinated person raises the risk borne by others, refusal
 *   is characterized as an externality imposed on the community rather than a
 *   self-regarding choice, and the community's agent is entitled to answer it
 *   with compulsion. The claimed type is tangled_rope: a genuine coordination
 *   function (protection against a non-excludable risk) and an asymmetric
 *   transfer (decisional authority over the body, and access to work and
 *   school, from refusers to administrators, with guaranteed markets and
 *   liability shields flowing to manufacturers) run through the same
 *   structure. The authored metrics describe the arrangement's actual
 *   operation; the reading's own self-assessment would place extraction far
 *   lower than these values, and that divergence is the measurement the
 *   corpus exists to take, not an error to reconcile.
 *
 * KEY AGENTS:
 *   - public_health_authorities: agenda-setter and beneficiary (institutional/arbitrage) - sets and enforces the schedule; jurisdiction grows with use
 *   - unvaccinated_individuals: primary payer (powerless/constrained) - bear exclusion, fines, and job loss
 *   - healthcare_workers_declining: payer (moderate/identity_locked) - license and livelihood conditioned on compliance
 *   - immunocompromised_patients: beneficiary (powerless/trapped) - depend on others' immunity, no exit from the risk
 *   - vaccine_manufacturers: beneficiary (powerful/mobile) - guaranteed market and public liability shield
 *   - dissenting_epidemiologists: excluded voice (moderate/constrained) - contest the externality premise but hold no administrative power
 *   - vaccine_injured_claimants: excluded payer (powerless/trapped) - bear injuries outside the justification
 *   - constitutional_courts: analytical observer (institutional/analytical) - can reshape the authority, neither collect nor pay
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vaccine_mandate_legitimacy__public_health_primacy_reading, 0.6).
domain_priors:suppression_score(vaccine_mandate_legitimacy__public_health_primacy_reading, 0.78).
domain_priors:theater_ratio(vaccine_mandate_legitimacy__public_health_primacy_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__public_health_primacy_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__public_health_primacy_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__public_health_primacy_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__public_health_primacy_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__public_health_primacy_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vaccine_mandate_legitimacy__public_health_primacy_reading, tangled_rope).
narrative_ontology:human_readable(vaccine_mandate_legitimacy__public_health_primacy_reading, "State Compulsory Vaccination Authority under Public Health Primacy").
narrative_ontology:topic_domain(vaccine_mandate_legitimacy__public_health_primacy_reading, "public_health/constitutional_law/bioethics").

domain_priors:requires_active_enforcement(vaccine_mandate_legitimacy__public_health_primacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vaccine_mandate_legitimacy__public_health_primacy_reading, '38509f28-6c09-4a87-b8ab-7457d52a137c').
narrative_ontology:cs_kernel_codification('38509f28-6c09-4a87-b8ab-7457d52a137c', formalized).
narrative_ontology:cs_authority_grounding('38509f28-6c09-4a87-b8ab-7457d52a137c', expertise).
narrative_ontology:cs_interpretation_layer_present('38509f28-6c09-4a87-b8ab-7457d52a137c').
narrative_ontology:cs_reading_relation('38509f28-6c09-4a87-b8ab-7457d52a137c', vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, forecloses).
narrative_ontology:cs_reading_relation('38509f28-6c09-4a87-b8ab-7457d52a137c', vaccine_mandate_legitimacy__risk_stratification_reading, influences).
narrative_ontology:cs_axiom('38509f28-6c09-4a87-b8ab-7457d52a137c', foundational, state_duty_to_prevent_collective_harm).
narrative_ontology:cs_axiom_status(state_duty_to_prevent_collective_harm, holdable).
narrative_ontology:cs_axiom_grounding('38509f28-6c09-4a87-b8ab-7457d52a137c', state_duty_to_prevent_collective_harm, deontological).
narrative_ontology:cs_axiom('38509f28-6c09-4a87-b8ab-7457d52a137c', foundational, unvaccinated_status_constitutes_externality).
narrative_ontology:cs_axiom_status(unvaccinated_status_constitutes_externality, holdable).
narrative_ontology:cs_axiom_grounding('38509f28-6c09-4a87-b8ab-7457d52a137c', unvaccinated_status_constitutes_externality, empirically_contingent).
narrative_ontology:cs_axiom('38509f28-6c09-4a87-b8ab-7457d52a137c', secondary, vaccine_immunity_fully_blocks_transmission).
narrative_ontology:cs_axiom_status(vaccine_immunity_fully_blocks_transmission, overridden).
narrative_ontology:cs_axiom_grounding('38509f28-6c09-4a87-b8ab-7457d52a137c', vaccine_immunity_fully_blocks_transmission, empirically_contingent).
narrative_ontology:cs_reference_frame('38509f28-6c09-4a87-b8ab-7457d52a137c', police_power_public_health_precedence).
narrative_ontology:cs_drift_state('38509f28-6c09-4a87-b8ab-7457d52a137c', post_emergency_powers_litigation, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('38509f28-6c09-4a87-b8ab-7457d52a137c', '').
narrative_ontology:cs_kernel_id(vaccine_mandate_legitimacy__public_health_primacy_reading, vaccine_mandate_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vaccine_mandate_legitimacy__public_health_primacy_reading, public_health_authorities).
narrative_ontology:constraint_beneficiary(vaccine_mandate_legitimacy__public_health_primacy_reading, immunocompromised_patients).
narrative_ontology:constraint_beneficiary(vaccine_mandate_legitimacy__public_health_primacy_reading, vaccine_manufacturers).
narrative_ontology:constraint_victim(vaccine_mandate_legitimacy__public_health_primacy_reading, unvaccinated_individuals).
narrative_ontology:constraint_victim(vaccine_mandate_legitimacy__public_health_primacy_reading, healthcare_workers_declining).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(vaccine_mandate_legitimacy__public_health_primacy_reading, vaccine_injured_claimants).
narrative_ontology:constraint_vindicates(vaccine_mandate_legitimacy__public_health_primacy_reading, state_police_power_doctrine).
narrative_ontology:constraint_vindicates(vaccine_mandate_legitimacy__public_health_primacy_reading, herd_immunity_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the immunization schedule, declares emergencies, issues the orders that condition school entry, employment, and public accommodation on vaccination status, and adjudicates the exemption requests its own orders create. Its jurisdiction, budget, and staff grow with each emergency it administers, and it can move a rule between statutory, emergency, and guidance channels depending on which forum is most favorable. It describes its role as protecting people who cannot protect themselves.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__public_health_primacy_reading, public_health_authorities, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(vaccine_mandate_legitimacy__public_health_primacy_reading, public_health_authorities, beneficiary).

% Excluded from schools, workplaces, and public venues while orders are in force, and exposed to fines, testing costs, or job loss. Medical exemptions are narrow and are weighed by boards appointed by the same agencies that issued the order. They argue their own bodies are not a source of harm to others, and they carry the practical costs of the policy whichever way the medical evidence runs.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__public_health_primacy_reading, unvaccinated_individuals, payer,
    powerless, biographical, constrained, national).

% Licensed staff whose employment and license are conditioned on a schedule set jointly by their employer and the state. Their training is not portable to another field, so refusal means leaving the profession rather than changing jobs. They work in the institutions that treat the people the mandate is meant to protect, which puts them on both sides of the order at once.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__public_health_primacy_reading, healthcare_workers_declining, payer,
    moderate, biographical, identity_locked, regional).

% Cannot mount an immune response, so their safety depends on the immunity of the people around them. They receive the benefit the mandate is meant to produce, but they do not set the schedule, do not sit on the boards, and have no exit from the risk if the mandate fails. Their vulnerability is the strongest justification offered for the coercion, and also the strongest argument for coercing other people whenever the two conflict.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__public_health_primacy_reading, immunocompromised_patients, beneficiary,
    powerless, biographical, trapped, national).

% Design and sell products into a market shaped by the schedule. Injury liability runs through a counterclaim table funded by an excise on each dose rather than through ordinary courts, and schedule requirements secure demand no advertising could. They are regulated by the same agency that recommends their products for mandatory use, and they can relocate trials and manufacturing internationally.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__public_health_primacy_reading, vaccine_manufacturers, beneficiary,
    powerful, generational, mobile, global).

% Would contest the size of the transmission externality and the risk-benefit accounting. They report difficulty placing analyses in advisory committees, journals, and grant review that are populated by grantees of the agencies and trialists of the manufacturers. They hold no administrative power over the orders.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__public_health_primacy_reading, dissenting_epidemiologists, excluded,
    moderate, biographical, constrained, national).

% Bear the sometimes severe injuries that the counterclaim table compensates. Their proceedings are adversarial and run against a fund administered by the government, their claims do not require the agencies to change the schedule, and their experience is not part of the justification offered for the mandate.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__public_health_primacy_reading, vaccine_injured_claimants, excluded,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(vaccine_mandate_legitimacy__public_health_primacy_reading, vaccine_injured_claimants, payer).

% Hear challenges to the orders and decide whether police power, statutory authority, or individual rights govern. They apply deference doctrines built in a smallpox era, can narrow or expand what the agencies may do, and bear no personal cost from either outcome beyond professional reputation.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__public_health_primacy_reading, constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vaccine_mandate_legitimacy__public_health_primacy_reading, public_health_authorities).
narrative_ontology:fixing_cost_class(vaccine_mandate_legitimacy__public_health_primacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Interrupts transmission of communicable disease by raising population immunity: individual vaccination reduces risk to others, and that reduction is non-excludable, so voluntary uptake undersupplies it. The mandate solves the collective-action problem of everyone waiting for someone else's immunity.
% TRANSFER_FUNCTION: Moves decisional authority over the body, and access to schooling, employment, and public space, from unvaccinated individuals to public health agencies; moves injury risk from manufacturers to a publicly administered compensation fund; distributes reduced infection risk to the immunocompromised and the wider population.
% ABSENT_VOICES: Vaccine-injured claimants, dissenting epidemiologists who dispute the transmission externality, and the unvaccinated themselves in the justification process. They would argue that the externality is disease-specific and smaller than stated, and that the costs of the policy fall on people who are not in the room where the schedule is set.
% DISAPPEARANCE_RATIONALE: If the mandate authority vanished overnight, childhood school-entry requirements would lapse, coverage would fall unevenly and cluster geographically, and agencies would lose the jurisdictional basis accumulated across emergencies; manufacturers would face a smaller guaranteed market and injury compensation would fall back on ordinary courts. The immunocompromised would bear the first-order increase in risk.
% FOUNDING_PROBLEM: Epidemic disease imposed mass mortality that no individual could avert through private action; compulsory vaccination for smallpox was the state's instrument for interrupting transmission in populations that could not otherwise be protected.
% FOUNDING_PROBLEM_CORROBORATION: Public health agencies attest the problem is still live. Historians of medicine, independent epidemiologists, and civil-liberties litigants attest that the externality is disease-specific and much weaker for several vaccines on the schedule, and that the authority has expanded beyond the diseases that motivated it. No corroboration comes from the unvaccinated population, which is not consulted.
narrative_ontology:disappearance_verdict(vaccine_mandate_legitimacy__public_health_primacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(vaccine_mandate_legitimacy__public_health_primacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vaccine_mandate_legitimacy__public_health_primacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vaccine_mandate_legitimacy__public_health_primacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vaccine_mandate_legitimacy__public_health_primacy_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vaccine_mandate_legitimacy__public_health_primacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vaccine_mandate_legitimacy__public_health_primacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vaccine_mandate_legitimacy__public_health_primacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.60: the coercion is sustained and covers schooling, employment, and movement, and the administering agency's jurisdiction grows with each use. Suppression 0.78 exceeds it because persistence depends on enforcement (exclusion, fines, license conditions) more than on voluntary acceptance. Theater 0.28: the disease-control function is real, but a rising share of activity is administrative ritual - exemption boards, preparedness posture, and repeated citation of a 1905 smallpox case as though it settled modern questions. Accessibility collapse 0.62: medical exemptions are narrow and adjudicated by the mandating agency, and litigation is slow, so alternatives narrow without disappearing. Resistance 0.55: organized refusal, litigation, and non-compliance are substantial and have not dislodged the authority. Measurements run on one shared grid (0, 6, 12, 18, 24, 30) spanning the deference frame to the post-emergency litigation environment: extractiveness and suppression rise monotonically with emergency-power accumulation (a ratchet, not a cycle), while theater rises more slowly because the functional core remains load-bearing. The claim is not tuned to the metrics: the reading claims legitimacy, and the metrics record what the arrangement does.
 *
 * PERSPECTIVAL GAP:
 *   From the agency seat the arrangement reads as protection: it administers a public good nobody else can administer and overcomes a free-rider problem voluntary uptake cannot solve. From the refuser seat the same structure reads as a condition on living in society, set by a board the refuser did not elect and cannot remove, where the personal benefit is often small (several vaccines reduce severity more than transmission) and the cost is concentrated (job, school, movement). From the immunocompromised seat the compulsion is the only thing standing between them and other people's choices, which is why they side with the agency despite holding no power in it. From the manufacturer seat the arrangement is a stable market with a public injury fund. The engine computes these divergences from power and exit data; nothing here adjudicates which seat is correct.
 *
 * DIRECTIONALITY LOGIC:
 *   public_health_authorities sit near the beneficiary end: they set and enforce the rule and their jurisdiction grows with its use, so the constraint subsidizes them. vaccine_manufacturers also sit near the beneficiary end on market terms, though they are regulated by the same agency that recommends their products for mandatory use. unvaccinated_individuals and healthcare_workers_declining sit near the target end: they pay, and their exits are narrow (exemption) or identity-locked (leave the profession). immunocompromised_patients are beneficiaries with respect to the mandate's protection even though they are powerless and trapped with respect to the risk that motivates it - benefit and exit are different axes and the derivation must not conflate them. Courts sit analytical: they can reshape the constraint but neither collect from nor pay for it.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is disease-specific while the authority is general, which is the classic mandatrophic setup. Classifying the structure as tangled_rope rather than rope keeps the coercion visible and blocks the naturalization of an administrative power as a biological necessity; classifying it as tangled_rope rather than snare keeps the real transmission externality in view for the diseases where it holds (measles, diphtheria) and marks it as weak for those where it does not (tetanus). The residual risk is a zombie authority: a power justified by problems that are partly solved (smallpox eradicated, polio nearly) but that no seat bears the cost of ending, while the agency bears the cost of not ending it. The R5 fields record the dispute rather than resolving it: the status is contested, and the corroboration that the externality has narrowed comes only from outside the beneficiary set.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading (public_health_primacy_reading) of the kernel vaccine_mandate_legitimacy: what would a sibling reading change structurally, and where is the disagreement located?',
    'Compare against the sibling readings bodily_autonomy_primacy_reading and risk_stratification_reading. The disagreement is located at two joints: the externality premise (does unvaccinated status constitute a harm the state may coerce against) and the proportionality threshold (blanket versus actuarial application). A bodily-autonomy reading reverses the beneficiary/victim polarity - the unvaccinated become the sole victims of the mandate and the agency the sole beneficiary - while a risk-stratification reading keeps the externality premise but narrows the coerced set to those above an actuarial threshold.',
    'If the externality premise fails (vaccines do not materially block transmission), this reading collapses toward paternalism and the autonomy reading inherits the victim polarity. If an actuarial threshold proves administrable, the stratification reading dominates without contradicting the primacy premise.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Reading-location of the kernel contest: externality premise versus proportionality threshold.').

omega_variable(
    externality_magnitude_transmission_dependence,
    'Does unvaccinated status impose a material externality on others under the actual transmission characteristics of each vaccine on the schedule?',
    'Per-disease evidence on sterilizing immunity, transmission from vaccinated individuals, waning, and the marginal risk reduction of each dose - strong for measles, weak or absent for tetanus.',
    'If the externality is small, the coercion is better classified as paternalistic extraction than coordination, moving unvaccinated_individuals further toward the target end and weakening the tangled_rope claim toward snare; if large, the coordination component is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(externality_magnitude_transmission_dependence, empirical, 'Whether unvaccinated status is a real externality or a rhetorical cover for compulsion.').

omega_variable(
    authority_accrual_vs_public_capacity,
    'Is the public health bureaucracy''s expanded authority a genuine public capacity or a rent capture?',
    'Audit of emergency-power sunsets, of agency budget and staffing growth per emergency declaration, and of whether powers once gained have ever been returned.',
    'If capture, the beneficiary seat''s directionality sits nearer the beneficiary end and gain_flow names it as capturer, making the structure snare-flavored; if capacity, the extraction is the price of coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(authority_accrual_vs_public_capacity, preference, 'Whether authority accrual is public capacity or institutional rent.').

omega_variable(
    risk_threshold_administrability,
    'Can an actuarial risk threshold be administered precisely enough to satisfy proportionality, or does stratification collapse into the same blanket authority with more steps?',
    'Post-hoc comparison of targeted versus blanket mandate outcomes, plus the realized error rates of exemption adjudication.',
    'Bears on whether risk_stratification_reading is a stable alternative: if not administrable, the primacy reading is the only workable form of the mandate and the proportionality critique loses force.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(risk_threshold_administrability, empirical, 'Administrability of actuarial stratification.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vaccine_mandate_legitimacy__public_health_primacy_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vacc_tr_t0, vaccine_mandate_legitimacy__public_health_primacy_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(vacc_tr_t6, vaccine_mandate_legitimacy__public_health_primacy_reading, theater_ratio, 6, 0.12).
narrative_ontology:measurement(vacc_tr_t12, vaccine_mandate_legitimacy__public_health_primacy_reading, theater_ratio, 12, 0.14).
narrative_ontology:measurement(vacc_tr_t18, vaccine_mandate_legitimacy__public_health_primacy_reading, theater_ratio, 18, 0.17).
narrative_ontology:measurement(vacc_tr_t24, vaccine_mandate_legitimacy__public_health_primacy_reading, theater_ratio, 24, 0.23).
narrative_ontology:measurement(vacc_tr_t30, vaccine_mandate_legitimacy__public_health_primacy_reading, theater_ratio, 30, 0.28).

% Extraction over time
narrative_ontology:measurement(vacc_be_t0, vaccine_mandate_legitimacy__public_health_primacy_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(vacc_be_t6, vaccine_mandate_legitimacy__public_health_primacy_reading, base_extractiveness, 6, 0.38).
narrative_ontology:measurement(vacc_be_t12, vaccine_mandate_legitimacy__public_health_primacy_reading, base_extractiveness, 12, 0.42).
narrative_ontology:measurement(vacc_be_t18, vaccine_mandate_legitimacy__public_health_primacy_reading, base_extractiveness, 18, 0.46).
narrative_ontology:measurement(vacc_be_t24, vaccine_mandate_legitimacy__public_health_primacy_reading, base_extractiveness, 24, 0.56).
narrative_ontology:measurement(vacc_be_t30, vaccine_mandate_legitimacy__public_health_primacy_reading, base_extractiveness, 30, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(vacc_su_t0, vaccine_mandate_legitimacy__public_health_primacy_reading, suppression_requirement, 0, 0.32).
narrative_ontology:measurement(vacc_su_t6, vaccine_mandate_legitimacy__public_health_primacy_reading, suppression_requirement, 6, 0.38).
narrative_ontology:measurement(vacc_su_t12, vaccine_mandate_legitimacy__public_health_primacy_reading, suppression_requirement, 12, 0.44).
narrative_ontology:measurement(vacc_su_t18, vaccine_mandate_legitimacy__public_health_primacy_reading, suppression_requirement, 18, 0.5).
narrative_ontology:measurement(vacc_su_t24, vaccine_mandate_legitimacy__public_health_primacy_reading, suppression_requirement, 24, 0.7).
narrative_ontology:measurement(vacc_su_t30, vaccine_mandate_legitimacy__public_health_primacy_reading, suppression_requirement, 30, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vaccine_mandate_legitimacy__public_health_primacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(vaccine_mandate_legitimacy__public_health_primacy_reading, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading).
narrative_ontology:affects_constraint(vaccine_mandate_legitimacy__public_health_primacy_reading, vaccine_mandate_legitimacy__risk_stratification_reading).

% DUAL FORMULATION NOTE:
% The kernel vaccine_mandate_legitimacy decomposes into three readings because the label covers structurally distinct claims: whether the state may coerce for collective harm (primacy versus autonomy) and at what threshold (stratification). Each reading is authored as its own epsilon-invariant constraint with its own beneficiary/victim polarity; they are linked, not averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
