% ============================================================================
% CONSTRAINT STORY: substance_control_legitimacy__harm_reduction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_substance_control_legitimacy__harm_reduction_reading, []).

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
 *   constraint_id: substance_control_legitimacy__harm_reduction_reading
 *   human_readable: Harm Reduction Substance Control Regime
 *   domain: public_health/criminal_justice/political_economy
 *
 * SUMMARY:
 *   A standing arrangement in which the state treats substance use as a
 *   health condition: it licenses opioid treatment programs, authorizes
 *   agonist medications and naloxone, funds syringe services, and routes
 *   people who use drugs through courts and clinics rather than primarily
 *   through prisons. The arrangement is presented as harm minimization. In
 *   operation it is a dual structure that delivers genuine medical goods and
 *   simultaneously supervises, rations, and mandates the people who receive
 *   them, while criminal supply prohibition remains in place so that an
 *   unregulated market persists alongside the clinical channel. The interval
 *   spans roughly three decades of the medicalization era. Metrics are
 *   authored as descriptively true of the arrangement's operation,
 *   independent of the claimed type.
 *
 * KEY AGENTS:
 *   - public_health_authorities: agenda setter and institutional beneficiary (institutional/constrained) â administers the medicalized regime; legitimacy depends on the health framing
 *   - licensed_opioid_treatment_programs: organized beneficiary (organized/constrained) â holds the dispensing monopoly and receives mandate-routed patients
 *   - agonist_medication_manufacturers: powerful beneficiary (powerful/mobile) â sells into the regulated market the regime creates
 *   - harm_reduction_service_providers: moderate beneficiary and street-level agenda setter (moderate/constrained) â delivers services on grant cycles
 *   - people_who_use_drugs_under_mandate: primary target (powerless/trapped) â bears mandate-driven treatment and legal leverage
 *   - opioid_use_disorder_patients: target and recipient (powerless/constrained) â bears clinic conditions in exchange for medication access
 *   - unregulated_supply_chains: beneficiary of retained prohibition (moderate/mobile) â captures the scarcity premium
 *   - police_and_court_systems: agenda setter (institutional/constrained) â enforces residual criminal law and administers diversion
 *   - criminalized_communities: target (powerless/trapped) â bears concentrated enforcement and family separation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(substance_control_legitimacy__harm_reduction_reading, 0.42).
domain_priors:suppression_score(substance_control_legitimacy__harm_reduction_reading, 0.52).
domain_priors:theater_ratio(substance_control_legitimacy__harm_reduction_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(substance_control_legitimacy__harm_reduction_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(substance_control_legitimacy__harm_reduction_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(substance_control_legitimacy__harm_reduction_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(substance_control_legitimacy__harm_reduction_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(substance_control_legitimacy__harm_reduction_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(substance_control_legitimacy__harm_reduction_reading, tangled_rope).
narrative_ontology:human_readable(substance_control_legitimacy__harm_reduction_reading, "Harm Reduction Substance Control Regime").
narrative_ontology:topic_domain(substance_control_legitimacy__harm_reduction_reading, "public_health/criminal_justice/political_economy").

domain_priors:requires_active_enforcement(substance_control_legitimacy__harm_reduction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(substance_control_legitimacy__harm_reduction_reading, 'fb067673-db2d-492d-85a1-aa0aa9562af1').
narrative_ontology:cs_kernel_codification('fb067673-db2d-492d-85a1-aa0aa9562af1', formalized).
narrative_ontology:cs_authority_grounding('fb067673-db2d-492d-85a1-aa0aa9562af1', expertise).
narrative_ontology:cs_interpretation_layer_present('fb067673-db2d-492d-85a1-aa0aa9562af1').
narrative_ontology:cs_reading_relation('fb067673-db2d-492d-85a1-aa0aa9562af1', substance_control_legitimacy__prohibition_reading, coexists_with).
narrative_ontology:cs_reading_relation('fb067673-db2d-492d-85a1-aa0aa9562af1', substance_control_legitimacy__legalization_reading, influences).
narrative_ontology:cs_axiom('fb067673-db2d-492d-85a1-aa0aa9562af1', foundational, harm_minimization_grounds_state_authority).
narrative_ontology:cs_axiom_status(harm_minimization_grounds_state_authority, holdable).
narrative_ontology:cs_axiom_grounding('fb067673-db2d-492d-85a1-aa0aa9562af1', harm_minimization_grounds_state_authority, instrumental).
narrative_ontology:cs_axiom('fb067673-db2d-492d-85a1-aa0aa9562af1', secondary, opioid_agonist_medication_is_standard_care).
narrative_ontology:cs_axiom_status(opioid_agonist_medication_is_standard_care, holdable).
narrative_ontology:cs_axiom_grounding('fb067673-db2d-492d-85a1-aa0aa9562af1', opioid_agonist_medication_is_standard_care, empirically_contingent).
narrative_ontology:cs_axiom('fb067673-db2d-492d-85a1-aa0aa9562af1', secondary, care_not_contingent_on_abstinence).
narrative_ontology:cs_axiom_status(care_not_contingent_on_abstinence, overridden).
narrative_ontology:cs_axiom_grounding('fb067673-db2d-492d-85a1-aa0aa9562af1', care_not_contingent_on_abstinence, empirically_contingent).
narrative_ontology:cs_reference_frame('fb067673-db2d-492d-85a1-aa0aa9562af1', health_centered_state_authority).
narrative_ontology:cs_drift_state('fb067673-db2d-492d-85a1-aa0aa9562af1', contemporary_fentanyl_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('fb067673-db2d-492d-85a1-aa0aa9562af1', '').
narrative_ontology:cs_kernel_id(substance_control_legitimacy__harm_reduction_reading, substance_control_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(substance_control_legitimacy__harm_reduction_reading, public_health_authorities).
narrative_ontology:constraint_beneficiary(substance_control_legitimacy__harm_reduction_reading, licensed_opioid_treatment_programs).
narrative_ontology:constraint_beneficiary(substance_control_legitimacy__harm_reduction_reading, agonist_medication_manufacturers).
narrative_ontology:constraint_beneficiary(substance_control_legitimacy__harm_reduction_reading, harm_reduction_service_providers).
narrative_ontology:constraint_beneficiary(substance_control_legitimacy__harm_reduction_reading, unregulated_supply_chains).
narrative_ontology:constraint_victim(substance_control_legitimacy__harm_reduction_reading, people_who_use_drugs_under_mandate).
narrative_ontology:constraint_victim(substance_control_legitimacy__harm_reduction_reading, opioid_use_disorder_patients).
narrative_ontology:constraint_victim(substance_control_legitimacy__harm_reduction_reading, criminalized_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(substance_control_legitimacy__harm_reduction_reading, people_who_use_drugs_under_mandate).
narrative_ontology:constraint_beneficiary(substance_control_legitimacy__harm_reduction_reading, opioid_use_disorder_patients).
narrative_ontology:constraint_vindicates(substance_control_legitimacy__harm_reduction_reading, harm_minimization_principle).
narrative_ontology:constraint_vindicates(substance_control_legitimacy__harm_reduction_reading, medication_first_treatment_standard).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the medicalized regime: they license opioid treatment programs, fund naloxone and syringe services, set prescribing rules for buprenorphine and methadone, and publish the official overdose statistics. Their budget and institutional standing rest on the framing that substance use is a health condition they are competent to manage, and their authority to regulate controlled substances depends on that framing continuing to hold.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__harm_reduction_reading, public_health_authorities, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(substance_control_legitimacy__harm_reduction_reading, public_health_authorities, beneficiary).

% Hold the legal monopoly on dispensing methadone and supervised buprenorphine, reimbursed per patient per dose, with daily-supervision requirements that generate recurring visits. Court, probation, and child-welfare mandates route a steady flow of patients to them. Their revenue depends on the continuation of both the medicalization and the mandate structure, and they are regulated by the same authority that channels the patients.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__harm_reduction_reading, licensed_opioid_treatment_programs, beneficiary,
    organized, biographical, constrained, national).

% Sell buprenorphine formulations, methadone, and naloxone into a market whose shape is set by scheduling rules and public purchasing. Their margins depend on the legal line between medical and non-medical supply that the medicalized regime maintains. They move capital and production easily and are routinely seated as expert stakeholders in the policy process.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__harm_reduction_reading, agonist_medication_manufacturers, beneficiary,
    powerful, generational, mobile, global).

% Run syringe exchange, naloxone distribution, drug checking, and outreach on grant cycles and municipal contracts. They deliver services people actually use and depend on the public-health framing for funding and legal cover. Their staff often include peer workers with lived experience, whose authority is advisory rather than decision-making.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__harm_reduction_reading, harm_reduction_service_providers, beneficiary,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(substance_control_legitimacy__harm_reduction_reading, harm_reduction_service_providers, agenda_setter).

% Participants in drug court, civil commitment, or child-welfare-driven treatment. They receive medication and sometimes lifesaving care, but attendance, urinalysis, medication choice, and custody of their children are controlled by court and clinic staff. A failed test or missed dose can mean jail, loss of take-home privileges, or termination of parental rights, and they cannot opt out without legal consequences.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__harm_reduction_reading, people_who_use_drugs_under_mandate, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(substance_control_legitimacy__harm_reduction_reading, people_who_use_drugs_under_mandate, beneficiary).

% Seek medication voluntarily but must attend clinics, accept counseling mandates, submit to urine testing, and often pay out of pocket or fight restricted insurance. Take-home doses are rationed by compliance history. They benefit from the medication, yet the terms of access are set by others, and disclosure carries employment, housing, and custody risk.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__harm_reduction_reading, opioid_use_disorder_patients, payer,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(substance_control_legitimacy__harm_reduction_reading, opioid_use_disorder_patients, beneficiary).

% Supply the illicit market that persists because legal supply for non-medical use does not exist. Their margins are protected by the same scheduling regime that creates the demand they serve, and the adulteration that drives the overdose toll is what makes the clinical channel necessary. They carry real enforcement risk while capturing the scarcity premium the medicalized regime leaves in place.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__harm_reduction_reading, unregulated_supply_chains, beneficiary,
    moderate, immediate, mobile, regional).

% Enforce the residual criminal law on possession, distribution, and diversion, and run the drug courts that convert penalties into treatment mandates. They hold discretion over who is diverted and who is incarcerated. Their workload and institutional mandate depend on the illegal market continuing and on the treatment system's capacity to absorb the people they refer.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__harm_reduction_reading, police_and_court_systems, agenda_setter,
    institutional, generational, constrained, national).

% Neighborhoods where policing, arrest, and child-welfare intervention concentrate, disproportionately Black, Latino, and poor. They bear the enforcement residue even under the medicalized reading, including surveillance and family separation, and they tend to receive harm reduction services later and thinner than wealthier areas. Their members are underrepresented among the clinicians and administrators who set policy.
narrative_ontology:constraint_stakeholder(substance_control_legitimacy__harm_reduction_reading, criminalized_communities, payer,
    powerless, generational, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(substance_control_legitimacy__harm_reduction_reading, licensed_opioid_treatment_programs).
narrative_ontology:fixing_cost_class(substance_control_legitimacy__harm_reduction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a legal, medically supervised channel for controlled substances (agonist therapy, naloxone, sterile supplies), a single trusted source of pharmaceutical-grade product for people who would otherwise rely on an unregulated market, and a public health surveillance apparatus that tracks overdose and disease transmission.
% TRANSFER_FUNCTION: Moves public funds and legal authority to licensed treatment programs, pharmaceutical manufacturers, harm reduction providers, and public health agencies; moves liberty, bodily autonomy, and access to medication from people who use drugs into the supervision of courts and clinics; and leaves a scarcity premium flowing to unregulated suppliers.
% ABSENT_VOICES: People who use drugs with no contact with services, especially those who distrust medical institutions; families who lost members to clinic discharge or mandate failure; residents of criminalized neighborhoods who object to the expansion of a carceral-medical apparatus; and users who want legal supply rather than treatment access. They sit outside the policy table. Peer workers with lived experience hold advisory rather than decision-making roles, and advocacy coalitions speak for them without a mandate.
% DISAPPEARANCE_RATIONALE: If the medicalized regime vanished overnight, naloxone distribution and agonist therapy would stop, overdose deaths would spike within weeks, the unregulated market would expand to fill demand, and the clinical workforce and funding streams would reallocate. The arrangement is institutional, not a natural fact, and real dependencies are organized around it.
% FOUNDING_PROBLEM: The late-twentieth-century overdose, HIV, and hepatitis C crises produced by injecting drug use under a criminalization regime that drove users away from care. The founding claim was that treating substance use as a health condition reduces death and disease more effectively than punishment does.
% FOUNDING_PROBLEM_CORROBORATION: Corroborated from outside the benefiting parties by epidemiological surveillance (overdose death counts, HIV and HCV incidence among people who inject drugs), by the clinical trial evidence base showing reduced mortality with agonist therapy, and by independent harm reduction evaluations. Whether the arrangement is solving the problem is contested by critics who note that overdose deaths have risen during the medicalization era and attribute that to supply policy rather than to the reading's provisions. Treatment providers and manufacturers are benefiting parties, so their attestation that the problem is still live is discounted.
narrative_ontology:disappearance_verdict(substance_control_legitimacy__harm_reduction_reading, world_rearranges).
narrative_ontology:founding_problem_status(substance_control_legitimacy__harm_reduction_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(substance_control_legitimacy__harm_reduction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(substance_control_legitimacy__harm_reduction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(substance_control_legitimacy__harm_reduction_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(substance_control_legitimacy__harm_reduction_reading_tests).
:- end_tests(substance_control_legitimacy__harm_reduction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42). The extraction is real but bounded: what users transfer is compliance, surveillance, and restricted autonomy rather than a cash rent to a single captor, and public funds flow to providers, manufacturers, and agencies. It is not near zero because mandated treatment and clinic conditions are coercive; it is not near one because the medication and overdose reversal are genuinely valuable to the people receiving them. Suppression (0.52) is coercion that persists through court leverage, civil commitment, child-welfare involvement, take-home rationing, urine testing, and residual criminal penalties on possession and supply; it is lower than a prohibition regime's because the medical pathway is decriminalized, and higher than a pure clinical service's because medication access is conditional on compliance. Theater (0.38) is moderate: public messaging that use is not criminalized coexists with arrest, and patient-centered care coexists with daily supervised dosing, but the core services are functional rather than performative. Accessibility collapse (0.45): non-medical use, unregulated supply, and treatment refusal remain available but are penalized or pathologized, and legal supply alternatives are closed by scheduling. Resistance (0.40): non-compliance and continued illicit use, clinician advocacy for less restrictive prescribing, objections from criminalized communities, and political factions pressing for more enforcement. The measurement grid is shared: time points 0, 10, 20, and 30 are authored for all three tracked metrics, so no metric is sampled on a different grid and no end-state value is substituted into an earlier row. The trajectory is not monotone: suppression falls as medicalization expands, then rises in the fentanyl era, while extractiveness climbs steadily as clinical infrastructure and mandates grow.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seats (public health authorities, police and courts) the arrangement is a coordinated clinical-legal system that reduces death and disorder and that would be irresponsible to dismantle. From the clinic seat it is a regulated care service operating under difficult rules with non-compliant patients. From the mandated user's seat the same structure is a supervised exchange in which compliance is the condition of liberty, of medication, and of custody of one's children. The clinic experiences itself as the provider of the only legal supply; the patient experiences the clinic as the gatekeeper of that supply. The engine computes this divergence from the structural data rather than from the claim.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiaries (public_health_authorities, licensed_opioid_treatment_programs, agonist_medication_manufacturers, harm_reduction_service_providers, unregulated_supply_chains) sit toward the beneficiary end: each collects something from the arrangement's continuation and none bears its costs. The declared victims (people_who_use_drugs_under_mandate, opioid_use_disorder_patients, criminalized_communities) sit toward the target end: they pay the transfer, and their exits are trapped or constrained. Within the target set the mandated users should derive the highest d because their exit is legally blocked, with voluntary patients lower because they can in principle leave, though at the price of losing medication, and criminalized communities highest in exposure but lowest in individual remedy. The beneficiary set is not homogeneous: harm reduction providers and unregulated suppliers both carry operational risk (grant dependence, enforcement exposure), so the structural derivation may understate their d. No directionality override is authored because overrides are keyed by power atom, and the same atom (moderate) covers both the harm reduction providers and the suppliers, whose exposures differ in kind. An override would misstate one to correct the other.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (overdose death and disease from unregulated use under criminalization) is live, so this is not a dead mandate kept alive by inertia. The classification risk runs in both directions: reading the arrangement as pure coordination because naloxone saves lives, or as pure extraction because mandates coerce. The structural data show both at once. The medication, naloxone, and disease-prevention components are the coordination layer. The mandate-driven patient flow, the dispensing monopoly, and the residual criminalization are the extractive layer, and they are held in place by active enforcement rather than by participant preference. Because the gain lands on a named seat rather than diffusing, and because removing the arrangement wholesale would cost lives, the extractive layer is stabilized by the coordinating layer's genuine value.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_coercion_locus,
    'This constraint is the harm_reduction_reading of the substance_control_legitimacy kernel. Where exactly does it locate coercion relative to the prohibition_reading and the legalization_reading?',
    'Structural comparison across the three readings'' constraint stories: inventory the coercive instruments each reading authorizes (criminal penalty, civil commitment, treatment mandate, licensing restriction) and the exit options each assigns to people who use drugs.',
    'If this reading''s coercion inventory converges with the prohibition reading''s, with mandates functioning as penalties, then the reading''s distinguishing premise is largely nominal and its extractiveness should rise toward the prohibition reading''s. If it converges with the legalization reading''s, extractiveness should fall.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_coercion_locus, conceptual, 'Where this reading sits on the coercion axis between its sibling readings.').

omega_variable(
    medicalization_vs_relabeled_coercion,
    'Are treatment mandates and civil commitment care, or coerced control administered through clinical authority?',
    'Compare outcomes and liberties for mandated versus voluntary patients: retention, overdose mortality, and legal measures of voluntariness, plus whether refusing medication yields jail or custody loss.',
    'If mandates are coercive control, effective extractiveness and suppression are higher than the medicalized framing implies. If they are care that would be chosen anyway, the measured extraction is mostly the cost of coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(medicalization_vs_relabeled_coercion, empirical, 'Whether clinical mandates are care or coercion in medical dress.').

omega_variable(
    black_market_persistence_cause,
    'Does the persistent unregulated market survive because of the supply prohibition this reading retains, or would it survive even under regulated legal supply?',
    'Jurisdictional comparison of supply regimes on price, adulteration, and overdose outcomes, combined with drug-checking data on substitution patterns.',
    'If prohibition sustains the market, the black market''s profits are a structural product of this reading''s supply stance and belong in its extraction count. If not, the market''s persistence is independent of the constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(black_market_persistence_cause, empirical, 'Whether retained supply prohibition causes the black market this reading leaves standing.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(substance_control_legitimacy__harm_reduction_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(subs_tr_t0, substance_control_legitimacy__harm_reduction_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(subs_tr_t10, substance_control_legitimacy__harm_reduction_reading, theater_ratio, 10, 0.28).
narrative_ontology:measurement(subs_tr_t20, substance_control_legitimacy__harm_reduction_reading, theater_ratio, 20, 0.34).
narrative_ontology:measurement(subs_tr_t30, substance_control_legitimacy__harm_reduction_reading, theater_ratio, 30, 0.38).

% Extraction over time
narrative_ontology:measurement(subs_be_t0, substance_control_legitimacy__harm_reduction_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(subs_be_t10, substance_control_legitimacy__harm_reduction_reading, base_extractiveness, 10, 0.36).
narrative_ontology:measurement(subs_be_t20, substance_control_legitimacy__harm_reduction_reading, base_extractiveness, 20, 0.41).
narrative_ontology:measurement(subs_be_t30, substance_control_legitimacy__harm_reduction_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(subs_su_t0, substance_control_legitimacy__harm_reduction_reading, suppression_requirement, 0, 0.62).
narrative_ontology:measurement(subs_su_t10, substance_control_legitimacy__harm_reduction_reading, suppression_requirement, 10, 0.48).
narrative_ontology:measurement(subs_su_t20, substance_control_legitimacy__harm_reduction_reading, suppression_requirement, 20, 0.5).
narrative_ontology:measurement(subs_su_t30, substance_control_legitimacy__harm_reduction_reading, suppression_requirement, 30, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(substance_control_legitimacy__harm_reduction_reading, resource_allocation).
narrative_ontology:affects_constraint(substance_control_legitimacy__harm_reduction_reading, substance_control_legitimacy__prohibition_reading).
narrative_ontology:affects_constraint(substance_control_legitimacy__harm_reduction_reading, substance_control_legitimacy__legalization_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the substance_control_legitimacy kernel. The three readings share a referent (state authority over substance use) and differ in grounding and instrument, so each is authored as its own constraint with its own extractiveness, stakeholders, and beneficiary structure. This reading is the medicalized middle path: it retains state control while relocating coercion from the criminal to the clinical register, which is why its victim set is defined by mandate rather than arrest and its beneficiary set includes both public health institutions and treatment providers.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
