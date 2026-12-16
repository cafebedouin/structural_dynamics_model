% ============================================================================
% CONSTRAINT STORY: vaccine_mandate_balance__bodily_autonomy_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vaccine_mandate_balance__bodily_autonomy_primary, []).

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
 *   constraint_id: vaccine_mandate_balance__bodily_autonomy_primary
 *   human_readable: Compulsory Medical Intervention Mandate (Bodily Autonomy Reading)
 *   domain: public_health_ethics/constitutional_law/political_philosophy
 *
 * SUMMARY:
 *   This story is the bodily_autonomy_primary reading of the
 *   vaccine_mandate_balance kernel: individual consent is inviolable, and the
 *   state may not compel medical intervention regardless of collective
 *   benefit. The standing arrangement under contest is the legal mandate
 *   apparatus that conditions schooling, employment, and in some periods
 *   movement on vaccination. Following the epsilon-invariance rule, the
 *   referent for extractiveness is that standing arrangement as this reading
 *   sees it, not the voluntary regime the reading would put in its place.
 *   Sibling readings are public_health_primary (collective protection
 *   supersedes consent when voluntary compliance fails to protect vulnerable
 *   people from lethal exposure) and proportionality_reading (mandates
 *   permissible only when severity, transmission risk, and vaccine safety
 *   meet strict thresholds, with robust exemptions). The readings share one
 *   referent but not one epsilon: this reading counts the coerced as the
 *   harmed set and registers high extraction from the compulsion mechanisms;
 *   public_health_primary counts the exposed as the harmed set and would
 *   register extraction near the coordination floor; proportionality_reading
 *   makes extraction conditional on the threshold findings. The
 *   immunocompromised-exposed are deliberately NOT in this reading's harmed
 *   set: risk acceptance is treated as inherent to liberty, so exposure is a
 *   shared condition of free association rather than an imposition that
 *   grounds coercion.
 *
 * KEY AGENTS:
 *   - state_public_health_authorities: agenda setter and beneficiary (institutional/constrained) â sets and enforces the requirement
 *   - mandated_institutional_employers: secondary agenda setter (organized/constrained) â translates the requirement into conditions of work and schooling
 *   - vaccine_manufacturers: beneficiary (powerful/mobile) â receives mandated demand without administering the rule
 *   - immunocompromised_high_risk: beneficiary, not harmed party under this reading (moderate/constrained) â protected by others' immunity, powerless over the rule's design
 *   - unvaccinated_coerced_individuals: primary target (powerless/constrained) â bears the material penalties of refusal
 *   - children_subject_to_school_mandates: secondary target (powerless/trapped) â no standing, no exit from schooling
 *   - medical_contraindication_patients: excluded (powerless/constrained) â depends on exemption processes they do not shape
 *   - constitutional_courts: analytical observer (institutional/analytical) â adjudicates the requirement's limits
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vaccine_mandate_balance__bodily_autonomy_primary, 0.8).
domain_priors:suppression_score(vaccine_mandate_balance__bodily_autonomy_primary, 0.78).
domain_priors:theater_ratio(vaccine_mandate_balance__bodily_autonomy_primary, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vaccine_mandate_balance__bodily_autonomy_primary, extractiveness, 0.8).
narrative_ontology:constraint_metric(vaccine_mandate_balance__bodily_autonomy_primary, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(vaccine_mandate_balance__bodily_autonomy_primary, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vaccine_mandate_balance__bodily_autonomy_primary, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(vaccine_mandate_balance__bodily_autonomy_primary, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vaccine_mandate_balance__bodily_autonomy_primary, tangled_rope).
narrative_ontology:human_readable(vaccine_mandate_balance__bodily_autonomy_primary, "Compulsory Medical Intervention Mandate (Bodily Autonomy Reading)").
narrative_ontology:topic_domain(vaccine_mandate_balance__bodily_autonomy_primary, "public_health_ethics/constitutional_law/political_philosophy").

domain_priors:requires_active_enforcement(vaccine_mandate_balance__bodily_autonomy_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vaccine_mandate_balance__bodily_autonomy_primary, 'e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e').
narrative_ontology:cs_kernel_codification('e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e', formalized).
narrative_ontology:cs_authority_grounding('e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e', lineage).
narrative_ontology:cs_interpretation_layer_present('e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e').
narrative_ontology:cs_reading_relation('e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e', vaccine_mandate_balance__public_health_primary, forecloses).
narrative_ontology:cs_reading_relation('e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e', vaccine_mandate_balance__proportionality_reading, influences).
narrative_ontology:cs_axiom('e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e', foundational, informed_consent_is_precondition).
narrative_ontology:cs_axiom_status(informed_consent_is_precondition, holdable).
narrative_ontology:cs_axiom_grounding('e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e', informed_consent_is_precondition, deontological).
narrative_ontology:cs_axiom('e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e', foundational, collective_benefit_insufficient_for_compulsion).
narrative_ontology:cs_axiom_status(collective_benefit_insufficient_for_compulsion, holdable).
narrative_ontology:cs_axiom_grounding('e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e', collective_benefit_insufficient_for_compulsion, deontological).
narrative_ontology:cs_axiom('e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e', secondary, exposure_risk_not_actionable_harm).
narrative_ontology:cs_axiom_status(exposure_risk_not_actionable_harm, holdable).
narrative_ontology:cs_axiom_grounding('e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e', exposure_risk_not_actionable_harm, deontological).
narrative_ontology:cs_reference_frame('e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e', informed_consent_precondition).
narrative_ontology:cs_drift_state('e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e', post_emergency_mandate_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e5d9ba3f-5a13-436b-af2d-5b3a65e7dd2e', '').
narrative_ontology:cs_kernel_id(vaccine_mandate_balance__bodily_autonomy_primary, vaccine_mandate_balance).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vaccine_mandate_balance__bodily_autonomy_primary, state_public_health_authorities).
narrative_ontology:constraint_beneficiary(vaccine_mandate_balance__bodily_autonomy_primary, vaccine_manufacturers).
narrative_ontology:constraint_beneficiary(vaccine_mandate_balance__bodily_autonomy_primary, immunocompromised_high_risk).
narrative_ontology:constraint_victim(vaccine_mandate_balance__bodily_autonomy_primary, unvaccinated_coerced_individuals).
narrative_ontology:constraint_victim(vaccine_mandate_balance__bodily_autonomy_primary, children_subject_to_school_mandates).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and enforces vaccination requirements as conditions of schooling, employment, and in some periods movement. Justifies the requirement by outbreak control and protection of the vulnerable. Receives compliance, purchasing authority, and expanded jurisdiction; answers to legislatures and courts.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__bodily_autonomy_primary, state_public_health_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Hospitals, school districts, and large employers translate state requirements into conditions of attendance or employment. They administer exemption requests they did not design, bear the staffing and liability consequences, and are themselves subject to the state's rules.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__bodily_autonomy_primary, mandated_institutional_employers, agenda_setter,
    organized, biographical, constrained, national).

% Supply the products that mandated demand purchases. They benefit commercially from a stable, predictable market and from liability protections, without administering the requirement. They can move investment between jurisdictions and do not answer for the compulsion their products carry.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__bodily_autonomy_primary, vaccine_manufacturers, beneficiary,
    powerful, biographical, mobile, global).

% Depend on population immunity they cannot generate themselves, and benefit when transmission is reduced. Under this reading, others' refusal does not wrong them: accepting infection risk is part of living freely among people, so their vulnerability does not supply the warrant for coercing anyone. They have little influence over how the requirement is designed.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__bodily_autonomy_primary, immunocompromised_high_risk, beneficiary,
    moderate, biographical, constrained, national).

% Adults who decline vaccination on grounds of bodily integrity, religious commitment, or medical history. They keep the legal right to refuse and lose schooling access, employment, and in some periods movement as a result. Exemption decisions are made by the same authorities that set the requirement, and their refusal is recorded as a risk factor.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__bodily_autonomy_primary, unvaccinated_coerced_individuals, payer,
    powerless, biographical, constrained, national).

% Depend on adults and school systems for access. Decisions about their bodies are made by parents or guardians and can be overridden by the state. They cannot refuse on their own account and cannot leave the schooling system without exclusion.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__bodily_autonomy_primary, children_subject_to_school_mandates, payer,
    powerless, biographical, trapped, local).

% Have documented contraindications and depend on exemption processes to avoid the requirement. Those processes are slow, discretionary, and rarely include them in the deliberation that defines the exemption categories. They would object to being counted as served by a requirement they cannot safely satisfy.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__bodily_autonomy_primary, medical_contraindication_patients, excluded,
    powerless, biographical, constrained, national).

% Adjudicate challenges to the requirement under constitutional and statutory law. They weigh bodily integrity against state authority, receive evidence from all parties, and can narrow or sustain the requirement. They do not administer it.
narrative_ontology:constraint_stakeholder(vaccine_mandate_balance__bodily_autonomy_primary, constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vaccine_mandate_balance__bodily_autonomy_primary, state_public_health_authorities).
narrative_ontology:fixing_cost_class(vaccine_mandate_balance__bodily_autonomy_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Raises population immunity against a transmissible pathogen, reducing severe outcomes in people who cannot mount their own protection; solves a collective-action problem in which individually rational non-uptake underprovides a population-level good.
% TRANSFER_FUNCTION: Moves decisional authority over medical intervention from individuals to state and institutional authorities, and moves the material costs of refusal (employment, schooling, movement) onto the people who refuse; also directs public and private purchasing to vaccine manufacturers.
% ABSENT_VOICES: People with contraindications, people without access to the mandated product, and children subject to decisions made for them are weakly represented in the deliberation that sets mandates; the unvaccinated whose refusal is grounded in bodily integrity appear as defendants and statistics rather than as participants. They would argue that a requirement enforced through livelihood and schooling is compulsion whatever it is called.
% DISAPPEARANCE_RATIONALE: If the requirement vanished overnight, school, hospital, and employer policies would re-open within weeks, exemption bureaucracies would dissolve, and vaccine purchasing would shift toward voluntary demand; public-health authorities would lose a primary enforcement lever and the immunization schedule would depend on persuasion alone. The rearrangement is institutional more than epidemiological.
% FOUNDING_PROBLEM: Prevent transmission of a severe pathogen to people who cannot protect themselves, at a point when voluntary uptake leaves population immunity below the level required to interrupt outbreaks.
% FOUNDING_PROBLEM_CORROBORATION: State public-health authorities and epidemiological models attest the problem is live for seasonal and novel outbreaks. Constitutional courts, civil-liberties organizations, and independent ethicists outside the benefiting set attest that improved treatment, prior immunity, strain evolution, and the availability of less restrictive measures have changed the problem the requirement was built for, leaving the compulsion machinery in place as the emergency warrant has weakened.
narrative_ontology:disappearance_verdict(vaccine_mandate_balance__bodily_autonomy_primary, world_rearranges).
narrative_ontology:founding_problem_status(vaccine_mandate_balance__bodily_autonomy_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vaccine_mandate_balance__bodily_autonomy_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vaccine_mandate_balance__bodily_autonomy_primary, 'none', 1).
narrative_ontology:epsilon_provenance(vaccine_mandate_balance__bodily_autonomy_primary, 0.8, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vaccine_mandate_balance__bodily_autonomy_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vaccine_mandate_balance__bodily_autonomy_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vaccine_mandate_balance__bodily_autonomy_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for the standing mandate arrangement as this reading sees it. Extractiveness is high (0.80) because the requirement reaches the body itself and attaches material penalties to refusal; nothing is taken in exchange that the refusing person asked for. Suppression is high (0.78) because enforcement runs through institutions people cannot avoid (schools, employers, hospitals) and exemption is granted by the same authority that imposes the rule; the suppression series tracks the enforcement machinery maturing from emergency orders into standing administrative practice. Theater is moderate (0.30): safety review and consultation do real work, but the exemption process and the language of voluntary consent carry a growing share of the enforcement burden. Accessibility collapse (0.60) is moderate rather than total: a person can refuse and accept exclusion, litigate, or move, but each alternative costs schooling, livelihood, or care. Resistance (0.62) is substantial and organized. The claimed type is tangled_rope: the arrangement genuinely coordinates protection of people who cannot protect themselves, and it genuinely extracts from the people it compels. The claim is authored independently of the metrics; if the extraction reading is right the engine will find it, and if the coordination reading is right it will find that instead. The leveled coercion grid is authored because compulsion in this domain is level-resolved: the individual faces the sharpest direct pressure, the organizational seats administer it, the unvaccinated as a class face coordinated exclusion, and the structural level carries the legal authority that makes the rest operate.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge structurally. The state authority sets the rule and collects compliance; from that seat the arrangement looks like ordinary public administration. A person who declines stands inside the same rule as its object, with exemption decisions made by the authority that imposed the requirement; from that seat the arrangement is a condition on livelihood and schooling. The immunocompromised beneficiary receives protection and has no power over the rule's design. The manufacturer receives revenue and can leave. The courts see the whole structure but only in the adversarial shape the parties bring. The engine computes each seat's type from power, exit, and directionality rather than from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where the arrangement's operation flows to an agent: the state (compliance and jurisdiction), manufacturers (mandated demand), and the immunocompromised (protection). Each derives toward the beneficiary end, with manufacturers lowest because they are mobile and do not administer the rule. The coerced are the target set: constrained exit for adults (refuse and lose access), trapped for children (no standing and no exit from schooling). Both derive near the target end. The immunocompromised are beneficiaries without being extractors, so no override is needed to move them; the derivation from beneficiary status alone is correct under this reading, which is precisely why the reading refuses to treat exposure as a claim. No overrides are authored because the beneficiary/harmed declarations already carry the true structural relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested rather than dead: the pathogen still circulates, but treatment, prior immunity, strain evolution, and less restrictive alternatives have changed what the requirement is doing. Classifying the arrangement as tangled_rope prevents two errors. Treating it as pure coordination would hide the compulsion of people whose refusal costs them schooling and work. Treating it as pure extraction would hide the real protection delivered to people who cannot mount their own immunity. The R5 mismatch check reads only the pair (founding_problem_status, disappearance_verdict): contested plus world_rearranges will not fire a zombie flag, but the drift state records the unacknowledged gap between the consent reference frame and current practice.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'This constraint is one reading of the vaccine_mandate_balance kernel: does the standing mandate arrangement warrant compulsion when collective protection is at stake, and where exactly does the disagreement with the public_health_primary and proportionality_reading siblings lie?',
    'Compare the sibling readings side by side: the same standing arrangement is re-read with a different referent for the harmed set (the coerced versus the exposed) and a different epsilon. Resolution is by which reading''s structural account survives constitutional and ethical scrutiny, not by a single measurement.',
    'If the public_health_primary reading is adopted, the unvaccinated-exposed rather than the unvaccinated-coerced populate the harmed set and extractiveness falls toward the coordination floor; if the proportionality_reading is adopted, extractiveness is conditional on disease severity and product safety and the mandate''s extraction is capped by a least-restrictive-means test. This story authors 0.80 for the standing arrangement as the bodily-autonomy reading sees it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Kernel contest: which reading of the mandate arrangement fixes the harmed set and the extraction value.').

omega_variable(
    coercion_threshold_definition,
    'What counts as compulsion: a fine, exclusion from schooling or employment, or physical administration? Is a mandate voluntary when refusal is legally permitted but materially punished?',
    'Legal analysis of the penalty structure plus empirical study of uptake attributable to each mechanism (fine, exclusion, requirement-with-exemption).',
    'If exclusion from livelihood is compulsion, the whole mandate apparatus falls under the coercion analysis and the authored extraction stands; if only physical administration is compulsion, most mandates are non-coercive and extraction collapses toward the coordination floor.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_threshold_definition, conceptual, 'Whether material penalties count as compulsion.').

omega_variable(
    risk_acceptance_vs_exposure_duty,
    'Does accepting the risk of infection belong to liberty, so that the exposed are not wronged by the unvaccinated, or does avoidable exposure create a duty that grounds coercion?',
    'Normative analysis of the difference between imposing risk and imposing harm, plus legal comparison across jurisdictions that treat bodily integrity as absolute versus defeasible.',
    'If exposure creates a duty, the immunocompromised-exposed enter the harmed set and the public_health_primary reading gains structural support; if risk acceptance is inherent to liberty, they remain beneficiaries only and this reading''s harmed set stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(risk_acceptance_vs_exposure_duty, preference, 'Whether the exposed are wronged by refusal or bearers of a shared risk.').

omega_variable(
    marginal_uptake_effect,
    'How much observed uptake is attributable to the mandate rather than to voluntary demand, access, and social norms?',
    'Natural experiments from jurisdictions that removed or suspended mandates, compared with matched voluntary-uptake periods.',
    'If marginal uptake is small, the coordination function is thin and the measured extraction is nearly pure compulsion; if it is large, part of the extraction is the price of a real coordination good.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(marginal_uptake_effect, empirical, 'Whether the mandate adds uptake beyond voluntary demand.').

omega_variable(
    grid_level_judgment_uncertainty,
    'How reliable are the level-resolved coercion judgments in the grid, particularly the class-level values, which rest on inference about how similarly positioned people experience exclusion rather than on direct observation?',
    'Survey and administrative data on the material consequences of refusal by level (individual, employer, class, legal structure), compared against the authored grid.',
    'If class-level suppression is lower than authored, the arrangement looks more like administratively administered individual burden; if higher, the class-coordination of penalties is the dominant mechanism and the structural reading strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(grid_level_judgment_uncertainty, empirical, 'Uncertainty in the level-resolved coercion grid values.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vaccine_mandate_balance__bodily_autonomy_primary, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vacc_tr_t0, vaccine_mandate_balance__bodily_autonomy_primary, theater_ratio, 0, 0.12).
narrative_ontology:measurement(vacc_tr_t6, vaccine_mandate_balance__bodily_autonomy_primary, theater_ratio, 6, 0.16).
narrative_ontology:measurement(vacc_tr_t12, vaccine_mandate_balance__bodily_autonomy_primary, theater_ratio, 12, 0.2).
narrative_ontology:measurement(vacc_tr_t18, vaccine_mandate_balance__bodily_autonomy_primary, theater_ratio, 18, 0.24).
narrative_ontology:measurement(vacc_tr_t24, vaccine_mandate_balance__bodily_autonomy_primary, theater_ratio, 24, 0.27).
narrative_ontology:measurement(vacc_tr_t30, vaccine_mandate_balance__bodily_autonomy_primary, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(vacc_be_t0, vaccine_mandate_balance__bodily_autonomy_primary, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(vacc_be_t6, vaccine_mandate_balance__bodily_autonomy_primary, base_extractiveness, 6, 0.61).
narrative_ontology:measurement(vacc_be_t12, vaccine_mandate_balance__bodily_autonomy_primary, base_extractiveness, 12, 0.67).
narrative_ontology:measurement(vacc_be_t18, vaccine_mandate_balance__bodily_autonomy_primary, base_extractiveness, 18, 0.72).
narrative_ontology:measurement(vacc_be_t24, vaccine_mandate_balance__bodily_autonomy_primary, base_extractiveness, 24, 0.76).
narrative_ontology:measurement(vacc_be_t30, vaccine_mandate_balance__bodily_autonomy_primary, base_extractiveness, 30, 0.8).

% Suppression requirement over time
narrative_ontology:measurement(vacc_su_t0, vaccine_mandate_balance__bodily_autonomy_primary, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(vacc_su_t6, vaccine_mandate_balance__bodily_autonomy_primary, suppression_requirement, 6, 0.61).
narrative_ontology:measurement(vacc_su_t12, vaccine_mandate_balance__bodily_autonomy_primary, suppression_requirement, 12, 0.67).
narrative_ontology:measurement(vacc_su_t18, vaccine_mandate_balance__bodily_autonomy_primary, suppression_requirement, 18, 0.71).
narrative_ontology:measurement(vacc_su_t24, vaccine_mandate_balance__bodily_autonomy_primary, suppression_requirement, 24, 0.75).
narrative_ontology:measurement(vacc_su_t30, vaccine_mandate_balance__bodily_autonomy_primary, suppression_requirement, 30, 0.78).

% Leveled coercion grid (OQ-93): 32/32 authored points at t0=0, tn=30
narrative_ontology:measurement(vacc_grid_01, vaccine_mandate_balance__bodily_autonomy_primary, accessibility_collapse(class), 0, 0.35).
narrative_ontology:measurement(vacc_grid_02, vaccine_mandate_balance__bodily_autonomy_primary, accessibility_collapse(class), 30, 0.6).
narrative_ontology:measurement(vacc_grid_03, vaccine_mandate_balance__bodily_autonomy_primary, accessibility_collapse(individual), 0, 0.45).
narrative_ontology:measurement(vacc_grid_04, vaccine_mandate_balance__bodily_autonomy_primary, accessibility_collapse(individual), 30, 0.65).
narrative_ontology:measurement(vacc_grid_05, vaccine_mandate_balance__bodily_autonomy_primary, accessibility_collapse(organizational), 0, 0.4).
narrative_ontology:measurement(vacc_grid_06, vaccine_mandate_balance__bodily_autonomy_primary, accessibility_collapse(organizational), 30, 0.7).
narrative_ontology:measurement(vacc_grid_07, vaccine_mandate_balance__bodily_autonomy_primary, accessibility_collapse(structural), 0, 0.3).
narrative_ontology:measurement(vacc_grid_08, vaccine_mandate_balance__bodily_autonomy_primary, accessibility_collapse(structural), 30, 0.55).
narrative_ontology:measurement(vacc_grid_09, vaccine_mandate_balance__bodily_autonomy_primary, resistance(class), 0, 0.32).
narrative_ontology:measurement(vacc_grid_10, vaccine_mandate_balance__bodily_autonomy_primary, resistance(class), 30, 0.78).
narrative_ontology:measurement(vacc_grid_11, vaccine_mandate_balance__bodily_autonomy_primary, resistance(individual), 0, 0.28).
narrative_ontology:measurement(vacc_grid_12, vaccine_mandate_balance__bodily_autonomy_primary, resistance(individual), 30, 0.68).
narrative_ontology:measurement(vacc_grid_13, vaccine_mandate_balance__bodily_autonomy_primary, resistance(organizational), 0, 0.18).
narrative_ontology:measurement(vacc_grid_14, vaccine_mandate_balance__bodily_autonomy_primary, resistance(organizational), 30, 0.52).
narrative_ontology:measurement(vacc_grid_15, vaccine_mandate_balance__bodily_autonomy_primary, resistance(structural), 0, 0.12).
narrative_ontology:measurement(vacc_grid_16, vaccine_mandate_balance__bodily_autonomy_primary, resistance(structural), 30, 0.38).
narrative_ontology:measurement(vacc_grid_17, vaccine_mandate_balance__bodily_autonomy_primary, stakes_inflation(class), 0, 0.4).
narrative_ontology:measurement(vacc_grid_18, vaccine_mandate_balance__bodily_autonomy_primary, stakes_inflation(class), 30, 0.75).
narrative_ontology:measurement(vacc_grid_19, vaccine_mandate_balance__bodily_autonomy_primary, stakes_inflation(individual), 0, 0.35).
narrative_ontology:measurement(vacc_grid_20, vaccine_mandate_balance__bodily_autonomy_primary, stakes_inflation(individual), 30, 0.7).
narrative_ontology:measurement(vacc_grid_21, vaccine_mandate_balance__bodily_autonomy_primary, stakes_inflation(organizational), 0, 0.45).
narrative_ontology:measurement(vacc_grid_22, vaccine_mandate_balance__bodily_autonomy_primary, stakes_inflation(organizational), 30, 0.65).
narrative_ontology:measurement(vacc_grid_23, vaccine_mandate_balance__bodily_autonomy_primary, stakes_inflation(structural), 0, 0.3).
narrative_ontology:measurement(vacc_grid_24, vaccine_mandate_balance__bodily_autonomy_primary, stakes_inflation(structural), 30, 0.5).
narrative_ontology:measurement(vacc_grid_25, vaccine_mandate_balance__bodily_autonomy_primary, suppression(class), 0, 0.35).
narrative_ontology:measurement(vacc_grid_26, vaccine_mandate_balance__bodily_autonomy_primary, suppression(class), 30, 0.78).
narrative_ontology:measurement(vacc_grid_27, vaccine_mandate_balance__bodily_autonomy_primary, suppression(individual), 0, 0.45).
narrative_ontology:measurement(vacc_grid_28, vaccine_mandate_balance__bodily_autonomy_primary, suppression(individual), 30, 0.82).
narrative_ontology:measurement(vacc_grid_29, vaccine_mandate_balance__bodily_autonomy_primary, suppression(organizational), 0, 0.4).
narrative_ontology:measurement(vacc_grid_30, vaccine_mandate_balance__bodily_autonomy_primary, suppression(organizational), 30, 0.74).
narrative_ontology:measurement(vacc_grid_31, vaccine_mandate_balance__bodily_autonomy_primary, suppression(structural), 0, 0.3).
narrative_ontology:measurement(vacc_grid_32, vaccine_mandate_balance__bodily_autonomy_primary, suppression(structural), 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vaccine_mandate_balance__bodily_autonomy_primary, enforcement_mechanism).
narrative_ontology:affects_constraint(vaccine_mandate_balance__bodily_autonomy_primary, public_health_primary).
narrative_ontology:affects_constraint(vaccine_mandate_balance__bodily_autonomy_primary, proportionality_reading).

% DUAL FORMULATION NOTE:
% vaccine_mandate_balance decomposes into three readings sharing one referent (the standing mandate arrangement): bodily_autonomy_primary (this story), public_health_primary, and proportionality_reading. They are not one constraint viewed from three angles: their harmed sets and extraction values differ. This story reads the arrangement as coercive extraction of bodily decisional authority (0.80); public_health_primary reads the same arrangement as coordination protecting the exposed (extraction near the floor); proportionality_reading reads it as conditionally extractive, capped by strict scrutiny and robust exemptions.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
