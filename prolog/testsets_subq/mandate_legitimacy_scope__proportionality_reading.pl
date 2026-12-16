% ============================================================================
% CONSTRAINT STORY: mandate_legitimacy_scope__proportionality_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_mandate_legitimacy_scope__proportionality_reading, []).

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
 *   constraint_id: mandate_legitimacy_scope__proportionality_reading
 *   human_readable: Vaccination Mandate Legitimacy Scope (Proportionality Reading)
 *   domain: public_health_ethics/constitutional_law/medical_autonomy
 *
 * SUMMARY:
 *   This story is one reading of the contested kernel
 *   mandate_legitimacy_scope: the proportionality reading, which holds that a
 *   vaccination mandate is legitimate only in proportion to disease severity,
 *   vaccine safety and efficacy, and the availability of less restrictive
 *   alternatives. The constraint described is the standing mandate regime as
 *   it actually operates, school-entry and occupational requirements together
 *   with the exemption rules and the compensation and preemption structure
 *   around them, assessed by the proportionality reading's own lights. The
 *   reading treats mandates as neither intrinsically valid nor intrinsically
 *   invalid: the same legal form is close to coordination for a measles
 *   requirement and close to extraction for an influenza requirement imposed
 *   on healthcare workers. Because the law treats these as one arrangement,
 *   the authored extractiveness is the aggregate, and the
 *   pathogen-conditional structure is carried in an omega rather than folded
 *   into the metric.
 *
 * KEY AGENTS:
 *   - public_health_agencies: agenda setter (institutional/constrained) - administer and enforce the requirement
 *   - immunocompromised_people: beneficiary (powerless/trapped) - protected by others' coercion, unable to avoid exposure
 *   - vaccine_manufacturers: beneficiary (organized/mobile) - guaranteed demand without bearing coercion or adverse events
 *   - healthcare_workers_under_mandate: payer (moderate/constrained) - vaccinate or lose employment
 *   - dissenting_parents: payer (moderate/constrained) - vaccinate children or lose enrollment
 *   - vaccine_injured_people: payer and excluded (powerless/trapped) - bear adverse events under capped, preempted remedies
 *   - prior_infection_immune_people: excluded (moderate/constrained) - natural immunity unrecognized as an alternative
 *   - reviewing_courts: analytical observer (institutional/analytical) - apply the legitimacy test, costless either way
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(mandate_legitimacy_scope__proportionality_reading, 0.48).
domain_priors:suppression_score(mandate_legitimacy_scope__proportionality_reading, 0.58).
domain_priors:theater_ratio(mandate_legitimacy_scope__proportionality_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(mandate_legitimacy_scope__proportionality_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(mandate_legitimacy_scope__proportionality_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(mandate_legitimacy_scope__proportionality_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(mandate_legitimacy_scope__proportionality_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(mandate_legitimacy_scope__proportionality_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(mandate_legitimacy_scope__proportionality_reading, tangled_rope).
narrative_ontology:human_readable(mandate_legitimacy_scope__proportionality_reading, "Vaccination Mandate Legitimacy Scope (Proportionality Reading)").
narrative_ontology:topic_domain(mandate_legitimacy_scope__proportionality_reading, "public_health_ethics/constitutional_law/medical_autonomy").

domain_priors:requires_active_enforcement(mandate_legitimacy_scope__proportionality_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(mandate_legitimacy_scope__proportionality_reading, 'c510657d-6c46-41b0-ad27-bc130048b723').
narrative_ontology:cs_kernel_codification('c510657d-6c46-41b0-ad27-bc130048b723', distributed).
narrative_ontology:cs_authority_grounding('c510657d-6c46-41b0-ad27-bc130048b723', distributed).
narrative_ontology:cs_reading_relation('c510657d-6c46-41b0-ad27-bc130048b723', mandate_legitimacy_scope__public_health_primary, influences).
narrative_ontology:cs_reading_relation('c510657d-6c46-41b0-ad27-bc130048b723', mandate_legitimacy_scope__bodily_autonomy_primary, forecloses).
narrative_ontology:cs_axiom('c510657d-6c46-41b0-ad27-bc130048b723', foundational, mandate_legitimacy_conditional_on_pathogen_severity).
narrative_ontology:cs_axiom_status(mandate_legitimacy_conditional_on_pathogen_severity, holdable).
narrative_ontology:cs_axiom_grounding('c510657d-6c46-41b0-ad27-bc130048b723', mandate_legitimacy_conditional_on_pathogen_severity, empirically_contingent).
narrative_ontology:cs_axiom('c510657d-6c46-41b0-ad27-bc130048b723', foundational, least_restrictive_alternative_required).
narrative_ontology:cs_axiom_status(least_restrictive_alternative_required, holdable).
narrative_ontology:cs_axiom_grounding('c510657d-6c46-41b0-ad27-bc130048b723', least_restrictive_alternative_required, instrumental).
narrative_ontology:cs_axiom('c510657d-6c46-41b0-ad27-bc130048b723', secondary, vaccine_safety_and_efficacy_are_legitimacy_conditions).
narrative_ontology:cs_axiom_status(vaccine_safety_and_efficacy_are_legitimacy_conditions, holdable).
narrative_ontology:cs_axiom_grounding('c510657d-6c46-41b0-ad27-bc130048b723', vaccine_safety_and_efficacy_are_legitimacy_conditions, empirically_contingent).
narrative_ontology:cs_reference_frame('c510657d-6c46-41b0-ad27-bc130048b723', proportional_emergency_police_power).
narrative_ontology:cs_drift_state('c510657d-6c46-41b0-ad27-bc130048b723', post_covid_litigation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('c510657d-6c46-41b0-ad27-bc130048b723', '').
narrative_ontology:cs_kernel_id(mandate_legitimacy_scope__proportionality_reading, mandate_legitimacy_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(mandate_legitimacy_scope__proportionality_reading, immunocompromised_people).
narrative_ontology:constraint_beneficiary(mandate_legitimacy_scope__proportionality_reading, public_health_agencies).
narrative_ontology:constraint_beneficiary(mandate_legitimacy_scope__proportionality_reading, vaccine_manufacturers).
narrative_ontology:constraint_victim(mandate_legitimacy_scope__proportionality_reading, vaccine_injured_people).
narrative_ontology:constraint_victim(mandate_legitimacy_scope__proportionality_reading, healthcare_workers_under_mandate).
narrative_ontology:constraint_victim(mandate_legitimacy_scope__proportionality_reading, dissenting_parents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issue and enforce school-entry and occupational vaccination requirements, define the exemption regime, and control most of the evidence base on which a mandate is justified. They collect jurisdiction, budget, and institutional standing from the arrangement, and they bear the political cost when a requirement outruns its justification. They could narrow or revoke a mandate without anyone else's consent, but doing so is costly against the coalition that supports it.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__proportionality_reading, public_health_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Cannot mount protective vaccine responses and depend on other people's immunity for their own safety. The coercion of the mandate is applied to others on their behalf, and they have no way to avoid exposure if coverage in their region falls. They pay nothing to the arrangement and cannot leave the risk environment it addresses.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__proportionality_reading, immunocompromised_people, beneficiary,
    powerless, biographical, trapped, regional).

% Supply the products a mandate requires. Compelled uptake guarantees a floor of demand and a captive purchaser, and they bear neither the coercion applied to mandatees nor the adverse-event costs. They collect revenue without administering the requirement, and they can move production to whichever jurisdiction keeps the demand.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__proportionality_reading, vaccine_manufacturers, beneficiary,
    organized, generational, mobile, global).

% Bear the rare serious adverse events of mandated products. Injury-compensation programs cap and schedule their remedies and preempt most ordinary tort claims, so they carry the cost without a forum that would weigh it against the mandate's justification. They cannot opt out of the requirement's risk and cannot exit the compensation scheme.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__proportionality_reading, vaccine_injured_people, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(mandate_legitimacy_scope__proportionality_reading, vaccine_injured_people, excluded).

% Face vaccination or the loss of employment and licensing. Refusal is expensive because their credentials do not transfer easily, and influenza and COVID-19 requirements have applied to them for diseases whose severity and transmission-blocking benefit are far more contested than measles. They can move employers within the field, not out of the requirement.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__proportionality_reading, healthcare_workers_under_mandate, payer,
    moderate, biographical, constrained, national).

% Must vaccinate their children or lose school enrollment. Exemption rules vary by state and have narrowed over time, so the practical cost of refusal depends on where they live. They can homeschool or move jurisdictions, which is a real but expensive exit, and they bear the decision on behalf of someone else's body as well as their own judgment.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__proportionality_reading, dissenting_parents, payer,
    moderate, biographical, constrained, regional).

% Hold documented immunity from prior infection, which several jurisdictions refused to recognize as a substitute for mandated vaccination. They would argue that natural immunity is the least restrictive alternative available, but they have no seat in the process that defines the mandate's terms and no standing to force the question in most proceedings.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__proportionality_reading, prior_infection_immune_people, excluded,
    moderate, biographical, constrained, national).

% Apply the legitimacy test, historically with strong deference and episodically with strict scrutiny. They take the record from agencies and mandatees and can narrow a requirement to a severity tier or to a class of settings. They neither bear the mandate's costs nor collect its benefits, and their exit from the matter is simply to decide differently.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__proportionality_reading, reviewing_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(mandate_legitimacy_scope__proportionality_reading, vaccine_manufacturers).
narrative_ontology:fixing_cost_class(mandate_legitimacy_scope__proportionality_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Raises population immunity against pathogens with serious morbidity, solving the collective-action problem that individual vaccination choices under-provide, and protects people who cannot be vaccinated at all.
% TRANSFER_FUNCTION: Moves the decision to accept medical risk from the individual to the state: mandatees bear injection risk and, on refusal, exclusion from school or employment; public health agencies acquire compliance and jurisdiction; manufacturers acquire guaranteed demand; immunocompromised people acquire reduced exposure.
% ABSENT_VOICES: People with prior natural immunity, and vaccine-injured claimants who are barred from ordinary tort remedy by compensation preemption, are outside the forum. In litigation over mandates, standing rules and the compensation scheme keep the cost-bearing seats out of the record while agencies and manufacturers are heard.
% DISAPPEARANCE_RATIONALE: School-entry mandates and exemption regimes shape enrollment, coverage, and outbreak size; removing them overnight would shift vaccination rates, schooling decisions, and the incidence of vaccine-preventable disease within a few seasons. Occupational mandates would end immediately and the employment relations of healthcare workers would reorganize around that.
narrative_ontology:disappearance_verdict(mandate_legitimacy_scope__proportionality_reading, world_rearranges).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(mandate_legitimacy_scope__proportionality_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(mandate_legitimacy_scope__proportionality_reading, 'none', 1).
narrative_ontology:epsilon_provenance(mandate_legitimacy_scope__proportionality_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(mandate_legitimacy_scope__proportionality_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(mandate_legitimacy_scope__proportionality_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(mandate_legitimacy_scope__proportionality_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.48) because the arrangement is a genuine collective-good mechanism in some applications and a coerced transfer in others; the aggregate is the mixture, not an average of convenience. Suppression is 0.58: coercion is real but exits exist in most jurisdictions through exemptions, employment changes, or relocation, and it rose across the interval as exemption regimes narrowed and occupational mandates expanded, peaked in the 2020-2022 period, and fell as courts and legislatures retreated. Theater is 0.28: some requirements are maintained past their justification, notably influenza mandates with weak transmission-blocking benefit, but the core school-entry requirement is functional rather than performative. The series share one time grid at 0,10,20,30,40,50,60 so no metric is silently carried forward from an end state; the rise-and-retreat shape is one cycle of expansion and partial contraction, not a monotone drift.
 *
 * PERSPECTIVAL GAP:
 *   From the agency seat the mandate is a public good it administers, and refusal is a free-rider problem. From the healthcare worker's seat the same requirement is a condition of continued employment for a disease whose severity and transmission-blocking benefit are contested. From the immunocompromised seat it is the only protection available. From the injured seat it is an uncompensated imposition with no forum. The engine computes these per-seat classifications from the authored structure; the aggregate claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Immunocompromised people sit nearest the beneficiary end: the arrangement directs other people's coercion toward their protection and they bear none of its costs. Public health agencies and manufacturers are also beneficiaries, though for different objects: agencies collect jurisdiction and budget, manufacturers collect guaranteed demand. Healthcare workers, dissenting parents, and vaccine-injured people are targets: they bear injection risk, employment or schooling loss, and, for the injured, costs that no forum will price. Prior-infection-immune people are neither coordinated nor extracted from differentially; they are simply outside the process that defines the terms. Reviewing courts sit at the analytical midpoint, bearing cost and collecting nothing. No directionality override is authored because the derivation from these declarations plus exit options already tracks the relationships, and an override keyed to a power atom would blur the two institutional seats (agencies and courts) rather than distinguish them.
 *
 * MANDATROPHY ANALYSIS:
 *   The characteristic failure mode here is not extraction by a single capturer but inertia: a requirement designed for a severe pathogen persists after the severity justification lapses, while the exemption machinery that once made it proportionate is narrowed for unrelated reasons. The proportionality reading is precisely what distinguishes a live coordination constraint from a piton-like remnant: a mandate that cannot show current severity, current safety and efficacy evidence, and the absence of a less restrictive alternative has lost its mandate in both senses. The R5 mismatch check is the relevant instrument; this story authors founding_problem_status as contested against a world_rearranges verdict, so the capture flag does not fire, but a pathogen-resolved influenza story would likely show dead-status with rearranging-verdict behavior.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    pathogen_conditional_epsilon,
    'Does the aggregate extractiveness conceal a bimodal distribution in which measles-type mandates are near-coordination and influenza-type mandates near-extraction?',
    'Decompose by pathogen (measles, influenza, COVID-19) into separate constraint stories under the epsilon-invariance principle and compare their authored extractiveness values.',
    'If bimodal, the aggregate story is a mixture and the pathogen-resolved stories should replace it in the corpus; if unimodal, the aggregate is the correct unit of analysis.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(pathogen_conditional_epsilon, empirical, 'Whether mandate extraction is pathogen-dependent rather than a single aggregate value.').

omega_variable(
    kernel_reading_dependence,
    'How would the classification of the same standing arrangement change under the sibling readings of this kernel?',
    'Compare the three readings'' stories for the same arrangement: public_health_primary would author lower extractiveness and a narrower victim set; bodily_autonomy_primary would author near-maximal extractiveness with all mandatees as victims.',
    'The comparison locates where the readings actually diverge: this reading differs from public_health_primary at the least-restrictive-alternative step and from bodily_autonomy_primary at the burden-of-proof step.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_dependence, conceptual, 'How the reading''s premises change the classification of one arrangement.').

omega_variable(
    least_restrictive_alternative_measurement,
    'What counts as a less restrictive alternative: exemption schemes, voluntary targeting of high-risk groups, recognition of natural immunity, or nothing short of the mandate itself?',
    'Jurisdictional comparison: where a less restrictive policy achieved comparable coverage and disease outcomes, it counts; where it did not, it does not.',
    'The wider the recognized alternative set, the more applications fail proportionality and the more the arrangement operates as extraction; the narrower, the more it is coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(least_restrictive_alternative_measurement, conceptual, 'The measurement of the least-restrictive-alternative prong, where the readings disagree.').

omega_variable(
    vaccine_injury_compensation_adequacy,
    'Does the compensation and preemption structure adequately price the adverse-event costs that mandatees bear?',
    'Compare compensation awards to actuarial estimates of injury cost, and compare with tort outcomes for non-mandated medical products.',
    'If inadequate, the extraction is higher than the base metric shows and the injured seat should weigh more heavily in directionality.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(vaccine_injury_compensation_adequacy, empirical, 'Whether mandatees are compensated for the risk imposed on them.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(mandate_legitimacy_scope__proportionality_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mand_tr_t0, mandate_legitimacy_scope__proportionality_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(mand_tr_t10, mandate_legitimacy_scope__proportionality_reading, theater_ratio, 10, 0.14).
narrative_ontology:measurement(mand_tr_t20, mandate_legitimacy_scope__proportionality_reading, theater_ratio, 20, 0.18).
narrative_ontology:measurement(mand_tr_t30, mandate_legitimacy_scope__proportionality_reading, theater_ratio, 30, 0.22).
narrative_ontology:measurement(mand_tr_t40, mandate_legitimacy_scope__proportionality_reading, theater_ratio, 40, 0.3).
narrative_ontology:measurement(mand_tr_t50, mandate_legitimacy_scope__proportionality_reading, theater_ratio, 50, 0.36).
narrative_ontology:measurement(mand_tr_t60, mandate_legitimacy_scope__proportionality_reading, theater_ratio, 60, 0.28).

% Extraction over time
narrative_ontology:measurement(mand_be_t0, mandate_legitimacy_scope__proportionality_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(mand_be_t10, mandate_legitimacy_scope__proportionality_reading, base_extractiveness, 10, 0.38).
narrative_ontology:measurement(mand_be_t20, mandate_legitimacy_scope__proportionality_reading, base_extractiveness, 20, 0.42).
narrative_ontology:measurement(mand_be_t30, mandate_legitimacy_scope__proportionality_reading, base_extractiveness, 30, 0.46).
narrative_ontology:measurement(mand_be_t40, mandate_legitimacy_scope__proportionality_reading, base_extractiveness, 40, 0.55).
narrative_ontology:measurement(mand_be_t50, mandate_legitimacy_scope__proportionality_reading, base_extractiveness, 50, 0.62).
narrative_ontology:measurement(mand_be_t60, mandate_legitimacy_scope__proportionality_reading, base_extractiveness, 60, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(mand_su_t0, mandate_legitimacy_scope__proportionality_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(mand_su_t10, mandate_legitimacy_scope__proportionality_reading, suppression_requirement, 10, 0.4).
narrative_ontology:measurement(mand_su_t20, mandate_legitimacy_scope__proportionality_reading, suppression_requirement, 20, 0.45).
narrative_ontology:measurement(mand_su_t30, mandate_legitimacy_scope__proportionality_reading, suppression_requirement, 30, 0.52).
narrative_ontology:measurement(mand_su_t40, mandate_legitimacy_scope__proportionality_reading, suppression_requirement, 40, 0.58).
narrative_ontology:measurement(mand_su_t50, mandate_legitimacy_scope__proportionality_reading, suppression_requirement, 50, 0.72).
narrative_ontology:measurement(mand_su_t60, mandate_legitimacy_scope__proportionality_reading, suppression_requirement, 60, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(mandate_legitimacy_scope__proportionality_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(mandate_legitimacy_scope__proportionality_reading, public_health_primary).
narrative_ontology:affects_constraint(mandate_legitimacy_scope__proportionality_reading, bodily_autonomy_primary).

% DUAL FORMULATION NOTE:
% This constraint is one reading of the kernel mandate_legitimacy_scope. The three readings share the referent (the standing mandate arrangement) and differ in extractiveness by their premises: public_health_primary authors the lowest value, proportionality the middle, bodily_autonomy_primary the highest. They are linked as a family rather than merged into one story because their values differ under the same observable.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
