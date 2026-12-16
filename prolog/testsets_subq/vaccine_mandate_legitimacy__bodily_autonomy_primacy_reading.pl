% ============================================================================
% CONSTRAINT STORY: vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, []).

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
 *   constraint_id: vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading
 *   human_readable: State Vaccine Mandates Under Absolute Medical Self-Sovereignty
 *   domain: public_health/constitutional_law/bioethics
 *
 * SUMMARY:
 *   State vaccine mandates condition school enrollment, healthcare
 *   employment, and in some periods civic participation on receiving
 *   specified vaccinations, with exemptions reviewed by the agencies that
 *   impose the requirement. This constraint is the mandate regime assessed
 *   from the seat of absolute medical self-sovereignty: bodily integrity is a
 *   boundary no collective outcome can override, so the public-health
 *   justification is recorded as a claim the regime makes rather than a
 *   warrant it holds. The story keeps the regime's operation (enforcement,
 *   exclusion, market expansion, residual exposure) separate from the
 *   reading's assessment of it (coercion is impermissible regardless of
 *   outcome).
 *
 * KEY AGENTS:
 *   - state_public_health_agencies: Agenda setter (institutional/constrained) - issues and enforces the requirements
 *   - mandated_healthcare_workers: Target (organized/constrained) - must comply or lose employment
 *   - school_children_and_families: Target (moderate/constrained) - must comply or lose schooling
 *   - immunocompromised_individuals: Target and justification (powerless/trapped) - cited as the reason for mandates, coerced, still exposed
 *   - people_with_prior_adverse_events: Target (powerless/trapped) - must comply despite injury history
 *   - liberty_advocacy_movements: Beneficiary (organized/mobile) - constituency and funding scale with the regime
 *   - vaccine_manufacturers: Beneficiary (powerful/mobile) - mandated demand expands revenue
 *   - constitutional_courts: Analytical observer (institutional/analytical) - adjudicates the requirements
 *   - dissenting_clinicians: Excluded (moderate/constrained) - absent from the advisory bodies that set the schedule
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, 0.75).
domain_priors:suppression_score(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, 0.82).
domain_priors:theater_ratio(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, extractiveness, 0.75).
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, resistance, 0.68).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, snare).
narrative_ontology:human_readable(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, "State Vaccine Mandates Under Absolute Medical Self-Sovereignty").
narrative_ontology:topic_domain(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, "public_health/constitutional_law/bioethics").

domain_priors:requires_active_enforcement(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, '52fb3215-a268-48d3-82b3-6c976d10aca4').
narrative_ontology:cs_kernel_codification('52fb3215-a268-48d3-82b3-6c976d10aca4', formalized).
narrative_ontology:cs_authority_grounding('52fb3215-a268-48d3-82b3-6c976d10aca4', lineage).
narrative_ontology:cs_interpretation_layer_present('52fb3215-a268-48d3-82b3-6c976d10aca4').
narrative_ontology:cs_reading_relation('52fb3215-a268-48d3-82b3-6c976d10aca4', vaccine_mandate_legitimacy__public_health_primacy_reading, forecloses).
narrative_ontology:cs_reading_relation('52fb3215-a268-48d3-82b3-6c976d10aca4', vaccine_mandate_legitimacy__risk_stratification_reading, forecloses).
narrative_ontology:cs_axiom('52fb3215-a268-48d3-82b3-6c976d10aca4', foundational, coercive_medical_intervention_categorically_impermissible).
narrative_ontology:cs_axiom_status(coercive_medical_intervention_categorically_impermissible, holdable).
narrative_ontology:cs_axiom_grounding('52fb3215-a268-48d3-82b3-6c976d10aca4', coercive_medical_intervention_categorically_impermissible, deontological).
narrative_ontology:cs_axiom('52fb3215-a268-48d3-82b3-6c976d10aca4', secondary, consequentialist_justification_inadmissible_for_bodily_integrity).
narrative_ontology:cs_axiom_status(consequentialist_justification_inadmissible_for_bodily_integrity, holdable).
narrative_ontology:cs_axiom_grounding('52fb3215-a268-48d3-82b3-6c976d10aca4', consequentialist_justification_inadmissible_for_bodily_integrity, deontological).
narrative_ontology:cs_reference_frame('52fb3215-a268-48d3-82b3-6c976d10aca4', medical_self_sovereignty_baseline).
narrative_ontology:cs_drift_state('52fb3215-a268-48d3-82b3-6c976d10aca4', post_emergency_mandate_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('52fb3215-a268-48d3-82b3-6c976d10aca4', '').
narrative_ontology:cs_kernel_id(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, vaccine_mandate_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, liberty_advocacy_movements).
narrative_ontology:constraint_beneficiary(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, vaccine_manufacturers).
narrative_ontology:constraint_victim(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, mandated_healthcare_workers).
narrative_ontology:constraint_victim(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, school_children_and_families).
narrative_ontology:constraint_victim(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, immunocompromised_individuals).
narrative_ontology:constraint_victim(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, people_with_prior_adverse_events).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issue and enforce school-entry, healthcare-employment, and emergency vaccination requirements, set the schedule of required products, and decide who qualifies for an exemption. They present the requirements as ordinary conditions of safe participation in schools and hospitals. They can narrow, broaden, or suspend the requirements, but each change is contested in courts and legislatures.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, state_public_health_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Must show vaccination or an approved exemption to keep working in hospitals and care facilities; refusal typically means redeployment, unpaid leave, or dismissal. Their medical histories are reviewed by the same institutions that employ them, and professional bodies negotiate the terms.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, mandated_healthcare_workers, payer,
    organized, biographical, constrained, national).

% Children must be vaccinated to enroll in school; families that decline must obtain an exemption, homeschool, or move. The child's body is the object of the requirement while adults make the decision, and refusal costs access to schooling and to the child's social world.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, school_children_and_families, payer,
    moderate, biographical, constrained, local).

% Live with impaired immune response, so vaccination may give them little protection and their exposure risk depends on other people's uptake. They are cited as the reason mandates exist, are subject to the same requirements, sometimes despite contraindications, and still bear residual exposure risk that the mandate does not remove.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, immunocompromised_individuals, payer,
    powerless, biographical, trapped, national).

% Attribute lasting injury to a prior vaccination and face requirements for further doses. Compensation programs are narrow and adversarial, exemption review is controlled by the agencies and employers that issue the requirement, and refusal can cost schooling, work, or care.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, people_with_prior_adverse_events, payer,
    powerless, biographical, trapped, national).

% Organize, litigate, and fundraise around opposition to mandates. Membership and resources grow when requirements are imposed and shrink when they are lifted, so their standing depends on the regime continuing. They neither run the regime nor receive its revenues.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, liberty_advocacy_movements, beneficiary,
    organized, generational, mobile, national).

% Produce the products the requirements name and sell into a market that mandates expand. They do not set the requirement, but they staff and fund the studies and advisory processes that shape the schedule, and their revenue scales with mandated uptake.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, vaccine_manufacturers, beneficiary,
    powerful, generational, mobile, global).

% Review whether requirements exceed statutory or constitutional authority, hear claims from every other seat, and can enjoin, uphold, or narrow the requirements. They have historically deferred to public-health agencies, so the payer seats must overcome that deference to be heard.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, constitutional_courts, observer,
    institutional, generational, analytical, national).

% Disagree with the official risk-benefit assessment and are largely absent from the advisory bodies that write the schedule. They treat patients who face the requirements and are often in dispute with employers and agencies as a result.
narrative_ontology:constraint_stakeholder(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, dissenting_clinicians, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, vaccine_manufacturers).
narrative_ontology:fixing_cost_class(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Raises vaccination coverage in congregate settings so that transmission chains break and people who cannot mount an immune response are less likely to be exposed; pools the cost of outbreak control that no individual institution can bear alone.
% TRANSFER_FUNCTION: Moves bodily compliance from individuals and families to the agencies that define the schedule, and moves demand for the named products to their manufacturers. The health benefit is spread across the population while the costs concentrate on those who refuse, cannot benefit, or have been harmed.
% ABSENT_VOICES: Children who bear the requirement but cannot consent or speak in the proceedings; immunocompromised people who are cited as the reason for mandates but rarely seated in the bodies that set them; people with contraindications or prior injuries whose exemption claims are judged by the mandating institutions. Dissenting clinicians are largely excluded from the advisory committees that write the schedule.
% DISAPPEARANCE_RATIONALE: If the requirements vanished overnight, school-entry and healthcare-employment conditions would change immediately, uptake would likely fall in some settings, mandated demand for manufacturers would shrink, the exemption and litigation apparatus and the advocacy economy built around it would lose their object, and the agencies would lose a central tool. Whether disease burden would rise is contested, but the institutional arrangement would plainly reorganize.
% FOUNDING_PROBLEM: Epidemic control in congregate populations: school and hospital outbreaks of smallpox, measles, polio, and later respiratory diseases were reduced by high vaccination coverage, and mandates were built as the enforcement mechanism when voluntary uptake fell short.
% FOUNDING_PROBLEM_CORROBORATION: Public health agencies and epidemiological records attest the historical disease-control effect, and historians of public health outside the benefiting parties also attest it. Whether the problem is still live at the current disease severity and product risk profile is disputed by independent epidemiologists, vaccine-injury researchers, and dissenting clinicians; no party outside the mandate's beneficiaries attests that coercion is necessary now.
narrative_ontology:disappearance_verdict(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, 0.75, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.75 at the end of the interval) because the cost imposed is bodily rather than financial: compliance is a physical intervention and refusal costs schooling, employment, or care. Suppression is higher (0.82) because persistence rests on exclusion from institutions rather than on persuasion. Theater is moderate (0.34): the exemption and screening machinery performs individualized review while the schedule and the requirement itself are set upstream. Accessibility collapse (0.55) is middling because exemptions, homeschooling, and relocation exist but are costly and controlled by the mandating institutions. Resistance (0.68) is substantial and organized. The claimed type is snare: from the absolute-self-sovereignty seat, the public-health coordination story is cover for coercion. The metrics are authored independently of that claim and describe a regime that expanded in scope and enforcement across the interval; if the engine computes a different type from the beneficiary structure, that divergence is the measurement, not an error to reconcile. All three temporal series are authored on one shared grid (0, 6, 12, 18, 24, 30) so every tracked metric has a value at every examined time point.
 *
 * PERSPECTIVAL GAP:
 *   From the agencies' seat the requirement is an ordinary condition of safe participation in schools and hospitals, and exemptions are a generous accommodation. From the payer seats the same machinery is a coercive medical condition of membership in school, work, and care. From the manufacturers' seat it is a demand guarantee; from the advocacy seat it is a constituency engine. The engine computes per-seat types from the structural data; the divergence is the measurement.
 *
 * DIRECTIONALITY LOGIC:
 *   State agencies set and enforce the requirement (agenda setter). Manufacturers collect expanded demand and liberty movements collect constituency and funding from the regime's existence (beneficiaries). Healthcare workers, families, immunocompromised people, and people with prior adverse events carry the costs and must comply, qualify for an exemption, or lose access (payers). The immunocompromised sit at the sharpest point: they are named as the reason for the mandate while also being subject to it and to residual exposure risk it does not remove. No directionality overrides are authored: the beneficiary/victim declarations already separate the seats, and a single power-atom override could not distinguish the institutional seats from one another.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy is the decay of a mandate into inertia. This regime is not inertial: it is actively renewed, litigated, and enforced, and the theater ratio (0.34) is moderate rather than dominant. The R5 interview is authored as contested x world_rearranges, which does not trigger the dead-mandate mismatch flag: the founding problem is disputed, not gone. The piton receipt cell is not authored: gain_flow names a capturing seat and the cost of fixing is prohibitive, so persistence is capture plus cost, not neglect.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_disagreement_locus,
    'This is one reading (bodily_autonomy_primacy_reading) of kernel vaccine_mandate_legitimacy. Where is the disagreement actually located: in the size of the collective harm, in the proportionality of risk classes, or in whether any outcome can justify bodily coercion?',
    'Compare this reading''s constraint with the sibling readings emitted from the same kernel: public_health_primacy_reading locates the question in the magnitude of collective harm, risk_stratification_reading locates it in actuarial proportionality, and this reading locates it in the admissibility of outcome justification at all.',
    'If the disagreement is really about harm magnitude or risk classification, this reading''s categorical premise is doing no work and the sibling structure governs; if it is really about the permissibility of coercion, the sibling empirical disputes are secondary and the victim set is the bodily cost borne by every coerced person.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_disagreement_locus, conceptual, 'One reading of kernel vaccine_mandate_legitimacy; the location of the disagreement across readings is under-determined.').

omega_variable(
    immunocompromised_net_position,
    'Are immunocompromised people net victims or net beneficiaries of the mandate regime?',
    'Compare immunocompromised cohorts under mandate and non-mandate regimes on attack rates, contraindicated vaccination, employment loss, and access to care.',
    'If net beneficiaries, this reading overstates its victim set; if net victims, the regime''s central justification inverts and the border between victim and beneficiary seats moves.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(immunocompromised_net_position, empirical, 'Whether the immunocompromised bear net costs or net gains from mandates.').

omega_variable(
    exposure_risk_externality,
    'How much exposure risk would shift onto vulnerable people if the mandates were removed?',
    'Compare transmission and outcomes across jurisdictions with and without mandates, holding voluntary uptake and other measures constant.',
    'A large shift would make this reading''s preferred arrangement extractive from the immunocompromised rather than only from the coerced, which changes the victim set on both sides of the comparison.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exposure_risk_externality, empirical, 'The exposure-risk externality of dismantling mandates.').

omega_variable(
    manufacturer_capture,
    'Do manufacturers materially direct the mandate schedule, or only profit from it?',
    'Disclosure of advisory-committee conflicts and financial flows, plus comparison of schedules across countries with different procurement structures.',
    'Material direction would establish a capture structure behind the public-health justification; mere profit leaves the coordination claim intact while still concentrating the gains.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(manufacturer_capture, empirical, 'Whether manufacturers shape mandates or merely benefit from them.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vacc_tr_t0, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(vacc_tr_t6, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, theater_ratio, 6, 0.2).
narrative_ontology:measurement(vacc_tr_t12, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, theater_ratio, 12, 0.24).
narrative_ontology:measurement(vacc_tr_t18, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, theater_ratio, 18, 0.28).
narrative_ontology:measurement(vacc_tr_t24, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, theater_ratio, 24, 0.31).
narrative_ontology:measurement(vacc_tr_t30, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, theater_ratio, 30, 0.34).

% Extraction over time
narrative_ontology:measurement(vacc_be_t0, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(vacc_be_t6, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(vacc_be_t12, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, base_extractiveness, 12, 0.58).
narrative_ontology:measurement(vacc_be_t18, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, base_extractiveness, 18, 0.65).
narrative_ontology:measurement(vacc_be_t24, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, base_extractiveness, 24, 0.71).
narrative_ontology:measurement(vacc_be_t30, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, base_extractiveness, 30, 0.75).

% Suppression requirement over time
narrative_ontology:measurement(vacc_su_t0, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(vacc_su_t6, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, suppression_requirement, 6, 0.62).
narrative_ontology:measurement(vacc_su_t12, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, suppression_requirement, 12, 0.68).
narrative_ontology:measurement(vacc_su_t18, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, suppression_requirement, 18, 0.74).
narrative_ontology:measurement(vacc_su_t24, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, suppression_requirement, 24, 0.78).
narrative_ontology:measurement(vacc_su_t30, vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, suppression_requirement, 30, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, vaccine_mandate_legitimacy__public_health_primacy_reading).
narrative_ontology:affects_constraint(vaccine_mandate_legitimacy__bodily_autonomy_primacy_reading, vaccine_mandate_legitimacy__risk_stratification_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel vaccine_mandate_legitimacy, decomposed under the epsilon-invariance principle: the standing commitment is one, but the readings instantiate structurally different constraints with different beneficiary/victim sets and different epsilon values. This reading takes bodily coercion as the referent cost; sibling readings take collective harm or actuarial proportionality as the referent. Linking them in affects_constraints lets contamination and comparison propagate across the family without merging them into one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
