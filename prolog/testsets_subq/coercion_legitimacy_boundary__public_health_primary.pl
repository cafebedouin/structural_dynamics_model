% ============================================================================
% CONSTRAINT STORY: coercion_legitimacy_boundary__public_health_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_coercion_legitimacy_boundary__public_health_primary, []).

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
 *   constraint_id: coercion_legitimacy_boundary__public_health_primary
 *   human_readable: State-Compelled Medical Intervention for Collective Harm Prevention
 *   domain: public_health/medical_ethics/constitutional_law
 *
 * SUMMARY:
 *   This is the public_health_primary reading of the
 *   coercion_legitimacy_boundary kernel: the state may compel medical
 *   intervention when collective harm prevention outweighs individual
 *   autonomy. The standing arrangement it describes is the ordinary exercise
 *   of compulsory public health powers: school-entry vaccination
 *   requirements, occupational mandates for health workers, testing and
 *   treatment orders, and quarantine or isolation detention. The reading
 *   treats autonomy as a real but defeasible weight and gives the
 *   epidemiological judgment of health agencies the central role in striking
 *   the balance. The arrangement is genuinely coordinating: communicable
 *   disease is a negative externality no private mechanism prices, and people
 *   who cannot be vaccinated depend on the immunity of those around them. It
 *   is also genuinely extractive: compliance is enforced by exclusion from
 *   school, work, and public space, by fines and testing costs, and in
 *   isolation cases by loss of liberty, and the same police power
 *   historically upheld eugenic sterilization. The expected structural delta
 *   for this reading is that unvaccinated individuals enter the victim set as
 *   coerced subjects, immunocompromised persons exit the victim set as
 *   protected beneficiaries, and epsilon is high because of the enforcement
 *   apparatus. This constraint is one reading only; the sibling readings are
 *   different constraints, not alternative descriptions of this one.
 *
 * KEY AGENTS:
 *   - public_health_agencies: agenda setter (institutional/mobile) - administers the mandate and the exemption machinery
 *   - vaccine_manufacturers: beneficiary (organized/mobile) - sell the products mandates stabilize demand for
 *   - immunocompromised_persons: beneficiary (powerless/constrained) - protected by others' immunity, no choice of their own
 *   - unvaccinated_workers: payer (powerless/trapped) - lose livelihood for declining
 *   - conscientious_objectors: payer (moderate/constrained) - refuse on ethical grounds and rely on exemptions
 *   - quarantine_detainees: payer (powerless/trapped) - lose liberty during infectious periods
 *   - school_children: payer (powerless/trapped) - receive mandated injections without legal capacity to consent
 *   - natural_immunity_holders: excluded/payer (moderate/constrained) - immune by infection, counted as unvaccinated
 *   - constitutional_courts: observer (institutional/analytical) - adjudicate the boundary
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(coercion_legitimacy_boundary__public_health_primary, 0.72).
domain_priors:suppression_score(coercion_legitimacy_boundary__public_health_primary, 0.75).
domain_priors:theater_ratio(coercion_legitimacy_boundary__public_health_primary, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__public_health_primary, extractiveness, 0.72).
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__public_health_primary, suppression_requirement, 0.75).
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__public_health_primary, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__public_health_primary, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__public_health_primary, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(coercion_legitimacy_boundary__public_health_primary, tangled_rope).
narrative_ontology:human_readable(coercion_legitimacy_boundary__public_health_primary, "State-Compelled Medical Intervention for Collective Harm Prevention").
narrative_ontology:topic_domain(coercion_legitimacy_boundary__public_health_primary, "public_health/medical_ethics/constitutional_law").

domain_priors:requires_active_enforcement(coercion_legitimacy_boundary__public_health_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(coercion_legitimacy_boundary__public_health_primary, '05901e1f-fbab-4a43-b695-345d47a7db4c').
narrative_ontology:cs_kernel_codification('05901e1f-fbab-4a43-b695-345d47a7db4c', formalized).
narrative_ontology:cs_authority_grounding('05901e1f-fbab-4a43-b695-345d47a7db4c', expertise).
narrative_ontology:cs_interpretation_layer_present('05901e1f-fbab-4a43-b695-345d47a7db4c').
narrative_ontology:cs_reading_relation('05901e1f-fbab-4a43-b695-345d47a7db4c', coercion_legitimacy_boundary__bodily_autonomy_primary, forecloses).
narrative_ontology:cs_reading_relation('05901e1f-fbab-4a43-b695-345d47a7db4c', coercion_legitimacy_boundary__proportionality_reading, coexists_with).
narrative_ontology:cs_axiom('05901e1f-fbab-4a43-b695-345d47a7db4c', foundational, collective_harm_prevention_can_override_consent).
narrative_ontology:cs_axiom_status(collective_harm_prevention_can_override_consent, holdable).
narrative_ontology:cs_axiom_grounding('05901e1f-fbab-4a43-b695-345d47a7db4c', collective_harm_prevention_can_override_consent, instrumental).
narrative_ontology:cs_axiom('05901e1f-fbab-4a43-b695-345d47a7db4c', secondary, state_is_competent_arbiter_of_the_harm_balance).
narrative_ontology:cs_axiom_status(state_is_competent_arbiter_of_the_harm_balance, holdable).
narrative_ontology:cs_axiom_grounding('05901e1f-fbab-4a43-b695-345d47a7db4c', state_is_competent_arbiter_of_the_harm_balance, conventional).
narrative_ontology:cs_reference_frame('05901e1f-fbab-4a43-b695-345d47a7db4c', public_health_police_power).
narrative_ontology:cs_drift_state('05901e1f-fbab-4a43-b695-345d47a7db4c', post_covid_mandate_era, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('05901e1f-fbab-4a43-b695-345d47a7db4c', '').
narrative_ontology:cs_kernel_id(coercion_legitimacy_boundary__public_health_primary, coercion_legitimacy_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(coercion_legitimacy_boundary__public_health_primary, immunocompromised_persons).
narrative_ontology:constraint_beneficiary(coercion_legitimacy_boundary__public_health_primary, public_health_agencies).
narrative_ontology:constraint_beneficiary(coercion_legitimacy_boundary__public_health_primary, vaccine_manufacturers).
narrative_ontology:constraint_victim(coercion_legitimacy_boundary__public_health_primary, unvaccinated_workers).
narrative_ontology:constraint_victim(coercion_legitimacy_boundary__public_health_primary, conscientious_objectors).
narrative_ontology:constraint_victim(coercion_legitimacy_boundary__public_health_primary, quarantine_detainees).
narrative_ontology:constraint_victim(coercion_legitimacy_boundary__public_health_primary, school_children).
narrative_ontology:constraint_victim(coercion_legitimacy_boundary__public_health_primary, natural_immunity_holders).
narrative_ontology:constraint_vindicates(coercion_legitimacy_boundary__public_health_primary, herd_immunity_public_good).
narrative_ontology:constraint_vindicates(coercion_legitimacy_boundary__public_health_primary, police_power_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Determine the epidemiological threshold at which coercion becomes lawful, draft the mandate orders, and run the exemption machinery. Their budget, legal authority, and institutional standing grow with a successful mandate and shrink when one fails. They can revise or rescind their own guidance, which makes them the seat with the most control over the constraint's intensity.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__public_health_primary, public_health_agencies, agenda_setter,
    institutional, generational, mobile, national).

% Sell the products whose demand mandates stabilize, and in several jurisdictions hold statutory immunity from liability for adverse effects, with compensation routed through public funds. They do not administer the mandate, but the uptake the mandate secures shows up as revenue. They can exit any single market; their licenses are global.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__public_health_primary, vaccine_manufacturers, beneficiary,
    organized, generational, mobile, global).

% Cannot mount protective immunity themselves, so their protection is a share of the immunity of the people around them. Mandates raise that share; when mandates fall they carry the risk with no choice of their own. They cannot leave the shared environment, and they are counted in the justification for coercion they do not administer.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__public_health_primary, immunocompromised_persons, beneficiary,
    powerless, biographical, constrained, national).

% Face loss of employment, unpaid leave, or testing costs if they decline a required intervention. They have little legal leverage, often cannot afford to relocate or litigate, and the mandate arrives as a condition of keeping their livelihood. Some hold medical or religious grounds; the burden falls hardest on those with the fewest resources to contest it.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__public_health_primary, unvaccinated_workers, payer,
    powerless, biographical, trapped, national).

% Refuse on religious, ethical, or political grounds and depend on exemption processes that exist in some jurisdictions and not others. Their objection is legible to courts and sometimes to legislatures, which gives them more traction than a worker without counsel. Where exemptions are narrow they face the same exclusion as anyone else.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__public_health_primary, conscientious_objectors, payer,
    moderate, biographical, constrained, national).

% Are confined, sometimes in secure facilities, for an infectious period they did not choose. Courts have upheld detention for noncompliant tuberculosis patients and for suspected contacts during outbreaks. They have almost no exit besides compliance or a court challenge they rarely reach, and their liberty is what the constraint takes.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__public_health_primary, quarantine_detainees, payer,
    powerless, immediate, trapped, local).

% Receive the injections that satisfy school-entry requirements, usually through a parent's consent, without legal capacity to refuse or to choose an exemption. If a parent objects the child may be excluded from school; if the parent consents the child has no veto. They carry the medical risk and the educational consequence of either branch.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__public_health_primary, school_children, payer,
    powerless, biographical, trapped, national).

% Recovered from the disease and carry protection comparable to vaccination, but are counted as unvaccinated and left out of most exemption categories. They would argue that the mandate imposes a cost on them without a corresponding prevention gain. They are not admitted to the policy conversation, and prior infection is not a recognized status in most regimes.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__public_health_primary, natural_immunity_holders, excluded,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(coercion_legitimacy_boundary__public_health_primary, natural_immunity_holders, payer).

% Adjudicate the boundary between the police power and bodily integrity. They set the standard of review, defer to agencies in ordinary times, and narrow the power when the emergency passes. Their rulings decide how much coercion survives, while they bear neither the disease risk nor the intervention.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__public_health_primary, constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(coercion_legitimacy_boundary__public_health_primary, public_health_agencies).
narrative_ontology:fixing_cost_class(coercion_legitimacy_boundary__public_health_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Controls the externality of communicable disease. A person who stays susceptible raises transmission risk for others, including people who cannot be vaccinated, and no voluntary or market mechanism prices that risk. Coordinated compulsion sustains herd immunity, protects hospital surge capacity, and is the only containment tool available before treatments exist for a novel pathogen.
% TRANSFER_FUNCTION: Moves bodily compliance from those subject to the mandate to the state and, through the state, to the protected population: unvaccinated people are excluded from workplaces, schools, and public spaces, and detainees lose their liberty, so that immunocompromised people and the general population receive reduced transmission risk. Fines and testing costs move money to the state; vaccine purchase and liability protection move money to manufacturers and providers.
% ABSENT_VOICES: People with prior-infection immunity, incarcerated people under public health orders, children whose parents disagree with each other, and residents of low-income countries excluded from vaccine supply would all have standing to object. Detained and incarcerated people and those without counsel have no seat in the conversation and appear only through litigation filed on their behalf.
% DISAPPEARANCE_RATIONALE: School-entry requirements are load-bearing for childhood coverage, occupational mandates for hospital workforce immunity, and quarantine powers are the only containment tool for a pathogen without countermeasures. If the power vanished overnight, coverage would drift down over years, outbreak response would lose its coercive backstop, and surge planning would lose its main lever, with immunocompromised people bearing the first-order risk. Some of the rearranging would be welcomed (the coercion ends, exemption fights become moot) and some would be costly (disease control weakens).
% FOUNDING_PROBLEM: Contagious disease is a negative externality and a collective-action failure: individual decisions about vaccination and exposure do not account for the risk imposed on people who cannot protect themselves, and voluntary uptake undershoots the level that protects the population. Before treatments exist, the state also needs the power to separate the infected from the susceptible.
% FOUNDING_PROBLEM_CORROBORATION: Independent epidemiologists and modeling groups outside the agencies attest that under-vaccination produces real outbreaks (measles resurgence where coverage falls), corroborating the externality story for some diseases. Disability-rights and civil-liberties organizations and dissenting clinicians attest that coercion has become detached from the acute problem in many applications (school mandates for diseases at near-zero incidence; COVID mandates whose transmission-blocking effect was weaker than claimed) and that the burden falls on those with the least power. The manufacturer and agency beneficiaries do not corroborate the founding problem from outside their own interest.
narrative_ontology:disappearance_verdict(coercion_legitimacy_boundary__public_health_primary, world_rearranges).
narrative_ontology:founding_problem_status(coercion_legitimacy_boundary__public_health_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(coercion_legitimacy_boundary__public_health_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(coercion_legitimacy_boundary__public_health_primary, 'none', 1).
narrative_ontology:epsilon_provenance(coercion_legitimacy_boundary__public_health_primary, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(coercion_legitimacy_boundary__public_health_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(coercion_legitimacy_boundary__public_health_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(coercion_legitimacy_boundary__public_health_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for the standing arrangement, not for the reading's ideal. Extractiveness is 0.72: compliance is secured by material consequences (exclusion from work and school, fines, testing costs, confinement) and the coercion reaches people who did not consent, including children. Suppression is 0.75 and is a raw structural property: the mandate does not persist because participants prefer it but because noncompliant people are excluded from institutions, and it would collapse quickly without that enforcement. Theater is 0.28: disease control is real, but a share of enforcement defends mandates whose disease target is at near-zero incidence or whose transmission benefit was overstated, and the apparatus reproduces itself independently of the epidemiological case. Accessibility collapse is 0.55 because exemptions, relocation, and litigation remain real exits for some seats while others have none. Resistance is 0.62 from litigation, refusal movements, and dissent inside the professions. The claimed type is tangled_rope, authored from the structure (real coordination plus asymmetric extraction plus active enforcement), independently of the metrics. All three series run on one shared time grid (0, 20, 40, 60, 80, 100, 120), tracing the constraint's modern history: earliest statutory compulsion, interwar expansion when the same police power was upheld for eugenic sterilization, a mid-century dip as treatment capacity grew, vaccine-schedule expansion, emergency-powers growth, the high-enforcement peak, and post-emergency retrenchment.
 *
 * PERSPECTIVAL GAP:
 *   From the agency seat the constraint is a coordination tool with a real public good and a bounded cost. From the unvaccinated worker seat it is an imposed condition on livelihood with no individual benefit and no realistic exit. From the immunocompromised seat it is protection purchased by other people's coercion. From the manufacturer seat it is a stabilized market. From the detained seat it is straightforwardly loss of liberty. The engine computes the per-seat types from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit toward d = 0: immunocompromised persons receive the protective externality, agencies receive compliance and authority, manufacturers receive stabilized demand. Victims sit toward d = 1: workers, children, and detainees have trapped exits and bear the coercion directly; conscientious objectors are constrained rather than trapped because exemption processes and courts give them some recourse; natural immunity holders bear the mandate while being excluded from the exemption conversation. Courts are an analytical seat: they shape the constraint without bearing its costs or collecting its gains.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate's function has atrophied unevenly rather than died. For high-transmission diseases and for novel pathogens before countermeasures, the founding problem is live and the coordination function is real. For mandates attached to diseases at near-zero incidence, and for the period when COVID mandates were justified by transmission claims the evidence did not support, the apparatus persisted after its function had thinned, which is the piton tendency inside an otherwise coordinating constraint. The R5 status is therefore contested, not dead: reading it as dead would mislabel the live core, and reading it as live would absolve the atrophied periphery. The tangled_rope claim keeps both facts: a pure rope reading would treat all the coercion as necessary overhead, a pure snare reading would treat the coordination as pure cover, and neither survives the structure.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_public_health_primary,
    'This constraint is one reading of the coercion_legitimacy_boundary kernel; what would the sibling readings change structurally?',
    'Generate the sibling constraints and compare their authored metrics on the same referent: bodily_autonomy_primary would move unvaccinated people from coerced subjects to rights-holders and treat the immunocompromised as third parties rather than beneficiaries, raising epsilon and denying the coordination function; proportionality_reading would make epsilon disease-specific, high for measles and low for influenza, splitting one constraint into a disease family.',
    'If the siblings measure similar epsilon on the same referent, the kernel is one constraint seen from different seats; if epsilon diverges widely, the readings are structurally distinct constraints and the family is the correct representation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_public_health_primary, conceptual, 'Committer-frame provenance: this story is the public_health_primary reading of the coercion_legitimacy_boundary kernel.').

omega_variable(
    mandate_coverage_effect,
    'Do mandates raise coverage materially above what voluntary uptake with access, persuasion, and nudges would achieve?',
    'Natural experiments across jurisdictions with different mandate strictness, controlling for access and trust; exemption-rate studies; comparison of coverage before and after mandate removal.',
    'If mandates add little coverage, the coordination story is largely cover for institutional authority and the constraint is closer to a snare; if they add substantially, the extraction is the price of a real public good and the tangled_rope reading holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mandate_coverage_effect, empirical, 'Whether coercion buys coverage that voluntary measures could not.').

omega_variable(
    burden_distribution,
    'Is the burden of compulsion concentrated on the powerless or distributed across classes?',
    'Compare exemption rates, litigation outcomes, and employment consequences by income, race, and occupation; track who is detained for quarantine noncompliance.',
    'Concentration on the powerless would raise effective extraction for those seats and support a snare reading at them; distribution would support a coordination-with-cost reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(burden_distribution, empirical, 'Distributional incidence of the coercion.').

omega_variable(
    gain_capture_public_good_vs_institution,
    'Do the gains of the mandate accrue to the protected population as a public good, or to the institutions and firms that administer and supply it?',
    'Decompose the surplus: manufacturer revenue and agency budget growth attributable to mandates against measured health gains for immunocompromised people; a capture reading is supported if institutional gains persist after mandates are shown not to add coverage.',
    'If capture dominates, the constraint is snare-flavored and gain_flow should name an institutional seat; if the protective good dominates, the receipt is diffuse and the tangled_rope reading is supported.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_capture_public_good_vs_institution, conceptual, 'Whether the receipt is a public good or an institutional rent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(coercion_legitimacy_boundary__public_health_primary, 0, 120).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(coer_tr_t0, coercion_legitimacy_boundary__public_health_primary, theater_ratio, 0, 0.1).
narrative_ontology:measurement(coer_tr_t20, coercion_legitimacy_boundary__public_health_primary, theater_ratio, 20, 0.15).
narrative_ontology:measurement(coer_tr_t40, coercion_legitimacy_boundary__public_health_primary, theater_ratio, 40, 0.2).
narrative_ontology:measurement(coer_tr_t60, coercion_legitimacy_boundary__public_health_primary, theater_ratio, 60, 0.18).
narrative_ontology:measurement(coer_tr_t80, coercion_legitimacy_boundary__public_health_primary, theater_ratio, 80, 0.22).
narrative_ontology:measurement(coer_tr_t100, coercion_legitimacy_boundary__public_health_primary, theater_ratio, 100, 0.36).
narrative_ontology:measurement(coer_tr_t120, coercion_legitimacy_boundary__public_health_primary, theater_ratio, 120, 0.28).

% Extraction over time
narrative_ontology:measurement(coer_be_t0, coercion_legitimacy_boundary__public_health_primary, base_extractiveness, 0, 0.64).
narrative_ontology:measurement(coer_be_t20, coercion_legitimacy_boundary__public_health_primary, base_extractiveness, 20, 0.66).
narrative_ontology:measurement(coer_be_t40, coercion_legitimacy_boundary__public_health_primary, base_extractiveness, 40, 0.56).
narrative_ontology:measurement(coer_be_t60, coercion_legitimacy_boundary__public_health_primary, base_extractiveness, 60, 0.58).
narrative_ontology:measurement(coer_be_t80, coercion_legitimacy_boundary__public_health_primary, base_extractiveness, 80, 0.62).
narrative_ontology:measurement(coer_be_t100, coercion_legitimacy_boundary__public_health_primary, base_extractiveness, 100, 0.76).
narrative_ontology:measurement(coer_be_t120, coercion_legitimacy_boundary__public_health_primary, base_extractiveness, 120, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(coer_su_t0, coercion_legitimacy_boundary__public_health_primary, suppression_requirement, 0, 0.62).
narrative_ontology:measurement(coer_su_t20, coercion_legitimacy_boundary__public_health_primary, suppression_requirement, 20, 0.64).
narrative_ontology:measurement(coer_su_t40, coercion_legitimacy_boundary__public_health_primary, suppression_requirement, 40, 0.56).
narrative_ontology:measurement(coer_su_t60, coercion_legitimacy_boundary__public_health_primary, suppression_requirement, 60, 0.58).
narrative_ontology:measurement(coer_su_t80, coercion_legitimacy_boundary__public_health_primary, suppression_requirement, 80, 0.64).
narrative_ontology:measurement(coer_su_t100, coercion_legitimacy_boundary__public_health_primary, suppression_requirement, 100, 0.84).
narrative_ontology:measurement(coer_su_t120, coercion_legitimacy_boundary__public_health_primary, suppression_requirement, 120, 0.75).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(coercion_legitimacy_boundary__public_health_primary, enforcement_mechanism).
narrative_ontology:affects_constraint(coercion_legitimacy_boundary__public_health_primary, coercion_legitimacy_boundary__bodily_autonomy_primary).
narrative_ontology:affects_constraint(coercion_legitimacy_boundary__public_health_primary, coercion_legitimacy_boundary__proportionality_reading).

% DUAL FORMULATION NOTE:
% The coercion_legitimacy_boundary kernel decomposes into three readings that share one referent (state-compelled medical intervention) but author different epsilon and different victim sets. public_health_primary (this story) treats autonomy as defeasible and places unvaccinated people in the victim set with immunocompromised people as beneficiaries. bodily_autonomy_primary denies that any collective benefit can justify non-consensual intervention and would author higher epsilon with the coerced as the central victims. proportionality_reading makes epsilon disease-specific and would split into a disease family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
