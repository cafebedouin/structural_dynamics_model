% ============================================================================
% CONSTRAINT STORY: mandate_legitimacy_scope__public_health_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_mandate_legitimacy_scope__public_health_primary, []).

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
 *   constraint_id: mandate_legitimacy_scope__public_health_primary
 *   human_readable: Vaccination Mandate Legitimacy - Public-Health-Primary Reading
 *   domain: public_health/constitutional_law/bioethics
 *
 * SUMMARY:
 *   This is the public_health_primary reading of the kernel
 *   mandate_legitimacy_scope: state authority to compel vaccination is
 *   legitimate when necessary to protect vulnerable populations from serious
 *   harm. The arrangement under contest is the standing
 *   vaccination-requirement regime (school-entry conditions, employment
 *   conditions, penalties, and the exemption apparatus) as operated in
 *   liberal democracies across a thirty-year interval, mapped here to
 *   1995-2025. Read from this seat, the requirement is primarily a
 *   coordination device: it maintains a shared immunity pool that people who
 *   cannot vaccinate depend on entirely, and it asks those who can vaccinate
 *   to carry a reciprocal duty toward them. The same structure is not pure
 *   coordination. It excludes refusers from school and work, transfers
 *   assured demand to manufacturers who are largely insulated from liability,
 *   and imposes rare but serious harms on a small number of compliant people.
 *   The metrics describe that mixed structure; the claimed type records my
 *   judgment that it is a hybrid rather than either a rope or a snare.
 *
 * KEY AGENTS:
 *   - immunocompromised_patients: Primary beneficiary and residual-risk bearer (powerless/trapped) - depend on others' immunity and cannot leave the shared environment
 *   - unvaccinated_adults: Primary cost bearer (moderate/constrained) - face exclusion and coercion; carry the reading's reciprocal duty
 *   - vaccine_injured_patients: Cost bearer (powerless/trapped) - complied, were harmed, compensation is capped and hard to win
 *   - vaccine_manufacturers: Concentrated beneficiary (powerful/mobile) - assured demand plus liability protection
 *   - school_children: Beneficiary and subject (powerless/trapped) - protected at population level and vaccinated without consent
 *   - state_public_health_authority: Agenda setter (institutional/mobile) - administers and can rescind the requirement
 *   - constitutional_courts: Analytical observer (institutional/analytical) - bound the requirement without collecting or bearing
 *   - future_adverse_effect_cohorts: Excluded (powerless/trapped) - no representation in the process that scopes requirements
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(mandate_legitimacy_scope__public_health_primary, 0.62).
domain_priors:suppression_score(mandate_legitimacy_scope__public_health_primary, 0.7).
domain_priors:theater_ratio(mandate_legitimacy_scope__public_health_primary, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(mandate_legitimacy_scope__public_health_primary, extractiveness, 0.62).
narrative_ontology:constraint_metric(mandate_legitimacy_scope__public_health_primary, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(mandate_legitimacy_scope__public_health_primary, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(mandate_legitimacy_scope__public_health_primary, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(mandate_legitimacy_scope__public_health_primary, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(mandate_legitimacy_scope__public_health_primary, tangled_rope).
narrative_ontology:human_readable(mandate_legitimacy_scope__public_health_primary, "Vaccination Mandate Legitimacy - Public-Health-Primary Reading").
narrative_ontology:topic_domain(mandate_legitimacy_scope__public_health_primary, "public_health/constitutional_law/bioethics").

domain_priors:requires_active_enforcement(mandate_legitimacy_scope__public_health_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(mandate_legitimacy_scope__public_health_primary, '110e1197-cc0a-474d-90a7-2e6e56d62079').
narrative_ontology:cs_kernel_codification('110e1197-cc0a-474d-90a7-2e6e56d62079', formalized).
narrative_ontology:cs_authority_grounding('110e1197-cc0a-474d-90a7-2e6e56d62079', expertise).
narrative_ontology:cs_interpretation_layer_present('110e1197-cc0a-474d-90a7-2e6e56d62079').
narrative_ontology:cs_reading_relation('110e1197-cc0a-474d-90a7-2e6e56d62079', mandate_legitimacy_scope__bodily_autonomy_primary, coexists_with).
narrative_ontology:cs_reading_relation('110e1197-cc0a-474d-90a7-2e6e56d62079', mandate_legitimacy_scope__proportionality_reading, influences).
narrative_ontology:cs_axiom('110e1197-cc0a-474d-90a7-2e6e56d62079', foundational, harm_to_vulnerable_third_parties_grounds_compulsion).
narrative_ontology:cs_axiom_status(harm_to_vulnerable_third_parties_grounds_compulsion, holdable).
narrative_ontology:cs_axiom_grounding('110e1197-cc0a-474d-90a7-2e6e56d62079', harm_to_vulnerable_third_parties_grounds_compulsion, deontological).
narrative_ontology:cs_axiom('110e1197-cc0a-474d-90a7-2e6e56d62079', secondary, unvaccinated_bear_reciprocal_duty_to_the_non_vaccinable).
narrative_ontology:cs_axiom_status(unvaccinated_bear_reciprocal_duty_to_the_non_vaccinable, holdable).
narrative_ontology:cs_axiom_grounding('110e1197-cc0a-474d-90a7-2e6e56d62079', unvaccinated_bear_reciprocal_duty_to_the_non_vaccinable, deontological).
narrative_ontology:cs_reference_frame('110e1197-cc0a-474d-90a7-2e6e56d62079', public_health_necessity_standard).
narrative_ontology:cs_drift_state('110e1197-cc0a-474d-90a7-2e6e56d62079', post_emergency_mandate_litigation, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('110e1197-cc0a-474d-90a7-2e6e56d62079', '').
narrative_ontology:cs_kernel_id(mandate_legitimacy_scope__public_health_primary, mandate_legitimacy_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(mandate_legitimacy_scope__public_health_primary, immunocompromised_patients).
narrative_ontology:constraint_beneficiary(mandate_legitimacy_scope__public_health_primary, school_children).
narrative_ontology:constraint_beneficiary(mandate_legitimacy_scope__public_health_primary, vaccine_manufacturers).
narrative_ontology:constraint_victim(mandate_legitimacy_scope__public_health_primary, unvaccinated_adults).
narrative_ontology:constraint_victim(mandate_legitimacy_scope__public_health_primary, vaccine_injured_patients).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(mandate_legitimacy_scope__public_health_primary, immunocompromised_patients).
narrative_ontology:constraint_victim(mandate_legitimacy_scope__public_health_primary, school_children).
narrative_ontology:constraint_vindicates(mandate_legitimacy_scope__public_health_primary, police_power_doctrine).
narrative_ontology:constraint_vindicates(mandate_legitimacy_scope__public_health_primary, herd_immunity_protection_principle).
narrative_ontology:constraint_vindicates(mandate_legitimacy_scope__public_health_primary, reciprocal_duty_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets school-entry and employment vaccination requirements, defines the exemption categories, and enforces them through exclusion from school, work, and in some places public benefits. Justifies each requirement with a necessity finding tied to outbreak risk and to the vulnerability of people who cannot vaccinate. Because it can amend, suspend, or rescind the mandate, it holds discretion no other seat has.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__public_health_primary, state_public_health_authority, agenda_setter,
    institutional, generational, mobile, national).

% Review mandates against constitutional limits (bodily integrity, due process, free exercise) and against the necessity showing. They neither collect from the mandate nor bear it; they decide how far it may reach, and their rulings are the main channel through which dissenting seats are heard.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__public_health_primary, constitutional_courts, observer,
    institutional, generational, analytical, national).

% Transplant recipients, people on chemotherapy, and people with primary immune deficiency who cannot mount a protective response to most vaccines. They depend on everyone else's immunity in hospitals, schools, and public transport, and they receive the protection the mandate produces. They also carry residual risk from imperfect coverage, and clinical staff applying a standard schedule sometimes press vaccination on them despite contraindications. They cannot leave the shared environment.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__public_health_primary, immunocompromised_patients, beneficiary,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(mandate_legitimacy_scope__public_health_primary, immunocompromised_patients, payer).

% Adults who decline one or more required vaccines for medical, religious, or other reasons. They bear exclusion of their children from school, exclusion from some employment and public accommodations, and in some jurisdictions penalties or benefit conditions. Under this reading they also carry a reciprocal duty toward people who cannot be vaccinated. Their options are to vaccinate, to claim a narrowing exemption, to litigate, or to relocate.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__public_health_primary, unvaccinated_adults, payer,
    moderate, biographical, constrained, national).

% The small number of people who suffer serious adverse events after complying with a requirement (anaphylaxis, myocarditis, Guillain-Barre syndrome, demyelinating injury). They did what was asked and carry lasting medical and financial harm. They cannot anticipate or exit it, and compensation runs through statutory injury programs with strict causation tables and capped awards.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__public_health_primary, vaccine_injured_patients, payer,
    powerless, biographical, trapped, national).

% Produce the required products and receive assured demand with low uncertainty, often backed by public purchasing and statutory liability protections that shield them from most tort claims arising from the products. They do not administer the requirement and bear little of its coercion; they gain from its stability.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__public_health_primary, vaccine_manufacturers, beneficiary,
    powerful, generational, mobile, global).

% They receive the protections of population immunity in childhood and at school, and they also undergo the vaccinations themselves without consent, through parents or guardians, as a condition of attendance. Their exit is not theirs to exercise.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__public_health_primary, school_children, beneficiary,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(mandate_legitimacy_scope__public_health_primary, school_children, payer).

% People who do not yet exist and who will bear whatever long-term harms the required products cause. They cannot testify, litigate, or vote, and no institution in the mandate process is charged with representing them beyond indirect safety review.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__public_health_primary, future_adverse_effect_cohorts, excluded,
    powerless, generational, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(mandate_legitimacy_scope__public_health_primary, diffuse).
narrative_ontology:fixing_cost_class(mandate_legitimacy_scope__public_health_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains population immunity as a shared good: individual vaccination decisions carry large externalities in both directions, and the requirement solves the assurance problem for people who cannot vaccinate by keeping transmission low without forcing each person to assess a complex risk alone.
% TRANSFER_FUNCTION: Moves risk and cost: reduced transmission flows to people who cannot mount immunity; bodily exposure, exclusion, and rare harms fall on people who must vaccinate or refuse; assured demand and limited liability flow to manufacturers; public funds flow to purchasing and to injury compensation.
% ABSENT_VOICES: People who will suffer rare adverse effects cannot be identified in advance and so are never seated when requirements are scoped; immunocompromised patients are the stated justification yet rarely sit at the table where exemptions and rollbacks are decided; children have no vote over what is done to them. Dissent is heard mainly through litigation after the rule is made.
% DISAPPEARANCE_RATIONALE: If the requirement vanished overnight, school-entry conditions would lapse and coverage would fall fastest in clusters that are already under-vaccinated; measles and pertussis outbreaks would grow and immunocompromised people would bear the first and worst of it; manufacturers would lose assured demand; the exemption apparatus and the litigation industry around it would disappear; and some adults would keep vaccinating voluntarily while others would not. Protection would not vanish uniformly, it would redistribute toward those with the most information and resources.
% FOUNDING_PROBLEM: In the pre-vaccine and early-vaccine eras, smallpox, polio, diphtheria, and measles killed and disabled large numbers, and the people at greatest risk (infants, the immunocompromised, people with contraindications) could not protect themselves through their own choices. Individual uptake under-supplied protection for exactly those people.
% FOUNDING_PROBLEM_CORROBORATION: The state authority and pediatric and public-health bodies attest the problem is still live, citing measles and pertussis outbreaks, polio importations, and immunocompromised mortality. Independent epidemiologic data support a real residual burden, but it is concentrated in under-vaccinated clusters that requirements reach unevenly. Opponents and some outside researchers attest that the most feared diseases are controlled or eradicated and that newer requirements (for example seasonal COVID vaccines in healthy adults) rest on weaker necessity evidence; several courts have partly agreed. Manufacturers also attest the problem is live, but they are a benefiting party, so their testimony carries less weight than the independent data.
narrative_ontology:disappearance_verdict(mandate_legitimacy_scope__public_health_primary, world_rearranges).
narrative_ontology:founding_problem_status(mandate_legitimacy_scope__public_health_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(mandate_legitimacy_scope__public_health_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(mandate_legitimacy_scope__public_health_primary, 'none', 1).
narrative_ontology:epsilon_provenance(mandate_legitimacy_scope__public_health_primary, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(mandate_legitimacy_scope__public_health_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(mandate_legitimacy_scope__public_health_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(mandate_legitimacy_scope__public_health_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.62 because the coercion is real and non-trivial (exclusion, penalties, bodily imposition) and because part of the value flows to manufacturers through assured demand and liability protection, while the health benefit is delivered as an unpriced public good. Suppression is 0.70: persistence depends on active enforcement (school exclusion, employment conditions) rather than on each participant's preference, and exemption categories are administratively narrowed. Accessibility collapse is 0.50 because within a requiring jurisdiction the alternatives (exemption, refusal with exclusion, relocation) remain real though costly, and the landscape is fragmented across jurisdictions. Resistance is 0.55: organized litigation, anti-mandate political movements, and noncompliance are substantial, as is medical and public support for core childhood requirements. Theater is 0.35: exemption review, advisory-committee process, and consent ritual are partly performative, but most of the apparatus does operational work. The temporal series share one seven-point grid (0,5,10,15,20,25,30 = 1995-2025), so every metric is authored at every examined point: suppression peaks in the 2020-2022 emergency period and subsides after the post-2022 litigation rollback, while extractiveness and theater keep rising as the number of required products and the administrative apparatus grow.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter's seat the requirement is a protective instrument it administers and can retune. From the immunocompromised seat it is the only thing between them and an environment they cannot leave - they receive protection and are still pressed toward contraindicated vaccination by staff applying a standard schedule. From the unvaccinated seat it is an imposed medical intervention with an exclusion penalty, and the reciprocal-duty framing is experienced as the state doing their moral reasoning for them. From the injured seat it is a bargain they kept and were harmed by, with compensation that is capped and difficult. From the manufacturer seat it is stable demand with limited downside. The engine computes these divergences from the declared seats; the claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: immunocompromised_patients (direct protection they cannot produce themselves), school_children (protected at population level), vaccine_manufacturers (assured demand and liability shield). Victims: unvaccinated_adults (coercion and exclusion), vaccine_injured_patients (serious harm after compliance). Directionality runs from target to beneficiary: the unvaccinated and the injured sit near the target end (trapped or constrained exit, costs without matching receipts); the immunocompromised sit near the beneficiary end despite being powerless; manufacturers sit at the beneficiary end with the most mobility. Immunocompromised patients are declared with a secondary payer role because they also bear residual risk and face pressure toward contraindicated products.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is only partly solved: the major childhood diseases are controlled and smallpox is gone, while measles and pertussis persist in under-vaccinated clusters and immunocompromised people remain genuinely dependent. Parts of the apparatus could therefore be drifting toward inertia where the disease threat is gone but institutional and market structures continue. The classification guards against both errors. It is not a snare claim, because the coordination function is real and independently attested and the primary beneficiaries are not the manufacturers. It is not a rope claim, because coercion, exclusion, capped harm compensation, and manufacturer rents are structural. Theater at 0.35 is the authored check on the inertia question: a fully inertial requirement would show theater above 0.5 with a weakening functional record, and this series does not.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    epsilon_referent_mandate_vs_absence,
    'Is epsilon assessed for the standing requirement regime or for the no-requirement baseline it displaces?',
    'Pre-register the referent before comparing readings: assess both arrangements with the same metric definitions on the same population, and check whether the ranking of readings reverses between referents.',
    'This reading assigns a moderate epsilon to the requirement (coercion, exclusion, adverse events, manufacturer rents) but a higher one to its absence, where immunocompromised people bear transmission risk they cannot avoid. If the referent is the no-requirement baseline the reading''s epsilon is high; if it is the requirement it is moderate. The beneficiary and victim sets swap between referents.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(epsilon_referent_mandate_vs_absence, conceptual, 'Which arrangement the extraction score refers to.').

omega_variable(
    kernel_reading_instantiation,
    'What does this reading change relative to its sibling readings of the same kernel?',
    'Compare the three readings'' authored epsilon, beneficiary and victim sets, and axiom sets for the same requirement arrangement; disagreement localizes to the consent boundary (autonomy reading) or the necessity test (proportionality reading).',
    'If the siblings converge on the same structure, the kernel is not genuinely contested and the readings should collapse into one constraint. If they diverge, the divergence itself is the measurement.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_instantiation, conceptual, 'Committer structure: this is one reading (public_health_primary) of kernel mandate_legitimacy_scope.').

omega_variable(
    coordination_coercion_separability,
    'Can protection of people who cannot vaccinate be achieved without compulsion - by persuasion, access improvements, or targeted prophylaxis?',
    'Compare coverage and outbreak outcomes in jurisdictions that removed requirements against those that kept them, controlling for exemption ease, and test whether voluntary uptake sustains herd thresholds for the specific diseases.',
    'If protection is achievable without compulsion, the extraction is not a necessary cost of coordination and the constraint reads closer to a snare. If not, the coercion is load-bearing and the tangled-rope claim is the honest one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_coercion_separability, empirical, 'Whether the coordination function is separable from the coercion.').

omega_variable(
    adverse_event_attribution,
    'How much of the observed serious harm following required vaccination is causally attributable to the product, and who should bear it?',
    'Large linked-database studies with pre-specified outcomes, plus review of statutory injury compensation decisions, which currently use strict causation tables and capped awards.',
    'If attributable harm is larger than the compensation system recognizes, the victim set is undercounted and extraction is higher than authored. If smaller, that payer seat is mostly theoretical.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(adverse_event_attribution, empirical, 'The size and compensation of adverse-event harms.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(mandate_legitimacy_scope__public_health_primary, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mand_tr_t0, mandate_legitimacy_scope__public_health_primary, theater_ratio, 0, 0.12).
narrative_ontology:measurement(mand_tr_t5, mandate_legitimacy_scope__public_health_primary, theater_ratio, 5, 0.15).
narrative_ontology:measurement(mand_tr_t10, mandate_legitimacy_scope__public_health_primary, theater_ratio, 10, 0.18).
narrative_ontology:measurement(mand_tr_t15, mandate_legitimacy_scope__public_health_primary, theater_ratio, 15, 0.22).
narrative_ontology:measurement(mand_tr_t20, mandate_legitimacy_scope__public_health_primary, theater_ratio, 20, 0.26).
narrative_ontology:measurement(mand_tr_t25, mandate_legitimacy_scope__public_health_primary, theater_ratio, 25, 0.3).
narrative_ontology:measurement(mand_tr_t30, mandate_legitimacy_scope__public_health_primary, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(mand_be_t0, mandate_legitimacy_scope__public_health_primary, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(mand_be_t5, mandate_legitimacy_scope__public_health_primary, base_extractiveness, 5, 0.48).
narrative_ontology:measurement(mand_be_t10, mandate_legitimacy_scope__public_health_primary, base_extractiveness, 10, 0.5).
narrative_ontology:measurement(mand_be_t15, mandate_legitimacy_scope__public_health_primary, base_extractiveness, 15, 0.53).
narrative_ontology:measurement(mand_be_t20, mandate_legitimacy_scope__public_health_primary, base_extractiveness, 20, 0.56).
narrative_ontology:measurement(mand_be_t25, mandate_legitimacy_scope__public_health_primary, base_extractiveness, 25, 0.6).
narrative_ontology:measurement(mand_be_t30, mandate_legitimacy_scope__public_health_primary, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(mand_su_t0, mandate_legitimacy_scope__public_health_primary, suppression_requirement, 0, 0.46).
narrative_ontology:measurement(mand_su_t5, mandate_legitimacy_scope__public_health_primary, suppression_requirement, 5, 0.48).
narrative_ontology:measurement(mand_su_t10, mandate_legitimacy_scope__public_health_primary, suppression_requirement, 10, 0.52).
narrative_ontology:measurement(mand_su_t15, mandate_legitimacy_scope__public_health_primary, suppression_requirement, 15, 0.56).
narrative_ontology:measurement(mand_su_t20, mandate_legitimacy_scope__public_health_primary, suppression_requirement, 20, 0.6).
narrative_ontology:measurement(mand_su_t25, mandate_legitimacy_scope__public_health_primary, suppression_requirement, 25, 0.72).
narrative_ontology:measurement(mand_su_t30, mandate_legitimacy_scope__public_health_primary, suppression_requirement, 30, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(mandate_legitimacy_scope__public_health_primary, enforcement_mechanism).
narrative_ontology:affects_constraint(mandate_legitimacy_scope__public_health_primary, mandate_legitimacy_scope__bodily_autonomy_primary).
narrative_ontology:affects_constraint(mandate_legitimacy_scope__public_health_primary, mandate_legitimacy_scope__proportionality_reading).

% DUAL FORMULATION NOTE:
% Constraint family: one kernel (mandate_legitimacy_scope), three readings. This file is the public_health_primary reading - the requirement is legitimate coordination when necessary to protect the vulnerable. The autonomy reading assesses the same arrangement with high epsilon (bodily integrity violated regardless of benefit) and places the unvaccinated as primary victims. The proportionality reading makes legitimacy conditional on severity, product safety, and less restrictive alternatives, and can read either way depending on the disease and product. They are linked rather than merged because their epsilon values differ widely on the same referent.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
