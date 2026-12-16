% ============================================================================
% CONSTRAINT STORY: legitimate_health_intervention__proportionality_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legitimate_health_intervention__proportionality_reading, []).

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
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: legitimate_health_intervention__proportionality_reading
 *   human_readable: Coercive Public Health Intervention under Proportionality Review
 *   domain: public_health/medical_ethics/constitutional_law
 *
 * SUMMARY:
 *   Communicable-disease control is the oldest exercise of coercive state
 *   power short of war, and its legitimacy is contested along one axis: how
 *   much restriction may be imposed for how much risk. This story is the
 *   proportionality reading of that kernel: intervention severity must track
 *   threat level, population harm and individual autonomy are both terms in
 *   the justification, and the weights between them are set by disease
 *   characteristics (transmissibility, case-fatality, countermeasure
 *   availability). The structure is conditional by construction: the same
 *   quarantine statute that is grossly disproportionate against seasonal
 *   influenza is near-proportionate against measles or a novel high-fatality
 *   respiratory pathogen, so the victim set expands and contracts with
 *   severity parameters rather than with formal rules. The arrangement is
 *   claimed as tangled rope: it performs a real coordination function
 *   (non-excludable transmission reduction plus a shared framework for
 *   allocating burden) while the burden concentrates on the confined, the
 *   captive, and the low-power, and the review doctrine meant to constrain it
 *   operates under substantial deference. The measurement series tracks one
 *   representative emergency cycle, T=0 pre-emergency baseline to T=48
 *   post-emergency judicial settlement, in which severity estimates fell
 *   while stringency persisted and then partially relaxed.
 *
 * KEY AGENTS:
 *   - public_health_authorities: primary agenda setter (institutional/arbitrage) â issues orders and sets severity thresholds
 *   - judicial_review_courts: secondary agenda setter and analytical observer (institutional/analytical) â applies proportionality review under deference
 *   - hospital_systems: concentrated beneficiary (institutional/mobile) â receives capacity protection and payment stability
 *   - general_public: diffuse beneficiary and secondary payer (organized/constrained) â receives non-excludable risk reduction, bears distributed costs
 *   - immunocompromised_people: justification-beneficiary and bearer of triage costs (powerless/constrained)
 *   - quarantined_individuals: primary target (powerless/constrained) â bears confinement and income loss
 *   - incarcerated_people: captive target (powerless/trapped) â no exit, no voice
 *   - nursing_home_residents: captive target (powerless/constrained) â their risk justifies bans on their visitors
 *   - essential_workers: target bearing continued exposure (moderate/constrained)
 *   - bodily_autonomy_advocates: excluded voice (organized/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legitimate_health_intervention__proportionality_reading, 0.55).
domain_priors:suppression_score(legitimate_health_intervention__proportionality_reading, 0.62).
domain_priors:theater_ratio(legitimate_health_intervention__proportionality_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legitimate_health_intervention__proportionality_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(legitimate_health_intervention__proportionality_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(legitimate_health_intervention__proportionality_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legitimate_health_intervention__proportionality_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(legitimate_health_intervention__proportionality_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legitimate_health_intervention__proportionality_reading, tangled_rope).
narrative_ontology:human_readable(legitimate_health_intervention__proportionality_reading, "Coercive Public Health Intervention under Proportionality Review").
narrative_ontology:topic_domain(legitimate_health_intervention__proportionality_reading, "public_health/medical_ethics/constitutional_law").

domain_priors:requires_active_enforcement(legitimate_health_intervention__proportionality_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legitimate_health_intervention__proportionality_reading, 'd0246551-1248-44c2-8ab8-f79e9f19bf71').
narrative_ontology:cs_kernel_codification('d0246551-1248-44c2-8ab8-f79e9f19bf71', formalized).
narrative_ontology:cs_authority_grounding('d0246551-1248-44c2-8ab8-f79e9f19bf71', distributed).
narrative_ontology:cs_reading_relation('d0246551-1248-44c2-8ab8-f79e9f19bf71', legitimate_health_intervention__public_health_primary, coexists_with).
narrative_ontology:cs_reading_relation('d0246551-1248-44c2-8ab8-f79e9f19bf71', legitimate_health_intervention__bodily_autonomy_primary, influences).
narrative_ontology:cs_axiom('d0246551-1248-44c2-8ab8-f79e9f19bf71', foundational, commensurable_autonomy_and_population_harm).
narrative_ontology:cs_axiom_status(commensurable_autonomy_and_population_harm, holdable).
narrative_ontology:cs_axiom_grounding('d0246551-1248-44c2-8ab8-f79e9f19bf71', commensurable_autonomy_and_population_harm, deontological).
narrative_ontology:cs_axiom('d0246551-1248-44c2-8ab8-f79e9f19bf71', secondary, severity_scaled_least_restrictive_means).
narrative_ontology:cs_axiom_status(severity_scaled_least_restrictive_means, holdable).
narrative_ontology:cs_axiom_grounding('d0246551-1248-44c2-8ab8-f79e9f19bf71', severity_scaled_least_restrictive_means, instrumental).
narrative_ontology:cs_reference_frame('d0246551-1248-44c2-8ab8-f79e9f19bf71', proportionate_necessity_framework).
narrative_ontology:cs_drift_state('d0246551-1248-44c2-8ab8-f79e9f19bf71', post_emergency_pandemic_settlement, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('d0246551-1248-44c2-8ab8-f79e9f19bf71', '').
narrative_ontology:cs_kernel_id(legitimate_health_intervention__proportionality_reading, legitimate_health_intervention).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legitimate_health_intervention__proportionality_reading, hospital_systems).
narrative_ontology:constraint_beneficiary(legitimate_health_intervention__proportionality_reading, general_public).
narrative_ontology:constraint_beneficiary(legitimate_health_intervention__proportionality_reading, immunocompromised_people).
narrative_ontology:constraint_victim(legitimate_health_intervention__proportionality_reading, quarantined_individuals).
narrative_ontology:constraint_victim(legitimate_health_intervention__proportionality_reading, incarcerated_people).
narrative_ontology:constraint_victim(legitimate_health_intervention__proportionality_reading, nursing_home_residents).
narrative_ontology:constraint_victim(legitimate_health_intervention__proportionality_reading, essential_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(legitimate_health_intervention__proportionality_reading, general_public).
narrative_ontology:constraint_victim(legitimate_health_intervention__proportionality_reading, immunocompromised_people).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issue the orders, set the severity thresholds, and control most of the data the proportionality judgment runs on. During an emergency their authority expands by delegation and they are rarely subject to the restrictions they impose. They could narrow guidance at low administrative cost, but face concentrated blame if they do, so the asymmetric cost of de-escalation is borne by them in reputation rather than in liberty.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__proportionality_reading, public_health_authorities, agenda_setter,
    institutional, generational, arbitrage, national).

% Review orders after the fact on compressed timelines. The doctrine they apply is nominally proportionality, but deference to the authority's factual findings means most challenges fail; their effective levers are procedural (requiring a hearing, narrowing a class of orders) rather than substantive. They bear none of the burden of the measures they sustain or strike.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__proportionality_reading, judicial_review_courts, agenda_setter,
    institutional, generational, analytical, national).
narrative_ontology:stakeholder_secondary_role(legitimate_health_intervention__proportionality_reading, judicial_review_courts, observer).

% Receive protected capacity and payment stability when transmission is suppressed: surge funding, reimbursement for emergency care, and avoidance of triage conditions. They advocate for restrictions while bearing few of them directly, though their staff carry the occupational exposure.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__proportionality_reading, hospital_systems, beneficiary,
    institutional, biographical, mobile, national).

% Receive reduced transmission risk whether or not they complied, since the benefit is non-excludable. They also bear the economic and social costs of restrictions, distributed unevenly across income and occupation. They vote and litigate, so the arrangement's continuation depends partly on their tolerance.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__proportionality_reading, general_public, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(legitimate_health_intervention__proportionality_reading, general_public, payer).

% Their elevated risk is cited as justification for population-level restrictions, which does reduce their exposure. They also bear the costs of the same severity framing: triage deprioritization, prolonged isolation, and denial of care when capacity is stressed. They rarely set the measures that invoke them.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__proportionality_reading, immunocompromised_people, beneficiary,
    powerless, immediate, constrained, regional).
narrative_ontology:stakeholder_secondary_role(legitimate_health_intervention__proportionality_reading, immunocompromised_people, payer).

% Confined by order, with lost income, separation from family, and legal exposure if they leave. They can formally challenge the order, but the hearing typically arrives after the confinement has done its work. Whether they are confined at all depends on severity parameters assigned to the pathogen, not on anything they did.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__proportionality_reading, quarantined_individuals, payer,
    powerless, immediate, constrained, local).

% Live in congregate settings where contact cannot be reduced by choice, subject to lockdowns, and last in line for testing, vaccination, and release. They cannot vote, litigate effectively, or leave, which makes them a captive population for whatever measures are applied. Their exposure is not part of the public justification in the way hospital capacity is.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__proportionality_reading, incarcerated_people, payer,
    powerless, immediate, trapped, local).

% Their own risk is used to justify bans on the visitors who sustain them, and they absorb isolation, restraint, and deprioritized care. Leaving the facility means losing the care arrangement they depend on, so exit exists on paper and not in practice. They have almost no standing in the proceedings that set their conditions.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__proportionality_reading, nursing_home_residents, payer,
    powerless, biographical, constrained, local).

% Required to keep working through the emergency while the restrictions are aimed at others. Their exposure is occupational and their ability to leave is constrained by income dependence. They bear both continued contact risk and the restrictions on the rest of their lives, with little voice in the severity parameters.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__proportionality_reading, essential_workers, payer,
    moderate, biographical, constrained, regional).

% Would argue that consent, not balancing, is the threshold for medical intervention, and that a framework in which autonomy is a weight to be traded is already tilted toward the authority. They litigate and comment but are not seated where severity thresholds are set.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__proportionality_reading, bodily_autonomy_advocates, excluded,
    organized, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legitimate_health_intervention__proportionality_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Reduces transmission of a communicable pathogen by changing contact patterns, and settles ex ante who must bear restrictions when risk is high. Both halves are genuine collective-action problems: the benefit of one person's restraint is non-excludable and the cost is concentrated, and without a shared standard for adjudicating burden every dispute would restart from first principles.
% TRANSFER_FUNCTION: Moves liberty, livelihood, and bodily exposure from the population at large onto the confined, the captive, and the low-power, who receive the least protection in exchange; the enforcement apparatus converts legal authority into compliance.
% ABSENT_VOICES: Incarcerated people, nursing-home residents, and detained immigrants have the largest exposure and the least representation in the proceedings that set restrictions; they would argue that their burden is fixed by parameters they cannot contest. Bodily-autonomy advocates and disability-rights critics are excluded from the threshold-setting tables. The future patient who needs the preserved hospital capacity is not in the room either, but benefits from it.
% DISAPPEARANCE_RATIONALE: Contagious disease would remain, so the coordination problem would not vanish; management would shift toward voluntary and market-mediated measures, workplaces and hospitals would rearrange around different risk pricing, and the burden would fall differently, probably less on captives and probably more unevenly on the vulnerable. Because positions and agents are organized around this arrangement, its disappearance rearranges the world rather than leaving it unchanged.
% FOUNDING_PROBLEM: Contagious disease spreads through contact; individual responses are uncoordinated; the cost of one person's restraint is concentrated while the benefit is shared; some authority must decide when coercion is justified, against whom, and for how long.
% FOUNDING_PROBLEM_CORROBORATION: Epidemiologists and immunologists outside the benefiting institutions attest the problem is live (measles resurgence, novel respiratory pathogens, antimicrobial resistance). Prisoner advocates, nursing-home resident advocates, disability-rights organizations, and civil-liberties litigants attest from outside the beneficiary set that application has drifted from the problem toward burden-shifting. Public health authorities attest the problem but not the drift; no beneficiary attests the proportionality gap independently.
narrative_ontology:disappearance_verdict(legitimate_health_intervention__proportionality_reading, world_rearranges).
narrative_ontology:founding_problem_status(legitimate_health_intervention__proportionality_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legitimate_health_intervention__proportionality_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legitimate_health_intervention__proportionality_reading, 'none', 1).
narrative_ontology:epsilon_provenance(legitimate_health_intervention__proportionality_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legitimate_health_intervention__proportionality_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legitimate_health_intervention__proportionality_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legitimate_health_intervention__proportionality_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are descriptive judgments about the arrangement at T=48, not tuned to the claimed type. Extractiveness 0.55: restrictions confer genuine risk reduction, but the burden is concentrated and weakly compensated, and the severity parameters that determine who is confined are set by authorities who bear none of them. Suppression 0.62: compliance is secured substantially by legal compulsion (fines, detention, exclusion from workplaces and schools), though challenge and refusal keep it from being near-total. Theater 0.40: proportionality review is real but frequently performative; the least-restrictive-means inquiry seldom defeats an order, and much of the hearing process yields procedure rather than relief. Accessibility collapse 0.40: less restrictive alternatives (voluntary measures, targeted protection, harm reduction) stay visible and known but are institutionally disfavored during an emergency. Resistance 0.60: litigation, refusal, protest, and open dissent from clinicians and ethicists are all substantial. The temporal series is cyclical, not monotone: escalation is fast and de-escalation is slow, and the asymmetry is itself part of the extraction mechanism, since each cycle leaves permanent powers behind. The oscillation between T=16 and T=40 is driven by both severity estimates and legal challenge; base properties are measured at the T=48 settlement.
 *
 * PERSPECTIVAL GAP:
 *   From the authority's seat the arrangement is protective administration: a fast-moving hazard, uncertain parameters, and a mandate to act before evidence is complete. From the hospital seat it is capacity insurance. From the confined and captive seats the same structure is enforced deprivation whose extent is set by parameters they cannot contest and whose orders they learn of after the fact. The engine computes these divergences from beneficiary/victim declarations and exit options; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   public_health_authorities, hospital_systems, general_public, and immunocompromised_people sit toward the beneficiary end: they receive risk reduction, capacity protection, or the authority to define the terms. general_public and immunocompromised_people are dual-positioned as secondary payers, so they sit nearer the symmetric center than the pure beneficiaries. quarantined_individuals, incarcerated_people, nursing_home_residents, and essential_workers are declared victims with constrained or trapped exit, so they sit near the full-target end. judicial_review_courts neither collect nor pay and land symmetric. bodily_autonomy_advocates are excluded from threshold-setting rather than targeted by it, and their seat is analytical. No directionality overrides are authored: the beneficiary/victim declarations plus exit options already differentiate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate has not outlived its function: the founding problem (contagious disease plus uncoordinated individual response) is live, so this is not a piton by mandate exhaustion. What has drifted is the weighting: severity parameters are revised asymmetrically, so measures invoked under an assumption of high lethality persist after the assumption falls. The classification keeps this from being misread in either direction. It is not pure extraction, because the transmission-reduction function is real and non-excludable and proportionality review does occasionally defeat an order. It is not pure coordination, because the burden falls on captive populations with no exit and no voice, and enforcement is active. Tangled rope is the honest middle: a genuine coordination function carrying asymmetric extraction through the same structure.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this proportionality reading and its sibling readings located?',
    'Nothing resolves it: the siblings differ on whether autonomy and population harm are commensurable at all (this reading and public_health_primary say yes with different weights; bodily_autonomy_primary says autonomy is a side constraint, not a term). Cross-reading comparison of the three constraint stories on the same referent.',
    'If autonomy is a side constraint rather than a weighted term, proportionality''s balancing structure is illegitimate exactly in the cases where the balance favors coercion, and this reading collapses toward public_health_primary.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This is one reading of the legitimate_health_intervention kernel; the disagreement is located at commensurability, not at disease facts.').

omega_variable(
    severity_weighting_function,
    'What function maps transmissibility and case-fatality rate onto the permissible severity of an intervention?',
    'Normative specification plus empirical calibration: derive weights from explicit ethical criteria (expected life-years lost, collapse risk, burden distribution) and test whether announced thresholds match the orders actually issued across diseases of differing severity.',
    'If no stable function is recoverable, ''weighted by disease characteristics'' is post-hoc rationalization and the conditional structure is cover for whatever the authority decides.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(severity_weighting_function, preference, 'What weights disease characteristics should carry against autonomy.').

omega_variable(
    marginal_effectiveness_of_coercive_measures,
    'Does each coercive measure reduce transmission by an amount proportionate to the burden it imposes, compared with available less restrictive alternatives?',
    'Natural experiments across jurisdictions with different timing and intensity, controlling for voluntary behavior change; measure burden in liberty, income, education, and morbidity.',
    'Where marginal effectiveness is low relative to burden, the measure is disproportionate under the reading''s own test and the measured extraction is not offset by coordination benefit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(marginal_effectiveness_of_coercive_measures, empirical, 'Whether burden and effect track each other per measure.').

omega_variable(
    parameter_instability_and_ratchet,
    'Are severity parameters revised as evidence arrives, and do restrictions ratchet down when severity estimates fall?',
    'Compare contemporaneous severity estimates at each time point with the stringency of measures in force, using publications available at the time rather than retrospective estimates.',
    'If measures persist after severity estimates fall, the conditional structure operates asymmetrically (easy to invoke, slow to release) and the arrangement is more extractive than a proportional reading would license.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(parameter_instability_and_ratchet, empirical, 'Whether the proportionality parameters are symmetric across escalation and de-escalation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legitimate_health_intervention__proportionality_reading, 0, 48).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(legi_tr_t0, legitimate_health_intervention__proportionality_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(legi_tr_t8, legitimate_health_intervention__proportionality_reading, theater_ratio, 8, 0.18).
narrative_ontology:measurement(legi_tr_t16, legitimate_health_intervention__proportionality_reading, theater_ratio, 16, 0.28).
narrative_ontology:measurement(legi_tr_t24, legitimate_health_intervention__proportionality_reading, theater_ratio, 24, 0.38).
narrative_ontology:measurement(legi_tr_t32, legitimate_health_intervention__proportionality_reading, theater_ratio, 32, 0.46).
narrative_ontology:measurement(legi_tr_t40, legitimate_health_intervention__proportionality_reading, theater_ratio, 40, 0.43).
narrative_ontology:measurement(legi_tr_t48, legitimate_health_intervention__proportionality_reading, theater_ratio, 48, 0.4).

% Extraction over time
narrative_ontology:measurement(legi_be_t0, legitimate_health_intervention__proportionality_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(legi_be_t8, legitimate_health_intervention__proportionality_reading, base_extractiveness, 8, 0.36).
narrative_ontology:measurement(legi_be_t16, legitimate_health_intervention__proportionality_reading, base_extractiveness, 16, 0.47).
narrative_ontology:measurement(legi_be_t24, legitimate_health_intervention__proportionality_reading, base_extractiveness, 24, 0.56).
narrative_ontology:measurement(legi_be_t32, legitimate_health_intervention__proportionality_reading, base_extractiveness, 32, 0.61).
narrative_ontology:measurement(legi_be_t40, legitimate_health_intervention__proportionality_reading, base_extractiveness, 40, 0.58).
narrative_ontology:measurement(legi_be_t48, legitimate_health_intervention__proportionality_reading, base_extractiveness, 48, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(legi_su_t0, legitimate_health_intervention__proportionality_reading, suppression_requirement, 0, 0.18).
narrative_ontology:measurement(legi_su_t8, legitimate_health_intervention__proportionality_reading, suppression_requirement, 8, 0.3).
narrative_ontology:measurement(legi_su_t16, legitimate_health_intervention__proportionality_reading, suppression_requirement, 16, 0.48).
narrative_ontology:measurement(legi_su_t24, legitimate_health_intervention__proportionality_reading, suppression_requirement, 24, 0.62).
narrative_ontology:measurement(legi_su_t32, legitimate_health_intervention__proportionality_reading, suppression_requirement, 32, 0.7).
narrative_ontology:measurement(legi_su_t40, legitimate_health_intervention__proportionality_reading, suppression_requirement, 40, 0.66).
narrative_ontology:measurement(legi_su_t48, legitimate_health_intervention__proportionality_reading, suppression_requirement, 48, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legitimate_health_intervention__proportionality_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(legitimate_health_intervention__proportionality_reading, legitimate_health_intervention__public_health_primary).
narrative_ontology:affects_constraint(legitimate_health_intervention__proportionality_reading, legitimate_health_intervention__bodily_autonomy_primary).

% DUAL FORMULATION NOTE:
% Kernel family decomposition of legitimate_health_intervention. The three readings share one referent (state coercion for disease control) and differ in the legitimacy criterion: proportionality weights autonomy and population harm by disease characteristics; public_health_primary weights population harm lexically; bodily_autonomy_primary treats consent as a side constraint. Per the epsilon-invariance principle they are separate constraints, not one constraint with a measurement parameter, because their victim sets and their epsilon values differ by disease severity.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
