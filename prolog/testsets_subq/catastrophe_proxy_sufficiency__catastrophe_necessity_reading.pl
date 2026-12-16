% ============================================================================
% CONSTRAINT STORY: catastrophe_proxy_sufficiency__catastrophe_necessity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_proxy_sufficiency__catastrophe_necessity_reading, []).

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
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: catastrophe_proxy_sufficiency__catastrophe_necessity_reading
 *   human_readable: Catastrophe Necessity: Irreducible Real-Stakes Requirement for Operational Competence
 *   domain: safety_engineering/organizational_learning
 *
 * SUMMARY:
 *   In safety-critical work, the strongest form of the claim that proxy
 *   catastrophes cannot substitute for real ones holds that only actual
 *   catastrophic events deliver the irreducible stress and uncertainty that
 *   maintain genuine competence. This file authors that reading of the
 *   catastrophe_proxy_sufficiency kernel. The reading presents itself as a
 *   limit of psychology and physics: real stakes cannot be simulated, so the
 *   residual can only be bought with real exposure. The standing arrangement
 *   under contest is the current hybrid regime, in which simulation supplies
 *   most training hours while real-event experience remains the certification
 *   standard; assessed by this reading's lights, that regime is extractive
 *   because it certifies competence in rare-event response without ever
 *   testing it, and because a credentialing establishment converts the
 *   requirement into gatekeeping authority. The story separates the limit
 *   claim (claimed as a natural constraint, emerges_naturally true) from the
 *   institutional operation (metrics authored independently: substantial
 *   extraction, moderate suppression, rising theater as practice drifts
 *   toward simulation while the categorical doctrine remains formally
 *   intact).
 *
 * KEY AGENTS:
 *   - experiential_credentialing_bodies: Agenda setter and beneficiary (institutional/arbitrage) - administers the experience requirement and converts it into gatekeeping authority
 *   - real_event_veterans: Beneficiary (moderate/mobile) - scarce real-event experience, priced
 *   - next_generation_operators: Payer (moderate/constrained) - must pass a gate whose key cannot be trained for on purpose
 *   - exposed_public: Payer and excluded (powerless/trapped) - bears the residual safety margin, no seat at the table
 *   - simulation_training_providers: Payer (organized/constrained) - capped credit for their products
 *   - safety_science_researchers: Analytical observer (analytical/analytical) - produces the transfer evidence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, 0.55).
domain_priors:suppression_score(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, 0.42).
domain_priors:theater_ratio(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, mountain).
narrative_ontology:human_readable(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, "Catastrophe Necessity: Irreducible Real-Stakes Requirement for Operational Competence").
narrative_ontology:topic_domain(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, "safety_engineering/organizational_learning").

domain_priors:requires_active_enforcement(catastrophe_proxy_sufficiency__catastrophe_necessity_reading).
domain_priors:emerges_naturally(catastrophe_proxy_sufficiency__catastrophe_necessity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, 'b3e0fc68-3769-4009-b8de-8649a984ad79').
narrative_ontology:cs_kernel_codification('b3e0fc68-3769-4009-b8de-8649a984ad79', distributed).
narrative_ontology:cs_authority_grounding('b3e0fc68-3769-4009-b8de-8649a984ad79', practice).
narrative_ontology:cs_interpretation_layer_present('b3e0fc68-3769-4009-b8de-8649a984ad79').
narrative_ontology:cs_reading_relation('b3e0fc68-3769-4009-b8de-8649a984ad79', catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, forecloses).
narrative_ontology:cs_reading_relation('b3e0fc68-3769-4009-b8de-8649a984ad79', catastrophe_proxy_sufficiency__hybrid_degradation_reading, coexists_with).
narrative_ontology:cs_reading_relation('b3e0fc68-3769-4009-b8de-8649a984ad79', catastrophe_proxy_sufficiency__simulation_fidelity_threshold, influences).
narrative_ontology:cs_axiom('b3e0fc68-3769-4009-b8de-8649a984ad79', foundational, real_uncertainty_cannot_be_simulated).
narrative_ontology:cs_axiom_status(real_uncertainty_cannot_be_simulated, holdable).
narrative_ontology:cs_axiom_grounding('b3e0fc68-3769-4009-b8de-8649a984ad79', real_uncertainty_cannot_be_simulated, empirically_contingent).
narrative_ontology:cs_axiom('b3e0fc68-3769-4009-b8de-8649a984ad79', secondary, catastrophe_exposure_sufficient_for_learning).
narrative_ontology:cs_axiom_status(catastrophe_exposure_sufficient_for_learning, overridden).
narrative_ontology:cs_axiom_grounding('b3e0fc68-3769-4009-b8de-8649a984ad79', catastrophe_exposure_sufficient_for_learning, empirically_contingent).
narrative_ontology:cs_reference_frame('b3e0fc68-3769-4009-b8de-8649a984ad79', real_stakes_primacy_reference).
narrative_ontology:cs_drift_state('b3e0fc68-3769-4009-b8de-8649a984ad79', contemporary_simulation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b3e0fc68-3769-4009-b8de-8649a984ad79', '').
narrative_ontology:cs_kernel_id(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, catastrophe_proxy_sufficiency).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, experiential_credentialing_bodies).
narrative_ontology:constraint_beneficiary(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, real_event_veterans).
narrative_ontology:constraint_victim(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, next_generation_operators).
narrative_ontology:constraint_victim(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, exposed_public).
narrative_ontology:constraint_victim(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, simulation_training_providers).
narrative_ontology:constraint_vindicates(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, experiential_learning_primacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writes and enforces the experience requirements that gate certification: hour minimums, type ratings, and incident-command prerequisites. Interprets what counts as real operational exposure and decides how much simulator time may substitute for it. Its authority, budget, and standing rest on the requirement remaining credible; loosening it shrinks its remit, tightening it expands its gate.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, experiential_credentialing_bodies, agenda_setter,
    institutional, generational, arbitrage, national).

% Operators who have lived through actual failures and carry the tacit record of them. Their experience is scarce and priced: they are sought as instructors, check airmen, and investigators, and their standing depends on the belief that what they saw cannot be learned in a box. They can move between employers and roles, carrying the credential with them.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, real_event_veterans, beneficiary,
    moderate, biographical, mobile, national).

% Train almost entirely in simulators and low-stakes practice. They are told the decisive part of competence cannot be acquired where they train, yet they are offered no route to the real thing short of being present when something goes badly wrong. Their progress depends on gatekeepers who hold the scarce experience they lack; leaving the field is possible but costly after years of training.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, next_generation_operators, payer,
    moderate, biographical, constrained, national).

% Fly, are treated, and live near the facilities in question. They bear the residual risk when competence in rare-event response is untested, and they have no seat at the table where experience requirements are set. Their safety margin is the thing that either holds or decays; they learn about it only after an event.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, exposed_public, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, exposed_public, excluded).

% Build and operate the simulators and training programs whose credit is capped by the experience requirements. Every demonstration that a skill transfers from simulation to operations expands their market and their legitimacy; every insistence that only the real thing counts shrinks both. They can lobby and publish, but they cannot certify what the gatekeepers refuse to credit.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, simulation_training_providers, payer,
    organized, generational, constrained, national).

% Study transfer of training, stress inoculation, and rare-event performance. They draw data from the other seats, run comparisons where they can, and produce the evidence that either sustains or erodes the categorical claim. They neither set requirements nor bear the risk; their standing depends on the credibility of their methods.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, safety_science_researchers, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, experiential_credentialing_bodies).
narrative_ontology:fixing_cost_class(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared, technology-independent assurance that people operating dangerous systems have met genuine uncertainty and made consequential judgments. It also allocates scarce real-event exposure to the people who will most need it, and keeps the definition of competence from being set by whoever sells the training devices.
% TRANSFER_FUNCTION: Moves risk and learning in opposite directions: real-event learning is drawn from the catastrophes that harm the public and converted into credential scarcity for veterans, while the costs of the requirement (delayed entry, capped simulator credit, residual risk in quiet periods) flow to trainees, training providers, and the public.
% ABSENT_VOICES: The public exposed to decayed margins is not seated in credentialing decisions; future operators, who must inherit whatever competence the system produces, have no vote; the victims of the catastrophes that supply the learning are absent by definition. All would press for measurable competence outcomes rather than experience counts.
% DISAPPEARANCE_RATIONALE: If the categorical requirement vanished overnight, the credentialing apparatus, insurance terms, and training economics would reorganize within months and simulator credit would expand sharply. Whether the residual safety margin would change is exactly what the parties dispute: this reading predicts slow, hard-to-detect decay in rare-event performance, while the proxy and threshold readings predict no measurable loss or a loss that better fidelity would close. The institutional rearrangement is certain; the competence consequence is not.
% FOUNDING_PROBLEM: Mid-century accident experience in aviation, medicine, and nuclear operations showed that crews met rare severe events having practiced only routine conditions; the only known way to build judgment under uncertainty was exposure to real outcomes, and certification was built around accumulated operational experience.
% FOUNDING_PROBLEM_CORROBORATION: Accident-investigation boards and safety-science researchers attest the underlying exposure gap is real. Whether it is still fatal to competence is contested from outside the benefiting set: transfer-of-training studies and aviation's safety record across the simulator era support substantial sufficiency, while rare-event performance audits and generational-knowledge research support a residual real-stakes requirement. The experiential establishment attests necessity, but it is a beneficiary of that verdict, so its attestation carries little independent weight.
narrative_ontology:disappearance_verdict(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, contested).
narrative_ontology:founding_problem_status(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_proxy_sufficiency__catastrophe_necessity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, ExtMetricName, E),
    domain_priors:suppression_score(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(catastrophe_proxy_sufficiency__catastrophe_necessity_reading),
    narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(catastrophe_proxy_sufficiency__catastrophe_necessity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.55 at the end of the interval (1975-2025) because the requirement imposes real costs on governed parties (long apprenticeship, capped simulator credit, delayed entry) and because credentialing bodies and veterans convert it into authority and scarcity value. Suppression is 0.42: the categorical doctrine actively limits simulator-only pathways, but enforcement has eased as fidelity improved, so the suppression_requirement series falls from 0.52 to 0.42. Theater is 0.45 and rising from 0.16: organizations increasingly claim experiential rigor while most training hours are simulated, and incident-learning rituals are maintained whether or not they transfer. Accessibility collapse is 0.55: if the limit were fully real, alternatives to real exposure would be foreclosed, but simulation demonstrably transfers many competencies, so alternatives only partly collapse. Resistance is 0.45: trainees, simulation providers, operating organizations, and the evidence base all push against the categorical requirement. All three series share one time grid (1975, 1985, 1995, 2005, 2015, 2025) so every metric is authored at every point, and the final values equal the story-level scalars. Coordination type is declared as identity_coordination because the requirement's primary function is maintaining a professional competence boundary; the extraction metrics are authored independently of that declaration.
 *
 * PERSPECTIVAL GAP:
 *   The credentialing bodies experience the requirement as a natural fact they merely administer, and veterans as the just price of scarce experience; both sit near the beneficiary end. Trainees experience it as a gate they cannot pass on purpose; simulation providers as a cap on their legitimacy; the public as an unconsented residual risk. The same structure reads as coordination from the first two seats and as extraction from the last three, which is the divergence the engine computes from the declared roles, exits, and scopes rather than from any authored type.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries get low d: the arrangement subsidizes the credentialing bodies' authority (they set the rule and can position around it, hence arbitrage exit) and the veterans' scarcity value (they carry the credential and can move with it, hence mobile exit). Victims get high d: the public is powerless and trapped, so it sits nearest the full-target end; trainees are constrained by gatekeepers they cannot bypass; simulation providers are organized but cannot certify what gatekeepers refuse to credit. The scientific seat is analytical: it neither pays nor collects. No overrides are authored because the beneficiary/victim declarations plus exit options already produce the right directionality for each seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (rare-event exposure) is real, but the arrangement's strongest mandate may have outlived its justification: simulation now transfers much of what the doctrine says it cannot. The story keeps the claim and the metrics independent: the claim is mountain (the reading's own structure), while the metrics record the institutional operation. If the engine computes something other than mountain for the paying seats, that divergence is the measurement; it separates a genuine natural limit that happens to have beneficiaries from a false summit where the institutional capture does the work. The R5 pair (founding_problem_status contested, disappearance_verdict contested) is deliberately not a capture flag: the parties genuinely dispute the competence consequence, while the institutional rearrangement is not disputed at all.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_catastrophe_proxy_sufficiency,
    'Is this constraint one reading of the contested kernel catastrophe_proxy_sufficiency, and where exactly does the disagreement with sibling readings sit?',
    'Compare this reading structurally against siblings simulation_as_proxy_catastrophe_reading, hybrid_degradation_reading, and simulation_fidelity_threshold on the same measures: rare-event performance after simulator-only versus real-exposure training, retention over catastrophe-free intervals, and the psychological reality of simulated stakes.',
    'If simulated stakes can be made psychologically real, this reading collapses into the threshold or proxy reading and the constraint is an institutional arrangement rather than a natural limit; if the residual is irreducible, the institutional arrangement rides on a genuine limit.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_location_catastrophe_proxy_sufficiency, empirical, 'Committer structure: this is the catastrophe_necessity_reading of the catastrophe_proxy_sufficiency kernel; the readings differ on whether the residual is stakes, fidelity, scope, or nothing.').

omega_variable(
    natural_limit_vs_experiential_rent,
    'Is the simulation-insufficiency limit a genuine psychological/physical constraint, or a constructed doctrine that protects the scarcity value of experiential credentialing?',
    'Controlled comparisons of simulator-trained and catastrophe-exposed operators on rare-event performance, plus measurement of credentialing rents (entry effects, wage premia, and budget growth attributable to experience requirements).',
    'If natural, the constraint is a limit and the beneficiaries merely coexist with it; if constructed, the claimed naturalness is a false summit and the credentialing establishment is where the gains land.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_limit_vs_experiential_rent, empirical, 'Whether the catastrophe-necessity limit is natural or a rent-preserving construction.').

omega_variable(
    stress_versus_procedural_residual,
    'Which components of competence are actually irreducible to simulation: autonomic stress response, tacit pattern recognition, or the authority to act under genuine ambiguity?',
    'Component-wise transfer studies; post-simulation versus post-incident performance audits; physiological measures of arousal under real versus simulated stakes.',
    'If only stress response is irreducible, the constraint is narrower than the reading claims and simulation plus stress inoculation could close most of the gap; if tacit recognition and authority are also irreducible, the categorical claim gains support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(stress_versus_procedural_residual, empirical, 'Decomposition of the claimed irreducible residual.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, 1975, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t1975, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, theater_ratio, 1975, 0.16).
narrative_ontology:measurement(cata_tr_t1985, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, theater_ratio, 1985, 0.22).
narrative_ontology:measurement(cata_tr_t1995, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, theater_ratio, 1995, 0.28).
narrative_ontology:measurement(cata_tr_t2005, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, theater_ratio, 2005, 0.34).
narrative_ontology:measurement(cata_tr_t2015, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, theater_ratio, 2015, 0.4).
narrative_ontology:measurement(cata_tr_t2025, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, theater_ratio, 2025, 0.45).

% Extraction over time
narrative_ontology:measurement(cata_be_t1975, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, base_extractiveness, 1975, 0.34).
narrative_ontology:measurement(cata_be_t1985, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, base_extractiveness, 1985, 0.4).
narrative_ontology:measurement(cata_be_t1995, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, base_extractiveness, 1995, 0.45).
narrative_ontology:measurement(cata_be_t2005, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, base_extractiveness, 2005, 0.49).
narrative_ontology:measurement(cata_be_t2015, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, base_extractiveness, 2015, 0.52).
narrative_ontology:measurement(cata_be_t2025, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, base_extractiveness, 2025, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t1975, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, suppression_requirement, 1975, 0.52).
narrative_ontology:measurement(cata_su_t1985, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, suppression_requirement, 1985, 0.5).
narrative_ontology:measurement(cata_su_t1995, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, suppression_requirement, 1995, 0.47).
narrative_ontology:measurement(cata_su_t2005, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, suppression_requirement, 2005, 0.44).
narrative_ontology:measurement(cata_su_t2015, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, suppression_requirement, 2015, 0.43).
narrative_ontology:measurement(cata_su_t2025, catastrophe_proxy_sufficiency__catastrophe_necessity_reading, suppression_requirement, 2025, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading).
narrative_ontology:affects_constraint(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, catastrophe_proxy_sufficiency__hybrid_degradation_reading).
narrative_ontology:affects_constraint(catastrophe_proxy_sufficiency__catastrophe_necessity_reading, catastrophe_proxy_sufficiency__simulation_fidelity_threshold).

% DUAL FORMULATION NOTE:
% Constraint family: the readings of the catastrophe_proxy_sufficiency kernel. This file is the catastrophe_necessity_reading; siblings are the proxy reading, the hybrid degradation reading, and the fidelity threshold reading. Each reading is a separate constraint with its own epsilon, beneficiaries, and victims, linked here so comparison and contamination analyses can propagate. Epsilon differs across readings because each assesses the same standing arrangement under contest by its own lights: the necessity reading sees a large irreducible residual in the arrangement's competence claims, the proxy reading sees little.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
