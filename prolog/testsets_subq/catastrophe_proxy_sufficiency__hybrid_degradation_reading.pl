% ============================================================================
% CONSTRAINT STORY: catastrophe_proxy_sufficiency__hybrid_degradation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_proxy_sufficiency__hybrid_degradation_reading, []).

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
 *   constraint_id: catastrophe_proxy_sufficiency__hybrid_degradation_reading
 *   human_readable: Simulation-Based Competence Assurance with Generational Tacit-Knowledge Decay
 *   domain: safety engineering / organizational learning / high-reliability organizations
 *
 * SUMMARY:
 *   In high-consequence work, competence is now produced mostly in
 *   simulators: pilots, reactor operators, anaesthetists, and emergency
 *   responders rehearse procedures against scripted scenarios, are examined
 *   on checkrides, and return every few months to be re-certified. The
 *   arrangement genuinely solves a coordination problem, since real failures
 *   are rare, expensive, and unacceptable as practice, and a workforce must
 *   nonetheless be made competent at scale. This reading holds that the
 *   procedural half of competence is preserved, and arguably improved, by
 *   simulation while the tacit and stress-response half is not exercised at
 *   all, and decays across generations because the people who carry it age
 *   out and the situations that would transmit it are engineered away. The
 *   decay is invisible on any individual career's timescale and is masked by
 *   an accident-free record that the arrangement itself produces. The
 *   expected structural delta is a tangled rope: a real coordination function
 *   whose persistence is maintained by an assurance and certification
 *   apparatus that collects continuously from it while the long-term safety
 *   margin is drawn down.
 *
 * KEY AGENTS:
 *   - - certification_industry: Primary beneficiary and agenda setter (institutional/constrained) â designs curriculum, issues certificates, collects recurring revenue
 *   - - regulatory_oversight_board: Agenda setter (institutional/constrained) â mandates the regime and consumes its assurance
 *   - - operating_organizations: Beneficiary (institutional/constrained) â receives liability cover and a hiring filter
 *   - - next_generation_operators: Primary target (moderate/constrained) â pays career time, inherits a certificate without the experience
 *   - - exposed_public: Target (powerless/trapped) â bears residual risk without voice
 *   - - catastrophe_experienced_veterans: Excluded (moderate/constrained) â holds the tacit knowledge the rubric cannot score
 *   - - safety_margin_analysts: Analytical observer (analytical/analytical) â measures the gap between certificate and margin
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_proxy_sufficiency__hybrid_degradation_reading, 0.55).
domain_priors:suppression_score(catastrophe_proxy_sufficiency__hybrid_degradation_reading, 0.48).
domain_priors:theater_ratio(catastrophe_proxy_sufficiency__hybrid_degradation_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__hybrid_degradation_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__hybrid_degradation_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__hybrid_degradation_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__hybrid_degradation_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__hybrid_degradation_reading, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_proxy_sufficiency__hybrid_degradation_reading, tangled_rope).
narrative_ontology:human_readable(catastrophe_proxy_sufficiency__hybrid_degradation_reading, "Simulation-Based Competence Assurance with Generational Tacit-Knowledge Decay").
narrative_ontology:topic_domain(catastrophe_proxy_sufficiency__hybrid_degradation_reading, "safety engineering / organizational learning / high-reliability organizations").

domain_priors:requires_active_enforcement(catastrophe_proxy_sufficiency__hybrid_degradation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_proxy_sufficiency__hybrid_degradation_reading, '6434541f-32aa-43a7-be61-af592b4c5f9f').
narrative_ontology:cs_kernel_codification('6434541f-32aa-43a7-be61-af592b4c5f9f', formalized).
narrative_ontology:cs_authority_grounding('6434541f-32aa-43a7-be61-af592b4c5f9f', extraction).
narrative_ontology:cs_interpretation_layer_present('6434541f-32aa-43a7-be61-af592b4c5f9f').
narrative_ontology:cs_reading_relation('6434541f-32aa-43a7-be61-af592b4c5f9f', catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, forecloses).
narrative_ontology:cs_reading_relation('6434541f-32aa-43a7-be61-af592b4c5f9f', catastrophe_proxy_sufficiency__simulation_fidelity_threshold, influences).
narrative_ontology:cs_reading_relation('6434541f-32aa-43a7-be61-af592b4c5f9f', catastrophe_proxy_sufficiency__catastrophe_necessity_reading, coexists_with).
narrative_ontology:cs_axiom('6434541f-32aa-43a7-be61-af592b4c5f9f', foundational, tacit_and_stress_capacities_are_distinct_from_procedural_skill).
narrative_ontology:cs_axiom_status(tacit_and_stress_capacities_are_distinct_from_procedural_skill, holdable).
narrative_ontology:cs_axiom_grounding('6434541f-32aa-43a7-be61-af592b4c5f9f', tacit_and_stress_capacities_are_distinct_from_procedural_skill, empirically_contingent).
narrative_ontology:cs_axiom('6434541f-32aa-43a7-be61-af592b4c5f9f', secondary, generational_timescale_exceeds_feedback_horizon).
narrative_ontology:cs_axiom_status(generational_timescale_exceeds_feedback_horizon, holdable).
narrative_ontology:cs_axiom_grounding('6434541f-32aa-43a7-be61-af592b4c5f9f', generational_timescale_exceeds_feedback_horizon, empirically_contingent).
narrative_ontology:cs_reference_frame('6434541f-32aa-43a7-be61-af592b4c5f9f', apprenticeship_under_real_uncertainty).
narrative_ontology:cs_drift_state('6434541f-32aa-43a7-be61-af592b4c5f9f', contemporary_simulation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('6434541f-32aa-43a7-be61-af592b4c5f9f', '').
narrative_ontology:cs_kernel_id(catastrophe_proxy_sufficiency__hybrid_degradation_reading, catastrophe_proxy_sufficiency).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_proxy_sufficiency__hybrid_degradation_reading, certification_industry).
narrative_ontology:constraint_beneficiary(catastrophe_proxy_sufficiency__hybrid_degradation_reading, operating_organizations).
narrative_ontology:constraint_victim(catastrophe_proxy_sufficiency__hybrid_degradation_reading, next_generation_operators).
narrative_ontology:constraint_victim(catastrophe_proxy_sufficiency__hybrid_degradation_reading, exposed_public).
narrative_ontology:constraint_vindicates(catastrophe_proxy_sufficiency__hybrid_degradation_reading, procedural_skill_transfers_from_simulator_to_operation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Designs the curricula, owns or leases the simulators, and issues the recurrent certificates that employers and regulators accept as proof of competence. Its revenue is the recurring kind: every operator must be re-trained and re-certified on a schedule it largely sets. It could sell training into other markets, but its standing depends on the present standard being the standard, so its interest lies in the arrangement continuing rather than in the arrangement being tested against real-incident outcomes.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__hybrid_degradation_reading, certification_industry, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(catastrophe_proxy_sufficiency__hybrid_degradation_reading, certification_industry, beneficiary).

% Writes and enforces the competency rules that make simulation-based certification mandatory and that authorize certificate-holders to operate. It answers to political principals after an accident and to the regulated industry continuously. It cannot easily drop the requirement, because employers lose their filter and the public loses its assurance, and it cannot easily raise the bar to real-exposure training, because the cost, the liability, and the absence of a catastrophe all argue against it.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__hybrid_degradation_reading, regulatory_oversight_board, agenda_setter,
    institutional, generational, constrained, national).

% Employ and insure the operators. Simulation-based certification gives them a legible hiring filter, a liability record, and insurance terms they could not obtain from supervised real operations alone. Their incentive is to keep the certificate rather than to interrogate what it certifies: a margin they cannot see does not appear in their costs until it fails.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__hybrid_degradation_reading, operating_organizations, beneficiary,
    institutional, generational, constrained, national).

% Learn the job mostly in simulators and on supervised routine runs. They can execute every checklist procedure correctly, but the situations that would teach them what the checklists are for are precisely the ones the training system removes. Leaving the profession is possible; practising it in any way that includes unsupervised real-uncertainty exposure is not, because the certificate is the job.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__hybrid_degradation_reading, next_generation_operators, payer,
    moderate, biographical, constrained, regional).

% Rides in the aircraft, is treated in the hospitals, lives near the plants. They never see the training system and cannot evaluate it; they receive the assurance claim through the regulator. What they hold is the residual risk that the certification margin quietly stopped covering.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__hybrid_degradation_reading, exposed_public, payer,
    powerless, biographical, trapped, national).

% Have actually been in the situation, and their knowledge is largely unverbalized: what the noise sounded like, when to stop trusting the instrument, how the body behaves. They can still instruct, but what they teach does not fit the evaluation rubric, so their testimony is received as anecdote. They are aging out of the workforce and no substitute channel carries what they hold.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__hybrid_degradation_reading, catastrophe_experienced_veterans, excluded,
    moderate, biographical, constrained, regional).

% Study the gap between what certification measures and what actually keeps the system safe: incident rates, near-miss distributions, loss-of-control events in trained crews, and the historical decline in real-incident exposure per career. They hold no authority over the curriculum, and their evidence arrives as papers and post-accident recommendations.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__hybrid_degradation_reading, safety_margin_analysts, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a workforce that can be trusted to execute high-consequence procedures without rehearsing real failures: it standardizes what 'competent' means, gives operators repeatable practice on rare scenarios, and lets employers and regulators verify competence at scale.
% TRANSFER_FUNCTION: Moves money and career time from operators and employers into recurrent training and certification, and moves assurance (legibility, liability cover, insurance terms) from the certification apparatus to employers and regulators. The deferred cost is the slow erosion of tacit and stress-response capacity, which transfers to future operators and to the people exposed to the systems those operators run.
% ABSENT_VOICES: Operators who learned through real incidents, and the future operators who cannot speak in the present, are not in the curriculum conversation. catastrophe_experienced_veterans are the excluded seat; exposed_public is represented only through a regulator that is itself inside the assurance loop.
% DISAPPEARANCE_RATIONALE: If simulation-based certification vanished overnight, employers would lose their liability shield and hiring filter, regulators their assurance metric, and operators their recurrent practice. The industry would reorganize around supervised real operations and incident-based training within a generation, with a sharp short-term increase in exposure.
% FOUNDING_PROBLEM: High-consequence work had to be trained without burning down the world to do it: real failures are rare, expensive, and unacceptable as practice, so competence had to be manufactured from safe proxies.
% FOUNDING_PROBLEM_CORROBORATION: The certification industry attests the problem is live and that the simulator is the only acceptable answer. Corroboration from outside the beneficiary set comes from accident-investigation findings that repeatedly cite tacit-knowledge and stress-response gaps in fully certified crews, and from safety-margin researchers who document the per-career decline in real-incident exposure. The accident-free record cannot settle the question, because that record is exactly what the arrangement produces.
narrative_ontology:disappearance_verdict(catastrophe_proxy_sufficiency__hybrid_degradation_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_proxy_sufficiency__hybrid_degradation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_proxy_sufficiency__hybrid_degradation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_proxy_sufficiency__hybrid_degradation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_proxy_sufficiency__hybrid_degradation_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_proxy_sufficiency__hybrid_degradation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(catastrophe_proxy_sufficiency__hybrid_degradation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(catastrophe_proxy_sufficiency__hybrid_degradation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.55, rising from 0.30 across the interval, because the arrangement does more than cover its costs: it moves recurring money and career time out of operators and employers, and it transfers a deferred risk to parties who never agreed to carry it. Suppression is 0.48 and is structural rather than violent: the certificate is a condition of practice, so learning through real exposure is not merely discouraged but unavailable to pursue unsupervised, and veteran testimony is discounted by the evaluation rubric rather than by censorship. Theater is 0.42: a real and growing share of recurrent training activity maintains the certificate rather than the competence it certifies, and the ratio rises as the curriculum standardizes and decouples from incident-derived feedback. Accessibility collapse is 0.45 rather than higher because mentored real operations still exist in most domains; the alternative is restricted, not eliminated. Resistance is 0.38: safety researchers, some regulators after an accident, and the veterans themselves push back, but none of them controls the curriculum. The claimed type is tangled rope because both halves hold at once: the coordination function, making a workforce competent at scale without rehearsing real failure, is genuine, and the extraction, in revenue, career time, and a drawn-down margin, is asymmetric and actively maintained.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter seats and the payer seats should compute differently. From the certification industry's position the constraint is a working standard that must be defended against cost-cutting; from the regulator's it is the only politically defensible assurance available; from the operator's it is the price of the job; from the public's it is an assurance claim they cannot audit. The sharpest same-level lateral gap is between next_generation_operators and catastrophe_experienced_veterans: both sit at moderate power, but one inherits a certificate without the experience and the other holds experience without certificate-valid form. That asymmetry, not global standing, is what differentiates their exit options.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries declared in base_properties are certification_industry (recurring revenue, agenda control) and operating_organizations (liability cover, hiring filter, insurance terms); both land near the beneficiary end, receiving subsidy from the arrangement. Victims are next_generation_operators (career time, and the tacit knowledge they never receive) and exposed_public (residual risk with no voice), both landing near the target end. The public's target weight is amplified by being trapped and powerless; the operators' is amplified by constrained exit, since the certificate is the job, but damped somewhat by their ability to leave the profession. catastrophe_experienced_veterans are declared excluded rather than victim: they are not primarily paying into the arrangement, they are being left out of it.
 *
 * MANDATROPHY ANALYSIS:
 *   The live question is not whether the arrangement is extractive but whether its coordination function has atrophied into assurance. The evidence points to partial atrophy: procedural competence is genuinely produced, so the coordination story is not merely cover, but the part of competence that only real uncertainty transmits is neither produced nor measured. That is why this reading should not be flattened into pure extraction, and equally why it should not be read as pure coordination: the assurance product and the safety product have come apart, and the revenue structure persists on the assurance side. base_properties.mandatrophy_resolved is authored false because the underlying mandate, preparing people for rare high-consequence events, is still live; what has drifted is the means, not the goal. gain_flow is named to the certification industry because that is where the recurring revenue demonstrably lands, not because it is the only beneficiary, since the operating organizations capture the liability half. fixing_cost is prohibitive: the fix is technically available and modest in absolute terms (longer supervised exposure, preserved veteran mentorship, direct margin measurement), but its cost falls on the current generation of operators and regulators while its benefit stays invisible until it is too late.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among this kernel''s readings actually sit: in whether simulation can exercise the stress/uncertainty channel at all, in the fidelity of the simulation, or in the timescale over which tacit and stress-response capacity decay?',
    'Longitudinal competence data across generations of operators, decomposed into procedural check performance versus tacit-knowledge and stress-response measures, in domains with different real-incident exposure rates.',
    'If the disagreement resolves toward simulation_fidelity_threshold, this reading''s decay becomes a technology parameter rather than a structural property; if it resolves toward catastrophe_necessity, the decay is faster and less reversible than authored here.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is the hybrid_degradation_reading of kernel catastrophe_proxy_sufficiency; sibling readings are catastrophe_necessity_reading, simulation_as_proxy_catastrophe_reading, and simulation_fidelity_threshold. They differ on one structural element: whether real-uncertainty exposure is the mechanism maintaining tacit and stress-response capacity, or one input among others that simulation can substitute for.').

omega_variable(
    tacit_knowledge_measurability,
    'Can tacit knowledge and stress-response capacity be measured independently of the outcomes they are supposed to prevent?',
    'Within-career comparisons of crews with high versus low real-incident exposure on tasks requiring unverbalized judgement (upset recovery, ambiguous instrument failure), plus physiological stress-response measures in high-fidelity scenarios validated against line events.',
    'If these capacities are observable only through catastrophic outcomes, the constraint''s own metrics cannot distinguish maintained competence from maintained procedure, and the decay claim stays permanently underdetermined.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(tacit_knowledge_measurability, empirical, 'Whether the capacities this reading says degrade are measurable at all before they fail.').

omega_variable(
    catastrophe_absence_attribution,
    'Is the absence of catastrophes evidence that simulation-based training preserves competence, or evidence that catastrophes are rare enough that a generation can pass without testing the margin?',
    'Base-rate modelling of catastrophic events per operating hour compared against the statistical power of the observed accident-free record, with near-miss and loss-of-control distributions read as earlier indicators.',
    'If the record has low power, the arrangement''s central assurance claim is unfalsifiable in practice, which raises the extractiveness of the constraint: it collects assurance in exchange for a margin it cannot demonstrate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(catastrophe_absence_attribution, empirical, 'Whether the accident-free record is evidence of maintained competence or of an untested margin.').

omega_variable(
    certification_revenue_mandatrophy,
    'Has the certification apparatus''s mandate shifted from transmitting competence to sustaining a revenue and liability structure that would persist even if it stopped transmitting competence?',
    'Comparison of training volume and curriculum churn against measured competence outcomes over the same period, plus evidence from domains where certification persisted while incident rates attributable to tacit-knowledge failures rose.',
    'If the mandate has shifted, the constraint is closer to a decayed institutional arrangement than to a working coordination mechanism, and the beneficiary structure becomes the primary explanation for its persistence.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(certification_revenue_mandatrophy, conceptual, 'Whether the certification apparatus persists because it trains, or because it certifies.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_proxy_sufficiency__hybrid_degradation_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_proxy_sufficiency__hybrid_degradation_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(cata_tr_t8, catastrophe_proxy_sufficiency__hybrid_degradation_reading, theater_ratio, 8, 0.2).
narrative_ontology:measurement(cata_tr_t16, catastrophe_proxy_sufficiency__hybrid_degradation_reading, theater_ratio, 16, 0.26).
narrative_ontology:measurement(cata_tr_t24, catastrophe_proxy_sufficiency__hybrid_degradation_reading, theater_ratio, 24, 0.33).
narrative_ontology:measurement(cata_tr_t32, catastrophe_proxy_sufficiency__hybrid_degradation_reading, theater_ratio, 32, 0.38).
narrative_ontology:measurement(cata_tr_t40, catastrophe_proxy_sufficiency__hybrid_degradation_reading, theater_ratio, 40, 0.42).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_proxy_sufficiency__hybrid_degradation_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(cata_be_t8, catastrophe_proxy_sufficiency__hybrid_degradation_reading, base_extractiveness, 8, 0.36).
narrative_ontology:measurement(cata_be_t16, catastrophe_proxy_sufficiency__hybrid_degradation_reading, base_extractiveness, 16, 0.42).
narrative_ontology:measurement(cata_be_t24, catastrophe_proxy_sufficiency__hybrid_degradation_reading, base_extractiveness, 24, 0.47).
narrative_ontology:measurement(cata_be_t32, catastrophe_proxy_sufficiency__hybrid_degradation_reading, base_extractiveness, 32, 0.51).
narrative_ontology:measurement(cata_be_t40, catastrophe_proxy_sufficiency__hybrid_degradation_reading, base_extractiveness, 40, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_proxy_sufficiency__hybrid_degradation_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(cata_su_t8, catastrophe_proxy_sufficiency__hybrid_degradation_reading, suppression_requirement, 8, 0.34).
narrative_ontology:measurement(cata_su_t16, catastrophe_proxy_sufficiency__hybrid_degradation_reading, suppression_requirement, 16, 0.38).
narrative_ontology:measurement(cata_su_t24, catastrophe_proxy_sufficiency__hybrid_degradation_reading, suppression_requirement, 24, 0.42).
narrative_ontology:measurement(cata_su_t32, catastrophe_proxy_sufficiency__hybrid_degradation_reading, suppression_requirement, 32, 0.45).
narrative_ontology:measurement(cata_su_t40, catastrophe_proxy_sufficiency__hybrid_degradation_reading, suppression_requirement, 40, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_proxy_sufficiency__hybrid_degradation_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_proxy_sufficiency__hybrid_degradation_reading, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading).
narrative_ontology:affects_constraint(catastrophe_proxy_sufficiency__hybrid_degradation_reading, catastrophe_proxy_sufficiency__simulation_fidelity_threshold).

% DUAL FORMULATION NOTE:
% These are readings of one kernel, not separate topics: sibling constraint IDs follow the kernel__reading convention from this story's own ID. The edge to simulation_as_proxy_catastrophe_reading records the direct contest (this reading's decay mechanism is that reading's counter-hypothesis); the edge to simulation_fidelity_threshold records that this reading's magnitude depends on whether a fidelity threshold exists and is crossable. catastrophe_necessity_reading is not linked by an edge because this reading neither requires nor rules out its categorical claim, though evidence for this reading's mechanism would strengthen it.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
