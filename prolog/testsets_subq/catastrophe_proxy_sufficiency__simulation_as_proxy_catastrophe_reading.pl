% ============================================================================
% CONSTRAINT STORY: catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, []).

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
 *   constraint_id: catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading
 *   human_readable: Catastrophe-Equivalent Simulation Practice as Sufficient Competence Maintenance
 *   domain: safety_engineering/organizational_learning/high_reliability_organizations
 *
 * SUMMARY:
 *   In high-reliability domains (nuclear power operations, commercial
 *   aviation, anesthesia, process safety), competence at rare,
 *   high-consequence events is maintained through recurrent simulation rather
 *   than through the events themselves. This story is the sufficiency reading
 *   of the catastrophe_proxy_sufficiency kernel: simulation exercises
 *   constitute catastrophe-equivalent practice sufficient to maintain
 *   operational competence indefinitely. The arrangement is a licensing and
 *   assurance system. Regulators set device and instructor standards and
 *   administer periodic check rides; licensed operators fund simulator
 *   capital, instructor cadres, and recurrent hours; a device-and-training
 *   industry supplies equipment and instruction into a mandated market;
 *   front-line operators train, are graded, and carry the career risk of a
 *   failed evaluation; the public receives the safety benefit and bears
 *   whatever residual risk the sufficiency claim leaves. Under this reading
 *   the arrangement is coordination with a modest extractive periphery:
 *   competence is genuinely maintained, the costs are the price of that
 *   maintenance, and no victim set is declared. The kernel contest is
 *   recorded in commentary.kernel_context and routed to the omegas rather
 *   than folded into this constraint's metrics.
 *
 * KEY AGENTS:
 *   - regulatory_bodies: agenda setter and assurance beneficiary (institutional/constrained) â sets standards, administers check rides, receives liability protection
 *   - licensed_operators: payer (institutional/constrained) â funds simulation infrastructure; holds license and insurance standing
 *   - front_line_operators: payer with competence benefit (organized/constrained) â trains and is graded; career risk on check rides
 *   - simulator_and_training_providers: beneficiary (organized/mobile) â supplies devices and instruction into a mandated market
 *   - general_public: beneficiary and residual-risk bearer (powerless/trapped) â no seat in scenario design
 *   - human_factors_researchers: excluded (moderate/analytical) â evidence on transfer limits sits outside the certification record
 *   - accident_investigation_bodies: observer (institutional/analytical) â post-event reconstruction; main external test of sufficiency
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, 0.25).
domain_priors:suppression_score(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, 0.28).
domain_priors:theater_ratio(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, 0.36).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, extractiveness, 0.25).
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, suppression_requirement, 0.28).
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, theater_ratio, 0.36).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, rope).
narrative_ontology:human_readable(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, "Catastrophe-Equivalent Simulation Practice as Sufficient Competence Maintenance").
narrative_ontology:topic_domain(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, "safety_engineering/organizational_learning/high_reliability_organizations").

domain_priors:requires_active_enforcement(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, '61c84e1b-1848-4abf-91e0-4081701bae70').
narrative_ontology:cs_kernel_codification('61c84e1b-1848-4abf-91e0-4081701bae70', formalized).
narrative_ontology:cs_authority_grounding('61c84e1b-1848-4abf-91e0-4081701bae70', expertise).
narrative_ontology:cs_interpretation_layer_present('61c84e1b-1848-4abf-91e0-4081701bae70').
narrative_ontology:cs_reading_relation('61c84e1b-1848-4abf-91e0-4081701bae70', catastrophe_proxy_sufficiency__catastrophe_necessity_reading, forecloses).
narrative_ontology:cs_reading_relation('61c84e1b-1848-4abf-91e0-4081701bae70', catastrophe_proxy_sufficiency__hybrid_degradation_reading, coexists_with).
narrative_ontology:cs_reading_relation('61c84e1b-1848-4abf-91e0-4081701bae70', catastrophe_proxy_sufficiency__simulation_fidelity_threshold, influences).
narrative_ontology:cs_axiom('61c84e1b-1848-4abf-91e0-4081701bae70', foundational, simulation_affords_catastrophe_equivalent_practice).
narrative_ontology:cs_axiom_status(simulation_affords_catastrophe_equivalent_practice, holdable).
narrative_ontology:cs_axiom_grounding('61c84e1b-1848-4abf-91e0-4081701bae70', simulation_affords_catastrophe_equivalent_practice, empirically_contingent).
narrative_ontology:cs_axiom('61c84e1b-1848-4abf-91e0-4081701bae70', foundational, competence_sustained_indefinitely_without_real_events).
narrative_ontology:cs_axiom_status(competence_sustained_indefinitely_without_real_events, holdable).
narrative_ontology:cs_axiom_grounding('61c84e1b-1848-4abf-91e0-4081701bae70', competence_sustained_indefinitely_without_real_events, empirically_contingent).
narrative_ontology:cs_reference_frame('61c84e1b-1848-4abf-91e0-4081701bae70', simulation_as_competence_standard).
narrative_ontology:cs_drift_state('61c84e1b-1848-4abf-91e0-4081701bae70', contemporary_high_fidelity_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('61c84e1b-1848-4abf-91e0-4081701bae70', '').
narrative_ontology:cs_kernel_id(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, catastrophe_proxy_sufficiency).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, regulatory_bodies).
narrative_ontology:constraint_beneficiary(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, general_public).
narrative_ontology:constraint_beneficiary(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, simulator_and_training_providers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, licensed_operators).
narrative_ontology:constraint_beneficiary(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, front_line_operators).
narrative_ontology:constraint_victim(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, licensed_operators).
narrative_ontology:constraint_victim(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, front_line_operators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets simulator qualification standards, approves devices and instructors, and administers the periodic check rides that licensees must pass. Receives an auditable assurance product and liability protection from the arrangement: after an event the record shows a qualified workforce. Cannot easily abandon the requirement without a replacement assurance mechanism, and bears political blame if an event exposes a fidelity gap.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, regulatory_bodies, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, regulatory_bodies, beneficiary).

% Fund simulator capital, instructor cadres, and recurrent training hours, and pass the cost into rates, fares, or prices. In exchange they hold the license, the insurance standing, and a workforce rehearsed on rare events. Leaving the regime means leaving the industry; the cost is real, but so is the license it buys.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, licensed_operators, payer,
    institutional, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, licensed_operators, beneficiary).

% Spend recurrent hours in simulators, are graded on check rides, and carry the career risk of a failed evaluation. They gain practice at rare events without risk, and their license depends on continued participation. Exit means leaving the profession, not opting out of the training.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, front_line_operators, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, front_line_operators, beneficiary).

% Build and qualify simulation devices and sell simulator time, courseware, and instructors. Device qualification standards and mandated recurrent hours guarantee demand; they do not run the regime, but they collect from it, and qualification barriers limit who can compete.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, simulator_and_training_providers, beneficiary,
    organized, biographical, mobile, global).

% Receives the safety benefit of a rehearsed workforce and bears the residual risk if the sufficiency claim is wrong. Has no seat in scenario design and cannot verify competence claims; exposure to a nearby plant, a flight, or a care team is not optional in any practical sense.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, general_public, beneficiary,
    powerless, generational, trapped, local).

% Study transfer of training, stress inoculation, and fidelity limits. Their findings on where simulation does not reproduce real-event uncertainty are published in the open literature but are not part of the certification record; they would contest the sufficiency claim if seated at the table.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, human_factors_researchers, excluded,
    moderate, generational, analytical, global).

% Examine real events and reconstruct what simulator-trained crews did and did not anticipate. They neither run nor pay for the regime; their findings are the main external test of whether the sufficiency claim holds, and they enter the record only after an event.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, accident_investigation_bodies, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, simulator_and_training_providers).
narrative_ontology:fixing_cost_class(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides standardized, safe rehearsal of rare, high-consequence events; calibrates competence across an industry without exposing anyone to an actual catastrophe; and produces auditable evidence of readiness that regulators, insurers, and operators can rely on.
% TRANSFER_FUNCTION: Moves training money and crew time from licensed operators (and ultimately ratepayers, passengers, and patients) into simulator capital, instructor cadres, and certification infrastructure; moves assurance from operators to regulators; leaves residual risk with the public.
% ABSENT_VOICES: Front-line workers reach scenario design only through management-labor channels; communities bearing residual risk are represented only by the regulator that also benefits from the arrangement; human-factors researchers who document transfer limits publish outside the rulemaking record. None of these seats is present when sufficiency is certified.
% DISAPPEARANCE_RATIONALE: Licensing, insurance, and staffing all rest on documented simulator qualification. Overnight disappearance would suspend operator certification, void training records, and force regulators either to ground the workforce or to accept unqualified practice; simulator vendors, instructor pipelines, and check-ride calendars would reorganize immediately.
% FOUNDING_PROBLEM: High-consequence events are too rare and too costly to learn from directly: an operator may never meet one in a career, and the first encounter must not be the last. Simulation was institutionalized to give repeated exposure to rare events without paying their price.
% FOUNDING_PROBLEM_CORROBORATION: Accident-investigation bodies (NTSB, CSB, ICAO, MAIB) and independent human-factors researchers attest that the problem remains live; they also attest the residual gap between simulated and real events. Regulators and training providers attest it too, but their testimony is not independent of the arrangement's benefits.
narrative_ontology:disappearance_verdict(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, 0.25, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading_tests).
:- end_tests(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.25: the governed pay real costs (simulator capital, instructor cadres, recurrent crew hours, check-ride career risk) and a device-and-training industry collects mandated revenue, but the transfer is small relative to the coordination benefit the arrangement produces, and participation is broadly valued rather than resented. Suppression is 0.28: the requirement is a condition of licensure, so there is no exit within the profession, but the coercion is credential-based rather than violent and alternatives outside the profession exist. Theater is 0.36: the core activity is real practice, yet a substantial share of it is documentation, standardized scenario sets, and check-ride performance calibrated to the examiner rather than to surprise. Accessibility collapse is 0.45: the regulatory requirement forecloses most non-simulation paths to qualification, but within the practice many methods remain. Resistance is 0.20: most participants defend the regime; the active critics are the research community and some workers. The temporal series run on one shared grid (0, 8, 16, 24, 32, 40) and show a slow rise in extraction and theater as device standards, documentation, and training-industry consolidation accumulate; suppression rises with post-accident ratchets.
 *
 * PERSPECTIVAL GAP:
 *   From the regulator's seat the arrangement is a working assurance system; from the training provider's seat it is a guaranteed market; from the operator's seat it is a costly license condition with real safety returns; from the front-line worker's seat it is practice plus career risk; from the public's seat it is an unverifiable promise. The engine computes each seat's classification from role, power, and exit; the divergence between the regulator's and the public's seats is the main perspectival gap.
 *
 * DIRECTIONALITY LOGIC:
 *   Regulators, the public, and the training industry are declared beneficiaries: regulators receive assurance and liability protection, the public receives the safety benefit, and providers receive mandated revenue. Operators and front-line workers are the payers: they fund the arrangement and are graded by it. No victims are declared under this reading, because the reading's claim is that the competence maintained is real and the costs are the price of it; the omega payer_or_victim_workforce records that the workforce's dual position is the contested classification. If the reading is wrong (see transfer_of_training_evidence), the public and workforce move into the victim set and effective extraction rises sharply.
 *
 * MANDATROPHY ANALYSIS:
 *   Not mandatrophic. The founding problem (rare, high-consequence events that cannot safely be experienced for training) is live, and the disappearance verdict is world_rearranges, so the R5 mismatch consumer sees live + world_rearranges and raises no capture/zombie flag. The classification also guards against two misreadings: reading check-ride documentation alone would suggest piton (theater without function), and reading mandated spend alone would suggest snare (extraction without coordination). The stakeholder structure shows a functioning coordination core (regulators, operators, workforce, public) with a partial rent periphery (device and training providers), which is why the claim is rope while the metrics record non-zero extraction and theater.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_frame,
    'This constraint is one reading of the catastrophe_proxy_sufficiency kernel; what would the sibling readings change, and where is the disagreement located?',
    'Author the sibling readings as separate constraint stories (catastrophe_necessity_reading, hybrid_degradation_reading, simulation_fidelity_threshold) and compare their extractiveness, beneficiary, and victim structures; the disagreement is structural rather than observational, so it cannot be resolved inside this story.',
    'If the catastrophe_necessity or hybrid_degradation reading is correct, the same arrangement carries a victim set (public, workforce) and much higher effective extraction; if the fidelity_threshold reading is correct, sufficiency is conditional on device fidelity rather than categorical and indefinite.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_frame, conceptual, 'Committer structure: the kernel contest behind the sufficiency reading.').

omega_variable(
    transfer_of_training_evidence,
    'Does simulator-acquired performance transfer to real catastrophe response, and to what degree?',
    'Prospective transfer studies, simulator-to-event comparisons in accident investigations, and natural experiments where simulator-qualified crews met real events.',
    'If transfer is limited, the arrangement provides false assurance, the public and workforce become victims, and the reading''s extractiveness is far higher than 0.25.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(transfer_of_training_evidence, empirical, 'Whether simulated catastrophe-equivalent practice is actually catastrophe-equivalent.').

omega_variable(
    indefinite_horizon,
    '''Indefinitely'' spans generational timescales that no simulator program has yet been observed over; can tacit knowledge and stress response be maintained without real-event exposure across generations?',
    'Longitudinal study of organizations with long simulator-only exposure to rare events, and pre/post comparison where real events have occurred.',
    'If tacit competence degrades over generations, the hybrid_degradation reading is vindicated and this reading''s categorical claim fails at its stated horizon.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(indefinite_horizon, empirical, 'The horizon claim built into ''indefinitely''.').

omega_variable(
    payer_or_victim_workforce,
    'Is the recurrent assessment burden on front-line operators a coordination cost they bear willingly for maintained competence, or extraction they cannot refuse?',
    'Workforce surveys, voluntary training uptake where training is optional, exit and burnout patterns, and labor representation in scenario design.',
    'If the burden is extraction, the workforce belongs in the victim set and the arrangement''s extractiveness rises toward tangled rope or snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(payer_or_victim_workforce, conceptual, 'Classification of the workforce''s dual payer/beneficiary position.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(cata_tr_t8, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, theater_ratio, 8, 0.23).
narrative_ontology:measurement(cata_tr_t16, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, theater_ratio, 16, 0.27).
narrative_ontology:measurement(cata_tr_t24, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, theater_ratio, 24, 0.3).
narrative_ontology:measurement(cata_tr_t32, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, theater_ratio, 32, 0.33).
narrative_ontology:measurement(cata_tr_t40, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, theater_ratio, 40, 0.36).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, base_extractiveness, 0, 0.12).
narrative_ontology:measurement(cata_be_t8, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, base_extractiveness, 8, 0.15).
narrative_ontology:measurement(cata_be_t16, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, base_extractiveness, 16, 0.18).
narrative_ontology:measurement(cata_be_t24, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, base_extractiveness, 24, 0.21).
narrative_ontology:measurement(cata_be_t32, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, base_extractiveness, 32, 0.23).
narrative_ontology:measurement(cata_be_t40, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, base_extractiveness, 40, 0.25).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, suppression_requirement, 0, 0.18).
narrative_ontology:measurement(cata_su_t8, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, suppression_requirement, 8, 0.2).
narrative_ontology:measurement(cata_su_t16, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, suppression_requirement, 16, 0.23).
narrative_ontology:measurement(cata_su_t24, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, suppression_requirement, 24, 0.25).
narrative_ontology:measurement(cata_su_t32, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, suppression_requirement, 32, 0.27).
narrative_ontology:measurement(cata_su_t40, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, suppression_requirement, 40, 0.28).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, catastrophe_necessity_reading).
narrative_ontology:affects_constraint(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, hybrid_degradation_reading).
narrative_ontology:affects_constraint(catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, simulation_fidelity_threshold).

% DUAL FORMULATION NOTE:
% This constraint is one reading of the catastrophe_proxy_sufficiency kernel. The sibling readings are separate stories with different extractiveness and different beneficiary/victim structures over the same arrangement: the sufficiency reading (this one) assesses it as coordination with modest extraction and no victim set; the catastrophe_necessity reading assesses it as false assurance with the public and workforce as victims; the hybrid_degradation reading sits between, granting procedural competence while denying generational tacit retention; the simulation_fidelity_threshold reading makes sufficiency conditional on device fidelity rather than categorical. Per the epsilon-invariance principle these are distinct constraints, not measurement variants, and each must be authored as its own file.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
