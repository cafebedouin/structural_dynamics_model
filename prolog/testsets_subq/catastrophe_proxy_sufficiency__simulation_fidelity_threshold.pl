% ============================================================================
% CONSTRAINT STORY: catastrophe_proxy_sufficiency__simulation_fidelity_threshold
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_proxy_sufficiency__simulation_fidelity_threshold, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: catastrophe_proxy_sufficiency__simulation_fidelity_threshold
 *   human_readable: Simulation Fidelity Threshold as the Criterion of Competence Sufficiency
 *   domain: safety_engineering/organizational_learning
 *
 * SUMMARY:
 *   Competence at rare, high-consequence events cannot be maintained by
 *   experiencing those events: a pilot may fly an entire career without an
 *   engine fire, a reactor crew may never see the accident it drills for, an
 *   anesthesiologist may never meet the specific crisis that kills. Since the
 *   1990s the dominant answer has been to rehearse catastrophe inside
 *   devices, and the certification question has become how faithful a device
 *   must be before practice in it counts as competence. This constraint is
 *   the reading that answers: sufficiency depends on crossing a fidelity
 *   threshold at which stress and uncertainty match the real event, and the
 *   threshold's location is a function of available technology rather than a
 *   categorical fact about simulation. The reading is genuinely
 *   coordination-shaped, because it addresses a problem nothing else
 *   addresses. It is also the reading through which a device market, a
 *   training industry, and a certification bureaucracy are funded, because
 *   the party that defines the threshold is close to the party that sells the
 *   means of crossing it. The metrics below describe that second half of the
 *   structure; the claimed type records what I believe the whole structure
 *   is.
 *
 * KEY AGENTS:
 *   - simulation_technology_vendors: beneficiary (organized/mobile) â supplies the technical vocabulary of fidelity, collects the device market
 *   - simulator_training_centers: beneficiary and secondary agenda setter (organized/constrained) â sells the hours, employs the instructors who decide careers
 *   - certifying_authorities: agenda setter (institutional/constrained) â writes and enforces currency rules, cannot observe the events it certifies for
 *   - high_reliability_operators: primary target (moderate/constrained) â pays in hours and in binary career risk
 *   - trainee_operators: primary target (powerless/constrained) â pays in tuition, debt, and unpaid hours
 *   - patients_and_passengers: target and incidental gainer (powerless/constrained) â bears residual risk, holds no seat
 *   - low_resource_operators: excluded (powerless/trapped) â would contest the capital-dependence of sufficiency
 *   - training_transfer_researchers: analytical observer (analytical/analytical) â produces the transfer evidence nobody can act on
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, 0.58).
domain_priors:suppression_score(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, 0.62).
domain_priors:theater_ratio(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, extractiveness, 0.58).
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, tangled_rope).
narrative_ontology:human_readable(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, "Simulation Fidelity Threshold as the Criterion of Competence Sufficiency").
narrative_ontology:topic_domain(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, "safety_engineering/organizational_learning").

domain_priors:requires_active_enforcement(catastrophe_proxy_sufficiency__simulation_fidelity_threshold).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, '12eb283a-7911-4d0e-a375-04cb6d4942b7').
narrative_ontology:cs_kernel_codification('12eb283a-7911-4d0e-a375-04cb6d4942b7', formalized).
narrative_ontology:cs_authority_grounding('12eb283a-7911-4d0e-a375-04cb6d4942b7', expertise).
narrative_ontology:cs_interpretation_layer_present('12eb283a-7911-4d0e-a375-04cb6d4942b7').
narrative_ontology:cs_reading_relation('12eb283a-7911-4d0e-a375-04cb6d4942b7', catastrophe_proxy_sufficiency__catastrophe_necessity_reading, forecloses).
narrative_ontology:cs_reading_relation('12eb283a-7911-4d0e-a375-04cb6d4942b7', catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading, influences).
narrative_ontology:cs_reading_relation('12eb283a-7911-4d0e-a375-04cb6d4942b7', catastrophe_proxy_sufficiency__hybrid_degradation_reading, influences).
narrative_ontology:cs_axiom('12eb283a-7911-4d0e-a375-04cb6d4942b7', foundational, sufficiency_is_a_fidelity_threshold).
narrative_ontology:cs_axiom_status(sufficiency_is_a_fidelity_threshold, holdable).
narrative_ontology:cs_axiom_grounding('12eb283a-7911-4d0e-a375-04cb6d4942b7', sufficiency_is_a_fidelity_threshold, empirically_contingent).
narrative_ontology:cs_axiom('12eb283a-7911-4d0e-a375-04cb6d4942b7', secondary, threshold_moves_with_available_technology).
narrative_ontology:cs_axiom_status(threshold_moves_with_available_technology, holdable).
narrative_ontology:cs_axiom_grounding('12eb283a-7911-4d0e-a375-04cb6d4942b7', threshold_moves_with_available_technology, instrumental).
narrative_ontology:cs_reference_frame('12eb283a-7911-4d0e-a375-04cb6d4942b7', fidelity_engineering_framework).
narrative_ontology:cs_drift_state('12eb283a-7911-4d0e-a375-04cb6d4942b7', contemporary_human_factors_evidence, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('12eb283a-7911-4d0e-a375-04cb6d4942b7', '').
narrative_ontology:cs_kernel_id(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, catastrophe_proxy_sufficiency).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, simulation_technology_vendors).
narrative_ontology:constraint_beneficiary(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, simulator_training_centers).
narrative_ontology:constraint_victim(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, high_reliability_operators).
narrative_ontology:constraint_victim(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, trainee_operators).
narrative_ontology:constraint_victim(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, patients_and_passengers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, patients_and_passengers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Build full-flight simulators, virtual-reality procedure trainers, and the scoring systems that run inside them. Their specification sheets become the reference documents regulators cite when they define what counts as adequate fidelity, and each revision of the standard opens a replacement market. They do not operate the training and are not exposed to the events it is meant to prepare people for, but they supply the vocabulary in which sufficiency is debated.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, simulation_technology_vendors, beneficiary,
    organized, generational, mobile, global).

% Own and operate the devices, sell the hours to airlines, hospitals, and militaries, and employ the instructors who sign off on competence. Their revenue depends on the standard counting device time rather than some cheaper form of practice. They are also where an operator's career is actually settled: a failed check ride in their facility ends a working life regardless of what the operator can actually do.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, simulator_training_centers, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, simulator_training_centers, agenda_setter).

% Write and enforce the currency rules: regulators, professional boards, and the standards committees beneath them. They must certify that a workforce is competent without ever being able to observe the events that competence is for. They adopt fidelity standards partly on evidence and partly on the consensus of committees that include device makers and training providers. If a certified operator later fails catastrophically they carry public blame; if they raise the standard they impose costs a workforce may not be able to bear.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, certifying_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Line pilots, reactor control-room crews, anesthesiologists. They must hold currency to work, they spend days each year inside devices, and they carry the career risk of a binary pass or fail. Many report that the scenarios which matter most are the ones scripted by an instructor rather than the ones the hardware makes vivid. They have no channel to demonstrate competence except the certification channel.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, high_reliability_operators, payer,
    moderate, biographical, constrained, national).

% Residents, cadets, and newly hired crews. They absorb the cost of device time as tuition, debt, or unpaid hours, and they learn early that meeting the threshold rather than understanding the system is what advances them. Their exposure to real rare events is by definition minimal, so the device is nearly their entire education in catastrophe.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, trainee_operators, payer,
    powerless, biographical, constrained, local).

% The public the arrangement exists to protect. They never see the device, cannot evaluate the fidelity standard, and carry the residual risk if the threshold sits where the technology happens to be rather than where competence actually transfers. They gain when it works and have no way to contest it when it does not, short of an accident inquiry.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, patients_and_passengers, payer,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, patients_and_passengers, beneficiary).

% Rural hospitals, small carriers, and regulators in lower-income jurisdictions who cannot buy the devices the threshold names. They would argue that a technology-dependent sufficiency criterion converts competence into capital: a well-trained surgeon with no device is declared insufficient, a poorly trained one with access is declared sufficient. They do not sit on the committees that set the standard.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, low_resource_operators, excluded,
    powerless, generational, trapped, regional).

% Human-factors psychologists and simulation scientists who study whether practice in a device transfers to performance in the world. Their evidence is uncomfortable for everyone: physical fidelity predicts transfer weakly, psychological fidelity predicts it better, and stress inoculation is the hardest thing to demonstrate at all. They are cited by every side and control no part of the standard.
narrative_ontology:constraint_stakeholder(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, training_transfer_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, simulation_technology_vendors).
narrative_ontology:fixing_cost_class(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a safe, repeatable, certifiable way to rehearse events that cannot be deliberately produced in real operations, so that a workforce retains handling competence for catastrophes it will rarely meet and so that a regulator can assert something about competence it cannot directly observe.
% TRANSFER_FUNCTION: Moves capital from operators, employers, trainees, and risk-bearing publics to device manufacturers and training centers; moves authority from observed real-world performance to certified device hours; concentrates residual risk on parties who never sit at the standards table.
% ABSENT_VOICES: Patients and passengers bear the residual risk and have no seat. Low-resource operators, who cannot buy the named devices, would contest a technology-dependent sufficiency criterion but are not on the committees. Operators who lost a career over a device artifact speak rarely and one at a time. The strongest absent voice is the future catastrophe itself: the event that would falsify the threshold cannot testify until it happens.
% DISAPPEARANCE_RATIONALE: If the fidelity-threshold criterion vanished overnight, simulator-hour currency requirements would lose their basis, the device market would shrink to what operators buy voluntarily, training would revert to revenue flying and mentored real-world experience, and some rare-event rehearsal would simply stop because there is no non-simulation substitute for it. The world rearranges in both directions: rents disappear and so do competence practices.
% FOUNDING_PROBLEM: High-consequence events are too rare to be experienced and too dangerous to be induced, so a workforce must be prepared for them by other means, and a society must be able to certify that preparation without waiting for the events themselves.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by accident investigators who repeatedly find unpreparedness for rare events, by human-factors researchers who document both transfer and its limits, and by operators and trainees who carry the currency burden. Device manufacturers and training centers attest it as well, but their attestation is discounted because their revenue depends on the answer.
narrative_ontology:disappearance_verdict(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_proxy_sufficiency__simulation_fidelity_threshold_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(catastrophe_proxy_sufficiency__simulation_fidelity_threshold_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58) is authored for the standing certification arrangement, not for an idealized version of it: the cost of crossing the threshold is paid in hours, tuition, and capital by parties who do not set it, and the threshold's location determines a device market. Suppression (0.62) is a raw structural property and is not scaled by anything: currency requirements are enforced by removal from practice, so non-compliance ends a working life rather than merely costing status. Theater ratio (0.44) is moderate: the devices do real work, but a substantial share of the activity is currency compliance and conformance to device specifications rather than demonstrated transfer. Accessibility collapse (0.58): alternatives to simulated catastrophe rehearsal are genuinely unavailable in part, because the events cannot be induced, and partly displaced by the certification channel, which crowds out mentored experience, incident review, and low-fidelity scenario work. Resistance (0.42): human-factors researchers, low-resource operators, and individual operators push back, but no organized party can contest the standard. The measurement grid is a single six-point grid (1990, 1997, 2004, 2011, 2018, 2025) shared by all three tracked metrics so that no metric is sampled where another is missing. All three rise: as devices improved their share of training grew, the currency machinery hardened into codified device standards and evidence-based training mandates, and the specification-conformance share of device time grew with it. Suppression_requirement is tracked because the enforcement apparatus itself changed across the interval, not because the base suppression value moved. The claimed type is tangled_rope rather than rope. A rope reading would treat the arrangement as pure coordination with vendors as incidental gainers; that fails on the enforcement requirement and on the direction of the threshold, since the party selling the means of crossing the line participates in locating it while the parties bearing the risk do not. Fixing cost is prohibitive because whoever could change the criterion must weigh a certain loss of the only safe rehearsal path against an uncertain gain in allocative efficiency, and a catastrophe following relaxation is an unbounded cost to them.
 *
 * PERSPECTIVAL GAP:
 *   From the certifying authority's seat the threshold is a hard-won compromise: some line must be drawn and nobody can observe the events it is drawn for. From the vendor's seat it is a specification, and each revision is a product cycle. From the operator's seat it is a gate on a career, decided by an instructor in a room where nothing is at stake but the score. From the patient's or passenger's seat it is invisible until an inquiry reads it aloud. From the trainee's seat it is a debt. One arrangement, five different objects, and the divergence is structural rather than a matter of opinion: the seats differ in what they pay and in what they can see.
 *
 * DIRECTIONALITY LOGIC:
 *   Vendors and training centers are declared beneficiaries because the threshold's location sets their market and they are not exposed to the events it is supposed to prevent; the derivation puts them near the beneficiary end. Operators, trainees, and the public are declared victims because the costs land on them, in hours, tuition, career risk, and residual risk respectively, so the derivation puts them toward the target end. The certifying authority is neither: it gains authority, budget, and a legible standard from administering the arrangement, depends on the industry's expertise to write it, and bears blame when it fails. The derivation, seeing no beneficiary or victim declaration for it, would place it near symmetric; I override the institutional atom to 0.38 to record partial capture, because its legitimacy is bound up with the standard it administers.
 *
 * MANDATROPHY ANALYSIS:
 *   I do not claim mandatrophy: the founding problem is live and the arrangement still does real coordination work. But there is a partial drift worth naming. The original mandate was to make the device resemble the event; the operating mandate has become to make the device the currency. Those are not the same, and the distance between them is where the capture lives. If a later reading showed that retention had decoupled from device fidelity entirely, this constraint would become a piton candidate, persisting because nobody is hurt enough to change it and somebody profits from leaving it. That is not the present state. The present state is a genuine coordination function carrying a vendor-mediated criterion, which is why the claimed type is tangled rope and not snare.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the four readings of the catastrophe proxy sufficiency kernel actually sit: in an empirical transfer function, in the meaning of stress, or in the timescale over which retention is measured?',
    'Cross-reading structural comparison. The necessity reading locates the disagreement in whether stress and uncertainty are transferable at all; the proxy reading in whether transfer is indefinite; the degradation reading in generational decay of tacit knowledge; this reading in the location of a fidelity threshold. Longitudinal competence-outcome data on operators trained at different fidelity levels, with and without real-event exposure, would separate the empirical question from the conceptual one.',
    'If the disagreement is empirical, this reading reduces to a measurement problem and the threshold can be located by experiment. If it is conceptual, that is, if matching catastrophe stress is not a well-defined property that a device can have, then no fidelity level settles it and the threshold is a policy choice wearing engineering clothes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the kernel disagreement among readings is located.').

omega_variable(
    physical_versus_psychological_fidelity,
    'Is the operative variable the physical fidelity of the device (motion, visuals, control loading) or the psychological fidelity of the scenario (uncertainty, time pressure, ambiguous information, consequence salience)?',
    'Transfer studies that hold scenario structure constant across device fidelity levels and vice versa, plus instructor-manipulated uncertainty as an independent variable.',
    'If psychological fidelity dominates, the technology-dependent threshold is mis-specified: cheap scenario design could cross it while expensive hardware could not, which would dissolve the vendor-beneficiary structure without touching the coordination function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(physical_versus_psychological_fidelity, empirical, 'Which dimension of fidelity governs transfer.').

omega_variable(
    binary_threshold_versus_graded_competence,
    'Is competence retention genuinely discontinuous at a fidelity threshold, or is it a graded function that the binary sufficiency condition artificially discretizes?',
    'Dose-response transfer curves across a fidelity continuum, with a test for a discontinuity in retention outcomes.',
    'If graded, the binary condition is a certification convenience that misallocates cost: operators just below the line are treated as incompetent and operators just above it as fully competent, and the market is driven by crossing the line rather than by marginal competence.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(binary_threshold_versus_graded_competence, empirical, 'Whether sufficiency is a step or a curve.').

omega_variable(
    threshold_location_versus_vendor_interest,
    'Is the threshold located where the evidence puts it, or where the device market puts it?',
    'Disclosure of standards-committee membership and of the evidence base behind each fidelity revision, plus independent replication of the transfer claims cited in rulemaking.',
    'If the threshold tracks the market, the coordination function is real but the criterion is captured: the transfer to vendors is not incidental to the threshold but constitutive of where it sits, which would move the claimed type toward snare at the certification seat specifically.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(threshold_location_versus_vendor_interest, empirical, 'Whether the threshold''s location is evidence-led or market-led.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, 1990, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_tr_t1990, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, theater_ratio, 1990, 0.2).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_tr_t1997, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, theater_ratio, 1997, 0.26).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_tr_t2004, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, theater_ratio, 2004, 0.31).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_tr_t2011, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, theater_ratio, 2011, 0.36).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_tr_t2018, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, theater_ratio, 2018, 0.41).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_tr_t2025, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, theater_ratio, 2025, 0.44).

% Extraction over time
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_be_t1990, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, base_extractiveness, 1990, 0.36).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_be_t1997, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, base_extractiveness, 1997, 0.42).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_be_t2004, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, base_extractiveness, 2004, 0.48).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_be_t2011, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, base_extractiveness, 2011, 0.53).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_be_t2018, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, base_extractiveness, 2018, 0.56).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_be_t2025, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, base_extractiveness, 2025, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_su_t1990, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, suppression_requirement, 1990, 0.4).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_su_t1997, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, suppression_requirement, 1997, 0.47).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_su_t2004, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, suppression_requirement, 2004, 0.53).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_su_t2011, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, suppression_requirement, 2011, 0.57).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_su_t2018, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, suppression_requirement, 2018, 0.6).
narrative_ontology:measurement(catastrophe_proxy_simulation_fidelity_su_t2025, catastrophe_proxy_sufficiency__simulation_fidelity_threshold, suppression_requirement, 2025, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, catastrophe_proxy_sufficiency__catastrophe_necessity_reading).
narrative_ontology:affects_constraint(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, catastrophe_proxy_sufficiency__simulation_as_proxy_catastrophe_reading).
narrative_ontology:affects_constraint(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, catastrophe_proxy_sufficiency__hybrid_degradation_reading).

% DUAL FORMULATION NOTE:
% Constraint family: catastrophe_proxy_sufficiency decomposes into four readings of one kernel, linked here. This reading holds that simulation can be sufficient but only above a technology-dependent fidelity threshold. It directly contradicts catastrophe_necessity_reading, which holds simulation categorically insufficient. It pressures simulation_as_proxy_catastrophe_reading by making sufficiency conditional on demonstrated fidelity rather than assumed. It pressures hybrid_degradation_reading by claiming stress and uncertainty can be matched, while leaving that reading's generational-decay claim untouched. The readings' epsilon values differ because their contested objects differ: this reading's epsilon is authored for the standing certification arrangement, the necessity reading's for the training regime as such.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(catastrophe_proxy_sufficiency__simulation_fidelity_threshold, institutional, 0.38).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
