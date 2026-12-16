% ============================================================================
% CONSTRAINT STORY: doomsday_clock_metric__objective_index_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_doomsday_clock_metric__objective_index_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: doomsday_clock_metric__objective_index_reading
 *   human_readable: Doomsday Clock as Objective Existential-Risk Index
 *   domain: science_communication/risk_governance
 *
 * SUMMARY:
 *   The Doomsday Clock is a single ordinal figure - minutes to midnight -
 *   maintained since 1947 by the Bulletin of the Atomic Scientists, intended
 *   to communicate how close humanity stands to catastrophic harm. Under the
 *   objective-index reading, the figure is an expert synthesis of empirical
 *   indicators (nuclear arsenals, climate trajectory, biosecurity, disruptive
 *   technology) and is therefore a measurement of existential risk rather
 *   than a rhetorical device: normative framing is set aside so that the
 *   number can speak for itself. This story authors the standing arrangement
 *   as that reading sees it - the clock as index - and measures what the
 *   arrangement actually does: it concentrates interpretive authority over
 *   existential risk in a small, unelected expert body, converts contested
 *   judgment into an apparent reading, and displaces public deliberation
 *   about which risks matter and what should be done. Only this reading is
 *   authored here; the sibling readings are separate constraints with their
 *   own extraction profiles.
 *
 * KEY AGENTS:
 *   - bulletin_science_council: Primary agenda setter (institutional/identity_locked) - sets the hand, owns the figure, and collects the authority it carries
 *   - expert_risk_establishment: Primary beneficiary (organized/mobile) - gains public reference and prestige from the index framing without administering it
 *   - science_media_gatekeepers: Secondary beneficiary (organized/mobile) - distributes the annual reading as a recurring story
 *   - lay_publics: Primary target (powerless/constrained) - bears the displacement of their own risk judgment
 *   - competing_risk_assessors: Target (moderate/constrained) - method-bearing estimates lose uptake to a methodless ordinal
 *   - science_studies_observers: Analytical observer (analytical/analytical) - sees the boundary work between measurement and advocacy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(doomsday_clock_metric__objective_index_reading, 0.58).
domain_priors:suppression_score(doomsday_clock_metric__objective_index_reading, 0.75).
domain_priors:theater_ratio(doomsday_clock_metric__objective_index_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(doomsday_clock_metric__objective_index_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(doomsday_clock_metric__objective_index_reading, suppression_requirement, 0.75).
narrative_ontology:constraint_metric(doomsday_clock_metric__objective_index_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(doomsday_clock_metric__objective_index_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(doomsday_clock_metric__objective_index_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(doomsday_clock_metric__objective_index_reading, tangled_rope).
narrative_ontology:human_readable(doomsday_clock_metric__objective_index_reading, "Doomsday Clock as Objective Existential-Risk Index").
narrative_ontology:topic_domain(doomsday_clock_metric__objective_index_reading, "science_communication/risk_governance").

domain_priors:requires_active_enforcement(doomsday_clock_metric__objective_index_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(doomsday_clock_metric__objective_index_reading, '1c030710-8cc6-4db5-b74d-424cf7401366').
narrative_ontology:cs_kernel_codification('1c030710-8cc6-4db5-b74d-424cf7401366', implicit).
narrative_ontology:cs_authority_grounding('1c030710-8cc6-4db5-b74d-424cf7401366', expertise).
narrative_ontology:cs_interpretation_layer_present('1c030710-8cc6-4db5-b74d-424cf7401366').
narrative_ontology:cs_reading_relation('1c030710-8cc6-4db5-b74d-424cf7401366', doomsday_clock_metric__performative_tool_reading, forecloses).
narrative_ontology:cs_reading_relation('1c030710-8cc6-4db5-b74d-424cf7401366', doomsday_clock_metric__hybrid_legitimacy_reading, coexists_with).
narrative_ontology:cs_axiom('1c030710-8cc6-4db5-b74d-424cf7401366', foundational, expert_synthesis_yields_measurable_risk_index).
narrative_ontology:cs_axiom_status(expert_synthesis_yields_measurable_risk_index, holdable).
narrative_ontology:cs_axiom_grounding('1c030710-8cc6-4db5-b74d-424cf7401366', expert_synthesis_yields_measurable_risk_index, empirically_contingent).
narrative_ontology:cs_axiom('1c030710-8cc6-4db5-b74d-424cf7401366', foundational, normative_framing_separable_from_risk_magnitude).
narrative_ontology:cs_axiom_status(normative_framing_separable_from_risk_magnitude, holdable).
narrative_ontology:cs_axiom_grounding('1c030710-8cc6-4db5-b74d-424cf7401366', normative_framing_separable_from_risk_magnitude, instrumental).
narrative_ontology:cs_axiom('1c030710-8cc6-4db5-b74d-424cf7401366', secondary, nuclear_monopoly_risk_scope).
narrative_ontology:cs_axiom_status(nuclear_monopoly_risk_scope, overridden).
narrative_ontology:cs_axiom_grounding('1c030710-8cc6-4db5-b74d-424cf7401366', nuclear_monopoly_risk_scope, empirically_contingent).
narrative_ontology:cs_reference_frame('1c030710-8cc6-4db5-b74d-424cf7401366', measurable_risk_indicator_index).
narrative_ontology:cs_drift_state('1c030710-8cc6-4db5-b74d-424cf7401366', contemporary_expanded_risk_landscape, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('1c030710-8cc6-4db5-b74d-424cf7401366', '').
narrative_ontology:cs_kernel_id(doomsday_clock_metric__objective_index_reading, doomsday_clock_metric).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(doomsday_clock_metric__objective_index_reading, bulletin_science_council).
narrative_ontology:constraint_beneficiary(doomsday_clock_metric__objective_index_reading, expert_risk_establishment).
narrative_ontology:constraint_beneficiary(doomsday_clock_metric__objective_index_reading, science_media_gatekeepers).
narrative_ontology:constraint_victim(doomsday_clock_metric__objective_index_reading, lay_publics).
narrative_ontology:constraint_victim(doomsday_clock_metric__objective_index_reading, competing_risk_assessors).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Convenes to weigh nuclear, climate, biological and technological indicators, sets the minute hand, and announces the result at a press event with an explanatory statement. Public authority flows to the institution that owns the hand: media requests, speaking invitations, and funder attention. Its public identity is the figure itself - the organization is known through the clock rather than the clock through the organization - so the option of simply ceasing to set it is not practically available to it.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__objective_index_reading, bulletin_science_council, agenda_setter,
    institutional, generational, identity_locked, global).

% The wider community of scientists and policy experts whose pronouncements on existential risk gain weight from the clock's framing: the figure gives their judgments a public reference point they did not have to build. They do not set the hand and bear no critique when it moves, but they collect prestige and agenda access from the association, and they can attach to another instrument if this one loses salience.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__objective_index_reading, expert_risk_establishment, beneficiary,
    organized, generational, mobile, global).

% Journalists and editors who report the annual setting as a ready-made story with a number, a photograph, and a quote. The clock supplies a recurring hook that structures coverage of existential risk; they amplify it because it is legible and cheap to explain, and their coverage is in turn what makes the council's setting consequential.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__objective_index_reading, science_media_gatekeepers, beneficiary,
    organized, immediate, mobile, global).

% Citizens who encounter the clock as a headline and are asked to take from it how endangered they are. They receive no scale, no uncertainty range, and no account of how the domains were weighted, and they have no procedural channel to contest the setting. Their risk judgment is displaced to a body they do not select; ignoring the clock is possible, but ignoring it does not restore the deliberation it substitutes for.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__objective_index_reading, lay_publics, payer,
    powerless, biographical, constrained, global).

% Researchers and institutions that produce structured existential-risk assessments - probabilistic estimates, scenario analyses, composite indices - with published methods. They compete with the clock for public attention and lose: a figure with no method outperforms their estimates in media uptake because it is easier to repeat. They bear the cost of a communication environment in which method transparency is not what gets attention.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__objective_index_reading, competing_risk_assessors, payer,
    moderate, biographical, constrained, global).

% Historians and social scientists of science who study the Bulletin's authority, the clock's rhetorical career, and the boundary work between measurement and advocacy. They read the annual statements as data about how expert authority is constructed and can compare the figure against other risk-communication instruments, but they do not sit in the setting room.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__objective_index_reading, science_studies_observers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(doomsday_clock_metric__objective_index_reading, bulletin_science_council).
narrative_ontology:fixing_cost_class(doomsday_clock_metric__objective_index_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Aggregates disparate existential risks - nuclear arsenals, climate trajectory, biosecurity, disruptive technology - into a single ordinal salience signal that media, educators, and publics can reference, providing one shared focal point where attention would otherwise be dispersed across specialist literatures.
% TRANSFER_FUNCTION: Moves interpretive authority over existential risk from dispersed publics and method-bearing assessors to a small expert council; converts contested expert judgment into an apparent measurement reading that circulates as a number.
% ABSENT_VOICES: Quantitative risk assessors whose estimates carry published uncertainty ranges, publics in regions that bear disproportionate exposure to the risks being weighed, and dissenting scientists who would demand a published method before the figure is cited as a measurement. They are absent from the setting room: the council deliberates with invited expertise, and none of these parties can contest the weighting on the record.
% DISAPPEARANCE_RATIONALE: Media coverage of existential risk would lose its recurring hook and would either disperse across specialist indices or elevate a successor symbol; the Bulletin's public identity would dissolve with the figure it is known through; method-bearing assessors would gain the uptake they currently lose. The risks themselves would be unchanged, but the arrangement that concentrates their public interpretation would reorganize around another instrument.
% FOUNDING_PROBLEM: After Hiroshima and Nagasaki, scientists who had built the weapon concluded that the public needed a comprehensible, non-technical warning of how close humanity stood to irreversible harm, so a single visual indicator was created to make an abstract and technical danger legible to citizens and policymakers.
% FOUNDING_PROBLEM_CORROBORATION: Academic historians of the atomic scientists' movement document the founding purpose from archival records outside the Bulletin's own account. Contemporary risk researchers and science-communication scholars contest whether an uncalibrated ordinal figure still serves it; the Bulletin attests that the problem remains live and cites current threats. No party outside the benefiting institutions argues that the figure still functions as a measurement.
narrative_ontology:disappearance_verdict(doomsday_clock_metric__objective_index_reading, world_rearranges).
narrative_ontology:founding_problem_status(doomsday_clock_metric__objective_index_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(doomsday_clock_metric__objective_index_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(doomsday_clock_metric__objective_index_reading, 'none', 1).
narrative_ontology:epsilon_provenance(doomsday_clock_metric__objective_index_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(doomsday_clock_metric__objective_index_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(doomsday_clock_metric__objective_index_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(doomsday_clock_metric__objective_index_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58: the clock's principal transfer is interpretive authority over existential risk rather than money, and it is substantial because the figure is consumed by media and policy audiences as though it were a reading. Suppression is 0.75: the objective-index framing forecloses normative contestation - there is no published scale, no uncertainty range, and no venue in which the weighting of nuclear versus climate versus AI risk can be disputed on the record, so deliberation is not merely absent but ruled out of order as politicizing the number. Theater ratio is 0.45: the annual announcement is a genuine communication act and also a ritual whose function is institutional relevance, and the two are not separable from the outside. Accessibility collapse is 0.45: specialist assessments remain available but do not reach the public channel the clock occupies. Resistance is 0.35: critiques from risk researchers and science-communication scholars are published but are not organized into a countervailing practice. The temporal series runs on one shared time grid and tracks the clock's expansion from a nuclear-only figure to a multi-domain index: extraction rises as domains multiply without a common metric, and theatrical share rises with the annual media event.
 *
 * PERSPECTIVAL GAP:
 *   From the council's seat the arrangement is coordination: specialized risk knowledge is compressed into a form the public can grasp, and the hand moves only when the evidence moves. From the lay public's seat the same arrangement delivers a magnitude without a scale, a judgment without an accountable author, and no channel to contest the weighting - the number answers a question the public did not get to ask. The engine should compute the council's seat near the benign end and the publics' seat near the target end from the same structural facts; the objective-index reading's claim is that this divergence is an artifact of misunderstanding, and the structural data are what test that claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: bulletin_science_council (sets and owns the figure, collects its authority), expert_risk_establishment (collects prestige without administering), science_media_gatekeepers (collects a recurring story). Victims: lay_publics (their risk judgment is displaced to a body they do not select) and competing_risk_assessors (their method-bearing estimates lose uptake to a methodless ordinal). Exit options differentiate the seats: the council is identity_locked to the clock it administers, while the expert establishment and media are mobile and can attach to another instrument if salience moves. Lay publics are constrained rather than trapped - they can ignore the clock, but ignoring it does not restore the deliberation it substitutes for. No directionality overrides are authored: the beneficiary/victim declarations plus exit options already separate the seats, and the derivation should produce a low d for the three beneficiaries and a high d for the two payers.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two mislabelings. Reading only the coordination function - aggregating dispersed risk signals into one shared salience point - would call this a pure information standard and miss that the aggregation is performed by an unaccountable body whose authority grows with each domain added. Reading only the transfer - interpretive monopoly - would call it pure extraction and miss that the salience coordination is real and would have to be replaced if the clock vanished. The tangled hybrid keeps both and makes the mandate question legible: the founding problem was public warning about nuclear danger, and the figure now covers domains with no shared metric. If the founding problem is dead, the coordination function atrophies into ritual and the arrangement drifts toward inertial maintenance; the evidence is mixed, so the founding problem is marked contested rather than dead. The fixing cost is prohibitive because the seat that could fix it is the seat whose public identity depends on not fixing it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Which reading of the doomsday_clock_metric kernel does this constraint instantiate, and where is the disagreement between readings located?',
    'Compare this story against the sibling readings authored as separate constraint stories (performative_tool_reading, hybrid_legitimacy_reading): the divergence is located at the determinant of the hand''s position - measurable indicators versus strategic impact versus irreducible entanglement - and at whether normative framing is separable from the reading.',
    'If the performative reading is correct, the coordination function is attention mobilization rather than risk measurement, the beneficiaries shift from scientific authority toward advocacy organizations, and the transfer runs from publics to mobilizers rather than to expert authority.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Records that this story is one reading (objective_index_reading) of the doomsday_clock_metric kernel and locates the disagreement between readings.').

omega_variable(
    minutes_scale_calibration,
    'Is there any published mapping from empirical risk indicators to minutes on the clock face, such that the setting is a measurement rather than an ordinal judgment?',
    'Disclosure of the Science and Security Board''s deliberation record and indicator set, and comparison of successive settings against independently coded risk indicators.',
    'If no stable mapping exists, the objective-index claim is a framing rather than a measurement and the interpretive transfer away from publics is confirmed; if a mapping exists, the constraint moves toward a genuine information standard and extractiveness falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(minutes_scale_calibration, empirical, 'Whether the minute hand is calibrated to indicators.').

omega_variable(
    expert_synthesis_vs_expert_discretion,
    'Can expert synthesis of indicators be distinguished from expert discretion in the setting of a single ordinal figure?',
    'Blind elicitation: independent expert panels given the same indicator set - tight convergence indicates synthesis, wide scatter indicates discretion.',
    'Wide scatter would shift the arrangement from information coordination toward identity coordination of expert authority, raising effective extraction on the democratic-accountability seat.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(expert_synthesis_vs_expert_discretion, conceptual, 'Whether the setting procedure is synthesis or discretion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(doomsday_clock_metric__objective_index_reading, 1947, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(doom_tr_t1947, doomsday_clock_metric__objective_index_reading, theater_ratio, 1947, 0.22).
narrative_ontology:measurement(doom_tr_t1953, doomsday_clock_metric__objective_index_reading, theater_ratio, 1953, 0.25).
narrative_ontology:measurement(doom_tr_t1968, doomsday_clock_metric__objective_index_reading, theater_ratio, 1968, 0.29).
narrative_ontology:measurement(doom_tr_t1984, doomsday_clock_metric__objective_index_reading, theater_ratio, 1984, 0.33).
narrative_ontology:measurement(doom_tr_t1991, doomsday_clock_metric__objective_index_reading, theater_ratio, 1991, 0.35).
narrative_ontology:measurement(doom_tr_t2002, doomsday_clock_metric__objective_index_reading, theater_ratio, 2002, 0.38).
narrative_ontology:measurement(doom_tr_t2015, doomsday_clock_metric__objective_index_reading, theater_ratio, 2015, 0.41).
narrative_ontology:measurement(doom_tr_t2020, doomsday_clock_metric__objective_index_reading, theater_ratio, 2020, 0.43).
narrative_ontology:measurement(doom_tr_t2025, doomsday_clock_metric__objective_index_reading, theater_ratio, 2025, 0.45).

% Extraction over time
narrative_ontology:measurement(doom_be_t1947, doomsday_clock_metric__objective_index_reading, base_extractiveness, 1947, 0.34).
narrative_ontology:measurement(doom_be_t1953, doomsday_clock_metric__objective_index_reading, base_extractiveness, 1953, 0.37).
narrative_ontology:measurement(doom_be_t1968, doomsday_clock_metric__objective_index_reading, base_extractiveness, 1968, 0.42).
narrative_ontology:measurement(doom_be_t1984, doomsday_clock_metric__objective_index_reading, base_extractiveness, 1984, 0.47).
narrative_ontology:measurement(doom_be_t1991, doomsday_clock_metric__objective_index_reading, base_extractiveness, 1991, 0.5).
narrative_ontology:measurement(doom_be_t2002, doomsday_clock_metric__objective_index_reading, base_extractiveness, 2002, 0.52).
narrative_ontology:measurement(doom_be_t2015, doomsday_clock_metric__objective_index_reading, base_extractiveness, 2015, 0.55).
narrative_ontology:measurement(doom_be_t2020, doomsday_clock_metric__objective_index_reading, base_extractiveness, 2020, 0.57).
narrative_ontology:measurement(doom_be_t2025, doomsday_clock_metric__objective_index_reading, base_extractiveness, 2025, 0.58).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(doomsday_clock_metric__objective_index_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(doomsday_clock_metric__objective_index_reading, information_standard).
narrative_ontology:affects_constraint(doomsday_clock_metric__objective_index_reading, doomsday_clock_metric__performative_tool_reading).
narrative_ontology:affects_constraint(doomsday_clock_metric__objective_index_reading, doomsday_clock_metric__hybrid_legitimacy_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the doomsday_clock_metric kernel decomposes into three structurally distinct readings over the same object (objective_index, performative_tool, hybrid_legitimacy). Each is authored as its own story with its own extraction value because the arrangement each reading describes is not the same arrangement; this story is the objective_index member.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
