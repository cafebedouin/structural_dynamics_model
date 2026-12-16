% ============================================================================
% CONSTRAINT STORY: doomsday_clock_metric__performative_tool_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_doomsday_clock_metric__performative_tool_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: doomsday_clock_metric__performative_tool_reading
 *   human_readable: Doomsday Clock as Strategic Mobilization Instrument
 *   domain: science_communication/normative_epistemology/risk_governance
 *
 * SUMMARY:
 *   The Doomsday Clock is a one-dimensional graphic published by the Bulletin
 *   of the Atomic Scientists: a minute hand approaching midnight, reset
 *   annually with a statement. Under this reading, the hand position is a
 *   rhetorical instrument whose value is selected for its expected effect on
 *   attention and political mobilization rather than as the output of a
 *   measurement model. Candidate settings are weighed for their capacity to
 *   make a diffuse, long-horizon risk feel urgent, to create a news hook for
 *   advocacy coalitions, and to sustain the Bulletin's standing as the
 *   authoritative voice on existential danger. The arrangement coordinates
 *   real attention around a real problem while concentrating the benefits in
 *   organized advocacy and media actors and concentrating the costs in the
 *   credibility stock of expert risk communication, which is drawn down
 *   against future claims. Nothing here asserts that risk assessment plays no
 *   role in the deliberation; it asserts that risk assessment is not the
 *   selection criterion for the number.
 *
 * KEY AGENTS:
 *   - bulletin_science_security_board: Agenda setter (institutional/mobile) - selects and announces the setting and holds the interpretive authority over what counts as a risk indicator.
 *   - policy_advocacy_coalitions: Primary beneficiary (organized/mobile) - convert the announcement into campaign hooks, fundraising, and legislative attention.
 *   - science_press: Beneficiary (moderate/mobile) - receive a ready-made annual story with an authoritative source and a vivid graphic.
 *   - attentive_public: Cost bearer (powerless/constrained) - receive a scalar risk impression they cannot audit.
 *   - future_risk_communicators: Downstream cost bearer (powerless/constrained) - inherit a discounted credibility stock for their own risk claims.
 *   - risk_communication_scholars: Analytical observer (analytical/analytical) - study the clock's effects and setting rationale from outside.
 *   - quantitative_risk_modelers: Excluded (moderate/constrained) - build auditable multi-indicator risk models the clock does not use.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(doomsday_clock_metric__performative_tool_reading, 0.42).
domain_priors:suppression_score(doomsday_clock_metric__performative_tool_reading, 0.28).
domain_priors:theater_ratio(doomsday_clock_metric__performative_tool_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(doomsday_clock_metric__performative_tool_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(doomsday_clock_metric__performative_tool_reading, suppression_requirement, 0.28).
narrative_ontology:constraint_metric(doomsday_clock_metric__performative_tool_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(doomsday_clock_metric__performative_tool_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(doomsday_clock_metric__performative_tool_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(doomsday_clock_metric__performative_tool_reading, tangled_rope).
narrative_ontology:human_readable(doomsday_clock_metric__performative_tool_reading, "Doomsday Clock as Strategic Mobilization Instrument").
narrative_ontology:topic_domain(doomsday_clock_metric__performative_tool_reading, "science_communication/normative_epistemology/risk_governance").

domain_priors:requires_active_enforcement(doomsday_clock_metric__performative_tool_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(doomsday_clock_metric__performative_tool_reading, '8210b5df-629f-4040-a06b-f1bb1e257e87').
narrative_ontology:cs_kernel_codification('8210b5df-629f-4040-a06b-f1bb1e257e87', formalized).
narrative_ontology:cs_authority_grounding('8210b5df-629f-4040-a06b-f1bb1e257e87', extraction).
narrative_ontology:cs_interpretation_layer_present('8210b5df-629f-4040-a06b-f1bb1e257e87').
narrative_ontology:cs_reading_relation('8210b5df-629f-4040-a06b-f1bb1e257e87', doomsday_clock_metric__objective_index_reading, influences).
narrative_ontology:cs_reading_relation('8210b5df-629f-4040-a06b-f1bb1e257e87', doomsday_clock_metric__hybrid_legitimacy_reading, coexists_with).
narrative_ontology:cs_axiom('8210b5df-629f-4040-a06b-f1bb1e257e87', foundational, setting_optimized_for_mobilization_impact).
narrative_ontology:cs_axiom_status(setting_optimized_for_mobilization_impact, holdable).
narrative_ontology:cs_axiom_grounding('8210b5df-629f-4040-a06b-f1bb1e257e87', setting_optimized_for_mobilization_impact, instrumental).
narrative_ontology:cs_axiom('8210b5df-629f-4040-a06b-f1bb1e257e87', secondary, epistemic_credibility_externalized_to_downstream_communicators).
narrative_ontology:cs_axiom_status(epistemic_credibility_externalized_to_downstream_communicators, holdable).
narrative_ontology:cs_axiom_grounding('8210b5df-629f-4040-a06b-f1bb1e257e87', epistemic_credibility_externalized_to_downstream_communicators, empirically_contingent).
narrative_ontology:cs_reference_frame('8210b5df-629f-4040-a06b-f1bb1e257e87', mobilization_instrument_framework).
narrative_ontology:cs_drift_state('8210b5df-629f-4040-a06b-f1bb1e257e87', contemporary_attention_economy, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('8210b5df-629f-4040-a06b-f1bb1e257e87', '').
narrative_ontology:cs_kernel_id(doomsday_clock_metric__performative_tool_reading, doomsday_clock_metric).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(doomsday_clock_metric__performative_tool_reading, policy_advocacy_coalitions).
narrative_ontology:constraint_beneficiary(doomsday_clock_metric__performative_tool_reading, science_press).
narrative_ontology:constraint_victim(doomsday_clock_metric__performative_tool_reading, attentive_public).
narrative_ontology:constraint_victim(doomsday_clock_metric__performative_tool_reading, future_risk_communicators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Deliberates and announces the hand position each year, publishes a statement justifying it, and speaks for the clock in the press. It decides what counts as a risk indicator and how far the hand moves. It could retire or re-specify the clock at any time, and its public identity is bound up with doing neither.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__performative_tool_reading, bulletin_science_security_board, agenda_setter,
    institutional, generational, mobile, global).

% Arms-control, climate, and emerging-technology campaign groups that use the announcement as a dated hook for press releases, fundraising appeals, and legislative outreach. They receive urgency and attention from the setting without bearing its credibility cost, and can re-anchor to other hooks if it loses salience.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__performative_tool_reading, policy_advocacy_coalitions, beneficiary,
    organized, biographical, mobile, global).

% Reporters and editors who get a scheduled, visual, authoritative-sounding story once a year. They amplify the setting but do not set it, and can shift coverage to other risk stories at little cost.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__performative_tool_reading, science_press, beneficiary,
    moderate, immediate, mobile, global).

% Receives a single alarming number with no visible derivation and no way to check it against underlying indicators. It cannot audit the setting, cannot avoid encountering it in coverage, and carries the resulting risk impression into judgments about other expert claims.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__performative_tool_reading, attentive_public, payer,
    powerless, biographical, constrained, global).

% The next cohort of public-health, climate, and technology-risk communicators, who will make urgent claims against a credibility stock that has already been drawn down. They did not participate in the setting and cannot refuse the inheritance.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__performative_tool_reading, future_risk_communicators, payer,
    powerless, generational, constrained, global).

% Study whether the clock changes risk perception, policy attention, or trust, and reconstruct how past settings were justified. They neither set the hand nor are charged by it, and their findings can legitimate or delegitimate the arrangement.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__performative_tool_reading, risk_communication_scholars, observer,
    analytical, generational, analytical, global).

% Build multi-indicator, auditable risk estimates and want the hand position tied to a published model. They are not seated in the deliberation, their models are not used to set the hand, and their objection that the number cannot be compared or falsified has no route into the announcement.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__performative_tool_reading, quantitative_risk_modelers, excluded,
    moderate, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(doomsday_clock_metric__performative_tool_reading, policy_advocacy_coalitions).
narrative_ontology:fixing_cost_class(doomsday_clock_metric__performative_tool_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Makes a diffuse, long-horizon, probabilistic class of hazards legible as a single ordinal signal, giving media, advocates, and publics a shared focal point and a recurrent calendar moment at which attention to existential risk can be coordinated.
% TRANSFER_FUNCTION: Moves attention and epistemic authority: finite public risk attention and the credibility stock of expert risk communication are converted into mobilization capacity for advocacy coalitions and institutional standing for the Bulletin.
% ABSENT_VOICES: Quantitative risk modelers and dissenting assessors would object that the hand position is not derived from any published model and cannot be audited, compared, or falsified; they sit outside the announcement apparatus. Future risk communicators, who inherit the credibility cost, are not present at all.
% DISAPPEARANCE_RATIONALE: Nothing physical would change, but the coordination equilibrium would: the media slot for a scalar existential-risk signal would be contested by other indices (nuclear inventories, emissions trajectories, democracy indices, model-based estimates), advocacy coalitions would re-anchor to those or to event-driven hooks, and the Bulletin would lose the product that constitutes its public identity. The rearrangement is institutional and attentional, not material.
% FOUNDING_PROBLEM: After Hiroshima and Nagasaki the public and policymakers had no legible way to register the imminence of nuclear catastrophe: the danger was abstract, probabilistic, long-horizon, and easily backgrounded. A clock face was designed to compress it into one image that could sustain attention across decades.
% FOUNDING_PROBLEM_CORROBORATION: The Bulletin attests from its own seat that the founding problem is live and worsening. Historians of science communication and risk-communication scholars outside the beneficiary set corroborate that the legibility problem was real while attesting that the setting no longer bears a documented relation to any risk model; press treatment of the announcement as a scheduled media event corroborates the mobilization function rather than the measurement one.
narrative_ontology:disappearance_verdict(doomsday_clock_metric__performative_tool_reading, world_rearranges).
narrative_ontology:founding_problem_status(doomsday_clock_metric__performative_tool_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(doomsday_clock_metric__performative_tool_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(doomsday_clock_metric__performative_tool_reading, 'none', 1).
narrative_ontology:epsilon_provenance(doomsday_clock_metric__performative_tool_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(doomsday_clock_metric__performative_tool_reading_tests).
:- end_tests(doomsday_clock_metric__performative_tool_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.42: the arrangement does not coerce, but it converts a shared good (the credibility of expert risk claims) into mobilization capacity, and the conversion is asymmetric. Suppression 0.28: low by construction, since there is no coercion and no exit barrier, yet nonzero because the clock occupies the single-scalar slot in the risk-attention market and dissenting assessors are not seated in the announcement. Theater 0.55: a large share of the apparatus stages the appearance of measurement - deliberation, a precise hand position, a justifying statement - rather than producing an auditable estimate; under this reading that staging is the instrument's function, which is why high theater registers as cost rather than as mere decay. Accessibility collapse 0.38: alternative risk framings remain available to anyone who looks, but the media slot is effectively occupied. Resistance 0.42: sustained critique from risk analysts and periodic internal dissent. The claim (tangled_rope) and the metrics are authored independently: the claim is my structural judgment that a genuine coordination function and an asymmetric transfer run through the same structure, and the metrics state what I believe is descriptively true. If the engine computes a different type at a seat, that divergence is the measurement, not an error to be reconciled.
 *
 * PERSPECTIVAL GAP:
 *   From the board's seat this is public education with a scientific warrant. From the advocacy coalition's seat it is a free, authoritative hook. From the press's seat it is a reliable annual story. From the attentive public's seat it is an alarming but uninterpretable number. From the future communicator's seat it is a debt. The same structure reads as coordination from the setter and as extraction from the cost-bearing seats, and the engine computes that divergence from the structural data rather than from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   The board sets the hand and is a net beneficiary of the institutional standing the clock yields; because it presents itself as a neutral administrator, the institutional atom is overridden to d = 0.30 so the asymmetry is recorded rather than left at a symmetric default. Advocacy coalitions sit nearest the beneficiary end, since the mobilization is what they capture, with the press just beside them. The attentive public is a target rather than a beneficiary: the signal is optimized for its effect on them and they cannot audit it, so their d sits near the target end. Future risk communicators are the most target-like seat, because the credibility externality lands on them with no exit. Modelers are neither served nor charged; they are excluded non-participants. Receipt of the gain is assigned to the advocacy coalitions, since the setting is tuned for policy impact and it is they who convert that impact into organized action; the board's institutional standing is a secondary receipt, handled by the override rather than by the receipt field.
 *
 * MANDATROPHY ANALYSIS:
 *   The performative reading risks two symmetric mislabels. Over-reading coordination would call the arrangement pure coordination because it genuinely makes a risk salient, ignoring that the salience is purchased with credibility it does not repay. Over-reading extraction would call it pure extraction because the setting is strategic, ignoring that mobilization around existential risk is a genuine collective-action problem the clock helps solve. The tangled_rope claim is the middle: both are true through one structure. A third possibility is degraded inertia - if mobilization efficacy is near zero and no seat captures the gains, what remains is theatrical maintenance of an atrophied instrument, and the constraint would read as a piton. The mobilization_efficacy omega adjudicates between those readings and remains unresolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the doomsday_clock_metric kernel correctly describes the hand position: a persuasion act tuned for impact, an objective index of measurable risk, or an irreducible entanglement of scientific judgment and normative stakes?',
    'Access to Bulletin deliberation records, board-member interviews, or successive drafts showing whether a candidate setting was adjusted after the risk assessment for expected media or policy effect.',
    'If the setting is shown to track indicators independent of impact considerations, this reading''s extraction estimate falls and the objective_index_reading gains force; if the setting is tuned post hoc for impact, this reading''s extraction estimate rises and the credibility externality is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Which of the kernel''s three readings describes the clock''s setting function.').

omega_variable(
    locus_of_reading_disagreement,
    'Do the readings disagree about the clock''s determination (how the number is produced) or about its function (what the number does once produced)?',
    'Separate the two claims empirically: compare published statements against actual hand movements for the determination claim, and measure media and policy response to the announcement for the function claim.',
    'If the readings disagree only about function, one party can hold both (a number can be an imperfect index and a deliberate tool) and coexistence is the correct relation; if they disagree about determination, at most one reading can be true of the same setting event and the objective reading is pressured.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(locus_of_reading_disagreement, conceptual, 'Where the sibling readings structurally diverge.').

omega_variable(
    mobilization_efficacy,
    'Does a more dramatic setting actually increase policy attention and collective action, or has the audience habituated to the alarm?',
    'Interrupted time series around announcement dates against matched control periods, using legislative-hearing counts, arms-control and climate coverage, and donation or membership data for the advocacy coalitions.',
    'If efficacy is near zero, the coordination half of this reading collapses and what remains is theatrical maintenance of an atrophied instrument with no capturing seat; if efficacy is high, the coordination function is vindicated and the arrangement reads as genuine coordination with an asymmetric transfer.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(mobilization_efficacy, empirical, 'Whether the strategic setting actually mobilizes.').

omega_variable(
    credibility_externality_size,
    'Does the clock''s alarmism measurably degrade public trust in other expert risk claims, or does it operate in an isolated media niche?',
    'Survey experiments measuring trust in expert risk communication after exposure to clock announcements, with other scientific bodies as controls, plus longitudinal tracking of trust in the specific domains the clock covers.',
    'If the externality is small, the victim set shrinks toward the attentive public alone and extraction falls toward a coordination reading; if it is large, the case for a harsher classification at the cost-bearing seats strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(credibility_externality_size, empirical, 'Size of the epistemic-credibility externality.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(doomsday_clock_metric__performative_tool_reading, 1947, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(doom_tr_t1947, doomsday_clock_metric__performative_tool_reading, theater_ratio, 1947, 0.22).
narrative_ontology:measurement(doom_tr_t1953, doomsday_clock_metric__performative_tool_reading, theater_ratio, 1953, 0.3).
narrative_ontology:measurement(doom_tr_t1962, doomsday_clock_metric__performative_tool_reading, theater_ratio, 1962, 0.36).
narrative_ontology:measurement(doom_tr_t1991, doomsday_clock_metric__performative_tool_reading, theater_ratio, 1991, 0.28).
narrative_ontology:measurement(doom_tr_t2007, doomsday_clock_metric__performative_tool_reading, theater_ratio, 2007, 0.42).
narrative_ontology:measurement(doom_tr_t2020, doomsday_clock_metric__performative_tool_reading, theater_ratio, 2020, 0.5).
narrative_ontology:measurement(doom_tr_t2025, doomsday_clock_metric__performative_tool_reading, theater_ratio, 2025, 0.55).

% Extraction over time
narrative_ontology:measurement(doom_be_t1947, doomsday_clock_metric__performative_tool_reading, base_extractiveness, 1947, 0.18).
narrative_ontology:measurement(doom_be_t1953, doomsday_clock_metric__performative_tool_reading, base_extractiveness, 1953, 0.24).
narrative_ontology:measurement(doom_be_t1962, doomsday_clock_metric__performative_tool_reading, base_extractiveness, 1962, 0.3).
narrative_ontology:measurement(doom_be_t1991, doomsday_clock_metric__performative_tool_reading, base_extractiveness, 1991, 0.26).
narrative_ontology:measurement(doom_be_t2007, doomsday_clock_metric__performative_tool_reading, base_extractiveness, 2007, 0.34).
narrative_ontology:measurement(doom_be_t2020, doomsday_clock_metric__performative_tool_reading, base_extractiveness, 2020, 0.39).
narrative_ontology:measurement(doom_be_t2025, doomsday_clock_metric__performative_tool_reading, base_extractiveness, 2025, 0.42).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(doomsday_clock_metric__performative_tool_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(doomsday_clock_metric__performative_tool_reading, information_standard).
narrative_ontology:affects_constraint(doomsday_clock_metric__performative_tool_reading, doomsday_clock_metric__objective_index_reading).
narrative_ontology:affects_constraint(doomsday_clock_metric__performative_tool_reading, doomsday_clock_metric__hybrid_legitimacy_reading).

% DUAL FORMULATION NOTE:
% The doomsday_clock_metric kernel decomposes into three readings with different extraction values. The objective_index_reading treats the hand position as a measurement output (low extraction, authority grounded in expertise). The hybrid_legitimacy_reading treats it as an irreducible entanglement of measurement and normative judgment (moderate extraction). This performative_tool_reading treats it as a persuasion instrument tuned for mobilization (higher extraction, authority grounded in the institutional benefit of drift denial). They are not one constraint seen from three angles: their beneficiary and victim structures and their extraction values differ, so they are authored as separate stories and linked here.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(doomsday_clock_metric__performative_tool_reading, institutional, 0.3).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
