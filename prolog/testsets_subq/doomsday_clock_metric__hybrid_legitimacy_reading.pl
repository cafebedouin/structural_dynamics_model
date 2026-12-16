% ============================================================================
% CONSTRAINT STORY: doomsday_clock_metric__hybrid_legitimacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_doomsday_clock_metric__hybrid_legitimacy_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: doomsday_clock_metric__hybrid_legitimacy_reading
 *   human_readable: Doomsday Clock Setting as Hybrid Scientific-Normative Judgment
 *   domain: science communication / normative epistemology / risk governance
 *
 * SUMMARY:
 *   The Doomsday Clock is a single number, expressed in minutes or seconds to
 *   midnight, set each year by the Bulletin of the Atomic Scientists' Science
 *   and Security Board and announced with a public statement. It compresses
 *   nuclear, climate, biological, and emerging-technology assessments into a
 *   symbol that media present as a scientific verdict and that the Bulletin
 *   uses as its flagship. This file is ONE reading of the
 *   doomsday_clock_metric kernel: the hybrid_legitimacy_reading holds that
 *   the clock's authority rests on an irreducible entanglement of scientific
 *   judgment and normative stakes, and that its legitimacy depends on keeping
 *   that entanglement rather than resolving it. The sibling readings are
 *   objective_index_reading (the clock tracks measurable risk through expert
 *   synthesis) and performative_tool_reading (the setting is strategically
 *   chosen to maximize policy impact). Per the epsilon-invariance principle
 *   each reading is a separate constraint with its own extractiveness; this
 *   story authors only the hybrid reading's structure and links to the
 *   siblings through the network section.
 *
 * KEY AGENTS:
 *   - science_and_security_board: Primary agenda setter (organized/constrained) â sets and defends the number
 *   - bulletin_of_atomic_scientists: Beneficiary and administrator (institutional/arbitrage) â converts the setting into reach, revenue, and authority
 *   - board_of_sponsors: Beneficiary (powerful/mobile) â lends prestige, collects association
 *   - media_outlets: Beneficiary (organized/arbitrage) â amplifies without auditing
 *   - general_public: Primary payer (powerless/constrained) â receives alarm without calibration or contest
 *   - existential_risk_researchers: Secondary payer (moderate/constrained) â supplies findings, bears credibility costs
 *   - future_generations: Excluded (powerless/trapped) â invoked by every setting, represented by none
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(doomsday_clock_metric__hybrid_legitimacy_reading, 0.55).
domain_priors:suppression_score(doomsday_clock_metric__hybrid_legitimacy_reading, 0.18).
domain_priors:theater_ratio(doomsday_clock_metric__hybrid_legitimacy_reading, 0.6).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(doomsday_clock_metric__hybrid_legitimacy_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(doomsday_clock_metric__hybrid_legitimacy_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(doomsday_clock_metric__hybrid_legitimacy_reading, theater_ratio, 0.6).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(doomsday_clock_metric__hybrid_legitimacy_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(doomsday_clock_metric__hybrid_legitimacy_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(doomsday_clock_metric__hybrid_legitimacy_reading, tangled_rope).
narrative_ontology:human_readable(doomsday_clock_metric__hybrid_legitimacy_reading, "Doomsday Clock Setting as Hybrid Scientific-Normative Judgment").
narrative_ontology:topic_domain(doomsday_clock_metric__hybrid_legitimacy_reading, "science communication / normative epistemology / risk governance").

domain_priors:requires_active_enforcement(doomsday_clock_metric__hybrid_legitimacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(doomsday_clock_metric__hybrid_legitimacy_reading, '6be72e2c-fb27-4715-a136-58068fa88b7e').
narrative_ontology:cs_kernel_codification('6be72e2c-fb27-4715-a136-58068fa88b7e', implicit).
narrative_ontology:cs_authority_grounding('6be72e2c-fb27-4715-a136-58068fa88b7e', practice).
narrative_ontology:cs_interpretation_layer_present('6be72e2c-fb27-4715-a136-58068fa88b7e').
narrative_ontology:cs_reading_relation('6be72e2c-fb27-4715-a136-58068fa88b7e', doomsday_clock_metric__objective_index_reading, influences).
narrative_ontology:cs_reading_relation('6be72e2c-fb27-4715-a136-58068fa88b7e', doomsday_clock_metric__performative_tool_reading, coexists_with).
narrative_ontology:cs_axiom('6be72e2c-fb27-4715-a136-58068fa88b7e', foundational, legitimacy_through_acknowledged_hybridity).
narrative_ontology:cs_axiom_status(legitimacy_through_acknowledged_hybridity, holdable).
narrative_ontology:cs_axiom_grounding('6be72e2c-fb27-4715-a136-58068fa88b7e', legitimacy_through_acknowledged_hybridity, conventional).
narrative_ontology:cs_axiom('6be72e2c-fb27-4715-a136-58068fa88b7e', secondary, pseudo_objectivity_undermines_accountability).
narrative_ontology:cs_axiom_status(pseudo_objectivity_undermines_accountability, holdable).
narrative_ontology:cs_axiom_grounding('6be72e2c-fb27-4715-a136-58068fa88b7e', pseudo_objectivity_undermines_accountability, deontological).
narrative_ontology:cs_reference_frame('6be72e2c-fb27-4715-a136-58068fa88b7e', open_hybrid_judgment).
narrative_ontology:cs_drift_state('6be72e2c-fb27-4715-a136-58068fa88b7e', contemporary_quantification_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('6be72e2c-fb27-4715-a136-58068fa88b7e', '').
narrative_ontology:cs_kernel_id(doomsday_clock_metric__hybrid_legitimacy_reading, doomsday_clock_metric).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(doomsday_clock_metric__hybrid_legitimacy_reading, bulletin_of_atomic_scientists).
narrative_ontology:constraint_beneficiary(doomsday_clock_metric__hybrid_legitimacy_reading, board_of_sponsors).
narrative_ontology:constraint_beneficiary(doomsday_clock_metric__hybrid_legitimacy_reading, media_outlets).
narrative_ontology:constraint_victim(doomsday_clock_metric__hybrid_legitimacy_reading, general_public).
narrative_ontology:constraint_victim(doomsday_clock_metric__hybrid_legitimacy_reading, existential_risk_researchers).
narrative_ontology:constraint_vindicates(doomsday_clock_metric__hybrid_legitimacy_reading, irreducibility_of_normative_judgment_in_risk_assessment).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Convenes each year to weigh nuclear, climate, biological, and emerging-technology assessments and to decide how close the clock should sit to midnight. Its members are appointed through the Bulletin's own process, not elected by any constituency, and it defends the setting in a public statement. It carries the criticism for the number but does not receive the media revenue or donations the number generates. Leaving means resigning from the board; the setting itself cannot be handed to an outside auditor.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__hybrid_legitimacy_reading, science_and_security_board, agenda_setter,
    organized, generational, constrained, global).

% Owns and runs the clock. Turns the annual setting into magazine content, press events, donor appeals, and educational programming, and its institutional standing is closely tied to the clock's visibility. It could reform, pause, or retire the clock, but its own relevance would shrink with it. Leaving the arrangement would mean giving up its flagship.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__hybrid_legitimacy_reading, bulletin_of_atomic_scientists, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(doomsday_clock_metric__hybrid_legitimacy_reading, bulletin_of_atomic_scientists, agenda_setter).

% Eminent scientists and Nobel laureates who lend their names to the Bulletin and the clock. They do not set the number, but their prestige is bundled into its authority and is reinforced by the association. They can withdraw their names at little cost and rarely face the criticism aimed at particular settings.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__hybrid_legitimacy_reading, board_of_sponsors, beneficiary,
    powerful, generational, mobile, global).

% Take the annual setting as a ready-made story: a dramatic number, a press release, and a familiar image. They present it as a scientific verdict and seldom ask how the number was derived. They gain recurring attention at low cost and can drop the story whenever it stops drawing readers.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__hybrid_legitimacy_reading, media_outlets, beneficiary,
    organized, immediate, arbitrage, global).

% Meets the clock as a headline and a number. Has no vote on the setting, no access to the deliberations, and no way to tell how much of the number is empirical assessment and how much is moral judgment. Carries the alarm and the anxiety it produces; can ignore or discount the clock, but cannot contest it. Leaving looks like turning away from the news, not like escaping the risk.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__hybrid_legitimacy_reading, general_public, payer,
    powerless, generational, constrained, global).

% Study the risks the clock summarizes, and their findings feed the board's judgment without giving them any authority over the number. When the clock is treated as an index, their credibility is spent defending or correcting it. They can distance themselves from the clock, but the public's conflation of their work with its number follows them.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__hybrid_legitimacy_reading, existential_risk_researchers, payer,
    moderate, biographical, constrained, global).

% Bear the consequences of the risks being scored but have no seat at any table, including the clock's. Their interests are invoked by every setting and represented by none. There is no exit available to them.
narrative_ontology:constraint_stakeholder(doomsday_clock_metric__hybrid_legitimacy_reading, future_generations, excluded,
    powerless, civilizational, trapped, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(doomsday_clock_metric__hybrid_legitimacy_reading, bulletin_of_atomic_scientists).
narrative_ontology:fixing_cost_class(doomsday_clock_metric__hybrid_legitimacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates a shared, cross-audience focal point that translates diffuse existential-risk research into a single salient symbol, coordinating public attention, media coverage, and policy urgency around long-horizon threats that otherwise have no common metric or constituency.
% TRANSFER_FUNCTION: Moves attention, moral urgency, and institutional prestige: the public supplies attention and alarm, the research community supplies findings and credibility, and the Bulletin converts both into media reach, donor support, and agenda-setting authority, while the board converts them into a normative verdict.
% ABSENT_VOICES: Future generations, who bear the actual consequences of the risks being scored, have no seat in the setting. Quantitative risk analysts who dispute the number's derivation are outside the closed process. The public subject to the alarm has no mechanism to contest or audit the setting. The excluded seats are where the strongest objection would come from.
% DISAPPEARANCE_RATIONALE: If the clock vanished overnight, the Bulletin would lose its flagship and its main media entry point, media coverage would redistribute to other risk indices and advocacy symbols, and the research community would lose a widely recognized (if contested) reference point. The underlying risks would not change, but the arrangements built around the number would reorganize quickly.
% FOUNDING_PROBLEM: In 1947 the atomic scientists' community needed to communicate the proximity of nuclear catastrophe to a broad public without a technical vocabulary; the clock translated expert concern into an instantly legible image.
% FOUNDING_PROBLEM_CORROBORATION: The Bulletin's board attests that the founding problem is still live and now broader. Science historians and risk-communication scholars outside the Bulletin document the 1947 founding and the post-Cold-War expansion of scope, and some argue the clock's function has shifted from nuclear education to media ritual and institutional brand maintenance. No party outside the Bulletin can corroborate the current settings, because the deliberation record and the weighting of the components are not published.
narrative_ontology:disappearance_verdict(doomsday_clock_metric__hybrid_legitimacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(doomsday_clock_metric__hybrid_legitimacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(doomsday_clock_metric__hybrid_legitimacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(doomsday_clock_metric__hybrid_legitimacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(doomsday_clock_metric__hybrid_legitimacy_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(doomsday_clock_metric__hybrid_legitimacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(doomsday_clock_metric__hybrid_legitimacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(doomsday_clock_metric__hybrid_legitimacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.55: the clock does real coordinating work, but the same act of setting also concentrates authority in a self-appointed board and converts public alarm into institutional reach, so the coordination and the capture cannot be separated. Suppression is low (0.18) because nothing is coerced and exits are open; the constraint governs by deference, not force. Theater is high (0.60) because the annual ritual, the second-level precision, and the press cycle carry more of the clock's operation than the unpublished derivation does. Accessibility collapse is low (0.30): many rival risk indices and symbols are available. Resistance is moderate (0.35), mostly from risk researchers and from critics who want either a real index or an honest advocacy tool. The claimed type is tangled_rope because the hybrid reading's whole point is that the coordinating and the extractive functions are one mechanism; the metrics are authored independently of that claim and are not tuned to it.
 *
 * PERSPECTIVAL GAP:
 *   From the board's seat the clock is a demanding public service; from the Bulletin's seat it is a mission and a brand; from the public's seat it is an unaccountable alarm; from the researchers' seat it is a distorting compression of their work; from the media's seat it is a reliable story. These are not disagreements about facts alone: the same structure looks like coordination from inside the setting room and like authority without accountability from outside it.
 *
 * DIRECTIONALITY LOGIC:
 *   The Bulletin, the sponsors, and the media sit toward the beneficiary end: they collect attention, prestige, and revenue, and they can change or abandon the arrangement. The board is an agenda setter with mixed position: it wields the authority but bears the criticism and captures little of the gain. The public and the researchers sit toward the target end: they bear the alarm and the epistemic costs and have constrained exit. Future generations are the full-target seat with no exit at all. The engine derives directionality from these declarations and exit options; the board's mixed position is the main place where the derivation is thinner than the situation.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two errors. Reading the clock as a pure rope would be right about the absence of coercion and wrong about the accountability void: the board's authority is real and unaccountable. Reading it as a pure snare would be right about the concentration of authority and wrong about the genuine coordination the symbol performs: the public does get a shared reference point that no single advocacy group provides. Tangled rope holds both, and the hybrid reading is precisely the claim that resolving the ambiguity in either direction would misdescribe it. The R5 interview is authored as contested: if the founding problem is dead while arrangements still depend on the clock, the mismatch consumer sees a capture signal, and that is the correct place for the question to be decided rather than in the author's self-report.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_hybrid_legitimacy,
    'Is the Doomsday Clock''s authority located in the irreducible entanglement of scientific assessment and normative judgment (this reading), in a measurable risk index (objective_index_reading), or in strategic impact maximization (performative_tool_reading)?',
    'Compare the three readings'' structural predictions against the setting record: whether settings are predictable from published empirical indicators (objective index), whether settings track policy windows and media cycles (performative), or whether neither explains the settings without the other and the ambiguity itself is load-bearing (hybrid).',
    'If the objective-index reading holds, the clock is a coordination standard with low extraction; if the performative reading holds, it is an advocacy instrument with a thin scientific cover; if the hybrid reading holds, it is a tangled structure whose coordination and extraction are the same mechanism.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_location_hybrid_legitimacy, conceptual, 'Which reading of the clock''s authority the structural evidence supports.').

omega_variable(
    beneficiary_or_steward,
    'Does the Bulletin capture the clock''s authority as a beneficiary, or does it bear costs as a public-interest steward of a coordination good?',
    'Financial and organizational analysis of the Bulletin: revenue attributable to the clock, board composition and self-selection, and whether the setting process is accountable to any external body.',
    'If the Bulletin captures rents, the constraint is a tangled rope with a real extraction layer; if it is a steward, the constraint is closer to a rope with diffuse accountability costs.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_or_steward, empirical, 'Whether the Bulletin is a rent-capturing beneficiary or a cost-bearing steward.').

omega_variable(
    ambiguity_as_legitimacy_source,
    'Is the deliberate ambiguity between measurement and advocacy the source of the clock''s legitimacy, or a defect that erodes it as audiences demand calibration?',
    'Audience-response and legitimacy studies: does trust in the clock rise or fall when its methodology is disclosed and its normative weighting made explicit?',
    'If ambiguity is the legitimacy source, resolving it would destroy the constraint (prohibitive fixing cost); if it is a defect, disclosure would strengthen it (cheap fixing cost).',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ambiguity_as_legitimacy_source, preference, 'Whether resolving the hybrid ambiguity would strengthen or dissolve the clock''s authority.').

omega_variable(
    deference_vs_normative_pressure,
    'Is the public''s deference to the clock voluntary epistemic trust, or normative pressure exercised without an exit?',
    'Survey and interview evidence on whether audiences treat the number as information they can evaluate or as a moral verdict they cannot contest; compare with the availability of rival risk communication.',
    'If it is normative pressure, the measured suppression is understated and the constraint sits closer to the extractive end; if it is voluntary trust, the coordination side dominates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(deference_vs_normative_pressure, empirical, 'Whether the clock governs by trust or by unanswerable normative pressure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(doomsday_clock_metric__hybrid_legitimacy_reading, 1947, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(doom_tr_t1947, doomsday_clock_metric__hybrid_legitimacy_reading, theater_ratio, 1947, 0.22).
narrative_ontology:measurement(doom_tr_t1953, doomsday_clock_metric__hybrid_legitimacy_reading, theater_ratio, 1953, 0.28).
narrative_ontology:measurement(doom_tr_t1963, doomsday_clock_metric__hybrid_legitimacy_reading, theater_ratio, 1963, 0.3).
narrative_ontology:measurement(doom_tr_t1991, doomsday_clock_metric__hybrid_legitimacy_reading, theater_ratio, 1991, 0.34).
narrative_ontology:measurement(doom_tr_t2002, doomsday_clock_metric__hybrid_legitimacy_reading, theater_ratio, 2002, 0.42).
narrative_ontology:measurement(doom_tr_t2018, doomsday_clock_metric__hybrid_legitimacy_reading, theater_ratio, 2018, 0.54).
narrative_ontology:measurement(doom_tr_t2023, doomsday_clock_metric__hybrid_legitimacy_reading, theater_ratio, 2023, 0.58).
narrative_ontology:measurement(doom_tr_t2025, doomsday_clock_metric__hybrid_legitimacy_reading, theater_ratio, 2025, 0.6).

% Extraction over time
narrative_ontology:measurement(doom_be_t1947, doomsday_clock_metric__hybrid_legitimacy_reading, base_extractiveness, 1947, 0.2).
narrative_ontology:measurement(doom_be_t1953, doomsday_clock_metric__hybrid_legitimacy_reading, base_extractiveness, 1953, 0.32).
narrative_ontology:measurement(doom_be_t1963, doomsday_clock_metric__hybrid_legitimacy_reading, base_extractiveness, 1963, 0.3).
narrative_ontology:measurement(doom_be_t1991, doomsday_clock_metric__hybrid_legitimacy_reading, base_extractiveness, 1991, 0.24).
narrative_ontology:measurement(doom_be_t2002, doomsday_clock_metric__hybrid_legitimacy_reading, base_extractiveness, 2002, 0.38).
narrative_ontology:measurement(doom_be_t2018, doomsday_clock_metric__hybrid_legitimacy_reading, base_extractiveness, 2018, 0.48).
narrative_ontology:measurement(doom_be_t2023, doomsday_clock_metric__hybrid_legitimacy_reading, base_extractiveness, 2023, 0.53).
narrative_ontology:measurement(doom_be_t2025, doomsday_clock_metric__hybrid_legitimacy_reading, base_extractiveness, 2025, 0.55).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(doomsday_clock_metric__hybrid_legitimacy_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(doomsday_clock_metric__hybrid_legitimacy_reading, information_standard).
narrative_ontology:affects_constraint(doomsday_clock_metric__hybrid_legitimacy_reading, doomsday_clock_metric__objective_index_reading).
narrative_ontology:affects_constraint(doomsday_clock_metric__hybrid_legitimacy_reading, doomsday_clock_metric__performative_tool_reading).

% DUAL FORMULATION NOTE:
% The doomsday_clock_metric kernel decomposes into three readings of one persisting commitment: the clock's authority. objective_index_reading reads it as measurement, performative_tool_reading as strategic advocacy, and this hybrid_legitimacy_reading as irreducible entanglement whose legitimacy depends on not resolving the first two. The readings share a referent but differ in extractiveness: the objective index reading authors low extraction (a coordination standard), the performative reading authors higher extraction (an advocacy instrument), and this reading authors moderate extraction (coordination and authority capture through one structure).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
