% ============================================================================
% CONSTRAINT STORY: monopoly_rulebook__social_scaffold_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_monopoly_rulebook__social_scaffold_reading, []).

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
 *   constraint_id: monopoly_rulebook__social_scaffold_reading
 *   human_readable: Socially-Played Monopoly Rulebook â House-Rules Overlay
 *   domain: game_theory/social_coordination/institutional_design
 *
 * SUMMARY:
 *   This is the social_scaffold_reading of the monopoly_rulebook kernel: one
 *   clean reading of a persisting commitment, not a description of the
 *   contest. The printed game is a fixed text with a harsh endgame (auctions
 *   accelerate concentration, rents compound, bankruptcy eliminates seats),
 *   and actual social play corrects it before and during play (Free Parking
 *   pot, no auctions, loans, passing-Go bonuses, a stopping time). This
 *   reading holds that the correction is what makes the text socially
 *   playable: it injects liquidity, slows elimination, and preserves
 *   coordination by preventing the endgame the text mandates. It is
 *   session-scoped support, justified by carrying the group through the
 *   evening rather than by a steady-state outcome. The sibling readings are
 *   other constraints linked through the kernel family:
 *   extraction_demo_reading reads the same text as a demonstration of
 *   concentration and elimination (its authored epsilon would be
 *   substantially higher, because the extraction is the point), and
 *   tournament_orthodoxy_reading reads the text as authoritative for
 *   competitive comparison (its authored epsilon would be substantially
 *   lower, because voluntary legitimate competition is not extraction). Each
 *   reading has its own stable epsilon; this one is moderate because the
 *   overlay coordinates genuinely, costs asymmetrically, and is easy to leave
 *   but socially costly to end. The interval is one three-hour evening in
 *   six-minute units (0-30).
 *
 * KEY AGENTS:
 *   - - rulebook_publisher: Beneficiary seat (institutional / arbitrage) â collects brand warmth without running the table
 *   - - house_rules_cabal: Agenda setter (organized / mobile) â negotiates and enforces the overlay
 *   - - casual_participants: Primary beneficiary (moderate / constrained) â receives liquidity and table time
 *   - - slow_elimination_losers: Primary payer (powerless / trapped) â absorbs prolonged play in a lost position
 *   - - rules_fidelity_players: Secondary payer (moderate / constrained) â outvoted text loyalists
 *   - - lapsed_competitive_players: Excluded seat (moderate / mobile) â want the text and no longer attend
 *   - - game_design_analyst: Analytical observer (analytical / analytical) â sees both the text and the table
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(monopoly_rulebook__social_scaffold_reading, 0.42).
domain_priors:suppression_score(monopoly_rulebook__social_scaffold_reading, 0.28).
domain_priors:theater_ratio(monopoly_rulebook__social_scaffold_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(monopoly_rulebook__social_scaffold_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(monopoly_rulebook__social_scaffold_reading, suppression_requirement, 0.28).
narrative_ontology:constraint_metric(monopoly_rulebook__social_scaffold_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(monopoly_rulebook__social_scaffold_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(monopoly_rulebook__social_scaffold_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(monopoly_rulebook__social_scaffold_reading, scaffold).
narrative_ontology:human_readable(monopoly_rulebook__social_scaffold_reading, "Socially-Played Monopoly Rulebook â House-Rules Overlay").
narrative_ontology:topic_domain(monopoly_rulebook__social_scaffold_reading, "game_theory/social_coordination/institutional_design").

domain_priors:requires_active_enforcement(monopoly_rulebook__social_scaffold_reading).
narrative_ontology:has_sunset_clause(monopoly_rulebook__social_scaffold_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(monopoly_rulebook__social_scaffold_reading, '56266086-2c90-4e41-92b8-b9c08996c147').
narrative_ontology:cs_kernel_codification('56266086-2c90-4e41-92b8-b9c08996c147', fixed_text).
narrative_ontology:cs_authority_grounding('56266086-2c90-4e41-92b8-b9c08996c147', practice).
narrative_ontology:cs_interpretation_layer_present('56266086-2c90-4e41-92b8-b9c08996c147').
narrative_ontology:cs_reading_relation('56266086-2c90-4e41-92b8-b9c08996c147', monopoly_rulebook__extraction_demo_reading, influences).
narrative_ontology:cs_reading_relation('56266086-2c90-4e41-92b8-b9c08996c147', monopoly_rulebook__tournament_orthodoxy_reading, coexists_with).
narrative_ontology:cs_axiom('56266086-2c90-4e41-92b8-b9c08996c147', foundational, text_requires_community_correction_for_social_play).
narrative_ontology:cs_axiom_status(text_requires_community_correction_for_social_play, holdable).
narrative_ontology:cs_axiom_grounding('56266086-2c90-4e41-92b8-b9c08996c147', text_requires_community_correction_for_social_play, empirically_contingent).
narrative_ontology:cs_axiom('56266086-2c90-4e41-92b8-b9c08996c147', secondary, session_scoped_override_preserves_text_authority).
narrative_ontology:cs_axiom_status(session_scoped_override_preserves_text_authority, holdable).
narrative_ontology:cs_axiom_grounding('56266086-2c90-4e41-92b8-b9c08996c147', session_scoped_override_preserves_text_authority, conventional).
narrative_ontology:cs_reference_frame('56266086-2c90-4e41-92b8-b9c08996c147', community_corrected_table_practice).
narrative_ontology:cs_drift_state('56266086-2c90-4e41-92b8-b9c08996c147', contemporary_digital_boardgame_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('56266086-2c90-4e41-92b8-b9c08996c147', '').
narrative_ontology:cs_kernel_id(monopoly_rulebook__social_scaffold_reading, monopoly_rulebook).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(monopoly_rulebook__social_scaffold_reading, rulebook_publisher).
narrative_ontology:constraint_beneficiary(monopoly_rulebook__social_scaffold_reading, casual_participants).
narrative_ontology:constraint_victim(monopoly_rulebook__social_scaffold_reading, slow_elimination_losers).
narrative_ontology:constraint_victim(monopoly_rulebook__social_scaffold_reading, rules_fidelity_players).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(monopoly_rulebook__social_scaffold_reading, house_rules_cabal).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the text and the brand. Publishes the canonical rules and sells the game worldwide; does not sit at the table, administer the evening, or bear its costs. The table cites its text at the start and then plays a corrected version, which keeps the game culturally alive and the brand warm. It collects that benefit in every market at once and can reissue, sanction, or ignore table practice at will.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__social_scaffold_reading, rulebook_publisher, beneficiary,
    institutional, generational, arbitrage, global).

% The regulars who convene the table and set the overlay before play: money in the middle for Free Parking, no auctions, loans to the broke, a passing-Go bonus, an agreed stopping time. They enforce it through table talk (reminders, ribbing, overruling the rules lawyer) and amend it mid-game. What they get is the evening they organized for: a full table that lasts. Leaving is easy on paper (play the text, or don't play) but they want this evening, so they stay and do the maintenance.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__social_scaffold_reading, house_rules_cabal, agenda_setter,
    organized, immediate, mobile, local).
narrative_ontology:stakeholder_secondary_role(monopoly_rulebook__social_scaffold_reading, house_rules_cabal, beneficiary).

% The less practiced players. The overlay hands them cash and delays their elimination: they keep a seat, keep rolling, stay in the conversation instead of watching from the side. They do not set the rules and could not defend a change to them. Leaving mid-evening means leaving the group's occasion, so they stay inside a property structure they rarely escape.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__social_scaffold_reading, casual_participants, beneficiary,
    moderate, immediate, constrained, local).

% The seat whose position has already collapsed (bad rolls, unlucky rent) and is kept alive by the redistribution. The extra cash does not touch the property ledger, so they play hours more in a losing seat, rolling and paying. Least power at the table, fewest exits: quitting forfeits the evening, staying absorbs its remainder. The rescue from elimination also prolongs what they are rescued into.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__social_scaffold_reading, slow_elimination_losers, payer,
    powerless, immediate, trapped, local).

% Knows the printed rules and wants them: auction unsold properties, resolve bankruptcy, let the game end. Argues the text, gets outvoted, then plays the corrected version while watching skill advantages get damped by liquidity. Exit is constrained: leaving costs more socially than enduring. Bears the evening without collecting much of what the evening is for.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__social_scaffold_reading, rules_fidelity_players, payer,
    moderate, immediate, constrained, local).

% Would want the tournament version and no longer comes. Their absence is structural: nobody at the table is left to argue for the text, so the overlay is never challenged and looks like consensus. They are mobile by definition (they left), and competitive play continues without them elsewhere.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__social_scaffold_reading, lapsed_competitive_players, excluded,
    moderate, biographical, mobile, regional).

% Studies the game as a designed system: reads the text, watches the table, compares published variants. Neither collects the evening's benefits nor pays its costs; sees the overlay as a case of players repairing a design. Moves analytically between the text's view and the table's view at will.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__social_scaffold_reading, game_design_analyst, observer,
    analytical, biographical, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(monopoly_rulebook__social_scaffold_reading, diffuse).
narrative_ontology:fixing_cost_class(monopoly_rulebook__social_scaffold_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps a multi-hour, elimination-driven board game playable as one shared social occasion: a common overlay settles expectations (no auctions, Free Parking pot, loans, a stopping time), injects liquidity, and slows the bankruptcy cascade so a mixed-skill group can stay at a single table for an evening.
% TRANSFER_FUNCTION: Moves cash and tempo from the property-concentrating core of the game toward whoever is behind, and moves everyone's time into the shared session. The Free Parking pot, player loans, and skipped auctions redistribute liquidity (not property) from leaders and lucky rent-collectors to lagging players; the publisher collects ongoing cultural attachment to the brand without running the table.
% ABSENT_VOICES: The printed design intent (auctions, bankruptcy resolution, a decisive endgame) is absent from the table, represented only by the outvoted rules-fidelity seat. Competitive players who wanted the text have stopped coming (lapsed_competitive_players). Future players who inherit the overlay as 'the rules' never encounter the alternative. The publisher's official position is not in the room either, though its text is cited ceremonially.
% DISAPPEARANCE_RATIONALE: Remove the overlay and the mandated endgame arrives faster: auctions concentrate property, rents compound, players go bankrupt, and the table empties. The group would end the evening early, switch games, or shift to a short competitive match. The social occasion as constituted depends on the correction, so the world at the table rearranges.
% FOUNDING_PROBLEM: The printed game is long and elimination-driven: once property concentrates, eliminated players have nothing to do while the remaining players grind rent cycles, and a mixed-skill group cannot stay together for an evening without intervention.
% FOUNDING_PROBLEM_CORROBORATION: The publisher attests it from outside the house-rules beneficiaries by publishing short-game variants, auction clarifications, and timed editions. Board-game design analysis and the lapsed competitive players attest the same problem from the opposite direction. Within the table, the seats kept alive in losing positions attest it most directly. No party claims the endgame problem is gone.
narrative_ontology:disappearance_verdict(monopoly_rulebook__social_scaffold_reading, world_rearranges).
narrative_ontology:founding_problem_status(monopoly_rulebook__social_scaffold_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(monopoly_rulebook__social_scaffold_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(monopoly_rulebook__social_scaffold_reading, 'none', 1).
narrative_ontology:epsilon_provenance(monopoly_rulebook__social_scaffold_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(monopoly_rulebook__social_scaffold_reading_tests).
:- end_tests(monopoly_rulebook__social_scaffold_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claim. Extractiveness is 0.42 at the end of the session: moderate, because the overlay's costs are real (hours of play, losing seats prolonged, competitive resolution damped) but there is no rent, no coercive transfer, and the redistribution is liquidity rather than property. Suppression is 0.28: the overlay is maintained by table talk, not coercion; nothing but social friction blocks playing the text. Theater is 0.45: the rulebook is cited ceremonially ('officially you'd auction') while practice runs on the overlay, and the ceremony grows as the evening goes on and nobody wants to invoke the text's endgame. Accessibility collapse is 0.38 and resistance 0.42: alternatives (play the text, switch games, leave) remain reachable, and the rules-fidelity seat and the losing seats actively resist. The measurement series share one grid (T = 0, 6, 12, 18, 24, 30 in six-minute units) so no metric's end-state is substituted into an earlier time. The claimed type comes from the reading's structural self-understanding: a session-scoped support with a declared stopping time, justified by carrying the group through the evening. The metrics do not certify it; the engine computes per seat.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute differently. From the cabal's seat the overlay is a coordination success: a full table, a long evening, no fights. From the slow-elimination loser's seat the same structure is enforced prolongation: kept rolling in a lost position with no exit but forfeiting. From the fidelity player's seat it is an unresolved game: skill advantage damped and the endgame indefinitely deferred. From the publisher's seat the text is ceremonially honored while being continuously overridden, and the brand is kept warm. The engine derives these differences from the declared power and exit options, not from the prose.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: casual_participants (liquidity, table time, constrained exit, so d well below 0.5) and rulebook_publisher (brand persistence, arbitrage exit, so d nearest the beneficiary end). Targets: slow_elimination_losers (pay time and position, trapped, so d near the full-target end) and rules_fidelity_players (pay competitive resolution, constrained, so d moderately high). The cabal sits between: it sets the rules but also performs the maintenance work and can leave. The excluded competitive players are absent rather than coordinated, so their exclusion is a fact about the table's consensus, not a cost the table bears.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two mislabels. Against pure coordination: the overlay is not costless for everyone, since the losing seat's time and the fidelity seat's competition are transferred into the shared evening, so the arrangement is not a simple rope. Against pure extraction: there is no coercive machinery, exit is real, the redistribution is real, and the arrangement sunsets each session; the payers are held not by force but by the social cost of leaving. The scaffold reading holds the middle: transitional support whose costs are asymmetric and whose benefits are shared. On the mandate question, the overlay's founding problem (the harsh endgame) is still live, so the overlay is not mandatrophic; the more suspect mandate is the publisher's claim that the text is authoritative while the same publisher sells short-game variants that concede the problem.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Which reading of the monopoly_rulebook kernel is structurally correct: the social scaffold reading (community correction sustains the occasion), the extraction demo reading (concentration and elimination are the necessary outcome), or the tournament orthodoxy reading (the text is authoritative and house rules are noise)?',
    'Compare epsilon across the three linked readings and test discriminating predictions: do groups abandon the overlay when a competitive frame is available; does the overlay change who wins or only how long losing takes; do players who learn the text stop playing socially?',
    'The readings differ in epsilon, beneficiary structure, and type. If the extraction reading is correct, this reading''s moderate extraction understates the text''s operation; if the orthodoxy reading is correct, the community correction is contamination rather than support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Which reading of the rulebook kernel is structurally correct.').

omega_variable(
    liquidity_redistribution_vs_prolongation,
    'Does the house-rules liquidity actually change who wins, or only how long losing takes?',
    'Track property ownership and final net worth across matched sessions with and without the overlay; if the same property-race winner emerges and only duration changes, the redistribution is nominal.',
    'If it only prolongs, the cost borne by slow-elimination losers is higher than the coordination account suggests and that seat''s directionality should approach full target; if it redistributes, the coordination function is confirmed and the seat sits nearer symmetric.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(liquidity_redistribution_vs_prolongation, empirical, 'Whether the liquidity injection redistributes outcomes or only prolongs play.').

omega_variable(
    scaffold_sunset_scope,
    'Is the sunset the session or the practice? Each game night ends, but the overlay is inherited across generations of players and taught as ''the rules''.',
    'Observe whether groups ever retire the overlay after a session, and whether new players learn it as the text or as a local correction.',
    'If there is no real sunset, the transitional justification weakens: the arrangement is a steady-state institution rather than a support, and the classification should move toward coordination-with-asymmetry rather than scaffold.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(scaffold_sunset_scope, conceptual, 'Whether the overlay''s sunset is real or notional.').

omega_variable(
    publisher_benefit_attribution,
    'Does the rulebook publisher benefit from the overlay, or is it harmed by the continuous override of its text?',
    'Compare brand engagement and sales where corrected social play dominates with contexts where standardized tournament play dominates; check whether the publisher''s own variants converge on the house rules.',
    'If the publisher is harmed rather than benefited, the beneficiary list is wrong and its directionality flips toward target; if benefited, the reading''s structural claim about the brand is confirmed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(publisher_benefit_attribution, empirical, 'Whether the publisher benefits from the community correction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(monopoly_rulebook__social_scaffold_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mono_tr_t0, monopoly_rulebook__social_scaffold_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(mono_tr_t6, monopoly_rulebook__social_scaffold_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement(mono_tr_t12, monopoly_rulebook__social_scaffold_reading, theater_ratio, 12, 0.33).
narrative_ontology:measurement(mono_tr_t18, monopoly_rulebook__social_scaffold_reading, theater_ratio, 18, 0.38).
narrative_ontology:measurement(mono_tr_t24, monopoly_rulebook__social_scaffold_reading, theater_ratio, 24, 0.42).
narrative_ontology:measurement(mono_tr_t30, monopoly_rulebook__social_scaffold_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(mono_be_t0, monopoly_rulebook__social_scaffold_reading, base_extractiveness, 0, 0.26).
narrative_ontology:measurement(mono_be_t6, monopoly_rulebook__social_scaffold_reading, base_extractiveness, 6, 0.3).
narrative_ontology:measurement(mono_be_t12, monopoly_rulebook__social_scaffold_reading, base_extractiveness, 12, 0.33).
narrative_ontology:measurement(mono_be_t18, monopoly_rulebook__social_scaffold_reading, base_extractiveness, 18, 0.36).
narrative_ontology:measurement(mono_be_t24, monopoly_rulebook__social_scaffold_reading, base_extractiveness, 24, 0.39).
narrative_ontology:measurement(mono_be_t30, monopoly_rulebook__social_scaffold_reading, base_extractiveness, 30, 0.42).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(monopoly_rulebook__social_scaffold_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(monopoly_rulebook__social_scaffold_reading, identity_coordination).
narrative_ontology:affects_constraint(monopoly_rulebook__social_scaffold_reading, monopoly_rulebook__extraction_demo_reading).
narrative_ontology:affects_constraint(monopoly_rulebook__social_scaffold_reading, monopoly_rulebook__tournament_orthodoxy_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the monopoly_rulebook kernel: three readings of one persisting commitment. This story (social_scaffold_reading) reads the socially-played text as session-scoped support whose community correction preserves coordination. extraction_demo_reading reads the same text as a demonstration of concentration and elimination; tournament_orthodoxy_reading reads the text as authoritative for competitive comparison. The family shares a kernel but not an epsilon: each reading authors its own extractiveness, beneficiary structure, and type. Linked, not merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
