% ============================================================================
% CONSTRAINT STORY: monopoly_rulebook__extraction_demo_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_monopoly_rulebook__extraction_demo_reading, []).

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
 *   constraint_id: monopoly_rulebook__extraction_demo_reading
 *   human_readable: Monopoly Rulebook as Extraction Demonstration
 *   domain: game theory / social coordination / institutional design
 *
 * SUMMARY:
 *   The Monopoly rulebook read as an extraction demonstration: the rules form
 *   a closed engine in which rent paid on a landed space is unrequited
 *   transfer to a title holder, unimproved properties appreciate through
 *   color-group consolidation, and no redistribution mechanism exists to
 *   reverse an accumulated position. On this reading elimination is not an
 *   accident of bad dice but the terminal state the rules are built to reach:
 *   one surviving landlord holding the board's rent-generating capacity. This
 *   is one reading of the monopoly_rulebook kernel, generated as its own
 *   eps-invariant constraint. The social-scaffold reading (house rules as
 *   needed correction) and the tournament-orthodoxy reading (the text as
 *   legitimate competitive authority) are siblings, not contents of this
 *   story. The claim and the metrics are authored independently: the claim is
 *   mountain, because the reading presents the concentration as an inevitable
 *   structural dynamic, while the metrics describe a substantially
 *   extractive, moderately resisted arrangement with identifiable
 *   beneficiaries -- exactly the false-summit signature the engine's
 *   evaluation path exists to catch.
 *
 * KEY AGENTS:
 *   - winning_landlord: Primary beneficiary (powerful/mobile) -- collects the consolidated rent stream
 *   - game_publisher: Institutional text authority and franchise beneficiary (institutional/arbitrage)
 *   - eliminated_players: Primary target (powerless/trapped) -- bankrupted out of the match
 *   - property_poor_players: Secondary target (powerless/constrained) -- drained without consolidating
 *   - table_banker: Enforcement seat (moderate/constrained) -- administers the bank and polices the rules
 *   - house_rules_players: Excluded voices (moderate/mobile) -- corrections marked unofficial
 *   - board_game_historians: Analytical observer (analytical/analytical) -- archive evidence on the game's lineage
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(monopoly_rulebook__extraction_demo_reading, 0.64).
domain_priors:suppression_score(monopoly_rulebook__extraction_demo_reading, 0.5).
domain_priors:theater_ratio(monopoly_rulebook__extraction_demo_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(monopoly_rulebook__extraction_demo_reading, extractiveness, 0.64).
narrative_ontology:constraint_metric(monopoly_rulebook__extraction_demo_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(monopoly_rulebook__extraction_demo_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(monopoly_rulebook__extraction_demo_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(monopoly_rulebook__extraction_demo_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(monopoly_rulebook__extraction_demo_reading, mountain).
narrative_ontology:human_readable(monopoly_rulebook__extraction_demo_reading, "Monopoly Rulebook as Extraction Demonstration").
narrative_ontology:topic_domain(monopoly_rulebook__extraction_demo_reading, "game theory / social coordination / institutional design").

domain_priors:requires_active_enforcement(monopoly_rulebook__extraction_demo_reading).
domain_priors:emerges_naturally(monopoly_rulebook__extraction_demo_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(monopoly_rulebook__extraction_demo_reading, '8c114a81-7410-44b9-a872-4e232568bed4').
narrative_ontology:cs_kernel_codification('8c114a81-7410-44b9-a872-4e232568bed4', fixed_text).
narrative_ontology:cs_authority_grounding('8c114a81-7410-44b9-a872-4e232568bed4', extraction).
narrative_ontology:cs_interpretation_layer_present('8c114a81-7410-44b9-a872-4e232568bed4').
narrative_ontology:cs_reading_relation('8c114a81-7410-44b9-a872-4e232568bed4', monopoly_rulebook__social_scaffold_reading, coexists_with).
narrative_ontology:cs_reading_relation('8c114a81-7410-44b9-a872-4e232568bed4', monopoly_rulebook__tournament_orthodoxy_reading, influences).
narrative_ontology:cs_axiom('8c114a81-7410-44b9-a872-4e232568bed4', foundational, rent_extraction_converges_to_monopoly).
narrative_ontology:cs_axiom_status(rent_extraction_converges_to_monopoly, holdable).
narrative_ontology:cs_axiom_grounding('8c114a81-7410-44b9-a872-4e232568bed4', rent_extraction_converges_to_monopoly, empirically_contingent).
narrative_ontology:cs_axiom('8c114a81-7410-44b9-a872-4e232568bed4', secondary, elimination_is_the_lesson_not_a_defect).
narrative_ontology:cs_axiom_status(elimination_is_the_lesson_not_a_defect, holdable).
narrative_ontology:cs_axiom_grounding('8c114a81-7410-44b9-a872-4e232568bed4', elimination_is_the_lesson_not_a_defect, instrumental).
narrative_ontology:cs_reference_frame('8c114a81-7410-44b9-a872-4e232568bed4', rent_extraction_demonstration).
narrative_ontology:cs_drift_state('8c114a81-7410-44b9-a872-4e232568bed4', contemporary_competitive_family_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('8c114a81-7410-44b9-a872-4e232568bed4', '').
narrative_ontology:cs_kernel_id(monopoly_rulebook__extraction_demo_reading, monopoly_rulebook).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(monopoly_rulebook__extraction_demo_reading, winning_landlord).
narrative_ontology:constraint_beneficiary(monopoly_rulebook__extraction_demo_reading, game_publisher).
narrative_ontology:constraint_victim(monopoly_rulebook__extraction_demo_reading, eliminated_players).
narrative_ontology:constraint_victim(monopoly_rulebook__extraction_demo_reading, property_poor_players).
narrative_ontology:constraint_vindicates(monopoly_rulebook__extraction_demo_reading, rent_concentration_thesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds and licenses the official text: prints the rulebook, sets the branding, and decides what counts as the authorized game. Collects the franchise's revenue without sitting at any table. It could revise the rules tomorrow and mostly does not, because the property-trading formula is the product; its stake in any single match is zero and its stake in the text staying fixed is large.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__extraction_demo_reading, game_publisher, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(monopoly_rulebook__extraction_demo_reading, game_publisher, beneficiary).

% A player drafted into administering the bank: issues starting capital, collects and pays rent, runs auctions, and polices whether payments and trades follow the text. Does not share in the rent flow, but is the seat that makes the rules binding at the table. The role can be challenged or rotated, yet someone must hold it or play stops.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__extraction_demo_reading, table_banker, agenda_setter,
    moderate, immediate, constrained, local).

% The player who has consolidated a color group or the high-rent spaces and now receives payment on nearly every circuit of the board. Rent received buys more titles, which raises future rent; the position compounds and needs no further defense. They can bank the win and leave, and the rules give them no reason to.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__extraction_demo_reading, winning_landlord, beneficiary,
    powerful, immediate, mobile, local).

% Players holding a scatter of ungrouped titles who pay more rent than they collect. Their only recourse is trading, and the player with the consolidated position has the most to offer and the least need to. Not bankrupt yet, but being drained: every circuit of the board narrows what they can do.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__extraction_demo_reading, property_poor_players, payer,
    powerless, immediate, constrained, local).

% Bankrupted players: titles and cash go to a creditor or the bank and they are out of the match. No re-entry, no loan, no reset is in the rules. They can leave the table, but inside the game there is nothing to return to, and play continues without them.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__extraction_demo_reading, eliminated_players, payer,
    powerless, immediate, trapped, local).

% Play variants that add liquidity or slow elimination: payouts on Free Parking, a salary for passing Go, skipped auctions, no rent in jail. Their corrections are marked unofficial and are not what ranked play uses. They would argue the official endgame is decided long before it ends; the official text does not answer them, it simply does not include them.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__extraction_demo_reading, house_rules_players, excluded,
    moderate, immediate, mobile, local).

% Document the lineage: Magie's 1904 patent, the Landlord's Game's two rule sets, the Quaker variant, the sale to Parker Brothers. They sit at no table and share in no rent; their evidence is the archive, and it is the main corroboration for the founding problem that lies outside the publisher's own account.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__extraction_demo_reading, board_game_historians, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(monopoly_rulebook__extraction_demo_reading, winning_landlord).
narrative_ontology:fixing_cost_class(monopoly_rulebook__extraction_demo_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies one authoritative rule set: a shared board, turn order, bank, property ledger, and resolution procedure, so that a group can play a competitive trading game without renegotiating terms on every move. It also supplies a cultural standard that makes matches comparable across tables, ages, and tournaments.
% TRANSFER_FUNCTION: Moves cash and property titles upward through the rent ladder: the bank issues starting capital, rent moves it from whoever lands to whoever owns the space, and trading consolidates color groups until one seat holds the board's rent-generating capacity while the others hold assets that only pay out. The terminal transfer is the bankrupted player's estate into a creditor's hands.
% ABSENT_VOICES: Bankrupted players who have left the table, house-rule players whose redistribution variants are marked unofficial, and historians who note the game's anti-rent origin. They would object that the endgame is locked in well before the last roll, that the skill narrative covers a position-driven outcome, and that elimination is a design choice rather than a discovered economic law.
% DISAPPEARANCE_RATIONALE: The specific culture around this text -- the branded board, ranked play, the family ritual, the publisher's franchise -- would rearrange into some other property-trading game within a generation. But the concentration dynamic would re-instantiate in whatever replaced it, which is exactly what this reading asserts: the rulebook is replaceable, the rent dynamic is not. The parties disagree about which of these is the real disappearance.
% FOUNDING_PROBLEM: To make the consequences of land rent visible: Elizabeth Magie's Landlord's Game (patented 1904) was built to demonstrate that rent collection concentrates ownership until everyone but the landlord is dispossessed. The commercially published rulebook inherited the mechanics while dropping the anti-monopoly rule set that made the demonstration symmetric.
% FOUNDING_PROBLEM_CORROBORATION: The publisher attests the game as a family competition and a skill contest. Outside that beneficiary set, board-game historians and the surviving 1904 patent and Landlord's Game variants attest the anti-rent pedagogical origin, and independent analysis of the endgame attests the concentration dynamic. Whether the demonstration still teaches or now celebrates its winner is disputed by parties who are not the publisher.
narrative_ontology:disappearance_verdict(monopoly_rulebook__extraction_demo_reading, contested).
narrative_ontology:founding_problem_status(monopoly_rulebook__extraction_demo_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(monopoly_rulebook__extraction_demo_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(monopoly_rulebook__extraction_demo_reading, 'none', 1).
narrative_ontology:epsilon_provenance(monopoly_rulebook__extraction_demo_reading, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(monopoly_rulebook__extraction_demo_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(monopoly_rulebook__extraction_demo_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(monopoly_rulebook__extraction_demo_reading, ExtMetricName, E),
    domain_priors:suppression_score(monopoly_rulebook__extraction_demo_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(monopoly_rulebook__extraction_demo_reading),
    narrative_ontology:constraint_metric(monopoly_rulebook__extraction_demo_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(monopoly_rulebook__extraction_demo_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(monopoly_rulebook__extraction_demo_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from what the rulebook does, not from the claim. Extractiveness is 0.64 because rent is unrequited transfer and the endgame concentrates the board's rent-generating capacity in one seat. Suppression is 0.50 because the rules bind absolutely inside the match while nothing binds a player to the match. Theater ratio is 0.50 because strategic framing is real early and mostly ceremony once a color group is consolidated. Accessibility collapse is 0.45 because other games and house variants stay available even though in-match alternatives collapse. Resistance is 0.40 because house-ruling, quitting, and critique are live. The claim is mountain: the reading asserts that concentration is inevitable and elimination structurally necessary. That claim and these metrics are deliberately independent facts. The declared beneficiaries (winning_landlord, game_publisher) are what route the story through false-summit evaluation, where the engine decides whether 'inevitable' names a natural law or a rulebook choice. The temporal series share one grid (0, 15, 30, 45, 60, 75, 90 minutes) so every metric is authored at every point: extractiveness climbs from 0.12 at the opening to 0.64 by the endgame as rents compound, and theater ratio rises from 0.15 to 0.50 as the strategic narrative outlives the contest.
 *
 * PERSPECTIVAL GAP:
 *   The same text reads differently by seat. The winning landlord experiences a well-coordinated contest that rewards position. The bankrupted player experiences an absorbing end state with no re-entry. The publisher experiences a durable cultural standard it did not have to defend at any table. The house-ruler experiences an endgame the official rules will not repair. The engine computes these per-seat classifications from power and exit; nothing here is authored as a per-seat type, and the claim does not adjudicate between the seats.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where value flows toward a seat: winning_landlord collects the rent stream, game_publisher collects the franchise. Victims are declared where value flows away: eliminated_players lose their assets and their seat, property_poor_players are drained without ever consolidating. table_banker administers without collecting, house_rules_players sit outside the official conversation, historians are analytical. The derivation gives the winner and the publisher low d and the victims high d; no override is needed because the declarations already match the structural relationship.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was anti-rent pedagogy: the Landlord's Game was built to show that rent concentrates ownership. The mechanism survives intact while its valence inverted, since the demonstration now reads as a celebration of the winner. Classifying the text as pure extraction would miss the genuine coordination it supplies (a playable, comparable contest). Classifying it as pure coordination would miss that elimination is the designed terminal state. The structural data carry both: coordination function stated, beneficiaries and victims named, enforcement located at the table. The genealogy mismatch is not asserted: founding_problem_status is contested rather than dead, because whether the demonstration still teaches is precisely what the pedagogical_valence omega leaves open.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_law_or_constructed_rulebook,
    'Is the wealth concentration a structural feature of exchange under rent, or an artifact of this rulebook''s specific design choices: no redistribution, uncapped rent escalation, winner takes all?',
    'Compare variants that keep the property mechanics but alter the redistributive rules (Magie''s anti-monopoly rule set, house rules with a salary on Go, tournament rule sets) and simulate whether concentration still converges to a single holder.',
    'If concentration persists across variants, the mountain claim is supported. If it depends on the chosen parameters, the constraint is a constructed arrangement and ''inevitability'' is a design claim rather than a discovered law.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_law_or_constructed_rulebook, empirical, 'Natural-law versus constructed-rulebook ambiguity in the concentration dynamic.').

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the monopoly_rulebook kernel; where exactly do the sibling readings disagree with it?',
    'Structural comparison against monopoly_rulebook__social_scaffold_reading (house rules as required correction) and monopoly_rulebook__tournament_orthodoxy_reading (the text as immutable competitive authority): the readings differ on whether elimination is necessary, where authority sits, and whether skill or rent position governs the endgame.',
    'If the disagreement is only normative, the siblings are observer-axis variants of one constraint. If they assign different structural roles to elimination and to text authority, they are genuinely distinct constraints and the family decomposition is correct.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the disagreement within the monopoly_rulebook kernel.').

omega_variable(
    skill_vs_position,
    'How much of a match''s outcome is attributable to trading skill versus dice and initial property position?',
    'Tournament records, Monte Carlo simulation of the official rules under fixed strategies, and analysis of actual trading behavior.',
    'If position dominates, the meritocratic claim is cover and the structural-necessity reading strengthens. If skill dominates, this reading describes only the tail of matches rather than their shape.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(skill_vs_position, empirical, 'Whether outcomes are skill-determined or position-determined.').

omega_variable(
    pedagogical_valence,
    'Does the demonstration teach the critique of monopoly or the celebration of the winner?',
    'Measure player attitudes before and after play, and examine the game''s cultural framing, in which the winner is celebrated and the bankrupted player is simply out.',
    'Determines whether the founding problem is live (the demonstration still teaches) or dead-but-persisting (the critique inverted into celebration), and therefore whether the genealogy mismatch flag should fire.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(pedagogical_valence, preference, 'Whether the pedagogy critiques or celebrates the demonstrated concentration.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(monopoly_rulebook__extraction_demo_reading, 0, 90).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mono_tr_t0, monopoly_rulebook__extraction_demo_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(mono_tr_t15, monopoly_rulebook__extraction_demo_reading, theater_ratio, 15, 0.22).
narrative_ontology:measurement(mono_tr_t30, monopoly_rulebook__extraction_demo_reading, theater_ratio, 30, 0.3).
narrative_ontology:measurement(mono_tr_t45, monopoly_rulebook__extraction_demo_reading, theater_ratio, 45, 0.38).
narrative_ontology:measurement(mono_tr_t60, monopoly_rulebook__extraction_demo_reading, theater_ratio, 60, 0.44).
narrative_ontology:measurement(mono_tr_t75, monopoly_rulebook__extraction_demo_reading, theater_ratio, 75, 0.48).
narrative_ontology:measurement(mono_tr_t90, monopoly_rulebook__extraction_demo_reading, theater_ratio, 90, 0.5).

% Extraction over time
narrative_ontology:measurement(mono_be_t0, monopoly_rulebook__extraction_demo_reading, base_extractiveness, 0, 0.12).
narrative_ontology:measurement(mono_be_t15, monopoly_rulebook__extraction_demo_reading, base_extractiveness, 15, 0.22).
narrative_ontology:measurement(mono_be_t30, monopoly_rulebook__extraction_demo_reading, base_extractiveness, 30, 0.33).
narrative_ontology:measurement(mono_be_t45, monopoly_rulebook__extraction_demo_reading, base_extractiveness, 45, 0.45).
narrative_ontology:measurement(mono_be_t60, monopoly_rulebook__extraction_demo_reading, base_extractiveness, 60, 0.54).
narrative_ontology:measurement(mono_be_t75, monopoly_rulebook__extraction_demo_reading, base_extractiveness, 75, 0.6).
narrative_ontology:measurement(mono_be_t90, monopoly_rulebook__extraction_demo_reading, base_extractiveness, 90, 0.64).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(monopoly_rulebook__extraction_demo_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(monopoly_rulebook__extraction_demo_reading, resource_allocation).
narrative_ontology:affects_constraint(monopoly_rulebook__extraction_demo_reading, monopoly_rulebook__social_scaffold_reading).
narrative_ontology:affects_constraint(monopoly_rulebook__extraction_demo_reading, monopoly_rulebook__tournament_orthodoxy_reading).

% DUAL FORMULATION NOTE:
% The monopoly_rulebook kernel decomposes into three readings linked as a family. This extraction reading holds that concentration is structural and elimination necessary. The social-scaffold reading holds that correction is required for social playability. The tournament-orthodoxy reading holds that the text is authoritative and skill decides outcomes. They share a kernel and differ in epsilon: this reading sees substantial extraction, the scaffold reading sees partial coordination under strain, the orthodoxy reading sees near-negligible extraction. They are linked rather than merged because their beneficiary sets, authority claims, and failure modes differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
