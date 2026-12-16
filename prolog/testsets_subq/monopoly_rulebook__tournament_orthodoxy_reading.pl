% ============================================================================
% CONSTRAINT STORY: monopoly_rulebook__tournament_orthodoxy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_monopoly_rulebook__tournament_orthodoxy_reading, []).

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
    narrative_ontology:measurement_basis/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
 *   constraint_id: monopoly_rulebook__tournament_orthodoxy_reading
 *   human_readable: Canonical Rulebook as Competitive Standard (Tournament Orthodoxy)
 *   domain: social/institutional
 *
 * SUMMARY:
 *   The tournament orthodoxy reading treats the canonical Monopoly rulebook
 *   as the legitimate competitive framework: the text fixes what counts as a
 *   game, house rules are local noise that obscures competitive depth, and
 *   the text's authority is immutable for ranking and comparison. Read this
 *   way the rulebook is a coordination standard rather than a disciplinary
 *   apparatus: it is what lets a result at one table be compared with a
 *   result at another, participation is voluntary, and exit to local variants
 *   is always available. Extractiveness therefore sits near the floor,
 *   suppression is low, and the constraint's grip comes from the value of
 *   comparability rather than from coercion. The reading is filed as one
 *   clean constraint: one text, one stable epsilon, one beneficiary structure
 *   assessed by its own lights.
 *
 * KEY AGENTS:
 *   - competitive_player_community: primary beneficiary (organized/mobile) - receives comparability and legible standing from the shared text
 *   - tournament_organizers: agenda setter (organized/constrained) - administer the text as the single referent and absorb dispute costs
 *   - rulebook_publisher: agenda setter (institutional/arbitrage) - holds and licenses the canonical text; collects licensing revenue but not the standings
 *   - casual_house_rule_players: excluded (moderate/arbitrage) - would object that local rules are what make the game playable; inadmissible to rankings
 *   - ludology_researchers: analytical observer (analytical/analytical) - measure whether the text delivers skill-determined outcomes
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(monopoly_rulebook__tournament_orthodoxy_reading, 0.06).
domain_priors:suppression_score(monopoly_rulebook__tournament_orthodoxy_reading, 0.1).
domain_priors:theater_ratio(monopoly_rulebook__tournament_orthodoxy_reading, 0.12).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(monopoly_rulebook__tournament_orthodoxy_reading, extractiveness, 0.06).
narrative_ontology:constraint_metric(monopoly_rulebook__tournament_orthodoxy_reading, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(monopoly_rulebook__tournament_orthodoxy_reading, theater_ratio, 0.12).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(monopoly_rulebook__tournament_orthodoxy_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(monopoly_rulebook__tournament_orthodoxy_reading, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(monopoly_rulebook__tournament_orthodoxy_reading, rope).
narrative_ontology:human_readable(monopoly_rulebook__tournament_orthodoxy_reading, "Canonical Rulebook as Competitive Standard (Tournament Orthodoxy)").
narrative_ontology:topic_domain(monopoly_rulebook__tournament_orthodoxy_reading, "social/institutional").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(monopoly_rulebook__tournament_orthodoxy_reading, 'e46e9883-ddc9-45c2-9074-df4d07cdf018').
narrative_ontology:cs_kernel_codification('e46e9883-ddc9-45c2-9074-df4d07cdf018', fixed_text).
narrative_ontology:cs_authority_grounding('e46e9883-ddc9-45c2-9074-df4d07cdf018', lineage).
narrative_ontology:cs_reading_relation('e46e9883-ddc9-45c2-9074-df4d07cdf018', monopoly_rulebook__extraction_demo_reading, coexists_with).
narrative_ontology:cs_reading_relation('e46e9883-ddc9-45c2-9074-df4d07cdf018', monopoly_rulebook__social_scaffold_reading, influences).
narrative_ontology:cs_axiom('e46e9883-ddc9-45c2-9074-df4d07cdf018', foundational, text_is_the_sole_ranking_referent).
narrative_ontology:cs_axiom_status(text_is_the_sole_ranking_referent, holdable).
narrative_ontology:cs_axiom_grounding('e46e9883-ddc9-45c2-9074-df4d07cdf018', text_is_the_sole_ranking_referent, conventional).
narrative_ontology:cs_axiom('e46e9883-ddc9-45c2-9074-df4d07cdf018', foundational, strategic_skill_determines_outcomes).
narrative_ontology:cs_axiom_status(strategic_skill_determines_outcomes, holdable).
narrative_ontology:cs_axiom_grounding('e46e9883-ddc9-45c2-9074-df4d07cdf018', strategic_skill_determines_outcomes, empirically_contingent).
narrative_ontology:cs_axiom('e46e9883-ddc9-45c2-9074-df4d07cdf018', secondary, house_rules_are_competitive_noise).
narrative_ontology:cs_axiom_status(house_rules_are_competitive_noise, holdable).
narrative_ontology:cs_axiom_grounding('e46e9883-ddc9-45c2-9074-df4d07cdf018', house_rules_are_competitive_noise, conventional).
narrative_ontology:cs_reference_frame('e46e9883-ddc9-45c2-9074-df4d07cdf018', text_authoritative_competitive_standard).
narrative_ontology:cs_drift_state('e46e9883-ddc9-45c2-9074-df4d07cdf018', contemporary_house_rule_proliferation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e46e9883-ddc9-45c2-9074-df4d07cdf018', '').
narrative_ontology:cs_kernel_id(monopoly_rulebook__tournament_orthodoxy_reading, monopoly_rulebook).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(monopoly_rulebook__tournament_orthodoxy_reading, competitive_player_community).
narrative_ontology:constraint_vindicates(monopoly_rulebook__tournament_orthodoxy_reading, canonical_text_comparability_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Plays by the canonical text because it makes results comparable across tables, clubs, and tournaments. What flows to them is a shared standard of skill assessment and a legible standing; they can walk to a house-rule table at any time, which is why the standard has to earn its keep rather than compel their loyalty.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__tournament_orthodoxy_reading, competitive_player_community, beneficiary,
    organized, biographical, mobile, global).

% Administer sanctioned play: publish the official text in force, adjudicate disputes, certify results. Their standing depends on the text being the single referent; where they deviate, rankings stop being comparable and their own authority drains. They carry the burden of dispute handling without collecting the play surplus the standard creates.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__tournament_orthodoxy_reading, tournament_organizers, agenda_setter,
    organized, generational, constrained, national).

% Holds and licenses the canonical text and its marks, and can issue official variants while insisting that only the official text counts for ranked play. It collects licensing and merchandise revenue from the text's authority, but it does not receive the standings players compete for, and it faces the constant risk that unauthorized local rules simply become how people play.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__tournament_orthodoxy_reading, rulebook_publisher, agenda_setter,
    institutional, generational, arbitrage, global).

% Play with locally negotiated rules: a free-parking pot, no auctions, a relaxed endgame. Their play is socially rich but inadmissible to rankings. They would argue the canonical endgame is long and grim and that local rules are what make the game an occasion; they are excluded from the comparison system, not from the game.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__tournament_orthodoxy_reading, casual_house_rule_players, excluded,
    moderate, biographical, arbitrage, local).

% Study recorded play and rule variants. They can measure whether the canonical text actually produces skill-determined outcomes or whether outcome variance is dominated by dice, seat order, and trade luck. Their findings bear on the reading's central claim without settling it, and they collect nothing from either outcome.
narrative_ontology:constraint_stakeholder(monopoly_rulebook__tournament_orthodoxy_reading, ludology_researchers, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Fixes a single authoritative text so that results across tables, clubs, and tournaments are comparable at all: without one shared rule set, 'who played better' has no referent and every contested moment is a renegotiation.
% TRANSFER_FUNCTION: Moves informational authority: it assigns legitimacy to standings produced under the canonical text and denies standing to outcomes produced under locally renegotiated rules. Nothing material is transferred in the ordinary case; what moves is the right to be compared.
% ABSENT_VOICES: House-rule players are absent from the ranked conversation. They would argue the canonical endgame is long and grim and that local rules are what make the game a social occasion. Their absence is what makes the orthodoxy's unanimity look clean.
% DISAPPEARANCE_RATIONALE: If the canonical text lost authority overnight, results would stop being comparable across venues, rankings and championships would lose their referent, and play would reorganize around negotiated local rules, as much casual play already has. The competitive community would have to rebuild a standard from below; the publisher would lose licensing leverage. Nothing in the physical game would change, which is why the rearrangement is institutional rather than material.
% FOUNDING_PROBLEM: Pre-canonical board-game play transmitted rules orally: variants multiplied house to house, results could not be compared, and disputes had no arbiter.
% FOUNDING_PROBLEM_CORROBORATION: Tournament organizers and the sanctioned-play record attest it from outside the beneficiary community: rankings, championship rules, and adjudication procedures exist because comparability is still the operative need. Ludology research independently documents persistent rule variation, corroborating that the problem is real rather than invented. House-rule players dispute that it is the important problem, not that it exists.
narrative_ontology:disappearance_verdict(monopoly_rulebook__tournament_orthodoxy_reading, world_rearranges).
narrative_ontology:founding_problem_status(monopoly_rulebook__tournament_orthodoxy_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(monopoly_rulebook__tournament_orthodoxy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(monopoly_rulebook__tournament_orthodoxy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(monopoly_rulebook__tournament_orthodoxy_reading, 0.06, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(monopoly_rulebook__tournament_orthodoxy_reading_tests).
:- end_tests(monopoly_rulebook__tournament_orthodoxy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.06 because nothing is taken from participants that they would not have spent anyway: the surplus the text produces (comparability) is consumed by the same community that submits to it. Suppression is 0.10 - the only pressure is loss of standing in the ranked conversation, and exit to house rules is unblocked. Accessibility collapse is 0.30: alternatives remain fully available and are in fact widely used, so the text never closes the field. Resistance is 0.20, coming almost entirely from house-rule players who find the canonical endgame unplayable rather than from any organized refusal. Theater is 0.12 and rising slowly as championship apparatus and licensing grow relative to ordinary play. The two temporal series run on a single shared grid (1935/1955/1975/1995/2010/2025) so every metric is authored at every examined point; suppression is not tracked temporally because the enforcement picture is static and the scalar already records it.
 *
 * PERSPECTIVAL GAP:
 *   The organizer seat experiences the text as a coordination device that must be defended against every dispute. The house-rule seat experiences the same text as an arbitrary gate excluding a more playable game. The publisher seat experiences it as an asset whose authority is revenue-bearing. The researcher seat sees the whole structure with no stake in it. Seats diverge on benefit, not on the identity of the constraint: all five are answering to one text. The engine computes those per-seat classifications from power and exit; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The competitive community is the declared beneficiary: the standard's value flows to them and their exit is mobile, so their directionality sits near the beneficiary end. Tournament organizers are near symmetric - they draw legitimacy from the standard but pay for it in adjudication and are constrained to it. The publisher sits toward the beneficiary end with an override-worthy nuance: it collects licensing revenue from text authority, but it is also hostage to the authority eroding, so its position is beneficiary-with-exposure rather than a clean capturer. House-rule players are outside the constraint's target set entirely - not beneficiaries, not payers - which is why no victim set is declared: participation is voluntary and exit is real. The researcher is analytical, neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   Two mislabels are what this classification has to prevent. First, text authority can be read as extraction: the publisher owns the text and players must conform. But extraction requires someone to be paying through the structure, and here the payers are absent - exit is mobile, the surplus accrues to the submitters, and epsilon sits near the floor. Second, the reading could be a piton: if the competitive function had atrophied and only ceremonial maintenance remained (championship theater while most actual play uses house rules), the text would be inert performance. The temporal series tracks that risk: theater rises but stays low, and the founding problem is still live wherever ranked play happens. The honest open question is recorded rather than resolved: practice drift is substantial and unacknowledged, and whether the text actually delivers skill-determined outcomes is an empirical matter filed as an omega.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_individuation,
    'Which reading of the monopoly_rulebook kernel does this constraint instantiate, and what would the sibling readings change structurally?',
    'Cross-reading comparison once all three readings are authored: extraction_demo_reading, social_scaffold_reading, tournament_orthodoxy_reading.',
    'If the readings differ only in framing they collapse into one constraint; if their beneficiary and victim structures diverge - as expected, since extraction names victims and orthodoxy names none - they remain three constraints with three distinct epsilons and must stay separate files linked by network edges.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_individuation, conceptual, 'Committer structure: this is one reading of the monopoly_rulebook kernel, not the kernel itself.').

omega_variable(
    skill_versus_luck_in_the_canonical_text,
    'Does the canonical text actually make strategic skill the dominant determinant of outcomes, or is outcome variance dominated by dice, seat order, and trade luck?',
    'Large-sample analysis of recorded canonical games, comparing observed outcome variance against simulated random-play baselines and fitting skill models to tournament results.',
    'If luck dominates, the reading''s legitimacy premise is empirically weakened and text authority functions as a conventional comparison standard rather than a merit instrument; the constraint stays rope-shaped, but its coordination function is comparability, not merit, which changes the beneficiary rationale rather than the type.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(skill_versus_luck_in_the_canonical_text, empirical, 'Whether the text delivers the skill-determined outcomes the reading claims for it.').

omega_variable(
    house_rules_noise_or_liquidity,
    'Are house rules competitive noise, or do they preserve playability and social coordination that the canonical text would otherwise destroy?',
    'Comparative retention and session-duration data for house-rule versus canonical tables, plus survey evidence on why players deviate.',
    'If house rules sustain play, the sibling social_scaffold_reading''s coordination claim is stronger than this reading''s noise claim - without changing this reading''s epsilon for ranking purposes, since ranking comparability is unaffected by what casual tables do.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(house_rules_noise_or_liquidity, empirical, 'Whether local variants degrade or sustain the game.').

omega_variable(
    text_authority_legitimacy_source,
    'Is the immutable text''s authority grounded in competitive merit, in the publisher''s licensed ownership, or simply in the coordination value of having any single shared referent?',
    'Comparison with competing fixed-text games under different ownership structures, and observation of whether players adhere to the text when no sanction attaches.',
    'If the authority is purely conventional coordination, the constraint is a rope on all seats. If it is ownership-backed, the publisher seat moves toward the target end and this reading''s low epsilon understates that seat''s experience.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(text_authority_legitimacy_source, conceptual, 'Where the text''s authority actually comes from.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(monopoly_rulebook__tournament_orthodoxy_reading, 1935, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mono_tr_t1935, monopoly_rulebook__tournament_orthodoxy_reading, theater_ratio, 1935, 0.04).
narrative_ontology:measurement_basis(mono_tr_t1935, projected).
narrative_ontology:measurement(mono_tr_t1955, monopoly_rulebook__tournament_orthodoxy_reading, theater_ratio, 1955, 0.05).
narrative_ontology:measurement_basis(mono_tr_t1955, projected).
narrative_ontology:measurement(mono_tr_t1975, monopoly_rulebook__tournament_orthodoxy_reading, theater_ratio, 1975, 0.07).
narrative_ontology:measurement_basis(mono_tr_t1975, projected).
narrative_ontology:measurement(mono_tr_t1995, monopoly_rulebook__tournament_orthodoxy_reading, theater_ratio, 1995, 0.09).
narrative_ontology:measurement_basis(mono_tr_t1995, projected).
narrative_ontology:measurement(mono_tr_t2010, monopoly_rulebook__tournament_orthodoxy_reading, theater_ratio, 2010, 0.11).
narrative_ontology:measurement_basis(mono_tr_t2010, projected).
narrative_ontology:measurement(mono_tr_t2025, monopoly_rulebook__tournament_orthodoxy_reading, theater_ratio, 2025, 0.12).
narrative_ontology:measurement_basis(mono_tr_t2025, projected).

% Extraction over time
narrative_ontology:measurement(mono_be_t1935, monopoly_rulebook__tournament_orthodoxy_reading, base_extractiveness, 1935, 0.02).
narrative_ontology:measurement_basis(mono_be_t1935, projected).
narrative_ontology:measurement(mono_be_t1955, monopoly_rulebook__tournament_orthodoxy_reading, base_extractiveness, 1955, 0.03).
narrative_ontology:measurement_basis(mono_be_t1955, projected).
narrative_ontology:measurement(mono_be_t1975, monopoly_rulebook__tournament_orthodoxy_reading, base_extractiveness, 1975, 0.03).
narrative_ontology:measurement_basis(mono_be_t1975, projected).
narrative_ontology:measurement(mono_be_t1995, monopoly_rulebook__tournament_orthodoxy_reading, base_extractiveness, 1995, 0.04).
narrative_ontology:measurement_basis(mono_be_t1995, projected).
narrative_ontology:measurement(mono_be_t2010, monopoly_rulebook__tournament_orthodoxy_reading, base_extractiveness, 2010, 0.05).
narrative_ontology:measurement_basis(mono_be_t2010, projected).
narrative_ontology:measurement(mono_be_t2025, monopoly_rulebook__tournament_orthodoxy_reading, base_extractiveness, 2025, 0.06).
narrative_ontology:measurement_basis(mono_be_t2025, projected).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(monopoly_rulebook__tournament_orthodoxy_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(monopoly_rulebook__tournament_orthodoxy_reading, information_standard).
narrative_ontology:affects_constraint(monopoly_rulebook__tournament_orthodoxy_reading, monopoly_rulebook__extraction_demo_reading).
narrative_ontology:affects_constraint(monopoly_rulebook__tournament_orthodoxy_reading, monopoly_rulebook__social_scaffold_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel monopoly_rulebook: tournament_orthodoxy_reading (this story), extraction_demo_reading, and social_scaffold_reading are three readings of one commitment, each with its own epsilon and beneficiary/victim structure. The orthodoxy reading supplies the canonical text whose authority the extraction reading contests and the social scaffold reading supplements; its legitimacy claim is the upstream term the other two argue over.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
