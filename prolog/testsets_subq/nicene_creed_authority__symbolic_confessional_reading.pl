% ============================================================================
% CONSTRAINT STORY: nicene_creed_authority__symbolic_confessional_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_nicene_creed_authority__symbolic_confessional_reading, []).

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
 *   constraint_id: nicene_creed_authority__symbolic_confessional_reading
 *   human_readable: Nicene Creed Authority as Symbolic Confession (Community Discernment Reading)
 *   domain: theology/ecclesiology/history_of_doctrine
 *
 * SUMMARY:
 *   The Nicene Creed is one text that several communities hold in
 *   incompatible ways. This story is the symbolic-confessional reading of
 *   that kernel: the creed is historically contingent witness, and whatever
 *   authority it has comes from the community's discernment and from personal
 *   faith rather than from a fixed metaphysical verdict backed by sanction.
 *   The reading does not deny that the creed has been enforced; it holds that
 *   enforcement is what happens when a community's witness is captured by an
 *   office. Assessed by this reading's own lights, the standing arrangement
 *   still extracts - subscription tests, licensing, doctrinal discipline -
 *   but far less than in the imperial and inquisitorial periods, and its
 *   remaining extraction falls on clergy bound to sign and on the offices
 *   that must maintain a guardianship the governed no longer grant. This is
 *   one reading of kernel nicene_creed_authority; strict_orthodox_reading and
 *   liturgical_habituation_reading are separate constraints with separate
 *   epsilon values, not angles on this one.
 *
 * KEY AGENTS:
 *   - local_congregations: beneficiary (organized/constrained) - hold the symbol as their own witness and bear little of the enforcement cost
 *   - centralized_doctrinal_authorities: cost-bearer and administrator (institutional/identity_locked) - receive the offices but spend legitimacy maintaining them
 *   - subscription_bound_clergy: target of the subscription regime (moderate/constrained) - sign the formula as a test while often reading it as witness
 *   - ecumenical_partners: beneficiary (organized/mobile) - gain a usable common text when it is treated as witness
 *   - interfaith_interlocutors: beneficiary (moderate/mobile) - gain a partner who can speak without universalizing its claims
 *   - patristics_scholars: analytical observer (analytical/analytical) - outside testimony to historical contingency
 *   - fourth_century_lay_christians: excluded (powerless/trapped) - never seated at the councils that authored the text
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(nicene_creed_authority__symbolic_confessional_reading, 0.27).
domain_priors:suppression_score(nicene_creed_authority__symbolic_confessional_reading, 0.3).
domain_priors:theater_ratio(nicene_creed_authority__symbolic_confessional_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(nicene_creed_authority__symbolic_confessional_reading, extractiveness, 0.27).
narrative_ontology:constraint_metric(nicene_creed_authority__symbolic_confessional_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(nicene_creed_authority__symbolic_confessional_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(nicene_creed_authority__symbolic_confessional_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(nicene_creed_authority__symbolic_confessional_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(nicene_creed_authority__symbolic_confessional_reading, tangled_rope).
narrative_ontology:human_readable(nicene_creed_authority__symbolic_confessional_reading, "Nicene Creed Authority as Symbolic Confession (Community Discernment Reading)").
narrative_ontology:topic_domain(nicene_creed_authority__symbolic_confessional_reading, "theology/ecclesiology/history_of_doctrine").

domain_priors:requires_active_enforcement(nicene_creed_authority__symbolic_confessional_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(nicene_creed_authority__symbolic_confessional_reading, '199e6266-ec2c-4a59-86b3-6fab95ee05cb').
narrative_ontology:cs_kernel_codification('199e6266-ec2c-4a59-86b3-6fab95ee05cb', fixed_text).
narrative_ontology:cs_authority_grounding('199e6266-ec2c-4a59-86b3-6fab95ee05cb', practice).
narrative_ontology:cs_interpretation_layer_present('199e6266-ec2c-4a59-86b3-6fab95ee05cb').
narrative_ontology:cs_reading_relation('199e6266-ec2c-4a59-86b3-6fab95ee05cb', nicene_creed_authority__strict_orthodox_reading, influences).
narrative_ontology:cs_reading_relation('199e6266-ec2c-4a59-86b3-6fab95ee05cb', nicene_creed_authority__liturgical_habituation_reading, coexists_with).
narrative_ontology:cs_axiom('199e6266-ec2c-4a59-86b3-6fab95ee05cb', foundational, symbol_is_contingent_historical_witness).
narrative_ontology:cs_axiom_status(symbol_is_contingent_historical_witness, holdable).
narrative_ontology:cs_axiom_grounding('199e6266-ec2c-4a59-86b3-6fab95ee05cb', symbol_is_contingent_historical_witness, empirically_contingent).
narrative_ontology:cs_axiom('199e6266-ec2c-4a59-86b3-6fab95ee05cb', foundational, confession_may_not_be_coerced).
narrative_ontology:cs_axiom_status(confession_may_not_be_coerced, holdable).
narrative_ontology:cs_axiom_grounding('199e6266-ec2c-4a59-86b3-6fab95ee05cb', confession_may_not_be_coerced, deontological).
narrative_ontology:cs_reference_frame('199e6266-ec2c-4a59-86b3-6fab95ee05cb', communal_discernment_of_the_symbol).
narrative_ontology:cs_drift_state('199e6266-ec2c-4a59-86b3-6fab95ee05cb', contemporary_pluralist_ecclesial_order, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('199e6266-ec2c-4a59-86b3-6fab95ee05cb', '').
narrative_ontology:cs_kernel_id(nicene_creed_authority__symbolic_confessional_reading, nicene_creed_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(nicene_creed_authority__symbolic_confessional_reading, local_congregations).
narrative_ontology:constraint_beneficiary(nicene_creed_authority__symbolic_confessional_reading, ecumenical_partners).
narrative_ontology:constraint_beneficiary(nicene_creed_authority__symbolic_confessional_reading, interfaith_interlocutors).
narrative_ontology:constraint_victim(nicene_creed_authority__symbolic_confessional_reading, centralized_doctrinal_authorities).
narrative_ontology:constraint_victim(nicene_creed_authority__symbolic_confessional_reading, subscription_bound_clergy).
narrative_ontology:constraint_vindicates(nicene_creed_authority__symbolic_confessional_reading, sensus_fidelium).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Recite the symbol in worship and carry it as the shared grammar of their faith. On this reading the creed's authority is theirs: they discern its sense, hand it on, and hold it as witness rather than as an examination they must pass. Their exit is real but expensive - leaving a communion means leaving family, place, and standing - so they more often exercise voice inside the institution than leave it.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__symbolic_confessional_reading, local_congregations, beneficiary,
    organized, generational, constrained, regional).

% Hold the creed as the deposit of faith and themselves as its authorized interpreters; they administer subscription tests, licensing, and doctrinal discipline. They still receive the offices, revenues, and deference the regime generates, but on this reading each act of enforcement spends legitimacy the community no longer grants them, and they cannot stop being the office that guards the symbol without ceasing to be what they are.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__symbolic_confessional_reading, centralized_doctrinal_authorities, payer,
    institutional, generational, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(nicene_creed_authority__symbolic_confessional_reading, centralized_doctrinal_authorities, agenda_setter).

% Sign the creed, or its functional equivalent, at ordination and often again at installation. Many read it as witness while signing it as a test, and they live in the gap between the two. Refusing to sign costs the office; leaving costs the vocation and often the community. Their discipline is the formula's most direct point of contact with a living person.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__symbolic_confessional_reading, subscription_bound_clergy, payer,
    moderate, biographical, constrained, regional).

% Other communions in dialogue. When the symbol is held as one tradition's witness rather than as a universal metaphysical verdict, a common text becomes usable for conversation instead of a hurdle for recognition. They gain a shared vocabulary without being asked to concede their own confessions, and they can walk away from the table at little cost.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__symbolic_confessional_reading, ecumenical_partners, beneficiary,
    organized, generational, mobile, global).

% Engage Christian partners in interreligious conversation. A creed confessed as witness lets the Christian partner state its conviction without claiming to have stated the truth about everyone else, which is what makes the exchange possible on terms both sides can accept. Their participation is voluntary and they can withdraw at any point.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__symbolic_confessional_reading, interfaith_interlocutors, beneficiary,
    moderate, biographical, mobile, global).

% Study the councils' composition, the imperial sponsorship of the settlements, the textual history of the symbol, and the shifting senses the same words carried. They are neither governed by the creed nor compensated by it; their work is the outside testimony to the historical contingency this reading asserts.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__symbolic_confessional_reading, patristics_scholars, observer,
    analytical, generational, analytical, global).

% Were not seated at Nicaea or Constantinople; the symbol was drafted by bishops under imperial sponsorship and applied to congregations whose consent was never asked. A reading that makes the community the creed's author assigns them an authority they did not exercise at the founding - which is either a retrieval of what was owed them or a fiction about what happened.
narrative_ontology:constraint_stakeholder(nicene_creed_authority__symbolic_confessional_reading, fourth_century_lay_christians, excluded,
    powerless, generational, trapped, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(nicene_creed_authority__symbolic_confessional_reading, centralized_doctrinal_authorities).
narrative_ontology:fixing_cost_class(nicene_creed_authority__symbolic_confessional_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a compact shared confession that lets members of a world-wide body recognize one another as participants in the same tradition, transmits the tradition across generations, and gives ecumenical and interfaith conversation a common reference point. On this reading it coordinates witness and vocabulary, not metaphysical agreement.
% TRANSFER_FUNCTION: Moves interpretive authority from centralized doctrinal offices to local communities of discernment, and - running the other way through the subscription regime - moves obedience and credentialing labor from clergy to the institution. It also moves the material perquisites of doctrinal authority upward while moving the legitimacy that funds them downward.
% ABSENT_VOICES: The lay Christians of the fourth-century churches, who were never seated at the councils that produced the symbol, and the lay members of every communion since who have been taught the creed as a test rather than consulted as its authors. Contemporary adherents of a strict reading are not absent - they are present and often outvote this reading within plural bodies - so the structural absence is the founding one, not the present one.
% DISAPPEARANCE_RATIONALE: If the text and the subscription machinery vanished overnight, ordination processes, liturgical identity, ecumenical dialogue, and the doctrinal offices would all have to be rebuilt around something else; the symbol is load-bearing even for the reading that treats it as witness. What would not rearrange is the witness itself, which this reading holds to be prior to the text.
% FOUNDING_PROBLEM: Fourth-century disputes over the relation of the Father and the Son, joined to the practical need for a baptismal and conciliar confession that a fragmented church under imperial pressure could recite, and that could mark who was in communion with whom.
% FOUNDING_PROBLEM_CORROBORATION: Patristics scholarship, outside the beneficiary set, documents the imperial sponsorship of the 325 and 381 settlements, the political conditions that made them stick, and the symbol's role as a communion marker as well as a doctrinal statement. The centralized authorities attest that the problem is still live (the church still needs a common confession); congregations and historians attest that the specific fourth-century dispute is dead and that the text now does different work.
narrative_ontology:disappearance_verdict(nicene_creed_authority__symbolic_confessional_reading, world_rearranges).
narrative_ontology:founding_problem_status(nicene_creed_authority__symbolic_confessional_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(nicene_creed_authority__symbolic_confessional_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(nicene_creed_authority__symbolic_confessional_reading, 'none', 1).
narrative_ontology:epsilon_provenance(nicene_creed_authority__symbolic_confessional_reading, 0.27, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(nicene_creed_authority__symbolic_confessional_reading_tests).
:- end_tests(nicene_creed_authority__symbolic_confessional_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.27) because under this reading the arrangement mostly coordinates: the text is a shared inheritance and its enforcement is light in the contemporary pluralist setting. Suppression is lower still (0.30) - subscription regimes still bind office-holders, but dissent is published, alternative communions exist, and refusal costs a post rather than a life. Theater is comparatively high (0.42) because recitation and subscription continue at a rate the underlying assent does not match: many who recite the formula do not hold the metaphysics it once encoded, and many who sign it read it symbolically. Accessibility collapse is modest (0.35) - the alternatives (other communions, reinterpretation, non-subscribing traditions) are visible and reachable. Resistance is moderate (0.50) because adherents of the strict reading actively contest the symbolic construal from inside the same bodies. The temporal series traces a real arc on one shared grid: extraction and suppression peaked inside the imperial-medieval enforcement regime (0.62 and 0.72 at the height) and fell after toleration and pluralization.
 *
 * PERSPECTIVAL GAP:
 *   From the congregation's seat the symbol is a gift and an inheritance with the institution as an unnecessary intermediary; from the clerical seat it is a signed document with a livelihood attached; from the doctrinal office's seat it is a trust that cannot be laid down and that the community keeps failing to honor; from the historian's seat it is a fourth-century settlement re-read ever since. These are the same text experienced at four different distances from its enforcement, and the engine computes each seat from its own power, exit, and scope rather than from a single authorial verdict.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats that receive the symbol as a usable inheritance without carrying its enforcement: local congregations (who hold it as witness and own its interpretation on this reading), ecumenical partners, and interfaith interlocutors (who gain a common text that does not demand capitulation). The declared cost-bearers are the centralized doctrinal authorities and the subscription-bound clergy. This inverts the conventional topology, and the inversion is the reading's substantive claim: the office that appears to own the creed is its custodian on borrowed legitimacy, while the community that appears to be governed is the source of whatever authority the text has. The clergy case is the ordinary extraction direction - a test imposed on an individual. The authorities' case is a legitimacy transfer, not a coerced one, which is why the same seat can appear as both the receiver of the regime's perquisites and the bearer of its costs.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading could be mistaken for pure extraction ('the hierarchy imposes a formula') or for pure coordination ('the creed is the community's gift'). Declaring both beneficiaries and victims, and requiring active enforcement, keeps both facts on the record: the coordination function is real - the symbol does carry a tradition and enable dialogue - and the extraction is real - someone signs under penalty of losing office. A reading that declared only beneficiaries would lose the discipline; one that declared only victims would lose the coordination. Tangled rope is the claim that both are true of the same structure, which is exactly what an atrophied or a captured arrangement would hide.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    authority_seat_contest,
    'Is the creed''s operative authority located in the semantic content of the text, in the community''s ongoing discernment, or in the liturgical performance that reproduces it?',
    'This is the kernel contest itself. Compare the three readings'' structural deltas: strict orthodoxy locates authority in the text''s ontology and the office that guards it; this reading locates it in communal discernment and personal faith; liturgical habituation locates it in repeated performance irrespective of assent. Empirical discrimination would require measuring what actually holds communion together - assent, practice, or deliberation - which no single dataset settles.',
    'If the answer is the text''s content, the strict reading is vindicated and this reading''s inverted topology collapses. If it is performance, the habituation reading subsumes this one and the question of assent becomes idle. If it is communal discernment, this reading''s low extraction and inverted beneficiary/victim structure hold.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(authority_seat_contest, conceptual, 'Where in the creedal arrangement the kernel''s disagreement is located - the text, the community, or the rite.').

omega_variable(
    contingency_and_bindingness,
    'If the creed''s formulations are historically contingent witnesses, what still binds anyone to them?',
    'An account of tradition as a rational constraint (a practice''s internal goods and its accumulated argument) or of the Spirit''s guidance of the community; the two give different answers and are separable in principle by whether the binding force survives the loss of the community''s consensus.',
    'If contingency dissolves authority, this reading reduces to historicism and the arrangement becomes a performance maintained after its function has atrophied. If contingency is compatible with authority (witness obligates precisely because it is a witness), the hybrid claim holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(contingency_and_bindingness, conceptual, 'Whether historical contingency is compatible with normative authority for the symbol.').

omega_variable(
    extraction_direction_in_the_creedal_regime,
    'In the standing arrangement, who actually pays: the congregations and clergy bound by subscription, or the offices that must maintain a guardianship no longer granted?',
    'Trace the material flows (stipends, appointments, censures, resignations compelled) against the legitimacy flows (authority defections, compliance rates, published dissent). The two answer the question differently, and only the joint ledger settles it.',
    'If clergy and congregations are the real cost-bearers, the topology is the conventional extraction one and the story''s claimed type moves toward snare. If the offices are, this reading''s inverted topology is confirmed. If both, the hybrid holds and the seat is genuinely dual.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_direction_in_the_creedal_regime, empirical, 'Whether the extraction in the creedal regime runs downward (to laity) or upward (to offices).').

omega_variable(
    discernment_population_and_timescale,
    'Whose discernment, over what period, counts as the community''s - the sensus fidelium across centuries, or the present local congregation''s judgment?',
    'Specify population and time-window and re-run: the historical majority of Christians have held the strict reading, while contemporary local congregations in many provinces hold something closer to this one.',
    'If the long-run sensus fidelium is authoritative, the strict reading may itself be the community''s discernment and this reading becomes the elite dissent - inverting the beneficiary/victim structure again. If present local judgment is authoritative, this reading''s topology holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(discernment_population_and_timescale, preference, 'Which community, over which horizon, is the seat of discernment this reading appeals to.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(nicene_creed_authority__symbolic_confessional_reading, 0, 1700).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nice_tr_t0, nicene_creed_authority__symbolic_confessional_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(nice_tr_t300, nicene_creed_authority__symbolic_confessional_reading, theater_ratio, 300, 0.25).
narrative_ontology:measurement(nice_tr_t700, nicene_creed_authority__symbolic_confessional_reading, theater_ratio, 700, 0.35).
narrative_ontology:measurement(nice_tr_t1100, nicene_creed_authority__symbolic_confessional_reading, theater_ratio, 1100, 0.45).
narrative_ontology:measurement(nice_tr_t1400, nicene_creed_authority__symbolic_confessional_reading, theater_ratio, 1400, 0.4).
narrative_ontology:measurement(nice_tr_t1700, nicene_creed_authority__symbolic_confessional_reading, theater_ratio, 1700, 0.42).

% Extraction over time
narrative_ontology:measurement(nice_be_t0, nicene_creed_authority__symbolic_confessional_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(nice_be_t300, nicene_creed_authority__symbolic_confessional_reading, base_extractiveness, 300, 0.55).
narrative_ontology:measurement(nice_be_t700, nicene_creed_authority__symbolic_confessional_reading, base_extractiveness, 700, 0.58).
narrative_ontology:measurement(nice_be_t1100, nicene_creed_authority__symbolic_confessional_reading, base_extractiveness, 1100, 0.62).
narrative_ontology:measurement(nice_be_t1400, nicene_creed_authority__symbolic_confessional_reading, base_extractiveness, 1400, 0.48).
narrative_ontology:measurement(nice_be_t1700, nicene_creed_authority__symbolic_confessional_reading, base_extractiveness, 1700, 0.27).

% Suppression requirement over time
narrative_ontology:measurement(nice_su_t0, nicene_creed_authority__symbolic_confessional_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(nice_su_t300, nicene_creed_authority__symbolic_confessional_reading, suppression_requirement, 300, 0.55).
narrative_ontology:measurement(nice_su_t700, nicene_creed_authority__symbolic_confessional_reading, suppression_requirement, 700, 0.6).
narrative_ontology:measurement(nice_su_t1100, nicene_creed_authority__symbolic_confessional_reading, suppression_requirement, 1100, 0.72).
narrative_ontology:measurement(nice_su_t1400, nicene_creed_authority__symbolic_confessional_reading, suppression_requirement, 1400, 0.45).
narrative_ontology:measurement(nice_su_t1700, nicene_creed_authority__symbolic_confessional_reading, suppression_requirement, 1700, 0.3).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(nicene_creed_authority__symbolic_confessional_reading, identity_coordination).
narrative_ontology:affects_constraint(nicene_creed_authority__symbolic_confessional_reading, nicene_creed_authority__strict_orthodox_reading).
narrative_ontology:affects_constraint(nicene_creed_authority__symbolic_confessional_reading, nicene_creed_authority__liturgical_habituation_reading).

% DUAL FORMULATION NOTE:
% One kernel, three constraints. The Nicene Creed's authority decomposes into structurally distinct readings whose epsilon values differ by construction: strict orthodoxy (authority in the text's ontology, enforced by office, high extraction with dissenters as targets), symbolic confession (authority in communal discernment, low extraction, inverted topology), and liturgical habituation (authority in repeated performance, indifferent to assent). Each is epsilon-invariant on its own; the colloquial label 'the creed' is what conflates them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
