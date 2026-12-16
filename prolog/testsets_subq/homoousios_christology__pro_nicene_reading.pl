% ============================================================================
% CONSTRAINT STORY: homoousios_christology__pro_nicene_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_homoousios_christology__pro_nicene_reading, []).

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
 *   constraint_id: homoousios_christology__pro_nicene_reading
 *   human_readable: Homoousian Nicene Settlement (pro-Nicene reading): Christ consubstantial with the Father
 *   domain: historical_theology/ecclesiastical_politics/commitment_system
 *
 * SUMMARY:
 *   The homoousios formula ('of one substance') was promulgated at Nicaea in
 *   325 to exclude Arius's claim that the Son was created and subordinate,
 *   and it became the test of orthodoxy in the imperial church. This story is
 *   the pro-Nicene reading of that contested kernel: the reading held by
 *   Athanasius, the Cappadocians (Basil, Gregory of Nazianzus, Gregory of
 *   Nyssa), and eventually Theodosius, according to which the Son shares the
 *   Father's identical divine substance. The constraint is the
 *   doctrinal-enforcement arrangement that carries the reading: conciliar
 *   definition, episcopal jurisdiction, anathema, deposition, exile, and
 *   imperial law. Its siblings (the Arian and semi-Arian readings) are
 *   separate constraints with their own epsilon and beneficiary/victim
 *   structure; this story does not average over them. The interval 325-381
 *   traces the contest from Nicaea to the Theodosian settlement, when the
 *   reading captured the enforcement machinery. Claim and metrics are
 *   authored independently: the reading's advocates experience the settlement
 *   as the church's genuine rule of faith (coordination), while the
 *   structural record shows asymmetric extraction through imperial-church
 *   alignment.
 *
 * KEY AGENTS:
 *   - nicene_episcopate: primary agenda-setter and beneficiary (institutional / arbitrage) - administers the creed, convenes councils, receives imperial favor and jurisdiction
 *   - imperial_administration: beneficiary (institutional / mobile) - uses the confession for imperial cohesion and backs it with civil law
 *   - arian_clergy: primary target (organized / constrained) - expelled from sees after 381, assemblies banned
 *   - semi_arian_clergy: target (moderate / constrained) - pressed to accept the Nicene formula or be classified as heretics
 *   - nicene_laity: beneficiary and bearer of discipline (powerless / constrained) - receive the liturgy, pay the tithe, absorb the anathemas
 *   - non_christian_subjects: excluded voice (powerless / trapped) - bear the settlement's civil penalties without a seat in the dispute
 *   - modern_historical_theologians: analytical observer (analytical / analytical) - reconstruct the settlement from conciliar acts and imperial laws
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(homoousios_christology__pro_nicene_reading, 0.72).
domain_priors:suppression_score(homoousios_christology__pro_nicene_reading, 0.85).
domain_priors:theater_ratio(homoousios_christology__pro_nicene_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(homoousios_christology__pro_nicene_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(homoousios_christology__pro_nicene_reading, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(homoousios_christology__pro_nicene_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(homoousios_christology__pro_nicene_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(homoousios_christology__pro_nicene_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(homoousios_christology__pro_nicene_reading, tangled_rope).
narrative_ontology:human_readable(homoousios_christology__pro_nicene_reading, "Homoousian Nicene Settlement (pro-Nicene reading): Christ consubstantial with the Father").
narrative_ontology:topic_domain(homoousios_christology__pro_nicene_reading, "historical_theology/ecclesiastical_politics/commitment_system").

domain_priors:requires_active_enforcement(homoousios_christology__pro_nicene_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(homoousios_christology__pro_nicene_reading, 'b1fa097c-a7ea-4402-9a12-0fe04af798ba').
narrative_ontology:cs_kernel_codification('b1fa097c-a7ea-4402-9a12-0fe04af798ba', formalized).
narrative_ontology:cs_authority_grounding('b1fa097c-a7ea-4402-9a12-0fe04af798ba', extraction).
narrative_ontology:cs_interpretation_layer_present('b1fa097c-a7ea-4402-9a12-0fe04af798ba').
narrative_ontology:cs_reading_relation('b1fa097c-a7ea-4402-9a12-0fe04af798ba', homoousios_christology__arian_reading, forecloses).
narrative_ontology:cs_reading_relation('b1fa097c-a7ea-4402-9a12-0fe04af798ba', homoousios_christology__semi_arian_reading, influences).
narrative_ontology:cs_axiom('b1fa097c-a7ea-4402-9a12-0fe04af798ba', foundational, son_shares_numerical_ousia_with_father).
narrative_ontology:cs_axiom_status(son_shares_numerical_ousia_with_father, holdable).
narrative_ontology:cs_axiom_grounding('b1fa097c-a7ea-4402-9a12-0fe04af798ba', son_shares_numerical_ousia_with_father, theological).
narrative_ontology:cs_axiom('b1fa097c-a7ea-4402-9a12-0fe04af798ba', secondary, worship_latria_requires_full_divinity).
narrative_ontology:cs_axiom_status(worship_latria_requires_full_divinity, holdable).
narrative_ontology:cs_axiom_grounding('b1fa097c-a7ea-4402-9a12-0fe04af798ba', worship_latria_requires_full_divinity, deontological).
narrative_ontology:cs_reference_frame('b1fa097c-a7ea-4402-9a12-0fe04af798ba', nicene_rule_of_faith).
narrative_ontology:cs_drift_state('b1fa097c-a7ea-4402-9a12-0fe04af798ba', post_christendom_era, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('b1fa097c-a7ea-4402-9a12-0fe04af798ba', '').
narrative_ontology:cs_kernel_id(homoousios_christology__pro_nicene_reading, homoousios_christology).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(homoousios_christology__pro_nicene_reading, nicene_episcopate).
narrative_ontology:constraint_beneficiary(homoousios_christology__pro_nicene_reading, imperial_administration).
narrative_ontology:constraint_victim(homoousios_christology__pro_nicene_reading, arian_clergy).
narrative_ontology:constraint_victim(homoousios_christology__pro_nicene_reading, semi_arian_clergy).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(homoousios_christology__pro_nicene_reading, nicene_laity).
narrative_ontology:constraint_victim(homoousios_christology__pro_nicene_reading, nicene_laity).
narrative_ontology:constraint_vindicates(homoousios_christology__pro_nicene_reading, christ_shares_the_fathers_ousia).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the creed, convenes councils, and pronounces anathemas. Receives imperial favor, church property, and jurisdiction over conforming congregations, and justifies its authority as guardianship of the apostolic faith. Individual bishops can be exiled when the imperial wind shifts (Athanasius was exiled five times), but the episcopal body can align with whichever settlement prevails; after 381 it holds the enforcement machinery.
narrative_ontology:constraint_stakeholder(homoousios_christology__pro_nicene_reading, nicene_episcopate, agenda_setter,
    institutional, generational, arbitrage, continental).
narrative_ontology:stakeholder_secondary_role(homoousios_christology__pro_nicene_reading, nicene_episcopate, beneficiary).

% Convenes and ratifies councils, backs their canons with civil law, and uses a single christological confession to reduce factional strife. Bears little of the doctrinal cost and receives a pacified church and a legitimating sacred order. It can change theological preference with the emperor, as it did repeatedly between 325 and 381 (Nicene under Constantine, homoian under Constantius, Nicene under Theodosius).
narrative_ontology:constraint_stakeholder(homoousios_christology__pro_nicene_reading, imperial_administration, beneficiary,
    institutional, generational, mobile, continental).

% Held imperial favor under Constantius and Valens and controlled many sees; after 381 they are expelled, their assemblies banned and their books suppressed. They bear deposition, exile, and property loss for holding the reading the settlement rejects. Some communities persist outside the empire (Gothic churches), which gives a constrained but real exit.
narrative_ontology:constraint_stakeholder(homoousios_christology__pro_nicene_reading, arian_clergy, payer,
    organized, biographical, constrained, regional).

% The homoiousians sought a compromise around 'like in substance'. They are pressed to accept the Nicene formula or be classed as heretics; many reconcile through the Cappadocian clarification of one ousia and three hypostases, while others are deposed after 381. Their cost is exclusion from a settlement they were close to.
narrative_ontology:constraint_stakeholder(homoousios_christology__pro_nicene_reading, semi_arian_clergy, payer,
    moderate, biographical, constrained, regional).

% Receive a coherent liturgical and catechetical grammar, a sense of communion, and the sacraments. They also bear tithes, the disruption of schism, and the pastoral discipline that anathemas impose on their communities; they have little say in the determinations made over them.
narrative_ontology:constraint_stakeholder(homoousios_christology__pro_nicene_reading, nicene_laity, beneficiary,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(homoousios_christology__pro_nicene_reading, nicene_laity, payer).

% Live under the same imperial religious legislation; the Theodosian settlement closes temples and penalizes sacrifice. They bear the settlement's civil coercion but have no seat in the christological dispute and no voice in the councils that define it.
narrative_ontology:constraint_stakeholder(homoousios_christology__pro_nicene_reading, non_christian_subjects, excluded,
    powerless, biographical, trapped, regional).

% Reconstruct the settlement from conciliar acts, imperial laws, and polemical literature. They compare the pro-Nicene self-account with the enforcement record and adjudicate among the readings without suffering the sanctions. Neither beneficiary nor payer.
narrative_ontology:constraint_stakeholder(homoousios_christology__pro_nicene_reading, modern_historical_theologians, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(homoousios_christology__pro_nicene_reading, nicene_episcopate).
narrative_ontology:fixing_cost_class(homoousios_christology__pro_nicene_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared christological grammar for worship, baptism, and eucharistic communion, so that scattered churches can recognize one faith across languages and jurisdictions; it also coordinates the church's relation with imperial authority by giving the state a single legitimating confession.
% TRANSFER_FUNCTION: Moves legitimacy, property, and jurisdiction from non-Nicene clergy and congregations to the Nicene episcopate aligned with the imperial administration; moves cultic authority from local communities to conciliar centers; and transfers the laity's religious allegiance and material support to the established church.
% ABSENT_VOICES: Arian and homoiousian clergy, and non-Christian subjects, would object if given a seat: they would argue that the settlement equates a particular metaphysical formula with the apostolic faith and enforces it by imperial sanction. They are found in exile, in banned assemblies, in churches outside the empire, and in the shrinking pagan cults; after 381 the councils that defined the formula were composed only of the winning party.
% DISAPPEARANCE_RATIONALE: If the homoousian settlement vanished overnight in 381, the imperial church would lose its confessional standard; the homoian and homoiousian parties would compete for the churches, the imperial administration would need a different legitimating formula, and the later history of Christology (Chalcedon and everything after) would not take this form.
% FOUNDING_PROBLEM: How the church should confess Christ as divine and yet distinct from the Father in a way that preserves worship, salvation, and the church's unity against subordinationist readings, and how to make that confession binding across a fractured, imperially sponsored church.
% FOUNDING_PROBLEM_CORROBORATION: The Nicene episcopate attests the soteriological problem from within the beneficiary set. Outside it: historians of dogma (Hanson, Ayres) attest both the genuine christological problem and its imperial-political function; Arian and homoiousian sources attest that the problem was defined in a partisan way; non-Christian subjects attest the coercive side. No source is neutral, which is why the status is contested.
narrative_ontology:disappearance_verdict(homoousios_christology__pro_nicene_reading, world_rearranges).
narrative_ontology:founding_problem_status(homoousios_christology__pro_nicene_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(homoousios_christology__pro_nicene_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(homoousios_christology__pro_nicene_reading, 'none', 1).
narrative_ontology:epsilon_provenance(homoousios_christology__pro_nicene_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(homoousios_christology__pro_nicene_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(homoousios_christology__pro_nicene_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(homoousios_christology__pro_nicene_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.72: the settlement transfers property, jurisdiction, and legitimacy, and the church's charge is decoupled from the marginal cost of its doctrinal administration. Suppression is 0.85 because persistence depends on anathema, deposition, exile, and civil law - not on the consent of the non-Nicene parties. Theater ratio 0.32: the theological function is real (catechesis, liturgy, articulation of the faith), but a substantial share of conciliar and episcopal activity is jurisdictional and imperially aligned. Accessibility collapse 0.5: Arian, homoiousian, and pagan alternatives survived through the interval, so alternatives did not fully collapse. Resistance 0.6: the non-Nicene parties actively resisted, and Nicene bishops themselves resisted when the imperial wind favored their opponents. The claimed type (tangled rope) is authored independently of these metrics: the reading's self-account is genuine coordination (rope), the structural record shows extraction riding on it (which is why the claim is tangled rope, not rope); the engine computes the final per-seat types from the authored data.
 *
 * PERSPECTIVAL GAP:
 *   From the Nicene episcopal seat the settlement is authentic consensus in the faith once delivered, enforced only against those who deny the church's worship of Christ; from the Arian and semi-Arian seats the same structure is coercive exclusion dressed as conciliar authority, in which a party that happened to hold the emperor defines the others as heretics. The laity experience the liturgy and the anathemas as ordinary church life, while the imperial administration experiences the same confession as a governability instrument. The engine derives these divergences from power, exit options, and beneficiary/victim declarations; this commentary does not adjudicate which experience is correct.
 *
 * DIRECTIONALITY LOGIC:
 *   nicene_episcopate and imperial_administration are declared beneficiaries: the settlement subsidizes them with property, jurisdiction, and legitimacy (low d, chi damped toward subsidy). arian_clergy and semi_arian_clergy are declared victims: they are the targets of anathema and expulsion (high d, high chi), and their exit is constrained - Arian communities could flee to Gothic territory or rural assemblies, but not leave the penalty behind. nicene_laity sit near symmetric: they receive the liturgy and community but bear tithes and the costs of schism. non_christian_subjects are excluded rather than coordinated; their d is high because the same civil settlement penalizes them. No directionality overrides are declared: the beneficiary/victim declarations plus exit options already produce the structural relationships, and overrides keyed to power atom could not distinguish imperial_administration from nicene_episcopate, which share the institutional level.
 *
 * MANDATROPHY ANALYSIS:
 *   The settlement's mandate - securing the church's unity in the true faith - is contested. One can argue the christological problem remains live (the relation of Christ to the Father is still a live theological question) while the imperial mechanism has outlived its function (disestablishment has ended most coercive enforcement without ending the confession). That mismatch is exactly the kind of resolution question the omegas carry. The classification prevents two errors: reading the genuine coordination function as pure extraction (the creed did produce a shared grammar of worship across churches, and it survived the loss of empire), and reading the extraction as pure coordination (the anathemas served episcopal privilege and imperial cohesion, and the losers' voices were structurally excluded). The tangled-rope claim records both, and the metrics record the extraction side independently.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_underdetermination,
    'Which reading of the homoousios kernel is being classified: the pro-Nicene, the Arian, or the semi-Arian?',
    'Comparative classification across the three linked constraint stories; each reading''s own epsilon and beneficiary/victim structure is evaluated separately and the results compared, rather than averaged.',
    'The kernel''s classification is reading-indexed. Under the Arian reading the same imperial-church machinery would appear as a persecuting power (high d for Nicene bishops, low d for Arians), inverting directionality. This story cannot adjudicate the kernel; it classifies one reading.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_underdetermination, conceptual, 'Kernel contest: this is one of three readings; classification is reading-indexed.').

omega_variable(
    homoousios_semantic_ambiguity,
    'Does homoousios assert numerical identity of substance with the Father, or only generic sameness of kind?',
    'Historical semantics of the term before and after Nicaea (its earlier condemnation at Antioch in 268 for Sabellian/materialist implications), and the Cappadocian clarification of one ousia and three hypostases.',
    'If generic sameness, the pro-Nicene reading''s claim to ''identical divine substance'' overstates the formula''s content and the anathemas against homoiousios lose their justification. If numerical identity, the settlement really does exclude the semi-Arian compromise.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(homoousios_semantic_ambiguity, conceptual, 'Whether the formula means numerical or generic unity of substance.').

omega_variable(
    coercion_versus_consensus,
    'How much of the settlement''s persistence is imperial coercion, and how much is genuine convergence of the churches?',
    'Post-enforcement persistence: the creed survived disestablishment and the collapse of imperial power; compare with the fate of non-Nicene communities that lost state support. Also examine council attendance and the number of bishops who accepted under pressure versus conviction.',
    'If coercion dominates, extractiveness should be read higher and the coordination function discounted; if consensus dominates, the coordination component is real and epsilon lower. This determines whether the settlement sits closer to rope or snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_versus_consensus, empirical, 'Coercion versus consensus in the settlement''s persistence.').

omega_variable(
    suppression_structural_or_internalized,
    'Is the suppression of non-Nicene dissent structural (law, exile, property loss) or internalized (clergy and laity accepting the settlement as their own faith)?',
    'Compare post-exile trajectories: bishops who accepted the settlement under Constantius and those who refused; the persistence of Arian communities outside the empire; and lay adherence in regions with different imperial policies.',
    'If internalized, effective suppression outlasts the coercive machinery and the victims carry the constraint with them; if structural, the extraction ends with disestablishment.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_or_internalized, empirical, 'Structural versus internalized suppression of dissent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(homoousios_christology__pro_nicene_reading, 325, 381).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(homo_tr_t325, homoousios_christology__pro_nicene_reading, theater_ratio, 325, 0.1).
narrative_ontology:measurement(homo_tr_t337, homoousios_christology__pro_nicene_reading, theater_ratio, 337, 0.12).
narrative_ontology:measurement(homo_tr_t341, homoousios_christology__pro_nicene_reading, theater_ratio, 341, 0.15).
narrative_ontology:measurement(homo_tr_t350, homoousios_christology__pro_nicene_reading, theater_ratio, 350, 0.18).
narrative_ontology:measurement(homo_tr_t359, homoousios_christology__pro_nicene_reading, theater_ratio, 359, 0.21).
narrative_ontology:measurement(homo_tr_t370, homoousios_christology__pro_nicene_reading, theater_ratio, 370, 0.25).
narrative_ontology:measurement(homo_tr_t381, homoousios_christology__pro_nicene_reading, theater_ratio, 381, 0.32).

% Extraction over time
narrative_ontology:measurement(homo_be_t325, homoousios_christology__pro_nicene_reading, base_extractiveness, 325, 0.3).
narrative_ontology:measurement(homo_be_t337, homoousios_christology__pro_nicene_reading, base_extractiveness, 337, 0.35).
narrative_ontology:measurement(homo_be_t341, homoousios_christology__pro_nicene_reading, base_extractiveness, 341, 0.42).
narrative_ontology:measurement(homo_be_t350, homoousios_christology__pro_nicene_reading, base_extractiveness, 350, 0.48).
narrative_ontology:measurement(homo_be_t359, homoousios_christology__pro_nicene_reading, base_extractiveness, 359, 0.54).
narrative_ontology:measurement(homo_be_t370, homoousios_christology__pro_nicene_reading, base_extractiveness, 370, 0.6).
narrative_ontology:measurement(homo_be_t381, homoousios_christology__pro_nicene_reading, base_extractiveness, 381, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(homo_su_t325, homoousios_christology__pro_nicene_reading, suppression_requirement, 325, 0.25).
narrative_ontology:measurement(homo_su_t337, homoousios_christology__pro_nicene_reading, suppression_requirement, 337, 0.32).
narrative_ontology:measurement(homo_su_t341, homoousios_christology__pro_nicene_reading, suppression_requirement, 341, 0.42).
narrative_ontology:measurement(homo_su_t350, homoousios_christology__pro_nicene_reading, suppression_requirement, 350, 0.55).
narrative_ontology:measurement(homo_su_t359, homoousios_christology__pro_nicene_reading, suppression_requirement, 359, 0.66).
narrative_ontology:measurement(homo_su_t370, homoousios_christology__pro_nicene_reading, suppression_requirement, 370, 0.72).
narrative_ontology:measurement(homo_su_t381, homoousios_christology__pro_nicene_reading, suppression_requirement, 381, 0.85).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(homoousios_christology__pro_nicene_reading, identity_coordination).
narrative_ontology:affects_constraint(homoousios_christology__pro_nicene_reading, homoousios_christology__arian_reading).
narrative_ontology:affects_constraint(homoousios_christology__pro_nicene_reading, homoousios_christology__semi_arian_reading).

% DUAL FORMULATION NOTE:
% The homoousios kernel is decomposed into three readings (pro-Nicene, Arian, semi-Arian); each is a separate constraint with its own epsilon and beneficiary/victim structure. The pro-Nicene reading is the one that captured the imperial-church settlement and therefore the enforcement machinery; the sibling readings are linked here rather than folded into this story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
