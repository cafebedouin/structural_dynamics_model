% ============================================================================
% CONSTRAINT STORY: homoousios_christology__semi_arian_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_homoousios_christology__semi_arian_reading, []).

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
 *   constraint_id: homoousios_christology__semi_arian_reading
 *   human_readable: Homoiousian (Like-Substance) Christology and Conciliar Enforcement
 *   domain: historical_theology/ecclesiastical_politics
 *
 * SUMMARY:
 *   The homoousios kernel is the fourth-century church's contested commitment
 *   about how to say that the Son is divine. This story is the semi-Arian
 *   reading: the Homoiousian party of Basil of Ancyra and George of Laodicea,
 *   which from the Dedication council of Antioch (341) to the synod of Ancyra
 *   (358) proposed 'like the Father in substance' as a scriptural middle way
 *   between the homoousios (feared as Sabellian or materialist) and the Arian
 *   denial of the Son's generation. Interval mapping: 0 = 325 (Nicaea), 16 =
 *   341 (Antioch), 33 = 358 (Ancyra), 34 = 359 (Rimini/Seleucia), 35 = 360
 *   (Constantinople), 56 = 381 (Constantinople). By this reading's own lights
 *   the imperial-creedal arrangement does real coordination work - a formula
 *   broad enough to hold the church together while preserving the persons -
 *   and does real extraction: deposition, exile, formula churn, and a laity
 *   that bears the costs without a seat. It was absorbed into the pro-Nicene
 *   settlement after 381, when the ousia/hypostasis distinction answered much
 *   of its objection and the Pneumatomachian remnant was excluded.
 *
 * KEY AGENTS:
 *   - imperial_court: agenda setter and structural beneficiary (institutional/arbitrage) - convenes councils, deposes bishops, promulgates and switches formulas
 *   - homoiousian_episcopate: agenda setter and beneficiary, later target (organized/constrained) - administers the like-substance formula and collects its sees
 *   - pro_nicene_bishops: primary target (organized/constrained) - deposed and exiled for refusing the formula, vindicated at 381
 *   - anomoean_clergy: target and excluded (moderate/constrained) - the 'like' clause is aimed at their 'unlike'
 *   - ordinary_clergy_and_laity: diffuse target (powerless/constrained) - sign successive formulas, hold no conciliar seat
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(homoousios_christology__semi_arian_reading, 0.52).
domain_priors:suppression_score(homoousios_christology__semi_arian_reading, 0.58).
domain_priors:theater_ratio(homoousios_christology__semi_arian_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(homoousios_christology__semi_arian_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(homoousios_christology__semi_arian_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(homoousios_christology__semi_arian_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(homoousios_christology__semi_arian_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(homoousios_christology__semi_arian_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(homoousios_christology__semi_arian_reading, tangled_rope).
narrative_ontology:human_readable(homoousios_christology__semi_arian_reading, "Homoiousian (Like-Substance) Christology and Conciliar Enforcement").
narrative_ontology:topic_domain(homoousios_christology__semi_arian_reading, "historical_theology/ecclesiastical_politics").

domain_priors:requires_active_enforcement(homoousios_christology__semi_arian_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(homoousios_christology__semi_arian_reading, '7f374afb-360c-41b3-b0a9-c8c6e722fcbd').
narrative_ontology:cs_kernel_codification('7f374afb-360c-41b3-b0a9-c8c6e722fcbd', formalized).
narrative_ontology:cs_authority_grounding('7f374afb-360c-41b3-b0a9-c8c6e722fcbd', lineage).
narrative_ontology:cs_interpretation_layer_present('7f374afb-360c-41b3-b0a9-c8c6e722fcbd').
narrative_ontology:cs_reading_relation('7f374afb-360c-41b3-b0a9-c8c6e722fcbd', homoousios_christology__pro_nicene_reading, influences).
narrative_ontology:cs_reading_relation('7f374afb-360c-41b3-b0a9-c8c6e722fcbd', homoousios_christology__arian_reading, forecloses).
narrative_ontology:cs_axiom('7f374afb-360c-41b3-b0a9-c8c6e722fcbd', foundational, likeness_of_ousia_grounds_true_sonship).
narrative_ontology:cs_axiom_status(likeness_of_ousia_grounds_true_sonship, holdable).
narrative_ontology:cs_axiom_grounding('7f374afb-360c-41b3-b0a9-c8c6e722fcbd', likeness_of_ousia_grounds_true_sonship, theological).
narrative_ontology:cs_axiom('7f374afb-360c-41b3-b0a9-c8c6e722fcbd', secondary, homoousios_collapses_the_persons).
narrative_ontology:cs_axiom_status(homoousios_collapses_the_persons, overridden).
narrative_ontology:cs_axiom_grounding('7f374afb-360c-41b3-b0a9-c8c6e722fcbd', homoousios_collapses_the_persons, theological).
narrative_ontology:cs_reference_frame('7f374afb-360c-41b3-b0a9-c8c6e722fcbd', likeness_preserves_personal_distinction).
narrative_ontology:cs_drift_state('7f374afb-360c-41b3-b0a9-c8c6e722fcbd', constantinopolitan_settlement_381, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('7f374afb-360c-41b3-b0a9-c8c6e722fcbd', '').
narrative_ontology:cs_kernel_id(homoousios_christology__semi_arian_reading, homoousios_christology).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(homoousios_christology__semi_arian_reading, homoiousian_episcopate).
narrative_ontology:constraint_beneficiary(homoousios_christology__semi_arian_reading, imperial_court).
narrative_ontology:constraint_victim(homoousios_christology__semi_arian_reading, pro_nicene_bishops).
narrative_ontology:constraint_victim(homoousios_christology__semi_arian_reading, anomoean_clergy).
narrative_ontology:constraint_victim(homoousios_christology__semi_arian_reading, ordinary_clergy_and_laity).
narrative_ontology:constraint_vindicates(homoousios_christology__semi_arian_reading, ousia_hypostasis_distinction).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The consistory of Constantius II (and later of Theodosius) convenes the councils, ratifies and promulgates formulas, and enforces them by deposition and exile. It seeks a single compliant church and treats doctrinal settlement as statecraft; it can switch formulas and factions as expedience dictates, backing the Homoiousians around 358, the Homoians in 359-360, and the Nicenes after 381. It is never trapped by any one theology and bears little of the cost of the settlement it imposes.
narrative_ontology:constraint_stakeholder(homoousios_christology__semi_arian_reading, imperial_court, agenda_setter,
    institutional, generational, arbitrage, continental).

% Basil of Ancyra, George of Laodicea and their allies administer the like-substance formula, convene the synod of Ancyra in 358, and lobby the court for its adoption. Sees and influence flow to them while it prevails; they are deposed when the Homoian party wins in 360. Their exit is constrained by their own stakes: signing another formula, or losing their sees and their version of the faith together.
narrative_ontology:constraint_stakeholder(homoousios_christology__semi_arian_reading, homoiousian_episcopate, agenda_setter,
    organized, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(homoousios_christology__semi_arian_reading, homoiousian_episcopate, beneficiary).

% Athanasius, Liberius, Hilary and their allies refuse the like-substance formula as insufficient and are deposed, exiled, or pressed to sign. They bear the enforcement directly: communion, sees and physical location depend on the emperor's pleasure, and their resistance is what the formula's suppression exists to overcome. Their cause is vindicated at Constantinople in 381.
narrative_ontology:constraint_stakeholder(homoousios_christology__semi_arian_reading, pro_nicene_bishops, payer,
    organized, biographical, constrained, continental).

% Aetius, Eunomius and their followers hold the Son to be unlike the Father. The 'like' clause of the Homoiousian formula is aimed directly at them; they are condemned at Ancyra and pressed out of communion without a seat at the councils that define the terms. They carry the cost of a formula they had no part in drafting.
narrative_ontology:constraint_stakeholder(homoousios_christology__semi_arian_reading, anomoean_clergy, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(homoousios_christology__semi_arian_reading, anomoean_clergy, excluded).

% Parish clergy and congregations must consent to successive formulas and absorb the consequences of their bishop's deposition: interrupted communion, imperial pressure, and the risk of being on the wrong side of the next council. They have no seat at any council and no realistic exit from the communion whose terms are set elsewhere.
narrative_ontology:constraint_stakeholder(homoousios_christology__semi_arian_reading, ordinary_clergy_and_laity, payer,
    powerless, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(homoousios_christology__semi_arian_reading, homoiousian_episcopate).
narrative_ontology:fixing_cost_class(homoousios_christology__semi_arian_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared doctrinal formula and vocabulary - the Son is like the Father in substance, generated rather than made - that lets bishops who reject both the homoousios (as Sabellian or materialist) and the Arian 'created out of nothing' remain in one communion, while preserving a distinction between Father and Son that a one-substance formula seemed to threaten.
% TRANSFER_FUNCTION: Moves ecclesial office, communion and imperial favor: sees and legitimacy flow to those who sign the current formula, while deposition, exile and loss of revenues flow to those who refuse. Beneath the doctrinal language, church property and episcopal jurisdiction follow the recognized communion.
% ABSENT_VOICES: Laypeople and lower clergy, who bear the formula-churn without a seat at any council; the Anomoeans, condemned by the 'like' clause and later excluded from the settlement; and those who would deny the Spirit's divinity, whose position the Homoiousian coalition carried without resolving and who were excluded at Constantinople in 381. No woman's voice appears in the conciliar record at all.
% DISAPPEARANCE_RATIONALE: Communion boundaries, episcopal sees and the creedal text of the church are organized around the outcome of this contest; had the imperial-creedal arrangement vanished, the Nicene-Constantinopolitan settlement and the later Trinitarian doctrine would not exist as they do. The rearrangement is contingent: the like-substance formula could have become the settlement instead.
% FOUNDING_PROBLEM: How to state the relation of the Son to the Father after Arius without either collapsing the persons (the Sabellian worry) or denying the Son's true divinity (the Arian alternative), and how to hold communion together under imperial pressure for a single formula.
% FOUNDING_PROBLEM_CORROBORATION: Pro-Nicene witnesses (Basil of Caesarea, Gregory of Nazianzus, and the council of 381) attest that the problem was resolved by the ousia/hypostasis distinction and the expanded creed. The Homoiousian and Pneumatomachian remnant attests that the homoousios formula still invites the Sabellian misreading and that the Spirit's divinity was settled by exclusion rather than argument. Modern historians (for instance Ayres on the formation of pro-Nicene theology) dispute how far the Homoiousian position was continuous with the settlement. No seat outside the benefiting parties attests the founding problem's status as settled at the moment it was decided.
narrative_ontology:disappearance_verdict(homoousios_christology__semi_arian_reading, world_rearranges).
narrative_ontology:founding_problem_status(homoousios_christology__semi_arian_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(homoousios_christology__semi_arian_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(homoousios_christology__semi_arian_reading, 'none', 1).
narrative_ontology:epsilon_provenance(homoousios_christology__semi_arian_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(homoousios_christology__semi_arian_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(homoousios_christology__semi_arian_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(homoousios_christology__semi_arian_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.52) is moderate: the formula is broad and its theological work is real, but its persistence rides on imperial deposition and exile. Suppression (0.58) exceeds extractiveness because refusing the formula costs a bishop his see and his location. Theater (0.32) is moderate: the councils do genuine doctrinal work, yet the sequence of formulas from 341 to 360 is also a performance of imperial loyalty - the ratio climbs from 0.14 at Nicaea to 0.46 at 360 and falls at the settlement. Accessibility collapse (0.45) is low-to-moderate because alternatives (homoousios, homoios, anomoios) remained available throughout: this is a contest among live options, not a closing of the field. Resistance (0.60) is substantial - the Nicenes, the Anomoeans and finally the Homoiousians themselves resisted the enforced settlement. All three series share one time grid, so no metric's end-state is substituted into an earlier row. The claimed type is authored independently of the metrics: I judge the arrangement genuinely hybrid, and the numbers describe its operation without being tuned to produce that classification.
 *
 * PERSPECTIVAL GAP:
 *   From the Homoiousian seat the arrangement is coordination: a formula wide enough to include bishops who feared both Sabellianism and Arianism, enforced only as any conciliar settlement must be. From the pro-Nicene seat the same arrangement is extraction: a doctrinally insufficient formula imposed by a court that exiled the defenders of Nicaea. From the ordinary laity it is an imposition neither understood nor consented to. The engine computes these divergences from the seat data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   imperial_court sits near the beneficiary end: it consumes the church's compliance and bears little of the cost. pro_nicene_bishops, anomoean_clergy and ordinary_clergy_and_laity sit near the target end - deposition, exile, coerced consent - with the laity the most trapped because they are powerless and have no exit. The homoiousian_episcopate is genuinely mixed: it collects sees while the formula prevails and is deposed when it does not, which the beneficiary declaration records rather than resolves. No directionality override is authored, because the beneficiary/victim declarations plus exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The Homoiousian mandate was to reconcile the church on a formula preserving both the Son's divinity and the personal distinction. After 381 the reconciliation was achieved on other terms - the ousia/hypostasis distinction and the expanded creed - while the Pneumatomachian remnant was excluded; the mandate outlived its institutional carrier. Classifying the arrangement as tangled_rope rather than rope keeps the imperial coercion in view; classifying it as tangled_rope rather than snare keeps the genuine theological coordination in view. The R5 mismatch consumer reads founding_problem_status (contested) against disappearance_verdict (world_rearranges): no capture flag arises because the status is not authored dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly does the semi-Arian reading disagree with its siblings: in the semantics of ousia (likeness versus identity), in the number of hypostases, or in the authority of the term homoousios itself?',
    'Compare the Homoiousian synodal letters (Ancyra 358) with the pro-Nicene corpus (Athanasius, the Cappadocians) and the Arian/Eunomian corpus, locating which propositions each party denies outright and which it reinterprets.',
    'If the disagreement is chiefly about the semantics of a single term, the readings are closer to coexisting interpretations of one commitment; if it is about the identity of the Son''s substance, the readings are mutually exclusive and the effective extraction of the shared arrangement differs by reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'The reading-relative location of the homoousios disagreement.').

omega_variable(
    enforcement_epsilon_relative_to_nicene,
    'Is the Homoiousian formula''s enforcement cost genuinely lower than the pro-Nicene formula''s, or does the apparent difference only track which party held imperial favor at the time?',
    'Count depositions and exiles under Homoiousian-ascendant councils (358-359) against those under Nicene-ascendant periods (325-341, 381 onward) at comparable institutional power.',
    'If the difference is an artifact of power, the semi-Arian reading''s lower extractiveness is not a property of the formula''s inclusiveness; if it is genuine, the broader formula really did require less coercion to hold.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(enforcement_epsilon_relative_to_nicene, empirical, 'Whether the semi-Arian formula is intrinsically less coercive than the pro-Nicene one.').

omega_variable(
    absorption_or_suppression,
    'Was the post-381 settlement a genuine absorption of the Homoiousian concern (the ousia/hypostasis distinction answering it) or a suppression that left the concern unaddressed?',
    'Trace which Homoiousians accepted 381 and on what terms, and whether the Pneumatomachi''s exclusion addressed or evaded the shared concern about the Spirit.',
    'Absorption supports a coordination reading of the arrangement; suppression supports an extraction reading. It also determines whether the founding problem is dead or contested.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(absorption_or_suppression, conceptual, 'Whether 381 absorbed or suppressed the Homoiousian position.').

omega_variable(
    homoousios_semantics,
    'Did homoousios in fact imply Sabellianism or material emanation as the Homoiousians feared, or was that a misreading of the Nicene term?',
    'Examine Athanasius''s and the Cappadocians'' usage: whether they taught a numerical identity that collapses the persons, or a shared divine nature consistent with three hypostases.',
    'If the fear was well-grounded, the Homoiousian resistance was a genuine coordination move protecting a real distinction; if it was a misreading, the resistance was a factional position dressed as a theological concern.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(homoousios_semantics, conceptual, 'Whether the Homoiousian objection to homoousios was theologically substantive.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(homoousios_christology__semi_arian_reading, 0, 56).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(homo_tr_t0, homoousios_christology__semi_arian_reading, theater_ratio, 0, 0.14).
narrative_ontology:measurement(homo_tr_t16, homoousios_christology__semi_arian_reading, theater_ratio, 16, 0.24).
narrative_ontology:measurement(homo_tr_t33, homoousios_christology__semi_arian_reading, theater_ratio, 33, 0.32).
narrative_ontology:measurement(homo_tr_t34, homoousios_christology__semi_arian_reading, theater_ratio, 34, 0.42).
narrative_ontology:measurement(homo_tr_t35, homoousios_christology__semi_arian_reading, theater_ratio, 35, 0.46).
narrative_ontology:measurement(homo_tr_t56, homoousios_christology__semi_arian_reading, theater_ratio, 56, 0.32).

% Extraction over time
narrative_ontology:measurement(homo_be_t0, homoousios_christology__semi_arian_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(homo_be_t16, homoousios_christology__semi_arian_reading, base_extractiveness, 16, 0.4).
narrative_ontology:measurement(homo_be_t33, homoousios_christology__semi_arian_reading, base_extractiveness, 33, 0.5).
narrative_ontology:measurement(homo_be_t34, homoousios_christology__semi_arian_reading, base_extractiveness, 34, 0.56).
narrative_ontology:measurement(homo_be_t35, homoousios_christology__semi_arian_reading, base_extractiveness, 35, 0.6).
narrative_ontology:measurement(homo_be_t56, homoousios_christology__semi_arian_reading, base_extractiveness, 56, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(homo_su_t0, homoousios_christology__semi_arian_reading, suppression_requirement, 0, 0.22).
narrative_ontology:measurement(homo_su_t16, homoousios_christology__semi_arian_reading, suppression_requirement, 16, 0.38).
narrative_ontology:measurement(homo_su_t33, homoousios_christology__semi_arian_reading, suppression_requirement, 33, 0.52).
narrative_ontology:measurement(homo_su_t34, homoousios_christology__semi_arian_reading, suppression_requirement, 34, 0.66).
narrative_ontology:measurement(homo_su_t35, homoousios_christology__semi_arian_reading, suppression_requirement, 35, 0.7).
narrative_ontology:measurement(homo_su_t56, homoousios_christology__semi_arian_reading, suppression_requirement, 56, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(homoousios_christology__semi_arian_reading, identity_coordination).
narrative_ontology:affects_constraint(homoousios_christology__semi_arian_reading, pro_nicene_reading).
narrative_ontology:affects_constraint(homoousios_christology__semi_arian_reading, arian_reading).

% DUAL FORMULATION NOTE:
% The homoousios kernel decomposes into three readings that share a referent but differ in effective extraction: the Arian reading (Son created), the semi-Arian reading (like substance) and the pro-Nicene reading (same substance). This story is the semi-Arian member; the other two are separate constraint stories linked here. The readings are not measurement variants of one constraint - their beneficiary/victim structures and enforcement profiles differ - so they are authored as a family rather than as one story with a parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
