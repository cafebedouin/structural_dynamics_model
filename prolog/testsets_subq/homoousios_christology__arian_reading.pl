% ============================================================================
% CONSTRAINT STORY: homoousios_christology__arian_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_homoousios_christology__arian_reading, []).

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
 *   constraint_id: homoousios_christology__arian_reading
 *   human_readable: Arian Reading of the Homoousios Kernel: The Son Is Created and Subordinate
 *   domain: religious/political
 *
 * SUMMARY:
 *   This constraint is the Arian reading of the homoousios kernel: the claim
 *   that the Son is created, subordinate to the Father, and not of identical
 *   substance with him. In the fourth century the reading was carried by a
 *   network of non-Nicene bishops who composed creedal formulas at Antioch,
 *   Sirmium, Rimini and Constantinople, backed at times by the imperial
 *   court, and it governed churches across the eastern empire between roughly
 *   350 and 379. Its defenders presented it as scriptural conservatism and as
 *   guardian of the Father's monarchia; its Nicene opponents presented it as
 *   a denial of the Son's divinity. The metrics describe the arrangement's
 *   operation, not its truth: it coordinated a real theological community and
 *   it also transferred sees, buildings and communion rights from Nicene
 *   clergy and congregations to conforming bishops, with the imperial court
 *   as enforcement apparatus and one of the beneficiaries. This is one
 *   reading of a contested kernel, not the kernel: the pro-Nicene and
 *   semi-Arian readings are separate constraints with separate beneficiary
 *   sets and separate epsilon values.
 *
 * KEY AGENTS:
 *   - Homoian episcopate: administers the creedal standard and collects the sees vacated by Nicene exiles (organized/constrained)
 *   - Imperial court: convenes councils, exiles bishops, reverses policy at will (institutional/arbitrage)
 *   - Nicene clergy: deposed and exiled, retain popular support and return (organized/constrained)
 *   - Nicene congregations: lose their buildings and are pressed into communion (powerless/trapped)
 *   - Arian lay communities: receive the theology and bear the reversals (powerless/constrained)
 *   - Gothic Arian churches: missionary network outside imperial reach (moderate/mobile)
 *   - Modern church historians: reconstruct the parties and contest the label (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(homoousios_christology__arian_reading, 0.52).
domain_priors:suppression_score(homoousios_christology__arian_reading, 0.58).
domain_priors:theater_ratio(homoousios_christology__arian_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(homoousios_christology__arian_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(homoousios_christology__arian_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(homoousios_christology__arian_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(homoousios_christology__arian_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(homoousios_christology__arian_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(homoousios_christology__arian_reading, tangled_rope).
narrative_ontology:human_readable(homoousios_christology__arian_reading, "Arian Reading of the Homoousios Kernel: The Son Is Created and Subordinate").
narrative_ontology:topic_domain(homoousios_christology__arian_reading, "religious/political").

domain_priors:requires_active_enforcement(homoousios_christology__arian_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(homoousios_christology__arian_reading, '3ac268b7-5ad6-484e-9855-e41333790127').
narrative_ontology:cs_kernel_codification('3ac268b7-5ad6-484e-9855-e41333790127', fixed_text).
narrative_ontology:cs_authority_grounding('3ac268b7-5ad6-484e-9855-e41333790127', distributed).
narrative_ontology:cs_reading_relation('3ac268b7-5ad6-484e-9855-e41333790127', homoousios_christology__pro_nicene_reading, forecloses).
narrative_ontology:cs_reading_relation('3ac268b7-5ad6-484e-9855-e41333790127', homoousios_christology__semi_arian_reading, influences).
narrative_ontology:cs_axiom('3ac268b7-5ad6-484e-9855-e41333790127', foundational, son_is_created_and_has_a_beginning).
narrative_ontology:cs_axiom_status(son_is_created_and_has_a_beginning, holdable).
narrative_ontology:cs_axiom_grounding('3ac268b7-5ad6-484e-9855-e41333790127', son_is_created_and_has_a_beginning, theological).
narrative_ontology:cs_axiom('3ac268b7-5ad6-484e-9855-e41333790127', secondary, ousia_formulas_are_unscriptural_innovations).
narrative_ontology:cs_axiom_status(ousia_formulas_are_unscriptural_innovations, holdable).
narrative_ontology:cs_axiom_grounding('3ac268b7-5ad6-484e-9855-e41333790127', ousia_formulas_are_unscriptural_innovations, conventional).
narrative_ontology:cs_reference_frame('3ac268b7-5ad6-484e-9855-e41333790127', scriptural_monarchia_of_the_father).
narrative_ontology:cs_drift_state('3ac268b7-5ad6-484e-9855-e41333790127', post_nicene_creedal_settlement, gap(repudiation_pressure, severe, true)).
narrative_ontology:cs_created_at('3ac268b7-5ad6-484e-9855-e41333790127', '').
narrative_ontology:cs_kernel_id(homoousios_christology__arian_reading, homoousios_christology).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(homoousios_christology__arian_reading, arian_episcopate).
narrative_ontology:constraint_beneficiary(homoousios_christology__arian_reading, imperial_court).
narrative_ontology:constraint_beneficiary(homoousios_christology__arian_reading, arian_lay_communities).
narrative_ontology:constraint_beneficiary(homoousios_christology__arian_reading, gothic_arian_churches).
narrative_ontology:constraint_victim(homoousios_christology__arian_reading, nicene_clergy).
narrative_ontology:constraint_victim(homoousios_christology__arian_reading, nicene_congregations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(homoousios_christology__arian_reading, arian_lay_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Composes and ratifies the creedal formulas at Antioch, Sirmium, Rimini and Constantinople, and occupies the sees vacated by deposed Nicene bishops. Its authority depends on imperial convening power and on the court's willingness to exile nonconformists; a bishop who loses court favor loses his see, so its exit is constrained by the same power it administers.
narrative_ontology:constraint_stakeholder(homoousios_christology__arian_reading, arian_episcopate, agenda_setter,
    organized, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(homoousios_christology__arian_reading, arian_episcopate, beneficiary).

% Convenes councils, ratifies or annuls their creeds, and enforces communion by edict, confiscation and exile, treating doctrinal uniformity as a condition of political order. It can reverse policy at will and does: it backs the Homoians under Constantius and Valens, tolerates the Nicenes under Julian, and abandons the Homoians after 378. It holds arbitrage over every other seat.
narrative_ontology:constraint_stakeholder(homoousios_christology__arian_reading, imperial_court, agenda_setter,
    institutional, generational, arbitrage, continental).

% Deposed, exiled and replaced in their sees; Athanasius alone goes into exile five times. They keep networks of popular support in Alexandria, in Rome, and among the monks, and they can sometimes return, but every return is hostage to a court reversal, so exit is constrained rather than trapped.
narrative_ontology:constraint_stakeholder(homoousios_christology__arian_reading, nicene_clergy, payer,
    organized, biographical, constrained, continental).

% Have their church buildings handed to Arian clergy and are pressed into communion with clergy they regard as heretical. They have no standing in the councils that decide their worship; their only leverage is refusal, riot, and appeal to a bishop in exile.
narrative_ontology:constraint_stakeholder(homoousios_christology__arian_reading, nicene_congregations, payer,
    powerless, immediate, trapped, local).

% Receive preaching, liturgy and pastoral care from Arian clergy, and a coherent account of the Son's mediatorial role. They also bear the costs of the settlement's reversals: when the court changes, their churches are taken in turn, and after 381 they are the ones governed as heretics.
narrative_ontology:constraint_stakeholder(homoousios_christology__arian_reading, arian_lay_communities, beneficiary,
    powerless, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(homoousios_christology__arian_reading, arian_lay_communities, payer).

% Receive the Arian mission: Ulfilas is consecrated in 341 and translates scripture into Gothic, and Gothic and Vandal kingdoms later protect the communities outside the empire. They are the seat for which the imperial settlement matters least, because their patronage is not the court and they outlast its reversal.
narrative_ontology:constraint_stakeholder(homoousios_christology__arian_reading, gothic_arian_churches, beneficiary,
    moderate, generational, mobile, regional).

% Reconstruct the fourth-century parties from conciliar acts, polemic and imperial rescripts, and contest the labels: whether 'Arian' names a coherent party or a Nicene polemical category, and how much of the Homoian ascendancy was theology rather than court politics.
narrative_ontology:constraint_stakeholder(homoousios_christology__arian_reading, modern_church_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(homoousios_christology__arian_reading, arian_episcopate).
narrative_ontology:fixing_cost_class(homoousios_christology__arian_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sustains a common creed, liturgy and episcopal order across a network of churches on scriptural grounds, while preserving the Father's unique ingenerate authority and the Son's genuine role as mediator of creation; it also coordinates the church's relation with imperial authority.
% TRANSFER_FUNCTION: Moves ecclesiastical office, church buildings and communion rights from Nicene clergy and congregations to conforming bishops, and moves imperial legitimacy to the episcopate in exchange for doctrinal conformity; after 381 the flow reverses.
% ABSENT_VOICES: Nicene congregations have no seat at the councils that define their communion; the homoiousian middle is squeezed out at Rimini and Constantinople in 360; the Gothic churches never appear in the imperial councils at all. The laity of every party are represented only by their bishops.
% DISAPPEARANCE_RATIONALE: If the Arian reading's authority structure vanished overnight, the Homoian episcopate loses its sees, the Gothic and Vandal churches lose their theological basis, and the fourth-century conciliar machinery loses one of its two poles; the Nicene settlement would have arrived earlier and with a different definition, and the imperial church would not have been forced to specify what ousia language is for.
% FOUNDING_PROBLEM: How to keep faith in one God while affirming the Son's real role in creation and salvation, and how to do it with scriptural language rather than the ousia vocabulary of the philosophers.
% FOUNDING_PROBLEM_CORROBORATION: The Homoian bishops attest the problem is live, holding that the homoousios formula threatens the Father's monarchia and is unscriptural; Nicene theologians and the post-381 councils attest that it was answered differently, not dissolved; church historians outside both parties attest that the exegetical problem was genuine while the Homoian settlement was carried by court politics.
narrative_ontology:disappearance_verdict(homoousios_christology__arian_reading, world_rearranges).
narrative_ontology:founding_problem_status(homoousios_christology__arian_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(homoousios_christology__arian_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(homoousios_christology__arian_reading, 'none', 1).
narrative_ontology:epsilon_provenance(homoousios_christology__arian_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(homoousios_christology__arian_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(homoousios_christology__arian_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(homoousios_christology__arian_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate-high (0.52) rather than maximal because the arrangement's costs fall unevenly: Nicene clergy and congregations bear the confiscations and exiles, while Arian lay communities receive genuine pastoral goods and Gothic churches receive a missionary network that outlives the empire. Suppression (0.58) is the authored structural property of the arrangement's coercive side - imperial councils, deposition, exile - and is not scaled by anything. Resistance (0.70) is high because the Nicene party was organized, held popular support in the major cities, and returned repeatedly from exile. Accessibility collapse (0.38) is low: alternatives never closed for anyone, since the Nicene reading survived in monasteries and in the west throughout the interval. Theater (0.42) rises across the interval because conciliar formulas multiply while the actual settlement is increasingly determined by court favor. The temporal series runs on one shared grid (0, 10, 20, 30, 40, 50, 63), so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the imperial court and the Homoian episcopate the arrangement is genuine coordination: a scriptural theology that preserves monotheism, backed by a political order that needs a unified church. From the Nicene congregations whose buildings were handed over, the same structure is coercion dressed in doctrinal vocabulary. The engine computes each seat's type from the structural data; the authored claim does not adjudicate between the seats.
 *
 * DIRECTIONALITY LOGIC:
 *   The Homoian episcopate is the seat where the gains demonstrably land: it occupies the sees and receives the revenues vacated by Nicene exiles, which is why gain_flow names it rather than reporting diffuse receipt. The imperial court is declared a beneficiary but is also partly captured: it appears to hold arbitrage over every other seat, yet its legitimacy is hostage to the settlement it enforces, so an institutional override raises its directionality from the beneficiary end (about 0.15 by derivation) to 0.35. Nicene clergy and congregations are the targets: they pay the transfer, and their exit runs from constrained (clergy, who can return) to trapped (congregations, who cannot). Arian lay communities sit near symmetric: they receive the theology and carry the reversals. Gothic churches are beneficiaries with mobile exit, since their patronage is not the imperial court.
 *
 * MANDATROPHY ANALYSIS:
 *   The Arian reading's institutional form atrophied after 381 inside the empire, but its founding problem - how to keep monotheism and the Son's real mediatorial role - is contested rather than dead, so this is not a mandatrophy case and no mandatrophy_resolved flag is declared. The classification matters because the same evidence supports two mislabelings. Read as pure rope, the imperial councils and confiscations disappear into 'the church working out its doctrine'; read as pure snare, the genuine exegetical tradition and the two-century Gothic persistence disappear into 'imperial coercion'. Tangled rope keeps both: a real coordination function and a real asymmetric transfer, held together by active enforcement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This story is one reading (arian) of the homoousios_christology kernel. Which structural elements would change if the pro-Nicene or semi-Arian reading were the one instantiated?',
    'Compare the three readings'' files: the beneficiary set (which episcopate collects the sees), the victim set (which clergy and congregations are dispossessed), and the epsilon value all shift with the reading.',
    'Classification is reading-indexed: under the pro-Nicene reading the same imperial machinery would show a different epsilon and a different beneficiary seat; the Arian reading''s epsilon is a property of this reading, not of the kernel.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Reading-indexical framing of the homoousios kernel.').

omega_variable(
    imperial_coercion_vs_theological_traction,
    'Did the Arian reading persist because of imperial enforcement, or because it answered a real exegetical and theological problem?',
    'Compare the imperial Homoian establishment, which collapsed within a decade of losing the court after 378, with the Gothic Arian churches, which persisted for two centuries without imperial backing, and examine the pre-Nicene subordinationist exegetical tradition.',
    'If coercion dominates, the constraint is snare-like (extraction with a coordination cover); if traction dominates, it is rope-like (coordination with incidental extraction).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(imperial_coercion_vs_theological_traction, empirical, 'Whether the Arian reading''s persistence was coercive or theological.').

omega_variable(
    arian_label_scope,
    'The polemical label ''Arian'' covers Homoian, Homoiousian and Anomoean positions with different Christologies. Which parties are inside this reading?',
    'Decompose by the epsilon-invariance principle: the Homoian (similar, ousia language unscriptural), Homoiousian (similar substance) and Anomoean (dissimilar) positions have different beneficiary sets and different extraction profiles and should be separate constraint stories.',
    'If the label is treated as one reading, the beneficiary set is inflated and the epsilon is averaged across structurally distinct constraints.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(arian_label_scope, conceptual, 'Scope of the polemical label ''Arian''.').

omega_variable(
    pre_nicene_subordinationism_baseline,
    'Was the Arian reading continuous with the pre-Nicene tradition, making the Nicene formula the innovation, or was it a novel position?',
    'Historical survey of pre-325 exegesis and creedal formulae (Origen, Dionysius of Alexandria, the old Roman creed); the homoousios formula was itself controversial before 325.',
    'If continuous, the Arian reading''s authority_grounding is lineage and the extraction attributed to it is better attributed to the imperial church as a whole; if novel, the reading''s own claim to tradition is a cover story.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(pre_nicene_subordinationism_baseline, empirical, 'Continuity of the Arian reading with pre-Nicene theology.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(homoousios_christology__arian_reading, 0, 63).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(homo_tr_t0, homoousios_christology__arian_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(homo_tr_t10, homoousios_christology__arian_reading, theater_ratio, 10, 0.22).
narrative_ontology:measurement(homo_tr_t20, homoousios_christology__arian_reading, theater_ratio, 20, 0.28).
narrative_ontology:measurement(homo_tr_t30, homoousios_christology__arian_reading, theater_ratio, 30, 0.34).
narrative_ontology:measurement(homo_tr_t40, homoousios_christology__arian_reading, theater_ratio, 40, 0.4).
narrative_ontology:measurement(homo_tr_t50, homoousios_christology__arian_reading, theater_ratio, 50, 0.44).
narrative_ontology:measurement(homo_tr_t63, homoousios_christology__arian_reading, theater_ratio, 63, 0.42).

% Extraction over time
narrative_ontology:measurement(homo_be_t0, homoousios_christology__arian_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(homo_be_t10, homoousios_christology__arian_reading, base_extractiveness, 10, 0.36).
narrative_ontology:measurement(homo_be_t20, homoousios_christology__arian_reading, base_extractiveness, 20, 0.46).
narrative_ontology:measurement(homo_be_t30, homoousios_christology__arian_reading, base_extractiveness, 30, 0.52).
narrative_ontology:measurement(homo_be_t40, homoousios_christology__arian_reading, base_extractiveness, 40, 0.6).
narrative_ontology:measurement(homo_be_t50, homoousios_christology__arian_reading, base_extractiveness, 50, 0.56).
narrative_ontology:measurement(homo_be_t63, homoousios_christology__arian_reading, base_extractiveness, 63, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(homo_su_t0, homoousios_christology__arian_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(homo_su_t10, homoousios_christology__arian_reading, suppression_requirement, 10, 0.38).
narrative_ontology:measurement(homo_su_t20, homoousios_christology__arian_reading, suppression_requirement, 20, 0.48).
narrative_ontology:measurement(homo_su_t30, homoousios_christology__arian_reading, suppression_requirement, 30, 0.55).
narrative_ontology:measurement(homo_su_t40, homoousios_christology__arian_reading, suppression_requirement, 40, 0.66).
narrative_ontology:measurement(homo_su_t50, homoousios_christology__arian_reading, suppression_requirement, 50, 0.64).
narrative_ontology:measurement(homo_su_t63, homoousios_christology__arian_reading, suppression_requirement, 63, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(homoousios_christology__arian_reading, identity_coordination).
narrative_ontology:affects_constraint(homoousios_christology__arian_reading, homoousios_christology__pro_nicene_reading).
narrative_ontology:affects_constraint(homoousios_christology__arian_reading, homoousios_christology__semi_arian_reading).

% DUAL FORMULATION NOTE:
% The homoousios kernel is decomposed into three readings (arian, pro-Nicene, semi-Arian) because the same scriptural kernel supports structurally distinct constraints with different beneficiary sets and different epsilon values; this file is the Arian reading only.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(homoousios_christology__arian_reading, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
