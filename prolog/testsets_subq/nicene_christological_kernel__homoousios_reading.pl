% ============================================================================
% CONSTRAINT STORY: nicene_christological_kernel__homoousios_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_nicene_christological_kernel__homoousios_reading, []).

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
 *   constraint_id: nicene_christological_kernel__homoousios_reading
 *   human_readable: Nicene Homoousios Settlement: the Son of the same substance as the Father
 *   domain: religious/doctrinal/institutional
 *
 * SUMMARY:
 *   The Nicene settlement is the fourth- and fifth-century arrangement by
 *   which the imperial church defined the Son's relation to the Father as
 *   identity of ousia ('homoousios'), enforcing the definition through
 *   councils, imperial law, exile, and confiscation. This story is one
 *   reading of a contested kernel: the homoousios_reading holds that the Son
 *   is of the same substance as the Father and therefore fully divine. The
 *   rival homoiousios_reading holds that he is of similar substance,
 *   preserving a real distinction for the sake of monotheism. The measured
 *   extraction is the operation of the settlement as an institution, not the
 *   truth of the doctrine: the epsilon referent is the standing arrangement
 *   under contest, not the reading's endorsed alternative.
 *
 * KEY AGENTS:
 *   - nicene_episcopate: Primary institutional beneficiary and administrator (institutional/constrained) - holds the creed, receives sees and property
 *   - imperial_administration: Agenda setter and secondary beneficiary (institutional/arbitrage) - convenes councils, enforces by law, exile, confiscation
 *   - homoian_churches: Primary target (organized/constrained) - lose churches and clergy under Nicene enforcement, enforce in turn when the court turns
 *   - homoiousian_clergy: Target (moderate/constrained) - condemned by both camps for 'similar substance', absorbed after 381
 *   - north_african_churches: Target under successive regimes (organized/constrained) - Donatists dispossessed by Catholic emperors, Catholics persecuted by Arian Vandals
 *   - lay_congregations: Excluded (powerless/constrained) - no conciliar voice, defined by others
 *   - women_ascetics: Excluded (powerless/constrained) - theological agency largely erased from the acts
 *   - conciliar_historian: Analytical observer (analytical/analytical) - reconstructs the record, decides which seats are visible
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(nicene_christological_kernel__homoousios_reading, 0.74).
domain_priors:suppression_score(nicene_christological_kernel__homoousios_reading, 0.8).
domain_priors:theater_ratio(nicene_christological_kernel__homoousios_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(nicene_christological_kernel__homoousios_reading, extractiveness, 0.74).
narrative_ontology:constraint_metric(nicene_christological_kernel__homoousios_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(nicene_christological_kernel__homoousios_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(nicene_christological_kernel__homoousios_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(nicene_christological_kernel__homoousios_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(nicene_christological_kernel__homoousios_reading, tangled_rope).
narrative_ontology:human_readable(nicene_christological_kernel__homoousios_reading, "Nicene Homoousios Settlement: the Son of the same substance as the Father").
narrative_ontology:topic_domain(nicene_christological_kernel__homoousios_reading, "religious/doctrinal/institutional").

domain_priors:requires_active_enforcement(nicene_christological_kernel__homoousios_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(nicene_christological_kernel__homoousios_reading, 'ce985a53-a19b-40e2-aabb-2ded4f286703').
narrative_ontology:cs_kernel_codification('ce985a53-a19b-40e2-aabb-2ded4f286703', fixed_text).
narrative_ontology:cs_authority_grounding('ce985a53-a19b-40e2-aabb-2ded4f286703', extraction).
narrative_ontology:cs_interpretation_layer_present('ce985a53-a19b-40e2-aabb-2ded4f286703').
narrative_ontology:cs_reading_relation('ce985a53-a19b-40e2-aabb-2ded4f286703', nicene_christological_kernel__homoiousios_reading, coexists_with).
narrative_ontology:cs_axiom('ce985a53-a19b-40e2-aabb-2ded4f286703', foundational, ousia_identity_not_mere_similarity).
narrative_ontology:cs_axiom_status(ousia_identity_not_mere_similarity, holdable).
narrative_ontology:cs_axiom_grounding('ce985a53-a19b-40e2-aabb-2ded4f286703', ousia_identity_not_mere_similarity, theological).
narrative_ontology:cs_axiom('ce985a53-a19b-40e2-aabb-2ded4f286703', secondary, divine_essence_admits_no_degrees).
narrative_ontology:cs_axiom_status(divine_essence_admits_no_degrees, holdable).
narrative_ontology:cs_axiom_grounding('ce985a53-a19b-40e2-aabb-2ded4f286703', divine_essence_admits_no_degrees, theological).
narrative_ontology:cs_axiom('ce985a53-a19b-40e2-aabb-2ded4f286703', secondary, coercive_enforcement_of_creed_is_legitimate).
narrative_ontology:cs_axiom_status(coercive_enforcement_of_creed_is_legitimate, overridden).
narrative_ontology:cs_axiom_grounding('ce985a53-a19b-40e2-aabb-2ded4f286703', coercive_enforcement_of_creed_is_legitimate, conventional).
narrative_ontology:cs_reference_frame('ce985a53-a19b-40e2-aabb-2ded4f286703', nicaea_325_as_normative_confession).
narrative_ontology:cs_drift_state('ce985a53-a19b-40e2-aabb-2ded4f286703', contemporary_post_christendom, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('ce985a53-a19b-40e2-aabb-2ded4f286703', '').
narrative_ontology:cs_kernel_id(nicene_christological_kernel__homoousios_reading, nicene_christological_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(nicene_christological_kernel__homoousios_reading, nicene_episcopate).
narrative_ontology:constraint_beneficiary(nicene_christological_kernel__homoousios_reading, imperial_administration).
narrative_ontology:constraint_victim(nicene_christological_kernel__homoousios_reading, homoian_churches).
narrative_ontology:constraint_victim(nicene_christological_kernel__homoousios_reading, homoiousian_clergy).
narrative_ontology:constraint_victim(nicene_christological_kernel__homoousios_reading, north_african_churches).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Bishops and sees holding the Nicene confession. They set the terms of communion, sit on the councils that judge rival clergy, and receive basilicas, endowments, and imperial favor when the court is Nicene. Their standing depends on the creed remaining the church's binding standard: a bishop who abandons it loses his see. They also bear imperial pressure in reigns when the court turns Homoian, but the institutional gains of the settlement accumulate in their office.
narrative_ontology:constraint_stakeholder(nicene_christological_kernel__homoousios_reading, nicene_episcopate, agenda_setter,
    institutional, generational, constrained, continental).

% Emperors, court officials, and the legal machinery that convenes councils, promulgates creedal law, exiles bishops, and transfers church property. It backs whichever confession promises ecclesiastical unity and withdraws support when a faction loses court favor; the same offices that enforced Nicaea enforced its reversal under Constantius II. It gains a legitimating church and social cohesion, and it loses legitimacy when its doctrinal bet is reversed.
narrative_ontology:constraint_stakeholder(nicene_christological_kernel__homoousios_reading, imperial_administration, agenda_setter,
    institutional, generational, arbitrage, continental).
narrative_ontology:stakeholder_secondary_role(nicene_christological_kernel__homoousios_reading, imperial_administration, beneficiary).

% Congregations and clergy, Roman and Gothic, who confess the Son as subordinate to the Father. Under Nicene emperors they lose churches and are exiled; under Homoian emperors they do the exiling. Gothic communities beyond the frontier keep the tradition for centuries and become the object of later mission; in the Vandal kingdom their patrons persecute Nicene Africans, which puts them on the other side of the ledger in Africa.
narrative_ontology:constraint_stakeholder(nicene_christological_kernel__homoousios_reading, homoian_churches, payer,
    organized, generational, constrained, continental).

% Clergy who rejected 'same substance' as Sabellian but also rejected Homoian subordination, saying the Son is like the Father in substance. They were condemned by both camps at various councils, lost sees, and sought imperial support. After 381 many accepted the Nicene formula once ousia and hypostasis were distinguished, but not on the terms they had proposed.
narrative_ontology:constraint_stakeholder(nicene_christological_kernel__homoousios_reading, homoiousian_clergy, payer,
    moderate, biographical, constrained, regional).

% Christian communities in North Africa, Donatist and Catholic, whose legitimacy was settled by the same imperial-church machinery. Donatists were condemned and dispossessed under Catholic emperors; Catholics were then persecuted under the Arian Vandal kingdom. Whichever confession held the court, the communities bore the enforcement, and their local theological traditions were not represented at the councils that defined the faith.
narrative_ontology:constraint_stakeholder(nicene_christological_kernel__homoousios_reading, north_african_churches, payer,
    organized, generational, constrained, regional).

% Ordinary Christians who recite the creed, receive the sacraments from whichever clergy hold the building, and follow or resist what they hear preached. They had no vote in the councils that defined their faith, and their devotional traditions, including popular subordinationist piety, were defined by others as error. Their situation changes when their bishop is exiled and when the court changes confession.
narrative_ontology:constraint_stakeholder(nicene_christological_kernel__homoousios_reading, lay_congregations, excluded,
    powerless, biographical, constrained, local).

% Widows, virgins, and deaconesses whose households and ascetic communities hosted clergy, copied and transmitted texts, and sometimes taught. They had no seat at councils and are largely absent from the acts, so the record of their theological agency survives mostly through hagiography and correspondence.
narrative_ontology:constraint_stakeholder(nicene_christological_kernel__homoousios_reading, women_ascetics, excluded,
    powerless, biographical, constrained, local).

% Modern historians and theologians reconstructing the councils from acts, letters, imperial laws, and polemical histories. They neither collect from the settlement nor bear its costs, but their accounts decide which seats are visible and which voices are counted, and they can read the same record from the Nicene, Homoian, or Homoiousian side.
narrative_ontology:constraint_stakeholder(nicene_christological_kernel__homoousios_reading, conciliar_historian, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(nicene_christological_kernel__homoousios_reading, nicene_episcopate).
narrative_ontology:fixing_cost_class(nicene_christological_kernel__homoousios_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, portable criterion for what the church means when it calls Christ 'Son of God': one divine ousia, not a creature of intermediate status. This lets Greek-speaking and Latin-speaking congregations, and councils across regions, reference the same claim, adjudicate rival exegeses of the same scriptures, and recognize each other's sacraments and orders as belonging to one communion.
% TRANSFER_FUNCTION: Moves ecclesiastical office, basilicas, endowments, and sacramental legitimacy from clergy and communities judged non-Nicene (Homoian, Homoiousian, Donatist, and others) into the hands of the Nicene episcopate, and moves legitimation from the church to the emperor who enforces the creed; backed by imperial law, exile, and confiscation.
% ABSENT_VOICES: Lay congregations and women ascetics had no seat at the councils that defined their faith; the Gothic and other churches beyond the frontier were represented as heresy rather than as interlocutors; the Donatists were in the room only as defendants. They are outside the imperial church, or inside it without voice.
% DISAPPEARANCE_RATIONALE: If the homoousios formula and its enforcement vanished overnight in the fourth century, the imperial church would lose its creedal criterion; the Homoian and Homoiousian parties would not have been anathematized, the Trinity's vocabulary would have developed differently, and the imperial state would have had to legitimate itself through another church or none. The later shape of the Latin and Greek churches depends on it.
% FOUNDING_PROBLEM: The early church had no agreed answer to the status of the Son: scripture calls him begotten, image, and subordinate to the Father, while worship was offered to him. Origenist subordinationism, Arius's claim that there was when he was not, and modalist reactions all threatened either monotheism or the worship of Christ. A council needed to say what 'Son of God' means ontologically.
% FOUNDING_PROBLEM_CORROBORATION: The Nicene episcopate is a self-interested party. Corroboration from outside it comes from Homoian historians and polemicists (Philostorgius, Auxentius), who describe the same controversy but deny that homoousios solved it, and from modern historians of the fourth century who belong to no party and who document both the genuine Trinitarian disagreement and the imperial coercion that decided its institutional outcome. No party attests that the settlement was purely doctrinal; all attest that it was disputed.
narrative_ontology:disappearance_verdict(nicene_christological_kernel__homoousios_reading, world_rearranges).
narrative_ontology:founding_problem_status(nicene_christological_kernel__homoousios_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(nicene_christological_kernel__homoousios_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(nicene_christological_kernel__homoousios_reading, 'none', 1).
narrative_ontology:epsilon_provenance(nicene_christological_kernel__homoousios_reading, 0.74, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(nicene_christological_kernel__homoousios_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(nicene_christological_kernel__homoousios_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(nicene_christological_kernel__homoousios_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled_rope: the settlement has a real coordination function (it gave rival parties a shared vocabulary for what 'Son of God' means, and even its opponents had to argue in its terms) and it also carried asymmetric extraction (anathema, exile, confiscation, transfer of sees). The metrics describe the operation, not the claim: extractiveness 0.74 with suppression 0.80, because the formula's persistence in the fourth and fifth centuries depended on imperial enforcement at critical moments (Theodosius, Justinian) as much as on consent. Theater 0.42: conciliar and liturgical performance was not empty, but the share of activity devoted to maintaining the formula's authority against rivals grew as the disputes multiplied. Accessibility collapse 0.55 and resistance 0.58 reflect that alternatives (Homoian, Homoiousian, Miaphysite) survived for long stretches and within whole kingdoms. The measurement series share one grid (325, 381, 431, 451, 484, 518, 553) so no metric is sampled at a time point another lacks. The claimed type and the metrics were authored independently; an observer weighting the coercion more heavily would claim snare, which is exactly what the coordination_versus_imposition omega tracks. coordination_type is identity_coordination because the creed coordinates membership and boundary maintenance; the extraction runs well above the identity-coordination floor, so the type declaration is not a defense of the settlement.
 *
 * PERSPECTIVAL GAP:
 *   From the Nicene episcopate's seat the settlement is the church's own act of definition, the vindication of the apostolic faith against novelty; coercion is discipline of the household. From the Homoian or Homoiousian seat it is the imposition of a non-scriptural word backed by exile and confiscation, and the 'coordination' is the coordination of winners. From the imperial seat it is statecraft: a doctrinal bet on social unity, reversible when the bet fails. The engine should compute these divergences from the declared power and exit data: the episcopate is institutional with constrained exit, the Homoian churches organized with constrained exit, the emperor institutional with arbitrage exit.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (nicene_episcopate, imperial_administration) sit at the low-d end: the settlement subsidizes their standing. Targets (homoian_churches, homoiousian_clergy, north_african_churches) sit at the high-d end: they bear the transfers and cannot leave the imperial church's jurisdiction without losing property or life. Exit modulates: the imperial seat has arbitrage exit, since an emperor can reverse the confession, which pulls its d toward the middle despite its gain; the Homoian churches are constrained inside the empire and mobile beyond the frontier, which is why the same community reads differently depending on geography. The lay congregations are powerless with constrained exit but are not declared victims, so their seat is carried by the excluded role rather than by the directionality derivation.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (what 'Son of God' means ontologically) was live in 325 and remains contested as a matter of interpretation, so founding_problem_status is contested, not dead. The mismatch consumer should not fire a zombie flag: the verdict is world_rearranges and the status is contested rather than dead. The mandatrophy risk here is different: the formula may have outlived its coordination function while the institution that administers it continues to extract, which is what the coordination_versus_imposition omega measures. The classification prevents mislabeling in both directions: reading the settlement only through its coercion gives snare; reading it only through its genuine semantic coordination gives rope; tangled_rope is the claim that both operate through the same structure, and the omega records that the split is unresolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_homoousios_within_nicene_kernel,
    'This constraint is the homoousios_reading of the nicene_christological_kernel; the sibling homoiousios_reading reads the same scriptural and conciliar corpus as requiring ''similar substance'' to preserve the Son''s distinctness and the oneness of God. Where is the disagreement located, and what would the sibling change structurally?',
    'Lay the two readings'' axiom sets beside each other against the shared corpus: the homoousios reading grounds itself in the identity of the Son''s ousia with the Father''s; the sibling grounds itself in the preservation of the Son''s ontological distinctness. Test whether the post-381 ousia/hypostasis distinction reconciles them or only re-describes the disagreement.',
    'If the distinction reconciles them, the sibling''s effective extraction should be far lower in periods without imperial backing and the extraction measured here belongs to the enforcement apparatus rather than to the doctrine; if not, the readings are genuinely different constraints with different victim sets and different persistence conditions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_homoousios_within_nicene_kernel, conceptual, 'Committer structure for the homoousios reading of the Nicene Christological kernel.').

omega_variable(
    coordination_versus_imposition,
    'Is the doctrinal uniformity a genuine coordination solution or an imperial imposition dressed as consensus?',
    'Trace persistence without state backing: compare non-imperial churches (Persian, Gothic) and the periods of imperial reversal (Constantius II, Julian''s toleration, the Vandal kingdom). Count how much of the formula''s acceptance survived where coercion was absent.',
    'If acceptance collapses without the state, the constraint is closer to a snare with a coordination cover story; if the creed keeps winning assent in non-imperial settings, the tangled-rope coordination is genuine.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_versus_imposition, empirical, 'Whether the settlement''s persistence is coordination or coercion.').

omega_variable(
    victim_set_boundary,
    'Are the North African and Gothic churches victims of THIS settlement or of adjacent enforcement regimes (the Donatist controversy, the Vandal conquest) that ran in opposite doctrinal directions?',
    'For each community at each time, identify the coercing regime and its doctrinal alignment; count as targets of this constraint only the coercions exercised in the name of the homoousios settlement.',
    'If North African Catholics were persecuted by Homoian Vandals, the same communities were beneficiaries and victims depending on the regime, and the per-seat classification should split rather than assign one direction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_boundary, conceptual, 'Whether the named victim groups are targets of this constraint or of inverse regimes.').

omega_variable(
    material_versus_symbolic_extraction,
    'How much of the extraction was material (confiscated property, exile, salaries, imperial subsidy) versus symbolic (anathema, proscription of a reading)?',
    'Compile the legal record of confiscations, deportations, and church transfers (Codex Theodosianus XVI, conciliar acts) and compare it with the count of anathemas and condemnations.',
    'If mostly symbolic, extractiveness should read lower, as suppression without transfer; if material, the receipt named in gain_flow is documented rather than inferred.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(material_versus_symbolic_extraction, empirical, 'Balance of material and symbolic extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(nicene_christological_kernel__homoousios_reading, 325, 553).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nice_tr_t325, nicene_christological_kernel__homoousios_reading, theater_ratio, 325, 0.2).
narrative_ontology:measurement(nice_tr_t381, nicene_christological_kernel__homoousios_reading, theater_ratio, 381, 0.26).
narrative_ontology:measurement(nice_tr_t431, nicene_christological_kernel__homoousios_reading, theater_ratio, 431, 0.32).
narrative_ontology:measurement(nice_tr_t451, nicene_christological_kernel__homoousios_reading, theater_ratio, 451, 0.36).
narrative_ontology:measurement(nice_tr_t484, nicene_christological_kernel__homoousios_reading, theater_ratio, 484, 0.38).
narrative_ontology:measurement(nice_tr_t518, nicene_christological_kernel__homoousios_reading, theater_ratio, 518, 0.39).
narrative_ontology:measurement(nice_tr_t553, nicene_christological_kernel__homoousios_reading, theater_ratio, 553, 0.42).

% Extraction over time
narrative_ontology:measurement(nice_be_t325, nicene_christological_kernel__homoousios_reading, base_extractiveness, 325, 0.45).
narrative_ontology:measurement(nice_be_t381, nicene_christological_kernel__homoousios_reading, base_extractiveness, 381, 0.6).
narrative_ontology:measurement(nice_be_t431, nicene_christological_kernel__homoousios_reading, base_extractiveness, 431, 0.64).
narrative_ontology:measurement(nice_be_t451, nicene_christological_kernel__homoousios_reading, base_extractiveness, 451, 0.67).
narrative_ontology:measurement(nice_be_t484, nicene_christological_kernel__homoousios_reading, base_extractiveness, 484, 0.62).
narrative_ontology:measurement(nice_be_t518, nicene_christological_kernel__homoousios_reading, base_extractiveness, 518, 0.7).
narrative_ontology:measurement(nice_be_t553, nicene_christological_kernel__homoousios_reading, base_extractiveness, 553, 0.74).

% Suppression requirement over time
narrative_ontology:measurement(nice_su_t325, nicene_christological_kernel__homoousios_reading, suppression_requirement, 325, 0.42).
narrative_ontology:measurement(nice_su_t381, nicene_christological_kernel__homoousios_reading, suppression_requirement, 381, 0.7).
narrative_ontology:measurement(nice_su_t431, nicene_christological_kernel__homoousios_reading, suppression_requirement, 431, 0.72).
narrative_ontology:measurement(nice_su_t451, nicene_christological_kernel__homoousios_reading, suppression_requirement, 451, 0.76).
narrative_ontology:measurement(nice_su_t484, nicene_christological_kernel__homoousios_reading, suppression_requirement, 484, 0.6).
narrative_ontology:measurement(nice_su_t518, nicene_christological_kernel__homoousios_reading, suppression_requirement, 518, 0.78).
narrative_ontology:measurement(nice_su_t553, nicene_christological_kernel__homoousios_reading, suppression_requirement, 553, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(nicene_christological_kernel__homoousios_reading, identity_coordination).
narrative_ontology:affects_constraint(nicene_christological_kernel__homoousios_reading, nicene_christological_kernel__homoiousios_reading).

% DUAL FORMULATION NOTE:
% This constraint and nicene_christological_kernel__homoiousios_reading are two readings of one kernel (the Nicene Christological settlement): the homoousios reading fixes the Son's ousia as identical with the Father's; the homoiousios reading fixes it as similar, preserving distinctness. Their epsilon values differ because their enforcement histories differ: the homoousios reading was backed by imperial law for most of the interval, while the homoiousios reading was a minority that was eventually absorbed. They are linked rather than merged because the same texts are read with different ontological commitments.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
