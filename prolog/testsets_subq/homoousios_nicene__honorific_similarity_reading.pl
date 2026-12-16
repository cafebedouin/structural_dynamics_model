% ============================================================================
% CONSTRAINT STORY: homoousios_nicene__honorific_similarity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_homoousios_nicene__honorific_similarity_reading, []).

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
 *   constraint_id: homoousios_nicene__honorific_similarity_reading
 *   human_readable: Nicene Homoousios as Honorific Likeness (the Homoiousios Blur)
 *   domain: historical theology / ecclesiastical history / philosophy of religion
 *
 * SUMMARY:
 *   The Nicene settlement made a single Greek word a test of communion:
 *   bishops who would not say the Son is 'of the same substance' as the
 *   Father lost their sees. This story is one reading of that kernel
 *   commitment. The honorific similarity reading holds that the word names
 *   likeness and unity of honor rather than a metaphysical identity of
 *   essence: the Son is like the Father and is honored with the Father,
 *   without reducing the divine to a shared ontological item. The reading's
 *   endorsed alternative is a more pastoral, apophatic, locally interpreted
 *   creed. Epsilon's referent is not that alternative but the standing
 *   arrangement under contest, namely imperial-conciliar enforcement of the
 *   formula as a communion test, assessed by this reading's lights. This is
 *   neither the metaphysical equality reading (the formula secures numerical
 *   identity of essence) nor the subordinationist reading (the formula is
 *   compatible with the Son's derivation).
 *
 * KEY AGENTS:
 *   - imperial_court: agenda setter (institutional/arbitrage) - convenes councils, enforces formulae, exiles dissenters
 *   - strict_nicene_enforcers: payer and secondary agenda setter (organized/identity_locked) - police the metaphysical reading, bear exile themselves
 *   - hard_subordinationists: payer (moderate/constrained) - condemned as heretics, lose churches and office
 *   - semi_arian_moderates: beneficiary (organized/mobile) - can sign the formula in an honorific sense
 *   - apophatic_tradition: beneficiary (moderate/constrained) - reserve becomes the creed's natural grammar under this reading
 *   - local_bishops: beneficiary and secondary agenda setter (moderate/constrained) - gain pastoral discretion, bear conciliar exposure
 *   - baptized_laity: payer (powerless/trapped) - no seat, cannot exit, absorb pastoral disruption
 *   - patristics_scholars: analytical observer (analytical/analytical) - reconstruct the term's historical semantics
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(homoousios_nicene__honorific_similarity_reading, 0.62).
domain_priors:suppression_score(homoousios_nicene__honorific_similarity_reading, 0.72).
domain_priors:theater_ratio(homoousios_nicene__honorific_similarity_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(homoousios_nicene__honorific_similarity_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(homoousios_nicene__honorific_similarity_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(homoousios_nicene__honorific_similarity_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(homoousios_nicene__honorific_similarity_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(homoousios_nicene__honorific_similarity_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(homoousios_nicene__honorific_similarity_reading, tangled_rope).
narrative_ontology:human_readable(homoousios_nicene__honorific_similarity_reading, "Nicene Homoousios as Honorific Likeness (the Homoiousios Blur)").
narrative_ontology:topic_domain(homoousios_nicene__honorific_similarity_reading, "historical theology / ecclesiastical history / philosophy of religion").

domain_priors:requires_active_enforcement(homoousios_nicene__honorific_similarity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(homoousios_nicene__honorific_similarity_reading, 'fcc99fa6-9bd6-4b58-a1c4-088d04aaf6d2').
narrative_ontology:cs_kernel_codification('fcc99fa6-9bd6-4b58-a1c4-088d04aaf6d2', fixed_text).
narrative_ontology:cs_authority_grounding('fcc99fa6-9bd6-4b58-a1c4-088d04aaf6d2', lineage).
narrative_ontology:cs_interpretation_layer_present('fcc99fa6-9bd6-4b58-a1c4-088d04aaf6d2').
narrative_ontology:cs_reading_relation('fcc99fa6-9bd6-4b58-a1c4-088d04aaf6d2', homoousios_nicene__metaphysical_equality_reading, forecloses).
narrative_ontology:cs_reading_relation('fcc99fa6-9bd6-4b58-a1c4-088d04aaf6d2', homoousios_nicene__subordinationist_reading, influences).
narrative_ontology:cs_axiom('fcc99fa6-9bd6-4b58-a1c4-088d04aaf6d2', foundational, homoousios_names_honorific_likeness).
narrative_ontology:cs_axiom_status(homoousios_names_honorific_likeness, holdable).
narrative_ontology:cs_axiom_grounding('fcc99fa6-9bd6-4b58-a1c4-088d04aaf6d2', homoousios_names_honorific_likeness, conventional).
narrative_ontology:cs_axiom('fcc99fa6-9bd6-4b58-a1c4-088d04aaf6d2', secondary, apophatic_reserve_over_divine_ousia).
narrative_ontology:cs_axiom_status(apophatic_reserve_over_divine_ousia, holdable).
narrative_ontology:cs_axiom_grounding('fcc99fa6-9bd6-4b58-a1c4-088d04aaf6d2', apophatic_reserve_over_divine_ousia, theological).
narrative_ontology:cs_reference_frame('fcc99fa6-9bd6-4b58-a1c4-088d04aaf6d2', doxological_honorific_communion).
narrative_ontology:cs_drift_state('fcc99fa6-9bd6-4b58-a1c4-088d04aaf6d2', post_chalcedonian_metaphysical_settlement, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('fcc99fa6-9bd6-4b58-a1c4-088d04aaf6d2', '').
narrative_ontology:cs_kernel_id(homoousios_nicene__honorific_similarity_reading, homoousios_nicene).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(homoousios_nicene__honorific_similarity_reading, semi_arian_moderates).
narrative_ontology:constraint_beneficiary(homoousios_nicene__honorific_similarity_reading, apophatic_tradition).
narrative_ontology:constraint_beneficiary(homoousios_nicene__honorific_similarity_reading, local_bishops).
narrative_ontology:constraint_victim(homoousios_nicene__honorific_similarity_reading, hard_subordinationists).
narrative_ontology:constraint_victim(homoousios_nicene__honorific_similarity_reading, strict_nicene_enforcers).
narrative_ontology:constraint_victim(homoousios_nicene__honorific_similarity_reading, baptized_laity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Convenes and ratifies councils, stamps whichever formula is approved with imperial authority, and enforces communion by exiling bishops who withhold assent. It can favor Nicene, homoiousian, or homoian formulae as dynastic interest shifts, so it arbitrates among the parties without being bound to any one of them. Political legitimacy and control of ecclesiastical appointments flow to it from the settlement.
narrative_ontology:constraint_stakeholder(homoousios_nicene__honorific_similarity_reading, imperial_court, agenda_setter,
    institutional, generational, arbitrage, continental).

% Hold that homoousios must mean numerical identity of essence and police that reading through synodal condemnation and alliance with the court. They are deposed and exiled repeatedly themselves and spend their careers answering both subordinationists and moderates. Their standing is fused with the formula's metaphysical reading; conceding the semantic point would dissolve the party identity their lives are organized around.
narrative_ontology:constraint_stakeholder(homoousios_nicene__honorific_similarity_reading, strict_nicene_enforcers, payer,
    organized, generational, identity_locked, continental).
narrative_ontology:stakeholder_secondary_role(homoousios_nicene__honorific_similarity_reading, strict_nicene_enforcers, agenda_setter).

% Hold that the Son is derived from the Father and not equal in being, whether as creature or as a lesser god. They are condemned as heretics by councils, their clergy deposed, their assemblies suppressed, and assent to the approved formula becomes a condition of holding property or office. They have churches and patrons only intermittently, and no lasting imperial sponsor.
narrative_ontology:constraint_stakeholder(homoousios_nicene__honorific_similarity_reading, hard_subordinationists, payer,
    moderate, biographical, constrained, national).

% Prefer 'like in substance' and treat the difference from 'of the same substance' as a matter of words rather than doctrine. They can sign the Nicene formula under an honorific reading without renouncing their theological caution, and they move between parties as the court changes. The blur between the two terms gives them a legitimacy they would not have as declared Arians.
narrative_ontology:constraint_stakeholder(homoousios_nicene__honorific_similarity_reading, semi_arian_moderates, beneficiary,
    organized, biographical, mobile, regional).

% Insist that God's ousia is unknowable and that theology must remain doxological rather than descriptive. Under strict metaphysical policing their reserve looks like evasion; under the honorific reading their practice is the creed's natural grammar. They hold no conciliar seat, though their vocabulary enters the settlement when the Cappadocians take it up.
narrative_ontology:constraint_stakeholder(homoousios_nicene__honorific_similarity_reading, apophatic_tradition, beneficiary,
    moderate, generational, constrained, regional).

% Administer congregations and catechize candidates. They receive formulae from councils but must make them preachable in a specific city, with specific clergy and a specific congregation. The honorific reading gives them discretion over how the term is taught; conciliar enforcement gives them exposure, since a sermon judged heterodox can end in deposition.
narrative_ontology:constraint_stakeholder(homoousios_nicene__honorific_similarity_reading, local_bishops, beneficiary,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(homoousios_nicene__honorific_similarity_reading, local_bishops, agenda_setter).

% Recite the creed, receive baptism and eucharist, and absorb the disruption of excommunications and competing claimants to their pulpits. They hold no seat in the councils and cannot exit a church whose sacraments claim their salvation. The disputes arrive as pastoral fact: who will baptize their children, who is permitted to preach.
narrative_ontology:constraint_stakeholder(homoousios_nicene__honorific_similarity_reading, baptized_laity, payer,
    powerless, immediate, trapped, local).

% Examine conciliar acts, letters, and creeds and contest what homoousios meant to its users. They take no ecclesiastical position in the story, but their readings supply the evidence for which reading of the kernel is historically defensible.
narrative_ontology:constraint_stakeholder(homoousios_nicene__honorific_similarity_reading, patristics_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(homoousios_nicene__honorific_similarity_reading, imperial_court).
narrative_ontology:fixing_cost_class(homoousios_nicene__honorific_similarity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared creedal term by which separated churches can recognize one another's communion and confess Father and Son together, after the Arian dispute made episcopal recognition and eucharistic fellowship impossible across parties.
% TRANSFER_FUNCTION: Moves ecclesiastical legitimacy, sees, and imperial favor toward whoever administers the approved formula; moves exile, deposition, and heresy stigma onto those who withhold assent; and passes the resulting pastoral disruption down to the congregations.
% ABSENT_VOICES: The baptized laity, especially rural and non-Greek-speaking congregations, are spoken about but not seated in the councils. Apophatic ascetics and hard subordinationists are also outside the room. They would object that the ousia vocabulary either over-specifies God or wrongly excludes the Son's derivation. Their absence is part of why conciliar consensus appears unanimous.
% DISAPPEARANCE_RATIONALE: If the formula and its enforcement vanished overnight, the imperial church's communion structure, the sees tied to the creed, and the liturgical identity of congregations would reorganize around another confessional marker, and the parties would realign within weeks. The underlying questions about the Son's status would remain, but the specific arrangement of councils, exiles, and creedal tests would not.
% FOUNDING_PROBLEM: The Arian dispute: Arius taught that the Son is a creature with a beginning, churches had excommunicated one another over the question, and the council needed a term that scriptural quotation alone could not evade.
% FOUNDING_PROBLEM_CORROBORATION: Imperial correspondence attests the unity motive from the court. Athanasius and the Cappadocians attest the doctrinal problem as still live, while Basil of Ancyra and the homoiousian synods attest that the term itself was the problem. No party outside the contest attests a settled answer, and modern patristics attests that the fourth-century settlement was politically enforced rather than achieved by consensus.
narrative_ontology:disappearance_verdict(homoousios_nicene__honorific_similarity_reading, world_rearranges).
narrative_ontology:founding_problem_status(homoousios_nicene__honorific_similarity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(homoousios_nicene__honorific_similarity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(homoousios_nicene__honorific_similarity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(homoousios_nicene__honorific_similarity_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(homoousios_nicene__honorific_similarity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(homoousios_nicene__honorific_similarity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(homoousios_nicene__honorific_similarity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Scores describe the standing arrangement, not the reading's preferred church order. Extractiveness 0.62: the formula is enforced as a condition of office and communion, and its administration moves sees, property, and imperial favor. It is not pure rent because it does coordinate a real confessional and liturgical identity. Suppression 0.72: persistence depends on active coercion (exile, deposition, suppression of assemblies, later criminalization), and suppression is a raw structural property, unscaled by scope or directionality. Theater 0.38: conciliar repetition, anathemas, and formula substitution continue while the underlying dispute persists; performance is present but not dominant. Accessibility collapse 0.55: alternatives existed (homoiousios, homoian, anomoean, local doxology) but were progressively excluded from legitimate space. Resistance 0.60: sustained from subordinationists, moderates, and apophatic traditions. The claimed type is what the structure as enforced looks like from this reading's seat; the metrics are authored independently of that claim, so any divergence the engine computes is the measurement, not an error. The temporal series share one grid (318, 325, 341, 351, 359, 370, 381) so no metric is silently backfilled at a point where it was not authored.
 *
 * PERSPECTIVAL GAP:
 *   From the imperial court the formula is an instrument of peace and a source of legitimacy. From the strict Nicene enforcer it is the only guard against the Son's reduction to a creature. From the semi-Arian moderate it is a word that can be signed in good conscience. From the apophatic tradition it is a dangerous over-specification. From the hard subordinationist it is an exclusion that costs livelihood. From the laity it arrives as who may baptize their children. The seats share a word and not a world.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (semi_arian_moderates, apophatic_tradition, local_bishops) sit toward the beneficiary end: the honorific reading gives their positions a legitimacy they lack under strict metaphysical policing. Victims (hard_subordinationists, strict_nicene_enforcers, baptized_laity) sit toward the target end, modulated by exit. Hard subordinationists are constrained; the laity are trapped, since the sacraments claim their salvation and leaving is not an available option; strict Nicenes are identity_locked to the formula even as they pay for maintaining it. The imperial court sits nearest the beneficiary end because it can switch formulae with dynastic interest. Mobile moderates sit nearer the beneficiary end than constrained local bishops.
 *
 * MANDATROPHY ANALYSIS:
 *   Two misreadings are blocked. Read as pure coordination, the coercion disappears and the exiles look like consensus. Read as pure extraction, the genuine liturgical coordination disappears and the creed becomes mere cover. The tangled rope classification keeps both: a real coordination function (shared confession, communion recognition) and asymmetric extraction through the same structure (the formula that identifies also excludes). The honorific reading presses the mandatrophy question further: if the founding dispute no longer requires the metaphysical guard, the enforcement may be an atrophied mandate maintained by institutional inertia and identity lock rather than by live function. The R5 status is authored contested because the parties dispute whether the problem is dead. The reading does not settle that question; it localizes it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story instantiates the honorific_similarity_reading of kernel homoousios_nicene. Where does it structurally diverge from its siblings, and what would change if another reading were adopted?',
    'Compare with the sibling constraints homoousios_nicene__metaphysical_equality_reading and homoousios_nicene__subordinationist_reading: the readings differ on the semantic referent of homoousios (honorific likeness vs numerical identity of essence vs derived divinity), which shifts the beneficiary and victim sets and the directionality of each seat.',
    'Under the metaphysical_equality_reading the victim set would relocate toward subordinationists and the apophatic tradition would read as evasion. Under the subordinationist_reading the victims would relocate toward strict Nicenes and the Son''s derivation would be the primary axis. This reading''s classification is indexed to the honorific semantics only.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel reading location: honorific likeness vs metaphysical identity vs subordination.').

omega_variable(
    homoousios_prenicene_semantics,
    'Did homoousios in pre-Nicene Greek usage carry a stable sense of ''of the same substance'', with material connotations, or was it a loose term for likeness and derivation?',
    'Lexical and patristic evidence: Origen''s usage, the term''s use in material and Gnostic contexts, and its absence from the earliest creedal formulae, assessed by corpus analysis of surviving uses.',
    'If the term was semantically indeterminate at Nicaea, the honorific reading is a legitimate recovery of its original force. If it already meant numerical identity, this reading is a later reinterpretation and its extractiveness rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(homoousios_prenicene_semantics, empirical, 'Pre-Nicene semantic range of homoousios.').

omega_variable(
    imperial_enforcement_counterfactual,
    'Would the homoousios settlement have persisted without imperial enforcement?',
    'Compare periods when imperial favor shifted (the homoian dominance of 341-359) with the post-381 settlement, and examine whether non-enforced versions of the formula survived in minority churches.',
    'If the formula needed the court to survive, the coordination function is thinner than the mixing story claims and extraction is higher. If it survived in liturgy independent of the court, the coordination component is more substantial.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(imperial_enforcement_counterfactual, empirical, 'Whether the creedal settlement depends on state coercion.').

omega_variable(
    honorific_unity_stability,
    'Is honorific unity a stable middle position, or does it collapse into subordinationism once ontological identity is denied?',
    'Trace the trajectory of moderate parties: homoiousians who moved toward Nicene metaphysics versus those who moved to homoian or subordinationist positions.',
    'If the honorific reading is unstable, its beneficiary set is transient and the reading functions as a way station to subordinationism. If stable, it is an independent tradition with persistent beneficiaries.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(honorific_unity_stability, conceptual, 'Stability of the honorific middle position.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(homoousios_nicene__honorific_similarity_reading, 318, 381).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(homo_tr_t318, homoousios_nicene__honorific_similarity_reading, theater_ratio, 318, 0.1).
narrative_ontology:measurement(homo_tr_t325, homoousios_nicene__honorific_similarity_reading, theater_ratio, 325, 0.18).
narrative_ontology:measurement(homo_tr_t341, homoousios_nicene__honorific_similarity_reading, theater_ratio, 341, 0.24).
narrative_ontology:measurement(homo_tr_t351, homoousios_nicene__honorific_similarity_reading, theater_ratio, 351, 0.28).
narrative_ontology:measurement(homo_tr_t359, homoousios_nicene__honorific_similarity_reading, theater_ratio, 359, 0.33).
narrative_ontology:measurement(homo_tr_t370, homoousios_nicene__honorific_similarity_reading, theater_ratio, 370, 0.36).
narrative_ontology:measurement(homo_tr_t381, homoousios_nicene__honorific_similarity_reading, theater_ratio, 381, 0.38).

% Extraction over time
narrative_ontology:measurement(homo_be_t318, homoousios_nicene__honorific_similarity_reading, base_extractiveness, 318, 0.3).
narrative_ontology:measurement(homo_be_t325, homoousios_nicene__honorific_similarity_reading, base_extractiveness, 325, 0.45).
narrative_ontology:measurement(homo_be_t341, homoousios_nicene__honorific_similarity_reading, base_extractiveness, 341, 0.5).
narrative_ontology:measurement(homo_be_t351, homoousios_nicene__honorific_similarity_reading, base_extractiveness, 351, 0.54).
narrative_ontology:measurement(homo_be_t359, homoousios_nicene__honorific_similarity_reading, base_extractiveness, 359, 0.57).
narrative_ontology:measurement(homo_be_t370, homoousios_nicene__honorific_similarity_reading, base_extractiveness, 370, 0.6).
narrative_ontology:measurement(homo_be_t381, homoousios_nicene__honorific_similarity_reading, base_extractiveness, 381, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(homo_su_t318, homoousios_nicene__honorific_similarity_reading, suppression_requirement, 318, 0.2).
narrative_ontology:measurement(homo_su_t325, homoousios_nicene__honorific_similarity_reading, suppression_requirement, 325, 0.35).
narrative_ontology:measurement(homo_su_t341, homoousios_nicene__honorific_similarity_reading, suppression_requirement, 341, 0.46).
narrative_ontology:measurement(homo_su_t351, homoousios_nicene__honorific_similarity_reading, suppression_requirement, 351, 0.54).
narrative_ontology:measurement(homo_su_t359, homoousios_nicene__honorific_similarity_reading, suppression_requirement, 359, 0.62).
narrative_ontology:measurement(homo_su_t370, homoousios_nicene__honorific_similarity_reading, suppression_requirement, 370, 0.68).
narrative_ontology:measurement(homo_su_t381, homoousios_nicene__honorific_similarity_reading, suppression_requirement, 381, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(homoousios_nicene__honorific_similarity_reading, identity_coordination).
narrative_ontology:affects_constraint(homoousios_nicene__honorific_similarity_reading, homoousios_nicene__metaphysical_equality_reading).
narrative_ontology:affects_constraint(homoousios_nicene__honorific_similarity_reading, homoousios_nicene__subordinationist_reading).

% DUAL FORMULATION NOTE:
% The homoousios kernel decomposes into three readings that share a referent but differ in epsilon and in beneficiary/victim structure: honorific similarity, metaphysical equality, and subordinationist. They are linked as a family rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
