% ============================================================================
% CONSTRAINT STORY: homoousios_nicene__subordinationist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_homoousios_nicene__subordinationist_reading, []).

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
    narrative_ontology:measurement_basis/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: homoousios_nicene__subordinationist_reading
 *   human_readable: Nicene Homoousios as an Enforced Test of Communion, Read as Compatible with the Son's Derivation from the Father
 *   domain: historical_theology/ecclesiastical_history/philosophy_of_religion
 *
 * SUMMARY:
 *   The homoousios of Nicaea, adopted in 325, was a single term over which
 *   three structurally different readings competed for half a century. This
 *   story is the subordinationist reading: the term asserts that the Son
 *   shares the Father's divinity while his being is derived from the Father,
 *   so the term does not entail equality of persons and the Father remains
 *   the fountainhead. On this reading the Nicene term is compatible with the
 *   theology of the communities labeled Arian, semi-Arian, and homoian; on
 *   the equality reading it excludes them. The interval spans 325 to 381 and
 *   covers the enforcement arc: imperial councils, alternating exile of
 *   bishops, the homoian ascendancy of 357 to 361, and the Theodosian
 *   settlement of 381, which made the equality reading normative and
 *   anathematized the alternatives.
 *
 * KEY AGENTS:
 *   - imperial_court: agenda setter (institutional/arbitrage) â convenes councils, enforces the formula, captures the gains
 *   - subordinationist_communities: beneficiary (organized/constrained) â their confession is compatible with the term under this reading
 *   - pro_nicene_equality_party: payer (organized/constrained) â exiled within the interval, winner of the settlement
 *   - ordinary_congregations: payer (moderate/constrained) â bear the disruption without a seat
 *   - strict_arian_eunomians: excluded (organized/constrained) â rejected by this reading as by the equality reading
 *   - scriptural_norma: non-agent (analytical) â the authority both parties appeal to
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(homoousios_nicene__subordinationist_reading, 0.58).
domain_priors:suppression_score(homoousios_nicene__subordinationist_reading, 0.75).
domain_priors:theater_ratio(homoousios_nicene__subordinationist_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(homoousios_nicene__subordinationist_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(homoousios_nicene__subordinationist_reading, suppression_requirement, 0.75).
narrative_ontology:constraint_metric(homoousios_nicene__subordinationist_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(homoousios_nicene__subordinationist_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(homoousios_nicene__subordinationist_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(homoousios_nicene__subordinationist_reading, tangled_rope).
narrative_ontology:human_readable(homoousios_nicene__subordinationist_reading, "Nicene Homoousios as an Enforced Test of Communion, Read as Compatible with the Son's Derivation from the Father").
narrative_ontology:topic_domain(homoousios_nicene__subordinationist_reading, "historical_theology/ecclesiastical_history/philosophy_of_religion").

domain_priors:requires_active_enforcement(homoousios_nicene__subordinationist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(homoousios_nicene__subordinationist_reading, 'e23e3961-a6f3-4276-926f-5dea8cc573be').
narrative_ontology:cs_kernel_codification('e23e3961-a6f3-4276-926f-5dea8cc573be', fixed_text).
narrative_ontology:cs_authority_grounding('e23e3961-a6f3-4276-926f-5dea8cc573be', lineage).
narrative_ontology:cs_interpretation_layer_present('e23e3961-a6f3-4276-926f-5dea8cc573be').
narrative_ontology:cs_reading_relation('e23e3961-a6f3-4276-926f-5dea8cc573be', homoousios_nicene__metaphysical_equality_reading, forecloses).
narrative_ontology:cs_reading_relation('e23e3961-a6f3-4276-926f-5dea8cc573be', homoousios_nicene__honorific_similarity_reading, influences).
narrative_ontology:cs_axiom('e23e3961-a6f3-4276-926f-5dea8cc573be', foundational, son_derives_being_from_father).
narrative_ontology:cs_axiom_status(son_derives_being_from_father, holdable).
narrative_ontology:cs_axiom_grounding('e23e3961-a6f3-4276-926f-5dea8cc573be', son_derives_being_from_father, theological).
narrative_ontology:cs_axiom('e23e3961-a6f3-4276-926f-5dea8cc573be', foundational, creedal_term_subordinate_to_scripture).
narrative_ontology:cs_axiom_status(creedal_term_subordinate_to_scripture, holdable).
narrative_ontology:cs_axiom_grounding('e23e3961-a6f3-4276-926f-5dea8cc573be', creedal_term_subordinate_to_scripture, conventional).
narrative_ontology:cs_axiom('e23e3961-a6f3-4276-926f-5dea8cc573be', secondary, subordination_entails_creaturehood).
narrative_ontology:cs_axiom_status(subordination_entails_creaturehood, overridden).
narrative_ontology:cs_axiom_grounding('e23e3961-a6f3-4276-926f-5dea8cc573be', subordination_entails_creaturehood, theological).
narrative_ontology:cs_reference_frame('e23e3961-a6f3-4276-926f-5dea8cc573be', pre_nicene_monarchy_tradition).
narrative_ontology:cs_drift_state('e23e3961-a6f3-4276-926f-5dea8cc573be', constantinopolitan_settlement, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('e23e3961-a6f3-4276-926f-5dea8cc573be', '').
narrative_ontology:cs_kernel_id(homoousios_nicene__subordinationist_reading, homoousios_nicene).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(homoousios_nicene__subordinationist_reading, subordinationist_communities).
narrative_ontology:constraint_victim(homoousios_nicene__subordinationist_reading, pro_nicene_equality_party).
narrative_ontology:constraint_victim(homoousios_nicene__subordinationist_reading, ordinary_congregations).
narrative_ontology:constraint_vindicates(homoousios_nicene__subordinationist_reading, monarchy_of_the_father).
narrative_ontology:constraint_vindicates(homoousios_nicene__subordinationist_reading, eternal_generation_of_the_son).
narrative_ontology:constraint_vindicates(homoousios_nicene__subordinationist_reading, scriptural_priority_over_conciliar_formula).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Convenes, ratifies, and enforces the creedal test of communion. Constantine called Nicaea in 325; Constantius II backed the formulas that dropped the term in 357 to 360; Theodosius imposed the Nicene settlement in 381. The court seeks one church for one empire and treats the formula as an instrument of governance: it grants and withdraws sees, exiles bishops, and can change the doctrine it enforces at will. Its own costs are paid in legitimacy and in the risk of civil disturbance when the church is divided.
narrative_ontology:constraint_stakeholder(homoousios_nicene__subordinationist_reading, imperial_court, agenda_setter,
    institutional, generational, arbitrage, continental).

% Communities labeled Arian, semi-Arian, or homoian by their opponents, though most were not followers of Arius. They confess the Son as divine and begotten of the Father while holding that his being is derived, so that the Father is greater in order and source. On this reading the Nicene term protects their central claim, that the Son is not a creature, without requiring them to affirm equality. They hold court favor between 357 and 361, and after 381 they lose churches and sees; exit is constrained because leaving the imperial church means losing legal standing.
narrative_ontology:constraint_stakeholder(homoousios_nicene__subordinationist_reading, subordinationist_communities, beneficiary,
    organized, generational, constrained, continental).

% Athanasius and the pro-Nicene episcopate who hold that sharing one essence entails equality and no subordination in being. They are deposed and exiled repeatedly, with Athanasius exiled five times between 335 and 365, and they win the settlement of 381. On this reading their exclusive claim to the term is displaced, and their insistence excludes the theological flexibility that the church had before Nicaea.
narrative_ontology:constraint_stakeholder(homoousios_nicene__subordinationist_reading, pro_nicene_equality_party, payer,
    organized, generational, constrained, continental).

% The lay Christians of the cities, whose communion is broken by the disputes and who must subscribe to whichever formula the court currently enforces. They carry the costs of disrupted worship, of competing claimants to the same see, and of imperial exactions. Their collective weight shows in the riots that accompany episcopal disputes, but they are seated at no council.
narrative_ontology:constraint_stakeholder(homoousios_nicene__subordinationist_reading, ordinary_congregations, payer,
    moderate, biographical, constrained, regional).

% The Eunomians and other strict Arians who hold the Son to be unlike the Father in essence, a creature. This reading rejects them as the equality reading does, since accepting the homoousios concedes the Son's divinity. They would object that the term is unscriptural and confounds the unbegotten with the begotten; after 381 they are shut out of the imperial church entirely.
narrative_ontology:constraint_stakeholder(homoousios_nicene__subordinationist_reading, strict_arian_eunomians, excluded,
    organized, generational, constrained, continental).

% Not an actor: the scriptural corpus to which all parties appeal. On this reading it is the authority that outranks the conciliar formula, and the councils claim only to interpret it. It is listed to mark where authority is claimed to lie, not as a party that collects or pays.
narrative_ontology:constraint_stakeholder(homoousios_nicene__subordinationist_reading, scriptural_norma, observer,
    analytical, civilizational, analytical, universal).
narrative_ontology:stakeholder_non_agent(homoousios_nicene__subordinationist_reading, scriptural_norma).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(homoousios_nicene__subordinationist_reading, imperial_court).
narrative_ontology:fixing_cost_class(homoousios_nicene__subordinationist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared term for the church's God-claim that excludes both modalism, in which Father and Son collapse into one person, and creationism, in which the Son is a creature. It gives baptism, catechesis, and communion a common criterion for what is being worshipped.
% TRANSFER_FUNCTION: Moves ecclesial office, communion, and imperial patronage between theological parties: toward the subordinationist communities while the court favors them between 357 and 361, and toward the pro-Nicene equality party after 381. The worship-language of the laity and the patronage of the treasury move with the same shifts.
% ABSENT_VOICES: The subordinationist communities were not seated at Constantinople in 381, which was uniformly pro-Nicene, and the strict Arians were excluded from every settlement. Both would object, the first that the term has been captured by an interpretation it does not require, the second that it is unscriptural. The Son is the subject of the dispute but never a speaker.
% DISAPPEARANCE_RATIONALE: If the homoousios test and its enforcement vanished overnight, the communion structure of the imperial church, the legitimacy of the episcopate, the Trinitarian formula of the liturgy, and the imperial ideology of a unified church would all reorganize. The parties organized around the formula would have to find another boundary marker or reconcile.
% FOUNDING_PROBLEM: The early-fourth-century crisis over the Son's status: Arius and others taught that the Son is a creature begotten from nothing, while the church worshipped him, and no shared formula specified what that worship asserted.
% FOUNDING_PROBLEM_CORROBORATION: The pro-Nicene party attests the problem is still live, pointing to recurring Arianism. The subordinationist reading attests it was solved once the Son's divinity was affirmed, and that the formula now enforces a further claim. Outside the beneficiary set, the homoian councils of 357 to 360 and secular historians of doctrine both attest that the dispute was originally about the Son's status; no party outside the dispute attests that the founding problem is dead.
narrative_ontology:disappearance_verdict(homoousios_nicene__subordinationist_reading, world_rearranges).
narrative_ontology:founding_problem_status(homoousios_nicene__subordinationist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(homoousios_nicene__subordinationist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(homoousios_nicene__subordinationist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(homoousios_nicene__subordinationist_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(homoousios_nicene__subordinationist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(homoousios_nicene__subordinationist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(homoousios_nicene__subordinationist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics are authored as descriptive claims about the enforced doctrinal test, independent of the claimed type. Extractiveness is substantial but not maximal at 0.58: the formula carries a genuine doctrinal function that even this reading affirms, while enforcement redistributes office and property. Suppression is high at 0.75 because persistence depends on imperial coercion, including deposition, exile, and confiscation, rather than on consent. Theater is moderate at 0.38: the sequence of competing councils and creeds between 325 and 381 produced much formula-churning whose main effect was factional advantage, while the doctrinal work was real. Accessibility collapse is moderate-low at 0.45 because homoian, homoiousian, and Anomoean alternatives remained live and were dominant for stretches. Resistance is high at 0.72 because the losing parties contested every settlement. All three measurement series share one grid at 0, 8, 16, 24, 32, 40, 48, and 56, so every metric is authored at every examined point; suppression_requirement is tracked because the story follows the build-up of enforcement capacity from Nicaea to the Theodosian settlement. Fixing cost is prohibitive for the court that could alter it: tolerating plurality would forfeit the unity benefit the court sought and reopen civil strife.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute in different directions. From the imperial court the arrangement is a governance instrument that it can change and that changes its own cost little. From the subordinationist communities the same term is a protection of the Son's divinity that was turned into an instrument of their exclusion by 381. From the pro-Nicene party the term is the only safeguard against creature-Christology, and they hold it only after repeated exile. From the ordinary congregations it is a shibboleth whose costs, broken communion, competing bishops, and exactions, arrive regardless of which party wins.
 *
 * DIRECTIONALITY LOGIC:
 *   The subordinationist communities are declared beneficiaries because this reading makes the creedal term compatible with their confession: the term concedes the Son's divinity while permitting derivation, which is what they most need to affirm. The pro-Nicene equality party is declared a victim because the reading displaces their exclusive claim to the term and because they carried the heaviest enforcement costs inside the interval, with repeated deposition and exile. The ordinary congregations are declared victims because they bear the disruption without a seat. The imperial court is neither beneficiary nor victim in the declared arrays: it sets and administers the constraint and captures its gains in legitimacy and church unity, which is why gain_flow names it. The assignment is interval-dependent: between 357 and 361 the direction reverses, with the subordinationists holding favor.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two errors. First, it prevents reading the homoousios test as pure coordination: the term did solve a real problem, specifying what the church worships, but it also moved sees and property by force, which is why it is a tangled rope rather than a rope. Second, it prevents reading it as pure extraction: even the subordinationist reading accepts the term and affirms what it was meant to protect, namely that the Son is not a creature, so the coordination story is not merely cover. The reading's own diagnosis is that the extraction comes from an interpretation layered onto a formula that does not require it, which is a claim about which part of the arrangement is extractive, not a claim that nothing is coordinated.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_position,
    'How does this reading of homoousios_nicene relate to its sibling readings, and what would change structurally if a sibling were adopted?',
    'Compare this story against homoousios_nicene__metaphysical_equality_reading and homoousios_nicene__honorific_similarity_reading on the same structural elements: whether the Son''s derivation from the Father is compatible with equality of essence, and whether the term asserts ontological identity or honorific likeness.',
    'Under the equality reading the subordinationist communities move from beneficiary to target and the pro-Nicene party from target to beneficiary; under the honorific reading the ontological claim itself dissolves and the victim set shifts toward those who assert real divinity.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_position, conceptual, 'This constraint is one reading of the homoousios kernel; sibling readings would redistribute beneficiaries and victims.').

omega_variable(
    taxis_or_ousia,
    'Is the subordination this reading permits a subordination of order and derivation only, or a subordination of being?',
    'Examine whether the reading''s proponents affirm the Son''s full possession of the divine essence, in which case only order differs, or affirm that the Son''s divinity is received and therefore lesser in being.',
    'If order only, this reading coexists with the equality reading and the foreclosure declared in reading_relations is too strong; if ontological, the reading is a distinct constraint with high extraction against equality theology.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(taxis_or_ousia, conceptual, 'Whether the permitted subordination concerns order or being.').

omega_variable(
    authority_grounding_lineage_or_extraction,
    'Is the conciliar authority that enforces the formula grounded in lineage, the received tradition interpreting scripture, or in extraction, institutional capture of the kernel?',
    'Trace who benefits from the authority''s judgments: if they consistently redistribute office and wealth to the interpreting body, the extraction framing is warranted; if they track the tradition''s own criteria against the interpreter''s interests, lineage is warranted.',
    'The framing changes cs_structure.authority_grounding and with it whether the constraint''s coordination function is genuine or is cover for institutional extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(authority_grounding_lineage_or_extraction, conceptual, 'Lineage versus extraction as the grounding of conciliar authority.').

omega_variable(
    extraction_direction_reversal,
    'Given that imperial favor reversed twice within the interval, is the beneficiary and victim assignment stable or interval-dependent?',
    'Segment the interval by imperial religious policy, 325 to 337, 337 to 361, and 361 to 381, and recompute directionality per segment.',
    'If interval-dependent, the single beneficiary and victim arrays are an average that hides a sign flip, and per-seat directionality overrides would be more faithful than the base arrays.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_direction_reversal, empirical, 'Whether the extraction direction is stable across the interval.').

omega_variable(
    homoousios_semantic_indeterminacy,
    'Does the term homoousios itself determine which reading is correct, or is it under-determined such that all three readings are semantically available?',
    'Lexical and historical analysis of the term''s usage before 325, in Gnostic, Origenist, and Sabellian contexts, and after, in Athanasian, Cappadocian, and homoian usage.',
    'If under-determined, the kernel''s contestedness is semantic rather than doctrinal, and the constraint''s extraction is attributable to the enforcement of an interpretation rather than to the formula.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(homoousios_semantic_indeterminacy, empirical, 'Whether the term or its interpretation carries the contestedness.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(homoousios_nicene__subordinationist_reading, 0, 56).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(homo_tr_t0, homoousios_nicene__subordinationist_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement_basis(homo_tr_t0, observed).
narrative_ontology:measurement(homo_tr_t8, homoousios_nicene__subordinationist_reading, theater_ratio, 8, 0.15).
narrative_ontology:measurement_basis(homo_tr_t8, observed).
narrative_ontology:measurement(homo_tr_t16, homoousios_nicene__subordinationist_reading, theater_ratio, 16, 0.2).
narrative_ontology:measurement_basis(homo_tr_t16, observed).
narrative_ontology:measurement(homo_tr_t24, homoousios_nicene__subordinationist_reading, theater_ratio, 24, 0.24).
narrative_ontology:measurement_basis(homo_tr_t24, observed).
narrative_ontology:measurement(homo_tr_t32, homoousios_nicene__subordinationist_reading, theater_ratio, 32, 0.3).
narrative_ontology:measurement_basis(homo_tr_t32, observed).
narrative_ontology:measurement(homo_tr_t40, homoousios_nicene__subordinationist_reading, theater_ratio, 40, 0.29).
narrative_ontology:measurement_basis(homo_tr_t40, observed).
narrative_ontology:measurement(homo_tr_t48, homoousios_nicene__subordinationist_reading, theater_ratio, 48, 0.34).
narrative_ontology:measurement_basis(homo_tr_t48, observed).
narrative_ontology:measurement(homo_tr_t56, homoousios_nicene__subordinationist_reading, theater_ratio, 56, 0.38).
narrative_ontology:measurement_basis(homo_tr_t56, observed).

% Extraction over time
narrative_ontology:measurement(homo_be_t0, homoousios_nicene__subordinationist_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement_basis(homo_be_t0, observed).
narrative_ontology:measurement(homo_be_t8, homoousios_nicene__subordinationist_reading, base_extractiveness, 8, 0.47).
narrative_ontology:measurement_basis(homo_be_t8, observed).
narrative_ontology:measurement(homo_be_t16, homoousios_nicene__subordinationist_reading, base_extractiveness, 16, 0.51).
narrative_ontology:measurement_basis(homo_be_t16, observed).
narrative_ontology:measurement(homo_be_t24, homoousios_nicene__subordinationist_reading, base_extractiveness, 24, 0.54).
narrative_ontology:measurement_basis(homo_be_t24, observed).
narrative_ontology:measurement(homo_be_t32, homoousios_nicene__subordinationist_reading, base_extractiveness, 32, 0.53).
narrative_ontology:measurement_basis(homo_be_t32, observed).
narrative_ontology:measurement(homo_be_t40, homoousios_nicene__subordinationist_reading, base_extractiveness, 40, 0.56).
narrative_ontology:measurement_basis(homo_be_t40, observed).
narrative_ontology:measurement(homo_be_t48, homoousios_nicene__subordinationist_reading, base_extractiveness, 48, 0.58).
narrative_ontology:measurement_basis(homo_be_t48, observed).
narrative_ontology:measurement(homo_be_t56, homoousios_nicene__subordinationist_reading, base_extractiveness, 56, 0.58).
narrative_ontology:measurement_basis(homo_be_t56, observed).

% Suppression requirement over time
narrative_ontology:measurement(homo_su_t0, homoousios_nicene__subordinationist_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement_basis(homo_su_t0, observed).
narrative_ontology:measurement(homo_su_t8, homoousios_nicene__subordinationist_reading, suppression_requirement, 8, 0.45).
narrative_ontology:measurement_basis(homo_su_t8, observed).
narrative_ontology:measurement(homo_su_t16, homoousios_nicene__subordinationist_reading, suppression_requirement, 16, 0.52).
narrative_ontology:measurement_basis(homo_su_t16, observed).
narrative_ontology:measurement(homo_su_t24, homoousios_nicene__subordinationist_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement_basis(homo_su_t24, observed).
narrative_ontology:measurement(homo_su_t32, homoousios_nicene__subordinationist_reading, suppression_requirement, 32, 0.63).
narrative_ontology:measurement_basis(homo_su_t32, observed).
narrative_ontology:measurement(homo_su_t40, homoousios_nicene__subordinationist_reading, suppression_requirement, 40, 0.66).
narrative_ontology:measurement_basis(homo_su_t40, observed).
narrative_ontology:measurement(homo_su_t48, homoousios_nicene__subordinationist_reading, suppression_requirement, 48, 0.71).
narrative_ontology:measurement_basis(homo_su_t48, observed).
narrative_ontology:measurement(homo_su_t56, homoousios_nicene__subordinationist_reading, suppression_requirement, 56, 0.75).
narrative_ontology:measurement_basis(homo_su_t56, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(homoousios_nicene__subordinationist_reading, identity_coordination).
narrative_ontology:affects_constraint(homoousios_nicene__subordinationist_reading, homoousios_nicene__metaphysical_equality_reading).
narrative_ontology:affects_constraint(homoousios_nicene__subordinationist_reading, homoousios_nicene__honorific_similarity_reading).
narrative_ontology:affects_constraint(homoousios_nicene__subordinationist_reading, filioque_controversy).

% DUAL FORMULATION NOTE:
% The homoousios kernel decomposes into three readings because one term supports structurally distinct constraints with different extraction, different beneficiary and victim sets, and different authority groundings. This story is the subordinationist member; it links to its siblings rather than averaging over them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
