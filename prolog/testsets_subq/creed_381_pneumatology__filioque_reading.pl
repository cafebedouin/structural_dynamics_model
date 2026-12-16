% ============================================================================
% CONSTRAINT STORY: creed_381_pneumatology__filioque_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_creed_381_pneumatology__filioque_reading, []).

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
 *   constraint_id: creed_381_pneumatology__filioque_reading
 *   human_readable: Filioque Clause and Papal Authority to Clarify Implicit Trinitarian Doctrine
 *   domain: historical_theology/ecclesiastical_authority/commitment_system
 *
 * SUMMARY:
 *   The Western church confesses that the Holy Spirit proceeds from the
 *   Father and the Son (Filioque). The clause entered Spain at Toledo (589),
 *   was pressed by the Frankish court (809), was sung at Rome from 1014, and
 *   was made de fide at Lyons (1274) and Florence (1439); the Roman
 *   magisterium defends it as a clarification of what the creed of 381
 *   already implies. Mutual anathemas followed the breach of 1054 and were
 *   lifted only in 1965, without resolution of the doctrine. This story is
 *   one reading of the kernel creed_381_pneumatology: the filioque_reading,
 *   which holds both the double procession and the magisterium's authority to
 *   clarify implicit Trinitarian doctrine. It is generated as a single,
 *   epsilon-invariant constraint: the sibling readings (monoprocession,
 *   ecumenical reunion) are separate constraints, linked in the network and
 *   named in the omega variables, not averaged into this one.
 *
 * KEY AGENTS:
 *   - papal_magisterium: agenda setter and primary beneficiary (institutional/generational) - defines the clause as doctrine and administers its liturgical imposition
 *   - latin_western_church: beneficiary (organized/generational) - inherits a unified doctrinal and juridical order it does not pay for
 *   - western_crowns: secondary agenda setter and beneficiary (powerful/generational) - pressed the insertion and funded its enforcement
 *   - eastern_patriarchates: payer (institutional/generational) - the Eastern thrones whose common creed was altered without their consent
 *   - eastern_lay_faithful: payer and excluded (powerless/biographical) - bear broken communion and Latinization without a voice
 *   - eastern_monastic_opposition: excluded (organized/generational) - the anti-union clergy and monks whose position carried the Byzantine church
 *   - eastern_catholic_uniate_churches: dual seat (moderate/generational) - collect recognition and pay Latinization
 *   - ecumenical_dialogue_commissions: analytical observer (moderate/generational) - see the whole structure without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(creed_381_pneumatology__filioque_reading, 0.74).
domain_priors:suppression_score(creed_381_pneumatology__filioque_reading, 0.45).
domain_priors:theater_ratio(creed_381_pneumatology__filioque_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(creed_381_pneumatology__filioque_reading, extractiveness, 0.74).
narrative_ontology:constraint_metric(creed_381_pneumatology__filioque_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(creed_381_pneumatology__filioque_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(creed_381_pneumatology__filioque_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(creed_381_pneumatology__filioque_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(creed_381_pneumatology__filioque_reading, tangled_rope).
narrative_ontology:human_readable(creed_381_pneumatology__filioque_reading, "Filioque Clause and Papal Authority to Clarify Implicit Trinitarian Doctrine").
narrative_ontology:topic_domain(creed_381_pneumatology__filioque_reading, "historical_theology/ecclesiastical_authority/commitment_system").

domain_priors:requires_active_enforcement(creed_381_pneumatology__filioque_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(creed_381_pneumatology__filioque_reading, '48a0491c-701b-4818-a3ff-8eb6d2905406').
narrative_ontology:cs_kernel_codification('48a0491c-701b-4818-a3ff-8eb6d2905406', fixed_text).
narrative_ontology:cs_authority_grounding('48a0491c-701b-4818-a3ff-8eb6d2905406', extraction).
narrative_ontology:cs_interpretation_layer_present('48a0491c-701b-4818-a3ff-8eb6d2905406').
narrative_ontology:cs_reading_relation('48a0491c-701b-4818-a3ff-8eb6d2905406', creed_381_pneumatology__monoprocession_reading, forecloses).
narrative_ontology:cs_reading_relation('48a0491c-701b-4818-a3ff-8eb6d2905406', creed_381_pneumatology__ecumenical_reunion_reading, influences).
narrative_ontology:cs_axiom('48a0491c-701b-4818-a3ff-8eb6d2905406', foundational, spirit_proceeds_from_father_and_son).
narrative_ontology:cs_axiom_status(spirit_proceeds_from_father_and_son, holdable).
narrative_ontology:cs_axiom_grounding('48a0491c-701b-4818-a3ff-8eb6d2905406', spirit_proceeds_from_father_and_son, theological).
narrative_ontology:cs_axiom('48a0491c-701b-4818-a3ff-8eb6d2905406', foundational, magisterium_authorized_to_clarify_implicit_doctrine).
narrative_ontology:cs_axiom_status(magisterium_authorized_to_clarify_implicit_doctrine, holdable).
narrative_ontology:cs_axiom_grounding('48a0491c-701b-4818-a3ff-8eb6d2905406', magisterium_authorized_to_clarify_implicit_doctrine, conventional).
narrative_ontology:cs_reference_frame('48a0491c-701b-4818-a3ff-8eb6d2905406', petrine_interpretive_primacy).
narrative_ontology:cs_drift_state('48a0491c-701b-4818-a3ff-8eb6d2905406', post_vatican_ii_ecumenical_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('48a0491c-701b-4818-a3ff-8eb6d2905406', '').
narrative_ontology:cs_kernel_id(creed_381_pneumatology__filioque_reading, creed_381_pneumatology).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(creed_381_pneumatology__filioque_reading, papal_magisterium).
narrative_ontology:constraint_beneficiary(creed_381_pneumatology__filioque_reading, latin_western_church).
narrative_ontology:constraint_victim(creed_381_pneumatology__filioque_reading, eastern_patriarchates).
narrative_ontology:constraint_victim(creed_381_pneumatology__filioque_reading, eastern_lay_faithful).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(creed_381_pneumatology__filioque_reading, western_crowns).
narrative_ontology:constraint_beneficiary(creed_381_pneumatology__filioque_reading, eastern_catholic_uniate_churches).
narrative_ontology:constraint_victim(creed_381_pneumatology__filioque_reading, eastern_catholic_uniate_churches).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Declares what the creed of 381 implies and has made the double procession de fide (Lyons 1274, Florence 1439), later defining its own teaching office as infallible (Vatican I, 1870). It administers the liturgical text, permits or forbids translations, and negotiates with the East from the position that the Greek form may be tolerated while the Latin doctrine remains normative. It collects jurisdiction, primacy of teaching, and the institutional rents of a centralized communion, and it can revise its own discipline at will, as it did when Rome long refused to sing the clause and then adopted it in 1014.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__filioque_reading, papal_magisterium, agenda_setter,
    institutional, generational, arbitrage, global).

% The Western bishops, clergy, theologians, and laity who recite the clause in the Mass and receive a unified doctrinal and juridical order from the see. Its theologians (Augustine, Ambrose, Anselm, Aquinas) supply the double-procession account, and its bishops inherit a system in which the Western formula simply is the faith. It bears little of the arrangement's cost and collects the benefits of communion with the see; individual dissenters can exit (to the Eastern rite, to Protestant churches, or to silence) but the corporate body does not pay.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__filioque_reading, latin_western_church, beneficiary,
    organized, generational, mobile, global).

% The Frankish court pressed the addition at Aachen (809), and later imperial, Spanish, and Portuguese crowns carried the Latin rite and hierarchy into the East (the Latin patriarchate of Constantinople after 1204; royal patronage over uniate churches). They collect legitimation and ecclesiastical patronage from a unified Western church. They are not the doctrinal authority, but they funded and enforced it, and they could withhold or redirect that support.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__filioque_reading, western_crowns, agenda_setter,
    powerful, generational, mobile, continental).
narrative_ontology:stakeholder_secondary_role(creed_381_pneumatology__filioque_reading, western_crowns, beneficiary).

% The sees of Constantinople, Alexandria, Antioch, and Jerusalem, with the Greek theological tradition (Photios, Mark Eugenikos, Gregory Palamas). Their common creed was sung for centuries without the clause, and the alteration was made without their consent, placing them on the Western account in defect of faith. They bear the broken communion, the Latin sack of 1204, the Latin hierarchies installed after it, and the pressure of uniate unions. Their exit is the schism they already inhabit, and it costs them the name of schismatic; under Ottoman rule their negotiating room was further bounded.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__filioque_reading, eastern_patriarchates, payer,
    institutional, generational, constrained, continental).

% The ordinary Eastern Christians who recite the creed without the clause and who lived through Latin conquest, uniate settlements, and the Latinization of their liturgies. They had no voice in the negotiations at Florence and none in the papal definitions, and they have repeatedly repudiated unions their hierarchs signed. They carry costs they did not choose; their options are to remain, to accept union, or to leave their communities.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__filioque_reading, eastern_lay_faithful, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(creed_381_pneumatology__filioque_reading, eastern_lay_faithful, excluded).

% The Athonite monks, Mark Eugenikos, and the anti-union clergy who rejected Florence. They held no vote in the imperial negotiations, yet their position carried the Byzantine church within a few years of the union's signing. They would have repudiated any settlement that accepted the Filioque and papal primacy, and they were able to mobilize popular and monastic resistance that the hierarchy could not ignore.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__filioque_reading, eastern_monastic_opposition, excluded,
    organized, generational, constrained, regional).

% Communities that accepted Roman communion while retaining an Eastern liturgy (Brest 1596, Uzhhorod 1646, the Melkites, the Maronites). They collect recognition, protection from the see, and the right to keep their rite; they also bear Latinization, including the insertion of the Filioque into their liturgies, celibacy requirements, and calendar changes. Returning to Orthodoxy would cost them what the union secured, so their exit is constrained.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__filioque_reading, eastern_catholic_uniate_churches, beneficiary,
    moderate, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(creed_381_pneumatology__filioque_reading, eastern_catholic_uniate_churches, payer).

% The bilateral theological dialogues and the Vatican's unity office since the 1960s. They analyze the historical record, propose that the clause be dropped from the creed or reinterpreted through 'through the Son' language, and have no power to change the liturgy. They see the whole structure without collecting from it or paying for it.
narrative_ontology:constraint_stakeholder(creed_381_pneumatology__filioque_reading, ecumenical_dialogue_commissions, observer,
    moderate, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(creed_381_pneumatology__filioque_reading, papal_magisterium).
narrative_ontology:fixing_cost_class(creed_381_pneumatology__filioque_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single shared confession of the Trinity across a multi-lingual communion, together with a common liturgical and juridical order, so that a dispersed church can recognize fellowship and transmit a stable rule of faith; the magisterial office supplies an adjudicating voice when the rule's meaning is disputed.
% TRANSFER_FUNCTION: Moves doctrinal authority, ecclesiastical jurisdiction, and the material rents attached to them (appointments, tithes, legations, liturgical uniformity) from the Eastern patriarchal churches toward the Roman see and its Western clerical establishment; the creed text itself moves from a jointly held conciliar possession to an instrument of papal definition.
% ABSENT_VOICES: The Eastern patriarchs were not consulted when the clause entered the Western liturgy (Toledo 589, Aachen 809, Rome 1014); the Greek delegates at Florence signed under imperial duress and were repudiated at home; the laity of both East and West, who recite the creed, had no voice in its alteration; and the anti-union monks were excluded from the negotiations even though their position carried the Byzantine church. They would argue that a common creed cannot be amended by one see, and that the theological autonomy of a church is not a papal possession.
% DISAPPEARANCE_RATIONALE: If the clause and the magisterial claim to clarify it vanished overnight, the Latin liturgical and doctrinal settlement would lose a defining article, the papal teaching office would be substantially narrower, the doctrinal core of the Roman-East schism would dissolve, the uniate churches' rationale would change, and the Augustinian pneumatology would lose its conciliar carrier. The Western church would have to renegotiate its confession with the East from a position of equality rather than definition.
% FOUNDING_PROBLEM: How to secure doctrinal unity in a communion spanning Latin and Greek worlds when the 381 creed's pneumatology states only that the Spirit proceeds from the Father while the Western Augustinian tradition confesses the Son's role; the arrangement was built to resolve that ambiguity and to keep the church speaking with one voice under a single adjudicating see.
% FOUNDING_PROBLEM_CORROBORATION: The Roman see attests the founding problem from its own seat: it says the clause clarifies an implicit doctrine and that the church needs a living magisterium to say so. Outside the beneficiary set, the Eastern patriarchs attest a different genealogy - the problem was Latin unilateralism, not ambiguity - and the historical record corroborates that Rome itself long refused to sing the clause and adopted it only in 1014, which undercuts the claim that the clarification was a settled necessity even in the West.
narrative_ontology:disappearance_verdict(creed_381_pneumatology__filioque_reading, world_rearranges).
narrative_ontology:founding_problem_status(creed_381_pneumatology__filioque_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(creed_381_pneumatology__filioque_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(creed_381_pneumatology__filioque_reading, 'none', 1).
narrative_ontology:epsilon_provenance(creed_381_pneumatology__filioque_reading, 0.74, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(creed_381_pneumatology__filioque_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(creed_381_pneumatology__filioque_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(creed_381_pneumatology__filioque_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.74 at the end of the interval) because the clause was not a negotiated common formula but an exercise of an interpretive monopoly whose benefits concentrate in the Roman see and the Western establishment; the arc rises as the claim is institutionalized (Toledo 589 to Florence 1439) and holds after the anathemas are lifted. Suppression is authored separately: it climbs from 0.15 to 0.70 across the enforcement peak at Florence, when union was pressed on a besieged Byzantine delegation, then falls to 0.45 after 1965 as coercion gives way to legitimacy and inertia. Theater rises from 0.12 to 0.48 as the claim that the clause clarifies an implicit doctrine carries more of the justificatory load for a text the 381 creed does not contain. Accessibility collapse (0.60) and resistance (0.55) record that alternatives (monoprocession, 'through the Son', reunion) remain live and that the arrangement is actively contested. The claimed type is tangled_rope and the metrics are authored independently of it: the engine computes the seats, and any divergence between claim and computed type is the measurement, not an error.
 *
 * PERSPECTIVAL GAP:
 *   From the papal seat, the arrangement is a service of unity: a living magisterium guards the deposit and says what it always meant, and the East's refusal is a defect to be healed. From the Eastern patriarchal seat, the same structure is an unconsented alteration of a common possession backed by political and military power; the payer experiences extraction where the beneficiary experiences coordination. The lay faithful on both sides experience the creed as a liturgical given rather than a decision, and the uniate communities experience both faces at once, collecting protection while paying Latinization. The dialogue commissions see the divergence without bearing either side of it.
 *
 * DIRECTIONALITY LOGIC:
 *   The papal magisterium is the structural beneficiary: it collects jurisdiction, primacy of teaching, and institutional rents from the arrangement, and it can move between positions (Rome resisted the clause in the Mass for two centuries before adopting it), so d sits near the beneficiary end. The Latin church collects a unified order at little cost (low d). The Eastern patriarchates and the Eastern laity bear the costs - broken communion, dispossession, Latinization - with constrained or trapped exit (d near the target end). The uniate churches are mixed and the monastic opposition is excluded rather than coordinated. No directionality override is authored: the power-atom keying of overrides would apply one correction to all institutional agents at once, which would blur the papal and patriarchal seats rather than distinguish them.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is the clarification of implicit doctrine and the unity of the church. If the doctrine is not implicit, or if communion held for centuries without the see's interpretive monarchy, then the mandate has outlived its function and what remains is extraction in coordination's clothing. The claimed tangled_rope records that both a genuine coordination function (a shared Trinitarian confession and a working adjudication of disputes) and asymmetric extraction (the unilateral interpretive monopoly) are structurally present. The omega variables keep that question open rather than resolving it in the story's favor; the piton and snare alternatives would be the right classification only if the coordination function were shown to be cover.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (filioque_reading) of the kernel creed_381_pneumatology; where exactly do the sibling readings differ structurally?',
    'Compare the three readings on the same referent: the monoprocession_reading relocates interpretive authority from the Roman magisterium to the ecumenical council, and the ecumenical_reunion_reading relocates it to bilateral recognition. Diffing the readings'' axiom sets isolates whether the disagreement sits in the procession formula, in the authority claim, or in both.',
    'If the disagreement is primarily about authority rather than about the pneumatology, then the measured extraction belongs to the magisterial claim, and a resolution of the procession formula alone would leave the constraint intact.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement across the three readings of creed_381_pneumatology.').

omega_variable(
    implicit_doctrine_retrojustification,
    'Is the Filioque genuinely implicit in the 381 creed, so that the magisterium only clarified it, or is ''clarification of implicit doctrine'' a retro-justification of a Western addition?',
    'Historical-critical study of the 381 text and its fourth-century context (the Spirit is said to proceed ''from the Father''), together with the documented route of the clause through Spain and Francia and its adoption at Rome only in 1014.',
    'If the doctrine is not implicit, the magisterial clarification claim is the sole warrant for the clause, and the extraction is attributable to the authority claim rather than to shared theological content.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(implicit_doctrine_retrojustification, conceptual, 'Whether the clause clarifies or alters the 381 creed.').

omega_variable(
    interpretive_monarchy_as_coordination,
    'Is a single adjudicating see a genuine coordination device for Trinitarian unity, or extraction riding on a real coordination function?',
    'Compare the first eight centuries, when communion held without a monarchical interpreter, with the post-schism West; and examine whether the Eastern churches'' unity is maintained by conciliar practice at comparable cost.',
    'If unity was maintained without the monarchy, part of the measured extraction is surplus rather than the price of coordination, and the tangled_rope claim would move toward snare.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(interpretive_monarchy_as_coordination, conceptual, 'Whether papal interpretive monarchy is necessary for creedal unity.').

omega_variable(
    eastern_cost_attribution,
    'How much of the Eastern churches'' loss (communion, property, hierarchy, liturgy) is attributable to the Filioque clause itself rather than to Latin-Byzantine political conflict?',
    'Disentangle 1204, the Ottoman conquest, and uniate pressure from the doctrinal dispute; examine cases where Latinization proceeded without doctrinal dispute and cases where the clause was contested without dispossession.',
    'If the clause is a small share of the cost, the extraction attributed to this constraint is overstated; if it functions as the marker of a wider jurisdictional regime, it is understated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(eastern_cost_attribution, empirical, 'Attribution of Eastern losses between doctrine and geopolitics.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(creed_381_pneumatology__filioque_reading, 589, 1965).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cree_tr_t589, creed_381_pneumatology__filioque_reading, theater_ratio, 589, 0.12).
narrative_ontology:measurement(cree_tr_t809, creed_381_pneumatology__filioque_reading, theater_ratio, 809, 0.2).
narrative_ontology:measurement(cree_tr_t1014, creed_381_pneumatology__filioque_reading, theater_ratio, 1014, 0.24).
narrative_ontology:measurement(cree_tr_t1054, creed_381_pneumatology__filioque_reading, theater_ratio, 1054, 0.32).
narrative_ontology:measurement(cree_tr_t1274, creed_381_pneumatology__filioque_reading, theater_ratio, 1274, 0.38).
narrative_ontology:measurement(cree_tr_t1439, creed_381_pneumatology__filioque_reading, theater_ratio, 1439, 0.42).
narrative_ontology:measurement(cree_tr_t1965, creed_381_pneumatology__filioque_reading, theater_ratio, 1965, 0.48).

% Extraction over time
narrative_ontology:measurement(cree_be_t589, creed_381_pneumatology__filioque_reading, base_extractiveness, 589, 0.3).
narrative_ontology:measurement(cree_be_t809, creed_381_pneumatology__filioque_reading, base_extractiveness, 809, 0.42).
narrative_ontology:measurement(cree_be_t1014, creed_381_pneumatology__filioque_reading, base_extractiveness, 1014, 0.52).
narrative_ontology:measurement(cree_be_t1054, creed_381_pneumatology__filioque_reading, base_extractiveness, 1054, 0.62).
narrative_ontology:measurement(cree_be_t1274, creed_381_pneumatology__filioque_reading, base_extractiveness, 1274, 0.68).
narrative_ontology:measurement(cree_be_t1439, creed_381_pneumatology__filioque_reading, base_extractiveness, 1439, 0.72).
narrative_ontology:measurement(cree_be_t1965, creed_381_pneumatology__filioque_reading, base_extractiveness, 1965, 0.74).

% Suppression requirement over time
narrative_ontology:measurement(cree_su_t589, creed_381_pneumatology__filioque_reading, suppression_requirement, 589, 0.15).
narrative_ontology:measurement(cree_su_t809, creed_381_pneumatology__filioque_reading, suppression_requirement, 809, 0.28).
narrative_ontology:measurement(cree_su_t1014, creed_381_pneumatology__filioque_reading, suppression_requirement, 1014, 0.38).
narrative_ontology:measurement(cree_su_t1054, creed_381_pneumatology__filioque_reading, suppression_requirement, 1054, 0.52).
narrative_ontology:measurement(cree_su_t1274, creed_381_pneumatology__filioque_reading, suppression_requirement, 1274, 0.62).
narrative_ontology:measurement(cree_su_t1439, creed_381_pneumatology__filioque_reading, suppression_requirement, 1439, 0.7).
narrative_ontology:measurement(cree_su_t1965, creed_381_pneumatology__filioque_reading, suppression_requirement, 1965, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(creed_381_pneumatology__filioque_reading, identity_coordination).
narrative_ontology:affects_constraint(creed_381_pneumatology__filioque_reading, monoprocession_reading).
narrative_ontology:affects_constraint(creed_381_pneumatology__filioque_reading, ecumenical_reunion_reading).

% DUAL FORMULATION NOTE:
% creed_381_pneumatology is a single contested commitment read differently by different parties. This story is the filioque_reading (double procession plus magisterial clarification); its siblings are monoprocession_reading (single procession plus conciliar inviolability) and ecumenical_reunion_reading (mutual recognition of regional formulae). The three share a referent but not an epsilon: this reading authors the arrangement as an interpretive monarchy with high extraction; the monoprocession reading authors the same referent from the East's seat; the reunion reading authors the mutual-recognition arrangement. They are linked, not merged, per epsilon-invariance.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
