% ============================================================================
% CONSTRAINT STORY: homoousios_nicene__metaphysical_equality_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_homoousios_nicene__metaphysical_equality_reading, []).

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
 *   constraint_id: homoousios_nicene__metaphysical_equality_reading
 *   human_readable: Nicene Homoousios as Full Ontological Equality of Father and Son
 *   domain: historical_theology/ecclesiastical_history/philosophy_of_religion
 *
 * SUMMARY:
 *   The kernel is homoousios, the term ratified at Nicaea and re-ratified
 *   with an expanded creed at Constantinople. This story is one reading of
 *   that kernel: the metaphysical equality reading, on which the term asserts
 *   that Father and Son share one divine ousia numerically, are co-eternal,
 *   and admit no subordination in being. The arrangement that carries the
 *   reading is conciliar and episcopal: bishops define the term, councils
 *   ratify it, and imperial power enforces the ratification by exile,
 *   deposition, and the reassignment of churches. Heterodox christologies
 *   enter the victim set as anathematized parties. Claim and metrics are
 *   authored independently: the constraint is claimed as tangled rope because
 *   it does solve a real coordination problem (a common criterion of
 *   communion across a dispersed church) while extracting asymmetrically from
 *   those it excludes; the metrics describe that extraction at substantial,
 *   not negligible, levels.
 *
 * KEY AGENTS:
 *   - pro_nicene_episcopate: primary agenda setter (institutional/constrained) - administers the creed and collects the sees
 *   - imperial_court: beneficiary and secondary agenda setter (institutional/arbitrage) - enforces the canons but can reverse its favor at low cost
 *   - arian_communities: primary target (organized/constrained) - hold churches under anathema
 *   - homoiousian_clergy: target (moderate/constrained) - accept essence-likeness but reject the term
 *   - pneumatomachi: target (moderate/constrained) - accept the Son's consubstantiality, deny the Spirit's
 *   - lay_congregations: beneficiary and payer (organized/constrained) - receive the liturgy, bear conformity costs
 *   - gothic_arian_churches: excluded (organized/constrained) - outside the imperial settlement
 *   - modern_historical_theologians: analytical observer (analytical/analytical) - see the full structure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(homoousios_nicene__metaphysical_equality_reading, 0.66).
domain_priors:suppression_score(homoousios_nicene__metaphysical_equality_reading, 0.78).
domain_priors:theater_ratio(homoousios_nicene__metaphysical_equality_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(homoousios_nicene__metaphysical_equality_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(homoousios_nicene__metaphysical_equality_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(homoousios_nicene__metaphysical_equality_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(homoousios_nicene__metaphysical_equality_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(homoousios_nicene__metaphysical_equality_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(homoousios_nicene__metaphysical_equality_reading, tangled_rope).
narrative_ontology:human_readable(homoousios_nicene__metaphysical_equality_reading, "Nicene Homoousios as Full Ontological Equality of Father and Son").
narrative_ontology:topic_domain(homoousios_nicene__metaphysical_equality_reading, "historical_theology/ecclesiastical_history/philosophy_of_religion").

domain_priors:requires_active_enforcement(homoousios_nicene__metaphysical_equality_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(homoousios_nicene__metaphysical_equality_reading, '92306cdd-8b99-4708-a750-5d12a3e2425b').
narrative_ontology:cs_kernel_codification('92306cdd-8b99-4708-a750-5d12a3e2425b', fixed_text).
narrative_ontology:cs_authority_grounding('92306cdd-8b99-4708-a750-5d12a3e2425b', lineage).
narrative_ontology:cs_interpretation_layer_present('92306cdd-8b99-4708-a750-5d12a3e2425b').
narrative_ontology:cs_reading_relation('92306cdd-8b99-4708-a750-5d12a3e2425b', homoousios_nicene__subordinationist_reading, forecloses).
narrative_ontology:cs_reading_relation('92306cdd-8b99-4708-a750-5d12a3e2425b', homoousios_nicene__honorific_similarity_reading, influences).
narrative_ontology:cs_axiom('92306cdd-8b99-4708-a750-5d12a3e2425b', foundational, numerical_identity_of_divine_ousia).
narrative_ontology:cs_axiom_status(numerical_identity_of_divine_ousia, holdable).
narrative_ontology:cs_axiom_grounding('92306cdd-8b99-4708-a750-5d12a3e2425b', numerical_identity_of_divine_ousia, theological).
narrative_ontology:cs_axiom('92306cdd-8b99-4708-a750-5d12a3e2425b', secondary, no_ontological_priority_in_generation).
narrative_ontology:cs_axiom_status(no_ontological_priority_in_generation, holdable).
narrative_ontology:cs_axiom_grounding('92306cdd-8b99-4708-a750-5d12a3e2425b', no_ontological_priority_in_generation, theological).
narrative_ontology:cs_reference_frame('92306cdd-8b99-4708-a750-5d12a3e2425b', consubstantial_coequality_of_father_and_son).
narrative_ontology:cs_drift_state('92306cdd-8b99-4708-a750-5d12a3e2425b', post_cappadocian_and_modern_trinitarian_debate, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('92306cdd-8b99-4708-a750-5d12a3e2425b', '').
narrative_ontology:cs_kernel_id(homoousios_nicene__metaphysical_equality_reading, homoousios_nicene).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(homoousios_nicene__metaphysical_equality_reading, pro_nicene_episcopate).
narrative_ontology:constraint_beneficiary(homoousios_nicene__metaphysical_equality_reading, imperial_court).
narrative_ontology:constraint_beneficiary(homoousios_nicene__metaphysical_equality_reading, lay_congregations).
narrative_ontology:constraint_victim(homoousios_nicene__metaphysical_equality_reading, arian_communities).
narrative_ontology:constraint_victim(homoousios_nicene__metaphysical_equality_reading, homoiousian_clergy).
narrative_ontology:constraint_victim(homoousios_nicene__metaphysical_equality_reading, pneumatomachi).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(homoousios_nicene__metaphysical_equality_reading, lay_congregations).
narrative_ontology:constraint_vindicates(homoousios_nicene__metaphysical_equality_reading, consubstantial_coequality_of_father_and_son).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Convokes and ratifies the councils, drafts the creedal formula, and administers the anathemas that decide who may hold a see. Its standing depends on the settlement holding: a bishop who repudiates homoousios loses his chair, so the seat that sets the rule is also bound by it. It receives the churches' endowments and the imperial favor that follows doctrinal agreement.
narrative_ontology:constraint_stakeholder(homoousios_nicene__metaphysical_equality_reading, pro_nicene_episcopate, agenda_setter,
    institutional, generational, constrained, continental).

% Convenes and funds the councils and enforces their canons by exile, deposition, and the reassignment of churches. It collects a unified ecclesiastical administration from the settlement, and it can reverse its doctrinal favor at low cost to itself (as it did between 337 and 361), transferring the costs of reversal onto the episcopate and the congregations.
narrative_ontology:constraint_stakeholder(homoousios_nicene__metaphysical_equality_reading, imperial_court, beneficiary,
    institutional, generational, arbitrage, continental).
narrative_ontology:stakeholder_secondary_role(homoousios_nicene__metaphysical_equality_reading, imperial_court, agenda_setter).

% Hold churches, bishops, and at times imperial favor, and after the settlement hold them under anathema. They can accept the term and be readmitted, or keep their congregations and lose legal standing, buildings, and clergy to the winners. Their theologians argue that the Son is genuinely begotten and not a creature like the others, and that homoousios erases the generation.
narrative_ontology:constraint_stakeholder(homoousios_nicene__metaphysical_equality_reading, arian_communities, payer,
    organized, generational, constrained, continental).

% Accept the Son's likeness to the Father in essence but reject homoousios as Sabellian or as implying a material division of the divine. They are neither the winners' allies nor the radical Arians' party, and the settlement treats them as heterodox; their sees are the swing vote that the court and the Nicene party both court and punish.
narrative_ontology:constraint_stakeholder(homoousios_nicene__metaphysical_equality_reading, homoiousian_clergy, payer,
    moderate, biographical, constrained, continental).

% Accept the Son's consubstantiality but deny that the Spirit is God in the same sense. The homoousios settlement applied to the Son does not by itself decide their case; the extension of the same logic to the Spirit costs them their sees. Their objection is that the settlement proves too much.
narrative_ontology:constraint_stakeholder(homoousios_nicene__metaphysical_equality_reading, pneumatomachi, payer,
    moderate, biographical, constrained, regional).

% Receive a settled liturgy, a creed to recite at baptism, and a coherent account of whom they pray to. They also bear the costs of conformity: pressure to communicate with whichever bishop is in favor, the loss of alternative congregations, and the penalties attached to dissent. They have no seat at the councils that decide their worship.
narrative_ontology:constraint_stakeholder(homoousios_nicene__metaphysical_equality_reading, lay_congregations, beneficiary,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(homoousios_nicene__metaphysical_equality_reading, lay_congregations, payer).

% Outside the imperial frontier, they receive the homoian faith and have no seat in the councils that define orthodoxy. The settlement's authority stops at the border, and their exclusion from the conversation is sealed by the political line rather than by argument.
narrative_ontology:constraint_stakeholder(homoousios_nicene__metaphysical_equality_reading, gothic_arian_churches, excluded,
    organized, generational, constrained, continental).

% Read the conciliar acts, the polemical literature, and the material record of the churches. They can see the whole structure at once: the doctrinal claim, the imperial enforcement, and the institutional interests that carried it. They neither collect from the settlement nor bear its costs.
narrative_ontology:constraint_stakeholder(homoousios_nicene__metaphysical_equality_reading, modern_historical_theologians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(homoousios_nicene__metaphysical_equality_reading, pro_nicene_episcopate).
narrative_ontology:fixing_cost_class(homoousios_nicene__metaphysical_equality_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single, precise criterion of shared faith by which bishops across the empire can recognize one another's churches as one communion, settle disputes by a common standard rather than local custom, and hand one teachable doctrine to catechumens across languages and provinces.
% TRANSFER_FUNCTION: Moves ecclesiastical legitimacy, communion, and control of episcopal sees and their endowments from non-Nicene clergy and congregations to the pro-Nicene episcopate, backed by imperial exile, deposition, and the reassignment of churches.
% ABSENT_VOICES: The deposed and exiled bishops; the homoiousian moderates who objected that homoousios smuggled in Sabellianism or a material division of the divine; the Pneumatomachi who accepted the Son's divinity but not the Spirit's; and the lay congregations who bore conformity costs with no vote. After the settlement they are outside the councils rather than in them, and their objections survive mainly in the writings of their opponents and in the churches beyond the frontier.
% DISAPPEARANCE_RATIONALE: If the settlement and its enforcement vanished overnight, the imperial church's communion structure would re-fragment into the rival confessions it had suppressed, episcopal sees would lose their legal standing, and the doctrinal vocabulary of Western and Eastern Christianity would be unrecognizable. The theological question would remain, but the institutional arrangement that answers it (councils, creeds, episcopal hierarchy) would reorganize.
% FOUNDING_PROBLEM: How to confess one God while worshipping and baptizing the Son and the Spirit, against the claim that the Son is a creature who was not before he was begotten.
% FOUNDING_PROBLEM_CORROBORATION: The pro-Nicene episcopate attests that the problem is answered by homoousios. Non-Nicene communities (the Arian churches of the successor kingdoms, the homoiousian tradition, later Socinians and Unitarians) and modern historians of doctrine outside the beneficiary set attest that the term redefined the problem rather than solving it. No non-Nicene party corroborates that the settlement resolves it.
narrative_ontology:disappearance_verdict(homoousios_nicene__metaphysical_equality_reading, world_rearranges).
narrative_ontology:founding_problem_status(homoousios_nicene__metaphysical_equality_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(homoousios_nicene__metaphysical_equality_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(homoousios_nicene__metaphysical_equality_reading, 'none', 1).
narrative_ontology:epsilon_provenance(homoousios_nicene__metaphysical_equality_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(homoousios_nicene__metaphysical_equality_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(homoousios_nicene__metaphysical_equality_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(homoousios_nicene__metaphysical_equality_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high because the settlement transfers control of sees, endowments, and legal standing from non-Nicene clergy to the pro-Nicene episcopate. Suppression is higher still: the settlement's persistence in the fourth and fifth centuries depended on imperial coercion (exile of bishops, confiscation of churches, penalties for assembly), and the anathemas are the legal form of that coercion; the suppression series peaks at the Theodosian establishment and then declines slightly as coercion is absorbed into ordinary law rather than conciliar action. Theater is moderate: the doctrinal work is real, but a growing share of conciliar activity is position-defense dressed as doctrinal clarification. Accessibility collapse is moderate-high: within the empire alternatives closed, but outside the frontier and in monastic networks they persisted. Resistance is substantial: the Arian and homoiousian parties resisted for decades with imperial backing of their own, and later Unitarian and Socinian movements reopened the question.
 *
 * PERSPECTIVAL GAP:
 *   From the pro-Nicene episcopate's seat the arrangement is a genuine resolution of a real doctrinal crisis and the term is the church's safeguard against Arian reduction. From the Arian and homoiousian seats the same structure is an imperially backed exclusion, and the term's ambiguity (ousia as substance, essence, or primary entity) is the vehicle of that exclusion. From the lay congregation's seat it is a mixed gift: a stable worship and a coerced one. From the imperial court's seat it is an instrument of administration whose doctrinal content is fungible. The engine computes these divergences from the power and exit data; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The pro-Nicene episcopate sits near the beneficiary end: it administers the rule and collects the sees. The imperial court is also a beneficiary but with arbitrage-grade exit, since it can reverse its doctrinal favor at low cost to itself, so its directionality sits nearer the middle than a pure beneficiary's. The Arian communities, homoiousian clergy, and Pneumatomachi sit near the full-target end: they pay the costs (churches, exile, legal disability) and have constrained exits (accept the term and be readmitted, or keep the congregations and lose standing). Lay congregations are mixed: a settled liturgy received, conformity costs borne. The Gothic Arian churches are excluded rather than targeted, since the settlement's reach ends at the frontier.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was to say who God is in a way that could be taught, prayed, and shared across the empire's churches. Whether the mandate is live is contested: pro-Nicene churches attest it as the faith, while non-Nicene communities and modern historical theologians attest that the term redefined rather than solved the problem. Classifying as tangled rope rather than rope prevents reading the settlement as pure coordination, since the coercion is not incidental to its persistence. Classifying as tangled rope rather than snare prevents reading it as pure extraction, since the coordination good (a shared creed, a common baptism, a teachable doctrine) is real and widely received, and even the victims largely accepted the doctrinal grammar while rejecting the term. Mandatrophy is not declared resolved: the institutional mandate has not clearly outlived its function, since the churches still recite the creed.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Is the disagreement among the readings of homoousios_nicene located in the semantic content of ousia, or in the authority to fix that content?',
    'Comparative reading of the three story files: if their extractiveness, beneficiary/victim structure, and classification diverge, the readings are distinct constraints; if they converge and differ only in declared interpretation, they are one constraint seen from the observer axis.',
    'If the disagreement is semantic, the family is correctly decomposed into three linked constraints; if it is authority-based, this story over-decomposes a single constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the committer-axis disagreement between homoousios readings is structurally located.').

omega_variable(
    ousia_referent_ambiguity,
    'Does homoousios assert numerical identity of substance, generic sameness of essence, or a primary-entity relation between Father and Son?',
    'Reconstruct fourth-century usage (Athanasius, the Cappadocians, the homoiousians) against later scholastic and modern distinctions, and test whether the homoiousian charge of Sabellianism or of material division was a misreading or a consequence of the term''s under-determination.',
    'If the term was under-determined, the metaphysical equality reading is a later specification rather than the term''s original sense, and the suppression of the honorific and subordinationist readings did interpretive work that the word alone did not.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ousia_referent_ambiguity, conceptual, 'The semantic under-determination of ousia that separates the readings.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression measured here structural (imperial law, exile, confiscation) or internalized (liturgical formation, creedal recitation, baptismal identity)?',
    'Post-establishment trajectory: once legal enforcement of dissent becomes impossible, does the constraint''s suppression persist in the churches'' own discipline and in believers'' formation? If so, a large share is internalized.',
    'If internalized, the constraint''s effective suppression is higher than the structural measure suggests, and the extraction is carried by the dissenting subject rather than by the imperial officer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression in a creedal constraint.').

omega_variable(
    cs_authority_framing,
    'Is the authority grounding of the settlement lineage (continuity with the apostles and fathers) or extraction (an episcopate that benefits from preventing kernel revision)?',
    'Test which account predicts observed behavior: does the episcopate accept revision when the kernel''s meaning is contested (as when the creed was revised), or does it accept only revisions that improve its position? Lineage predicts faithful interpretation; extraction predicts position-preserving interpretation.',
    'If extraction, cs_structure.authority_grounding should be extraction rather than lineage, and the interpretation layer is a drift-absorption device for institutional benefit rather than for fidelity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cs_authority_framing, conceptual, 'Whether the episcopate''s authority is lineage-grounded or extractive.').

omega_variable(
    imperial_support_contingency,
    'Is the settlement''s persistence dependent on imperial enforcement, or did it survive on its own once imperial support was withdrawn?',
    'Natural experiment in the successor kingdoms: the Nicene settlement persisted in the Romanized churches under Arian rulers, while Arian churches disappeared after their kingdoms fell. Compare with the churches outside the empire.',
    'If the settlement survived without imperial support, the extraction attributed to the imperial-beneficiary structure is lower than measured; if it depended on that support, the tangled rope classification is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(imperial_support_contingency, empirical, 'Whether the settlement is self-sustaining or enforcement-dependent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(homoousios_nicene__metaphysical_equality_reading, 0, 126).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(homoousios_metaphysical_tr_t0, homoousios_nicene__metaphysical_equality_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(homoousios_metaphysical_tr_t12, homoousios_nicene__metaphysical_equality_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement(homoousios_metaphysical_tr_t35, homoousios_nicene__metaphysical_equality_reading, theater_ratio, 35, 0.33).
narrative_ontology:measurement(homoousios_metaphysical_tr_t56, homoousios_nicene__metaphysical_equality_reading, theater_ratio, 56, 0.42).
narrative_ontology:measurement(homoousios_metaphysical_tr_t81, homoousios_nicene__metaphysical_equality_reading, theater_ratio, 81, 0.45).
narrative_ontology:measurement(homoousios_metaphysical_tr_t106, homoousios_nicene__metaphysical_equality_reading, theater_ratio, 106, 0.47).
narrative_ontology:measurement(homoousios_metaphysical_tr_t126, homoousios_nicene__metaphysical_equality_reading, theater_ratio, 126, 0.48).

% Extraction over time
narrative_ontology:measurement(homoousios_metaphysical_be_t0, homoousios_nicene__metaphysical_equality_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(homoousios_metaphysical_be_t12, homoousios_nicene__metaphysical_equality_reading, base_extractiveness, 12, 0.5).
narrative_ontology:measurement(homoousios_metaphysical_be_t35, homoousios_nicene__metaphysical_equality_reading, base_extractiveness, 35, 0.55).
narrative_ontology:measurement(homoousios_metaphysical_be_t56, homoousios_nicene__metaphysical_equality_reading, base_extractiveness, 56, 0.6).
narrative_ontology:measurement(homoousios_metaphysical_be_t81, homoousios_nicene__metaphysical_equality_reading, base_extractiveness, 81, 0.62).
narrative_ontology:measurement(homoousios_metaphysical_be_t106, homoousios_nicene__metaphysical_equality_reading, base_extractiveness, 106, 0.64).
narrative_ontology:measurement(homoousios_metaphysical_be_t126, homoousios_nicene__metaphysical_equality_reading, base_extractiveness, 126, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(homoousios_metaphysical_su_t0, homoousios_nicene__metaphysical_equality_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(homoousios_metaphysical_su_t12, homoousios_nicene__metaphysical_equality_reading, suppression_requirement, 12, 0.58).
narrative_ontology:measurement(homoousios_metaphysical_su_t35, homoousios_nicene__metaphysical_equality_reading, suppression_requirement, 35, 0.66).
narrative_ontology:measurement(homoousios_metaphysical_su_t56, homoousios_nicene__metaphysical_equality_reading, suppression_requirement, 56, 0.86).
narrative_ontology:measurement(homoousios_metaphysical_su_t81, homoousios_nicene__metaphysical_equality_reading, suppression_requirement, 81, 0.83).
narrative_ontology:measurement(homoousios_metaphysical_su_t106, homoousios_nicene__metaphysical_equality_reading, suppression_requirement, 106, 0.8).
narrative_ontology:measurement(homoousios_metaphysical_su_t126, homoousios_nicene__metaphysical_equality_reading, suppression_requirement, 126, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(homoousios_nicene__metaphysical_equality_reading, identity_coordination).
narrative_ontology:affects_constraint(homoousios_nicene__metaphysical_equality_reading, homoousios_nicene__subordinationist_reading).
narrative_ontology:affects_constraint(homoousios_nicene__metaphysical_equality_reading, homoousios_nicene__honorific_similarity_reading).

% DUAL FORMULATION NOTE:
% The homoousios kernel decomposes into three linked readings, not one constraint with an interpretation parameter: metaphysical equality (this story), subordination of being, and honorific similarity. The equality reading is upstream of the other two because its conciliar ratification fixed the term's official referent and thereby changed the legitimacy conditions under which the sibling readings could be held.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
