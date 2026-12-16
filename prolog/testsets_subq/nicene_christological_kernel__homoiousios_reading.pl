% ============================================================================
% CONSTRAINT STORY: nicene_christological_kernel__homoiousios_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_nicene_christological_kernel__homoiousios_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: nicene_christological_kernel__homoiousios_reading
 *   human_readable: Homoiousian Christological Formula (Similar Substance)
 *   domain: historical_theology/christology/ecclesiastical_authority
 *
 * SUMMARY:
 *   The homoiousios reading is an ecclesiastical-authority constraint
 *   articulated by Eastern bishops in the mid-fourth century: Christ is of
 *   similar substance to the Father, preserving the ontological distinction
 *   of persons within a single divine monarchy. It coordinates scriptural
 *   interpretation and doctrinal identity across regional churches, and it
 *   redistributes authority toward conciliar and exegetical networks. Its
 *   enforcement, its pluralizing effects, and its costs for Nicene
 *   communities and imperial uniformity are the structural data this story
 *   records.
 *
 * KEY AGENTS:
 *   - homoiousian_bishop_coalition: agenda-setter and doctrinal entrepreneur
 *   - constantius_ii_court: imperial enforcer and payer of uniformity costs
 *   - regional_eastern_churches: primary beneficiary
 *   - exegetical_theologians: beneficiary of exegetical latitude
 *   - nicene_communion: constrained payer
 *   - lay_congregations: excluded from conciliar voice
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(nicene_christological_kernel__homoiousios_reading, 0.4).
domain_priors:suppression_score(nicene_christological_kernel__homoiousios_reading, 0.55).
domain_priors:theater_ratio(nicene_christological_kernel__homoiousios_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(nicene_christological_kernel__homoiousios_reading, extractiveness, 0.4).
narrative_ontology:constraint_metric(nicene_christological_kernel__homoiousios_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(nicene_christological_kernel__homoiousios_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(nicene_christological_kernel__homoiousios_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(nicene_christological_kernel__homoiousios_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(nicene_christological_kernel__homoiousios_reading, tangled_rope).
narrative_ontology:human_readable(nicene_christological_kernel__homoiousios_reading, "Homoiousian Christological Formula (Similar Substance)").
narrative_ontology:topic_domain(nicene_christological_kernel__homoiousios_reading, "historical_theology/christology/ecclesiastical_authority").

domain_priors:requires_active_enforcement(nicene_christological_kernel__homoiousios_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(nicene_christological_kernel__homoiousios_reading, 'f568ddaf-a350-4363-88d5-c795824a65b6').
narrative_ontology:cs_kernel_codification('f568ddaf-a350-4363-88d5-c795824a65b6', formalized).
narrative_ontology:cs_authority_grounding('f568ddaf-a350-4363-88d5-c795824a65b6', lineage).
narrative_ontology:cs_interpretation_layer_present('f568ddaf-a350-4363-88d5-c795824a65b6').
narrative_ontology:cs_reading_relation('f568ddaf-a350-4363-88d5-c795824a65b6', nicene_christological_kernel__homoousios_reading, forecloses).
narrative_ontology:cs_axiom('f568ddaf-a350-4363-88d5-c795824a65b6', foundational, ontological_distinction_required_for_monotheism).
narrative_ontology:cs_axiom_status(ontological_distinction_required_for_monotheism, holdable).
narrative_ontology:cs_axiom_grounding('f568ddaf-a350-4363-88d5-c795824a65b6', ontological_distinction_required_for_monotheism, theological).
narrative_ontology:cs_axiom('f568ddaf-a350-4363-88d5-c795824a65b6', foundational, similar_substance_adequately_expresses_union).
narrative_ontology:cs_axiom_status(similar_substance_adequately_expresses_union, holdable).
narrative_ontology:cs_axiom_grounding('f568ddaf-a350-4363-88d5-c795824a65b6', similar_substance_adequately_expresses_union, theological).
narrative_ontology:cs_reference_frame('f568ddaf-a350-4363-88d5-c795824a65b6', distinct_hypostases_monotheistic_clarity).
narrative_ontology:cs_drift_state('f568ddaf-a350-4363-88d5-c795824a65b6', post_constantinopolitan_settlement, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('f568ddaf-a350-4363-88d5-c795824a65b6', '').
narrative_ontology:cs_kernel_id(nicene_christological_kernel__homoiousios_reading, nicene_christological_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(nicene_christological_kernel__homoiousios_reading, regional_eastern_churches).
narrative_ontology:constraint_beneficiary(nicene_christological_kernel__homoiousios_reading, exegetical_theologians).
narrative_ontology:constraint_victim(nicene_christological_kernel__homoiousios_reading, nicene_communion).
narrative_ontology:constraint_victim(nicene_christological_kernel__homoiousios_reading, constantius_ii_court).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(nicene_christological_kernel__homoiousios_reading, homoiousian_bishop_coalition).
narrative_ontology:constraint_vindicates(nicene_christological_kernel__homoiousios_reading, distinction_of_hypostases).
narrative_ontology:constraint_vindicates(nicene_christological_kernel__homoiousios_reading, monotheistic_clarity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Convenes synods, drafts creedal statements around 'similar substance,' and negotiates with the imperial court for recognition. The formula gives this coalition a shared theological vocabulary and room for regional exegesis; if the court turns against it, its bishops can be deposed, so its exit is constrained by imperial favor.
narrative_ontology:constraint_stakeholder(nicene_christological_kernel__homoiousios_reading, homoiousian_bishop_coalition, agenda_setter,
    organized, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(nicene_christological_kernel__homoiousios_reading, homoiousian_bishop_coalition, beneficiary).

% Convenes councils and enforces doctrinal settlements by deposition and exile, aiming at imperial religious uniformity. The homoiousian formula serves its Eastern coalition and divide-and-rule needs, but its pluralizing effect defeats uniformity: the court administers the formula while bearing the cost of fragmented ecclesiastical administration.
narrative_ontology:constraint_stakeholder(nicene_christological_kernel__homoiousios_reading, constantius_ii_court, payer,
    institutional, generational, arbitrage, continental).
narrative_ontology:stakeholder_secondary_role(nicene_christological_kernel__homoiousios_reading, constantius_ii_court, agenda_setter).

% Receive greater latitude to retain local liturgical and exegetical traditions under a formula that does not require them to assert numerical identity with the Father. The cost of imperial doctrinal uniformity falls less on them, though they still depend on imperial recognition and conciliar networks.
narrative_ontology:constraint_stakeholder(nicene_christological_kernel__homoiousios_reading, regional_eastern_churches, beneficiary,
    organized, generational, constrained, regional).

% Work with scriptural language and Greek philosophical categories to articulate the relation of Father and Son. The homoiousios formula leaves them room to distinguish persons and preserve monotheism; they can move among sees and schools, though their influence depends on episcopal patronage.
narrative_ontology:constraint_stakeholder(nicene_christological_kernel__homoiousios_reading, exegetical_theologians, beneficiary,
    moderate, biographical, mobile, continental).

% Holds to the same-substance formula and bears the costs of the homoiousian settlement: deposition, exile, and exclusion from imperial favor. It resists the formula as tending toward Arian subordination, even though it shares the concern for monotheism.
narrative_ontology:constraint_stakeholder(nicene_christological_kernel__homoiousios_reading, nicene_communion, payer,
    organized, generational, constrained, continental).

% Receive doctrinal settlements from bishops and court; they have little voice in councils, though their adherence determines whether a formula is socially viable. Their local worship is the practical test of whether 'similar substance' sustains or divides the church.
narrative_ontology:constraint_stakeholder(nicene_christological_kernel__homoiousios_reading, lay_congregations, excluded,
    powerless, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(nicene_christological_kernel__homoiousios_reading, homoiousian_bishop_coalition).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared doctrinal formula that affirms the Son's divine likeness while preserving a real distinction of persons, allowing regional churches to coordinate scriptural interpretation and worship under a monotheistic grammar.
% TRANSFER_FUNCTION: Moves ecclesiastical authority and legitimacy from a strict same-substance test toward conciliar and exegetical networks; it also transfers the costs of doctrinal enforcement onto Nicene communities and onto the imperial project of religious uniformity.
% ABSENT_VOICES: Lay congregations and the Nicene minority are not seated in the homoiousian councils. Lay voices would object that 'similar substance' cannot secure the worship due to Christ, and Nicene bishops in exile would object that it reopens subordination; they are present in the wider church but excluded from the formula's authoritative circle.
% DISAPPEARANCE_RATIONALE: If the homoiousios formula vanished overnight, the Eastern coalition would lose its theological basis, the imperial court would need a different settlement, Nicene communities would no longer be excluded on that ground, and the path to the 381 settlement would change. Ecclesiastical alliances and the balance of regional autonomy would reorganize.
% FOUNDING_PROBLEM: How to affirm the Son's divine status and the church's monotheism after Nicaea without either collapsing the persons into one or subordinating the Son.
% FOUNDING_PROBLEM_CORROBORATION: The homoiousian bishops attest it. Outside the benefiting coalition, Nicene theologians attest the anti-modalist concern but deny that the formula solves it; historians of dogma corroborate the imperial and regional interests. No party outside the homoiousian coalition attests that homoiousios is the needed solution.
narrative_ontology:disappearance_verdict(nicene_christological_kernel__homoiousios_reading, world_rearranges).
narrative_ontology:founding_problem_status(nicene_christological_kernel__homoiousios_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(nicene_christological_kernel__homoiousios_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(nicene_christological_kernel__homoiousios_reading, 'none', 1).
narrative_ontology:epsilon_provenance(nicene_christological_kernel__homoiousios_reading, 0.4, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(nicene_christological_kernel__homoiousios_reading_tests).
:- end_tests(nicene_christological_kernel__homoiousios_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.40 at the interval end) because the formula lowers doctrinal conformity costs for some churches while imposing exclusion and administrative costs on others. Suppression is 0.55: conciliar and imperial enforcement are real but not total, and the reading deliberately permits theological pluralism. Theater is 0.38: creedal formulation does real coordination work, but a growing share of conciliar activity is positional defense. Accessibility collapse is 0.45 because alternatives remain intelligible even when institutionally penalized; resistance is 0.62 because the Nicene communion actively contests the settlement. The measurement series use one shared time grid for both tracked metrics.
 *
 * PERSPECTIVAL GAP:
 *   From the homoiousian bishop's seat the constraint is a principled defense of monotheism and regional exegesis; from the Nicene seat it is an enforced doctrinal settlement that excludes the strongest claim to Christ's divinity; from the court's seat it is an instrument of uniformity that produces fragmentation. The engine computes these divergences from role, power, and exit declarations rather than from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Regional eastern churches and exegetical theologians sit near the beneficiary end: the formula lowers conformity costs and expands interpretive latitude, with constrained and mobile exits respectively modulating that benefit. The Nicene communion is a target: it bears exclusion and has constrained exit. The imperial court is structurally dual: it administers the formula yet pays in lost uniformity, so its seat is the main source of perspectival divergence. Lay congregations are excluded rather than coordinated or extracted from directly.
 *
 * MANDATROPHY ANALYSIS:
 *   The story does not reduce the formula to pure extraction: it has a real coordination function in shared monotheistic grammar and scriptural interpretation. Nor does it treat the formula as pure rope: enforcement, exclusion, and the court's uniformity costs are structurally present. Tangled rope names that hybrid; the metrics are authored independently of the claim so the engine can measure divergence.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Is the nicene_christological_kernel better captured by the homoiousios reading''s ontological distinction or by a sibling reading''s stronger identity claim?',
    'Comparative reception history, conciliar reception, and exegetical adequacy of ''similar substance'' versus ''same substance'' in Trinitarian doctrine.',
    'If a sibling reading better captures the kernel, this reading''s extraction is borne by an excluded legitimate alternative; if not, the extraction is the cost of an unresolved kernel.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Kernel reading under-determination: homoiousios versus sibling readings.').

omega_variable(
    ousia_referent_ambiguity,
    'Does ousia in this formula denote a common generic nature shared by Father and Son, or a numerically identical substance?',
    'Philological and doctrinal analysis of fourth-century usage; comparison of creedal contexts where homoiousios and homoousios were each defended.',
    'A generic-nature reading makes ''similar substance'' a weaker but coherent monotheism; a numerical-identity reading makes it logically unstable and increases the measured extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ousia_referent_ambiguity, conceptual, 'Ambiguity in the referent of ousia.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression measured here structural, through imperial and conciliar enforcement, or internalized through theological identity?',
    'Post-381 trajectory: if suppression persists after enforcement is removed, reclassify as partially internalized.',
    'If internalized, the constraint''s effective suppression is higher than the structural measure suggests and the Nicene payer seat carries it after institutional reversal.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression.').

omega_variable(
    regional_autonomy_fragmentation_tradeoff,
    'Does homoiousios genuinely preserve monotheistic clarity, or does it primarily license regional theological fragmentation?',
    'Historical test: whether churches using the formula produced durable communion or further division over the following generation.',
    'If fragmentation dominates, the constraint is more extractive and closer to a snare; if clarity dominates, it is closer to a rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(regional_autonomy_fragmentation_tradeoff, empirical, 'Tradeoff between regional autonomy and ecclesiastical fragmentation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(nicene_christological_kernel__homoiousios_reading, 341, 381).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nice_tr_t341, nicene_christological_kernel__homoiousios_reading, theater_ratio, 341, 0.18).
narrative_ontology:measurement(nice_tr_t350, nicene_christological_kernel__homoiousios_reading, theater_ratio, 350, 0.22).
narrative_ontology:measurement(nice_tr_t357, nicene_christological_kernel__homoiousios_reading, theater_ratio, 357, 0.26).
narrative_ontology:measurement(nice_tr_t358, nicene_christological_kernel__homoiousios_reading, theater_ratio, 358, 0.3).
narrative_ontology:measurement(nice_tr_t360, nicene_christological_kernel__homoiousios_reading, theater_ratio, 360, 0.35).
narrative_ontology:measurement(nice_tr_t381, nicene_christological_kernel__homoiousios_reading, theater_ratio, 381, 0.38).

% Extraction over time
narrative_ontology:measurement(nice_be_t341, nicene_christological_kernel__homoiousios_reading, base_extractiveness, 341, 0.28).
narrative_ontology:measurement(nice_be_t350, nicene_christological_kernel__homoiousios_reading, base_extractiveness, 350, 0.32).
narrative_ontology:measurement(nice_be_t357, nicene_christological_kernel__homoiousios_reading, base_extractiveness, 357, 0.37).
narrative_ontology:measurement(nice_be_t358, nicene_christological_kernel__homoiousios_reading, base_extractiveness, 358, 0.43).
narrative_ontology:measurement(nice_be_t360, nicene_christological_kernel__homoiousios_reading, base_extractiveness, 360, 0.46).
narrative_ontology:measurement(nice_be_t381, nicene_christological_kernel__homoiousios_reading, base_extractiveness, 381, 0.4).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(nicene_christological_kernel__homoiousios_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(nicene_christological_kernel__homoiousios_reading, identity_coordination).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
