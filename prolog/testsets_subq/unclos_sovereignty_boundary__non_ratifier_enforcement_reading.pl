% ============================================================================
% CONSTRAINT STORY: unclos_sovereignty_boundary__non_ratifier_enforcement_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_unclos_sovereignty_boundary__non_ratifier_enforcement_reading, []).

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
 *   constraint_id: unclos_sovereignty_boundary__non_ratifier_enforcement_reading
 *   human_readable: Customary Freedom of Navigation Enforced by Naval Presence
 *   domain: international_law/maritime_governance/geopolitical_strategy
 *
 * SUMMARY:
 *   Freedom of navigation is asserted as customary international law that
 *   binds states regardless of whether they have ratified UNCLOS, and is
 *   maintained in practice by naval transit through contested waters. This
 *   story treats the operative constraint as the customary rule plus the
 *   naval capacity that evidences and enforces it, rather than as the treaty
 *   text. Naval powers sit at the agenda-setting seat: they declare the
 *   custom and collect the strategic mobility it guarantees. Coastal states
 *   asserting exclusive economic zone authority sit at the paying seat: their
 *   jurisdictional claims are transited, protested, and restated as disputed
 *   rather than exclusive. Commercial shipping benefits from the resulting
 *   openness without being able to enforce it, and states party to UNCLOS
 *   without meaningful navies are excluded from the enforcement conversation
 *   despite having ratified the framework.
 *
 * KEY AGENTS:
 *   - blue_water_naval_powers: agenda setter and beneficiary (institutional/mobile) - declares and demonstrates the custom
 *   - commercial_shipping_operators: beneficiary (organized/constrained) - consumes the openness, cannot enforce it
 *   - coastal_states_asserting_eez_exclusivity: payer (moderate/constrained) - bears the cost of transited jurisdiction
 *   - unclos_state_parties_without_enforcement_capacity: excluded voice (powerless/constrained) - ratified the framework but cannot shape its enforcement
 *   - international_tribunal_for_the_law_of_the_sea: observer (institutional/analytical) - adjudicates disputes the enforcement reading partly bypasses
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, 0.56).
domain_priors:suppression_score(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, 0.64).
domain_priors:theater_ratio(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, 0.36).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, extractiveness, 0.56).
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, suppression_requirement, 0.64).
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, theater_ratio, 0.36).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, tangled_rope).
narrative_ontology:human_readable(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, "Customary Freedom of Navigation Enforced by Naval Presence").
narrative_ontology:topic_domain(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, "international_law/maritime_governance/geopolitical_strategy").

domain_priors:requires_active_enforcement(unclos_sovereignty_boundary__non_ratifier_enforcement_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, 'dbe72adc-7460-4769-8327-2089b9035134').
narrative_ontology:cs_kernel_codification('dbe72adc-7460-4769-8327-2089b9035134', distributed).
narrative_ontology:cs_authority_grounding('dbe72adc-7460-4769-8327-2089b9035134', practice).
narrative_ontology:cs_interpretation_layer_present('dbe72adc-7460-4769-8327-2089b9035134').
narrative_ontology:cs_reading_relation('dbe72adc-7460-4769-8327-2089b9035134', unclos_sovereignty_boundary__strict_eez_reading, coexists_with).
narrative_ontology:cs_reading_relation('dbe72adc-7460-4769-8327-2089b9035134', unclos_sovereignty_boundary__historical_rights_reading, influences).
narrative_ontology:cs_axiom('dbe72adc-7460-4769-8327-2089b9035134', foundational, customary_navigation_binds_non_ratifiers).
narrative_ontology:cs_axiom_status(customary_navigation_binds_non_ratifiers, holdable).
narrative_ontology:cs_axiom_grounding('dbe72adc-7460-4769-8327-2089b9035134', customary_navigation_binds_non_ratifiers, conventional).
narrative_ontology:cs_axiom('dbe72adc-7460-4769-8327-2089b9035134', foundational, naval_presence_evidences_navigation_custom).
narrative_ontology:cs_axiom_status(naval_presence_evidences_navigation_custom, holdable).
narrative_ontology:cs_axiom_grounding('dbe72adc-7460-4769-8327-2089b9035134', naval_presence_evidences_navigation_custom, conventional).
narrative_ontology:cs_reference_frame('dbe72adc-7460-4769-8327-2089b9035134', customary_navigation_practice_baseline).
narrative_ontology:cs_drift_state('dbe72adc-7460-4769-8327-2089b9035134', post_unclos_entrenchment, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('dbe72adc-7460-4769-8327-2089b9035134', '').
narrative_ontology:cs_kernel_id(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, unclos_sovereignty_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, blue_water_naval_powers).
narrative_ontology:constraint_beneficiary(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, commercial_shipping_operators).
narrative_ontology:constraint_victim(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, coastal_states_asserting_eez_exclusivity).
narrative_ontology:constraint_vindicates(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, freedom_of_the_seas_custom).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Operates warships through waters that coastal states claim as exclusive, without having ratified the treaty that codifies those claims. Declares what customary navigation requires and then demonstrates it by transit, so each passage both tests and restates the rule. Collects strategic mobility and the authority to define the standard; can leave any contested water at will, while the coastal state cannot leave its coast.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, blue_water_naval_powers, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, blue_water_naval_powers, beneficiary).

% Moves cargo through straits and economic zones under the openness that naval presence sustains. Does not set or enforce the rule and cannot decide where it runs, but every completed contested transit lowers route cost and insurance risk. If the openness narrowed, would face permission regimes and rerouting immediately; the alternative is to pay coastal fees or abandon the route.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, commercial_shipping_operators, beneficiary,
    organized, biographical, constrained, global).

% Claims resource jurisdiction and, in many cases, security review over the 200-nautical-mile zone off its coast, backed by coast guards and domestic law. Foreign warships transit the zone without notification, and its protests are treated as evidence of a disputed rule rather than as control of the water. Bears the cost of the asymmetry: it cannot reciprocate the transits without escalation, and the group spans from small island states to major powers, none of which can enforce exclusivity against a warship without a serious incident.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, coastal_states_asserting_eez_exclusivity, payer,
    moderate, generational, constrained, regional).

% Ratified the treaty framework and relies on its navigational guarantees and dispute mechanisms, but fields no navy that matters. Would object that the operative rule is being defined by states that rejected the treaty, and that enforcement outside the framework bypasses the institutions it joined. Is present at negotiations but absent from the water where the rule is actually made.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, unclos_state_parties_without_enforcement_capacity, excluded,
    powerless, generational, constrained, global).

% Adjudicates disputes over maritime boundaries, transit, and jurisdiction when parties consent. Sees both claims in full: the coastal state's jurisdictional argument and the naval power's customary-law argument. Can clarify the rule on paper but commands no vessel; its judgments are read by both sides as evidence of what the custom already is.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, international_tribunal_for_the_law_of_the_sea, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, blue_water_naval_powers).
narrative_ontology:fixing_cost_class(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains one navigational order over the ocean commons: predictable transit rules, right-of-way and collision avoidance, and the assurance that sea lanes stay open to commerce without per-voyage permission from every coastal state.
% TRANSFER_FUNCTION: Moves navigational access out of coastal-state jurisdiction and toward whoever can enforce transit: naval powers convert presence into authority, commercial shipping converts that authority into lower route costs, and coastal states lose the ability to set terms inside their own economic zones.
% ABSENT_VOICES: Small coastal and strait states with no navy, and fishing communities that depend on inshore resource control, are absent from the enforcement conversation; they would argue that warship transit normalizes incursions they cannot reciprocate and that the custom is written by the states that can afford to demonstrate it.
% DISAPPEARANCE_RATIONALE: Without the custom and the naval presence that evidences it, coastal states would extend permission regimes across their economic zones, shipping would reroute or pay for transit, insurance and freight rates would rise, and naval mobility would depend on bilateral consent. The ocean order would reorganize around coastal permission rather than open passage.
% FOUNDING_PROBLEM: Warships and merchant vessels needed assured passage through waters claimed by coastal states without per-voyage negotiation, in a postwar order where naval powers would not accept universal coastal consent over movement.
% FOUNDING_PROBLEM_CORROBORATION: Naval powers and shipping associations attest the problem is live, citing chokepoint risk and coercive coastal interference. Coastal states attest the problem has shifted: that navigation safety is largely solved and what remains is resource and security jurisdiction, which the treaty itself grants them. The tribunal's case law provides a seat outside the naval-power beneficiary set.
narrative_ontology:disappearance_verdict(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, world_rearranges).
narrative_ontology:founding_problem_status(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, 'none', 1).
narrative_ontology:epsilon_provenance(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, 0.56, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(unclos_sovereignty_boundary__non_ratifier_enforcement_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(unclos_sovereignty_boundary__non_ratifier_enforcement_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.56: the constraint delivers a large navigational subsidy to shipping and strategic mobility to naval powers while curtailing coastal jurisdiction, but it also solves a real coordination problem, so it is not pure extraction. Suppression is 0.64 because the rule's persistence depends on the credible presence of warships, not on the consent of the governed waters. Theater is 0.36: transit operations are partly demonstrative (a warship passing through to prove a point), but the underlying navigational function is real. Accessibility collapse 0.55 and resistance 0.52 reflect that coastal states cannot exit the maritime order and do contest it, yet closing the sea lanes is not a realistic alternative for anyone. Measurements run on a single shared grid (1973, 1982, 1994, 2005, 2016, 2025) so no metric is sampled at a time point where another was not authored; the final values match the base properties.
 *
 * PERSPECTIVAL GAP:
 *   From a naval power's seat the arrangement is a lawful custom maintained against creeping jurisdiction. From a coastal state's seat the same transits are incursions backed by force and then narrated as law. From the shipping seat it is simply the condition of doing business. The engine computes these per-seat classifications from power and exit options; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Naval powers sit near the full-beneficiary end: they set the interpretation, enforce it, and collect mobility. Commercial shipping also sits toward the beneficiary end, but with constrained exit - it benefits without agenda control. Coastal states asserting exclusivity sit near the full-target end: they bear the cost of transited jurisdiction and cannot reciprocate the enforcement. The excluded UNCLOS parties are structurally ambiguous: they gain from the treaty's navigational guarantees but bear the cost of having the custom defined outside it.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification distinguishes this constraint from a pure snare: the navigational regime genuinely coordinates shipping and reduces collision and permission costs, so the coordination story is not mere cover. It distinguishes it from a rope: enforcement is asymmetric, costs concentrate on coastal states with less naval capacity, and the rule is maintained by active presence rather than voluntary participation. If naval enforcement were removed while the custom remained, the structure would drift toward an inertial, ceremonial norm; if the coordination function were removed while enforcement remained, it would drift toward pure extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the unclos_sovereignty_boundary kernel does this constraint instantiate, and what would a sibling reading change structurally?',
    'Structural comparison across the kernel family: the strict_eez_reading and the historical_rights_reading instantiate the same kernel with different referents and inverted seat structures.',
    'Under the strict_eez_reading the coastal states become the beneficiaries and the naval powers the payers; under the historical_rights_reading historic title holders enter the beneficiary set. Classification is stable only within this reading.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'One reading of a contested kernel; sibling readings invert the seat structure.').

omega_variable(
    disagreement_locus_warship_transit,
    'Where exactly do the readings disagree - specifically, does warship transit in the exclusive economic zone require coastal consent?',
    'Case-level comparison of tribunal arbitrations and state practice on prior notification for warships.',
    'If consent is required, the constraint''s extraction is reallocated: coastal states gain enforcement authority and naval powers lose mobility.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(disagreement_locus_warship_transit, conceptual, 'The readings diverge on consent for warship transit, not on the existence of navigation rights.').

omega_variable(
    custom_vs_treaty_constraint_identity,
    'Is customary freedom of navigation the same constraint as the UNCLOS Article 58 navigation regime, or a distinct constraint that happens to overlap?',
    'Test invariance of the extraction estimate: does it change when the observable is treaty text rather than custom plus naval practice? Diverging values indicate two constraints.',
    'If distinct, this reading must be linked to a treaty-regime story rather than merged with it; if identical, the ratification-status framing is epiphenomenal.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(custom_vs_treaty_constraint_identity, conceptual, 'Whether the custom and the treaty regime are one constraint or two.').

omega_variable(
    enforcement_stabilizes_or_degrades_custom,
    'Does unilateral naval enforcement stabilize the customary rule, or convert it into a contest of naval power that weakens its legitimacy?',
    'Longitudinal comparison of transit incidents: whether transited states comply more, or escalate and harden their claims, over the interval.',
    'If enforcement degrades the custom, the coordination component shrinks and the extraction component dominates; if it stabilizes the custom, the coordination reading is stronger.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(enforcement_stabilizes_or_degrades_custom, empirical, 'Whether naval presence maintains the norm or corrodes it.').

omega_variable(
    gain_capture_naval_vs_shipping,
    'Do the gains of the constraint accrue to naval powers or to commercial shipping?',
    'Compare the incidence of enforcement costs with the incidence of navigational benefits across the two seats.',
    'If shipping captures most of the gain, the receipt surface should be diffuse or shipping-named; if naval powers convert the gain into strategic position, the named-seat reading holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_capture_naval_vs_shipping, empirical, 'Who actually receives the extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, 1973, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(uncl_tr_t1973, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, theater_ratio, 1973, 0.18).
narrative_ontology:measurement(uncl_tr_t1982, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, theater_ratio, 1982, 0.22).
narrative_ontology:measurement(uncl_tr_t1994, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, theater_ratio, 1994, 0.26).
narrative_ontology:measurement(uncl_tr_t2005, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, theater_ratio, 2005, 0.3).
narrative_ontology:measurement(uncl_tr_t2016, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, theater_ratio, 2016, 0.33).
narrative_ontology:measurement(uncl_tr_t2025, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, theater_ratio, 2025, 0.36).

% Extraction over time
narrative_ontology:measurement(uncl_be_t1973, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, base_extractiveness, 1973, 0.38).
narrative_ontology:measurement(uncl_be_t1982, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, base_extractiveness, 1982, 0.43).
narrative_ontology:measurement(uncl_be_t1994, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, base_extractiveness, 1994, 0.47).
narrative_ontology:measurement(uncl_be_t2005, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, base_extractiveness, 2005, 0.5).
narrative_ontology:measurement(uncl_be_t2016, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, base_extractiveness, 2016, 0.53).
narrative_ontology:measurement(uncl_be_t2025, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, base_extractiveness, 2025, 0.56).

% Suppression requirement over time
narrative_ontology:measurement(uncl_su_t1973, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, suppression_requirement, 1973, 0.45).
narrative_ontology:measurement(uncl_su_t1982, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, suppression_requirement, 1982, 0.5).
narrative_ontology:measurement(uncl_su_t1994, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, suppression_requirement, 1994, 0.55).
narrative_ontology:measurement(uncl_su_t2005, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, suppression_requirement, 2005, 0.58).
narrative_ontology:measurement(uncl_su_t2016, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, suppression_requirement, 2016, 0.61).
narrative_ontology:measurement(uncl_su_t2025, unclos_sovereignty_boundary__non_ratifier_enforcement_reading, suppression_requirement, 2025, 0.64).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, global_infrastructure).
narrative_ontology:affects_constraint(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, unclos_sovereignty_boundary__strict_eez_reading).
narrative_ontology:affects_constraint(unclos_sovereignty_boundary__non_ratifier_enforcement_reading, unclos_sovereignty_boundary__historical_rights_reading).

% DUAL FORMULATION NOTE:
% Kernel family decomposition of unclos_sovereignty_boundary. This reading (custom plus naval enforcement) coexists with the strict_eez_reading as the opposing live position and influences the historical_rights_reading by shifting what counts as the relevant custom. Each reading carries its own extraction estimate; they are not averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
