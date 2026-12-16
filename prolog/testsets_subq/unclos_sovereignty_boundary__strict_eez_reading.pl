% ============================================================================
% CONSTRAINT STORY: unclos_sovereignty_boundary__strict_eez_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_unclos_sovereignty_boundary__strict_eez_reading, []).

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
 *   constraint_id: unclos_sovereignty_boundary__strict_eez_reading
 *   human_readable: Strict 200-Nautical-Mile Exclusive Economic Zone Allocation under UNCLOS Article 57
 *   domain: international_law/maritime_governance/geopolitical_strategy
 *
 * SUMMARY:
 *   The 1982 UN Convention on the Law of the Sea gives every coastal state an
 *   exclusive economic zone extending 200 nautical miles from its baselines,
 *   and this reading of the sovereignty-boundary kernel takes that allocation
 *   at face value: the zone is exclusive, it is enforceable, and no
 *   historical-title, traditional-use, or navigation-doctrine overlay can
 *   validly survive inside it. The arrangement solves a real problem (who
 *   governs which water) with a text nearly every state has ratified. It also
 *   moves the great majority of the ocean's harvestable living and mineral
 *   resources to coastal states, concentrated among those with the naval and
 *   coast guard capacity to police their zones. Overlapping claimants,
 *   distant-water fleets, traditional fishing communities and landlocked
 *   states bear the costs of that transfer. Small island states hold enormous
 *   legal zones relative to their size and almost no capacity to enforce
 *   them. The strict reading is one of three live readings of the same
 *   kernel; the historical-rights and non-ratifier readings are separate
 *   constraints, not alternatives averaged into this one.
 *
 * KEY AGENTS:
 *   - large_eez_coastal_states: primary beneficiary and rule-setter (institutional/constrained) - collect resource rents and defend the strict text
 *   - small_island_coastal_states: nominal beneficiary, practical payer (moderate/constrained) - hold title without enforcement capacity
 *   - overlapping_eez_claimants: target (powerful/trapped) - lose access while claims are frozen or invalidated
 *   - distant_water_fishing_states: target (organized/constrained) - pay access fees or exit the fishery
 *   - traditional_fishing_communities: target (powerless/identity_locked) - no standing, identity bound to the fishery
 *   - landlocked_states: target (powerless/trapped) - paper sharing rights, no zone
 *   - non_ratifier_naval_powers: excluded (institutional/mobile) - reject the forum, operate in the water
 *   - unclos_dispute_resolution_bodies: agenda setter (institutional/analytical) - interpret and narrow exceptions
 *   - maritime_shipping_operators: coordination beneficiary (organized/mobile) - gain navigational predictability
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(unclos_sovereignty_boundary__strict_eez_reading, 0.62).
domain_priors:suppression_score(unclos_sovereignty_boundary__strict_eez_reading, 0.7).
domain_priors:theater_ratio(unclos_sovereignty_boundary__strict_eez_reading, 0.33).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__strict_eez_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__strict_eez_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__strict_eez_reading, theater_ratio, 0.33).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__strict_eez_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__strict_eez_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(unclos_sovereignty_boundary__strict_eez_reading, tangled_rope).
narrative_ontology:human_readable(unclos_sovereignty_boundary__strict_eez_reading, "Strict 200-Nautical-Mile Exclusive Economic Zone Allocation under UNCLOS Article 57").
narrative_ontology:topic_domain(unclos_sovereignty_boundary__strict_eez_reading, "international_law/maritime_governance/geopolitical_strategy").

domain_priors:requires_active_enforcement(unclos_sovereignty_boundary__strict_eez_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(unclos_sovereignty_boundary__strict_eez_reading, '398e0254-11c2-46a9-86b0-60f7eb0424c0').
narrative_ontology:cs_kernel_codification('398e0254-11c2-46a9-86b0-60f7eb0424c0', fixed_text).
narrative_ontology:cs_authority_grounding('398e0254-11c2-46a9-86b0-60f7eb0424c0', lineage).
narrative_ontology:cs_interpretation_layer_present('398e0254-11c2-46a9-86b0-60f7eb0424c0').
narrative_ontology:cs_reading_relation('398e0254-11c2-46a9-86b0-60f7eb0424c0', unclos_sovereignty_boundary__historical_rights_reading, forecloses).
narrative_ontology:cs_reading_relation('398e0254-11c2-46a9-86b0-60f7eb0424c0', unclos_sovereignty_boundary__non_ratifier_enforcement_reading, coexists_with).
narrative_ontology:cs_axiom('398e0254-11c2-46a9-86b0-60f7eb0424c0', foundational, treaty_text_allocates_exclusive_rights_within_200nm).
narrative_ontology:cs_axiom_status(treaty_text_allocates_exclusive_rights_within_200nm, holdable).
narrative_ontology:cs_axiom_grounding('398e0254-11c2-46a9-86b0-60f7eb0424c0', treaty_text_allocates_exclusive_rights_within_200nm, conventional).
narrative_ontology:cs_axiom('398e0254-11c2-46a9-86b0-60f7eb0424c0', foundational, no_unilateral_overlay_claim_survives_treaty_allocation).
narrative_ontology:cs_axiom_status(no_unilateral_overlay_claim_survives_treaty_allocation, holdable).
narrative_ontology:cs_axiom_grounding('398e0254-11c2-46a9-86b0-60f7eb0424c0', no_unilateral_overlay_claim_survives_treaty_allocation, conventional).
narrative_ontology:cs_reference_frame('398e0254-11c2-46a9-86b0-60f7eb0424c0', article_57_uniform_200nm_exclusivity).
narrative_ontology:cs_drift_state('398e0254-11c2-46a9-86b0-60f7eb0424c0', contemporary_state_practice, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('398e0254-11c2-46a9-86b0-60f7eb0424c0', '').
narrative_ontology:cs_kernel_id(unclos_sovereignty_boundary__strict_eez_reading, unclos_sovereignty_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(unclos_sovereignty_boundary__strict_eez_reading, large_eez_coastal_states).
narrative_ontology:constraint_beneficiary(unclos_sovereignty_boundary__strict_eez_reading, small_island_coastal_states).
narrative_ontology:constraint_beneficiary(unclos_sovereignty_boundary__strict_eez_reading, maritime_shipping_operators).
narrative_ontology:constraint_victim(unclos_sovereignty_boundary__strict_eez_reading, overlapping_eez_claimants).
narrative_ontology:constraint_victim(unclos_sovereignty_boundary__strict_eez_reading, distant_water_fishing_states).
narrative_ontology:constraint_victim(unclos_sovereignty_boundary__strict_eez_reading, traditional_fishing_communities).
narrative_ontology:constraint_victim(unclos_sovereignty_boundary__strict_eez_reading, landlocked_states).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(unclos_sovereignty_boundary__strict_eez_reading, small_island_coastal_states).
narrative_ontology:constraint_vindicates(unclos_sovereignty_boundary__strict_eez_reading, unclos_treaty_primacy).
narrative_ontology:constraint_vindicates(unclos_sovereignty_boundary__strict_eez_reading, exclusive_economic_zone_customary_status).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the largest exclusive economic zones and the navies, coast guards and satellite monitoring that make them real. They defend the strict reading in tribunals, license fishing and seabed access to domestic and foreign operators, and collect the rents. Withdrawing from the regime would surrender rights they already enforce, so their practical option is to keep the text strict and the enforcement visible.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__strict_eez_reading, large_eez_coastal_states, beneficiary,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(unclos_sovereignty_boundary__strict_eez_reading, large_eez_coastal_states, agenda_setter).

% Hold zones many times larger than their land area, so on paper they gain most from the strict reading. In practice they cannot patrol those waters; foreign fleets fish under access agreements whose value share is small and opaque, and monitoring depends on donors. The legal title is their main asset, and enforcement is mostly someone else's.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__strict_eez_reading, small_island_coastal_states, beneficiary,
    moderate, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(unclos_sovereignty_boundary__strict_eez_reading, small_island_coastal_states, payer).

% Claim waters that overlap a neighbor's declared zone or depend on features whose entitlement is disputed. Under the strict reading their claims are frozen, forced into arbitration, or treated as invalid overlays, and their fishermen and offshore operators lose access while the case grinds on. Backing out means accepting the other side's line, so they stay in the dispute.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__strict_eez_reading, overlapping_eez_claimants, payer,
    powerful, generational, trapped, regional).

% Their fleets once fished across the oceans and now must buy access agreements or stay in shrinking high-seas pockets. They pay license fees and carry monitoring costs, and they can flag-switch or fish illegally when access is refused. They cannot recover open access, only negotiate better terms.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__strict_eez_reading, distant_water_fishing_states, payer,
    organized, biographical, constrained, global).

% Fish waters their communities used for generations that now lie inside a state's zone and are often licensed to industrial operators. They have no standing in the tribunal system, and their identity is bound up with the fishery. Their options are national licensing, illegal fishing, or leaving the work.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__strict_eez_reading, traditional_fishing_communities, payer,
    powerless, biographical, identity_locked, local).

% Have no zone at all. The convention gives them a right to share in the surplus of coastal states' living resources, but surplus is usually declared not to exist, so they negotiate bilateral access and are mostly excluded in practice.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__strict_eez_reading, landlocked_states, payer,
    powerless, generational, trapped, global).

% Reject the treaty's dispute settlement while claiming their own zone and asserting many of its navigation freedoms. They patrol contested waters to challenge restrictions they consider unlawful. They have no standing in the tribunals but have the military capacity the tribunals lack.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__strict_eez_reading, non_ratifier_naval_powers, excluded,
    institutional, generational, mobile, global).

% ITLOS and Annex VII arbitral tribunals interpret the text and decide boundary and entitlement disputes between states. They have no enforcement power of their own; their authority rests on parties accepting their judgments. Their case law has steadily narrowed historic-title and navigation-based exceptions.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__strict_eez_reading, unclos_dispute_resolution_bodies, agenda_setter,
    institutional, generational, analytical, global).

% Benefit from a uniform line: one recognizable limit is easier to navigate than a patchwork of unilateral claims. They are also regulated by coastal states inside the zones. They can reroute but cannot opt out of the regime.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__strict_eez_reading, maritime_shipping_operators, beneficiary,
    organized, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(unclos_sovereignty_boundary__strict_eez_reading, large_eez_coastal_states).
narrative_ontology:fixing_cost_class(unclos_sovereignty_boundary__strict_eez_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Draws a single 200-nautical-mile line so that ships, fishermen, miners and navies know whose rules apply, and provides a forum for overlaps. It replaced a patchwork of unilateral claims (Truman Proclamation 1945, the 1952 Santiago Declaration, Icelandic fisheries extensions) that produced cod wars and contested seabed rights.
% TRANSFER_FUNCTION: Moves exclusive rights to fish, mine and drill within 200 nautical miles from open-access users to the adjacent coastal state, which then licenses access back to foreign fleets for fees. Where enforcement is weak it moves the catch itself from the titled state to the foreign fleet.
% ABSENT_VOICES: Landlocked states, traditional fishing communities and non-ratifier navies are not in the interpretive conversation, though the last are in the water. They would argue for common heritage, historic use, or freedom of navigation over exclusivity.
% DISAPPEARANCE_RATIONALE: Without the exclusive zone, coastal states would lose fisheries and seabed rents, distant-water fleets would re-enter, and the access-agreement economy and coast guard fleets built around the line would reorient. Navigation would not collapse, but resource allocation would reorganize quickly.
% FOUNDING_PROBLEM: Mid-century unilateral maritime claims were proliferating and colliding, and the 1958 Geneva conventions left territorial sea width unsettled. Fisheries and seabed minerals were the flashpoints.
% FOUNDING_PROBLEM_CORROBORATION: The treaty preamble and coastal states attest the fragmentation problem. From outside the benefiting parties: non-ratifier navies still run freedom-of-navigation operations, attesting that navigational ambiguity persists; landlocked-state delegations and FAO/IUU fisheries analyses attest that the resource-sharing and enforcement promises have not been delivered. Whether the founding problem is solved or relocated into a resource-transfer regime is disputed.
narrative_ontology:disappearance_verdict(unclos_sovereignty_boundary__strict_eez_reading, world_rearranges).
narrative_ontology:founding_problem_status(unclos_sovereignty_boundary__strict_eez_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(unclos_sovereignty_boundary__strict_eez_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(unclos_sovereignty_boundary__strict_eez_reading, 'none', 1).
narrative_ontology:epsilon_provenance(unclos_sovereignty_boundary__strict_eez_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(unclos_sovereignty_boundary__strict_eez_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(unclos_sovereignty_boundary__strict_eez_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(unclos_sovereignty_boundary__strict_eez_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from the strict reading's own operation, not from what the engine might compute. Extractiveness (0.62 at interval end) is high because the zone transfers exclusive resource rights over a large share of the ocean to a subset of states, and the transfer does not track need. Suppression (0.70) is high because the reading's central move is to declare competing frameworks invalid (no overlay claims valid), which is legal suppression first and physical suppression second, with coast guards supplying the physical part. Theater ratio (0.33) is moderate: much of the declared zone cannot actually be policed, so a large share of claimed exclusion is performative, but enforcement is real and improving with AIS/VMS monitoring and coast guard expansion, which is why the series declines. Accessibility collapse (0.62) and resistance (0.55) are intermediate: alternatives survive outside the legal forum (naval operations, historical claims, artisanal resistance) but collapse inside it. All three series share one time grid [0, 6, 12, 18, 24, 30] so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   The coastal-state seat sees a coordination success: a single line that ships, fishermen and miners can rely on. The distant-water, landlocked and historical-use seats see the same line as dispossession enforced by text. Small island states see a title in the abstract and foreign trawlers in the water. The tribunal seat sees doctrine. These are structural differences in position, not disagreements about facts, and the engine should compute them from the seats rather than from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   Large-EEZ coastal states are declared beneficiaries and collect the resource rents (gain_flow); with constrained exit they sit at the beneficiary end. Distant-water fishing states, overlapping claimants, traditional communities and landlocked states are declared victims and carry payer roles; their exits differ (constrained, trapped, identity-locked, trapped), which is why they should not all land at the same d: identity-locked traditional communities sit nearest the full-target end, landlocked states just behind, distant-water fleets less extreme because they can negotiate access. Non-ratifier navies are excluded rather than targeted: they reject the forum but operate in the water, and their exit is mobile. One override is authored: the moderate power atom (small island coastal states) is set to d=0.55 rather than the low value the beneficiary declaration would derive, because their legal benefit is largely captured by foreign fleets and their enforcement costs are real.
 *
 * MANDATROPHY ANALYSIS:
 *   The coordination mandate (a uniform line) is still live: nobody proposes returning to unilateral claims. The extractive apparatus built on it, exclusive resource capture and the tribunal narrowing of historic-title exceptions, is where mandate drift would show. Claiming tangled rope rather than rope keeps the coordination function visible while requiring the extraction to be named; claiming snare would deny the genuine navigational coordination. The measurement that would settle it is whether access revenues actually reach the states that hold the title.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_selection,
    'Which reading of the UNCLOS sovereignty-boundary kernel governs a given water: strict 200nm exclusivity, pre-existing historical title, or navigation-based customary enforcement?',
    'Case-by-case adjudication (ITLOS, Annex VII), state practice, and naval incidents. No textual interpretation settles it, because the readings disagree about what the kernel commits to.',
    'Under the historical-rights reading the beneficiary set flips toward historical users and away from coastal states; under the non-ratifier reading, exclusivity would depend on enforcement capacity rather than treaty title. This story authors the strict reading only.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_selection, conceptual, 'Which reading of the UNCLOS kernel this constraint instantiates (strict EEZ).').

omega_variable(
    paper_eez_vs_enforced_eez,
    'Is the exclusive zone a real exclusion for states without enforcement capacity, or a title on paper?',
    'Compare AIS/VMS fishing effort inside zones against access-agreement revenues for small island states; satellite monitoring plus catch reconstruction.',
    'If it is paper title only, the beneficiary set narrows to states with navies and small island states move to the victim set, raising effective extraction at the powerless seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(paper_eez_vs_enforced_eez, empirical, 'Whether exclusive title equals exclusive access.').

omega_variable(
    customary_binding_of_non_ratifiers,
    'Does the strict zone norm bind non-ratifiers as customary international law, or only treaty parties?',
    'State practice and opinio juris evidence; non-ratifier diplomatic notes, their own zone claims, and their protests.',
    'If non-ratifiers are bound by the norm but not by the tribunal, the enforcement asymmetry grows and the non-ratifier seat shifts from excluded toward a beneficiary of the norm who rejects its procedure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(customary_binding_of_non_ratifiers, conceptual, 'Whether the norm outruns the forum.').

omega_variable(
    traditional_use_survival,
    'Should artisanal and historical use survive the strict allocation, and at what threshold?',
    'Human rights and fisheries policy analysis; comparative state practice on small-scale fisheries; negotiation over community quotas.',
    'If traditional use were recognized as an overlay, the no-overlay premise would narrow and the traditional communities'' seat would move from target toward symmetric.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(traditional_use_survival, preference, 'Whether historical use is a valid exception to exclusivity.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(unclos_sovereignty_boundary__strict_eez_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(uncl_tr_t0, unclos_sovereignty_boundary__strict_eez_reading, theater_ratio, 0, 0.46).
narrative_ontology:measurement(uncl_tr_t6, unclos_sovereignty_boundary__strict_eez_reading, theater_ratio, 6, 0.44).
narrative_ontology:measurement(uncl_tr_t12, unclos_sovereignty_boundary__strict_eez_reading, theater_ratio, 12, 0.41).
narrative_ontology:measurement(uncl_tr_t18, unclos_sovereignty_boundary__strict_eez_reading, theater_ratio, 18, 0.38).
narrative_ontology:measurement(uncl_tr_t24, unclos_sovereignty_boundary__strict_eez_reading, theater_ratio, 24, 0.35).
narrative_ontology:measurement(uncl_tr_t30, unclos_sovereignty_boundary__strict_eez_reading, theater_ratio, 30, 0.33).

% Extraction over time
narrative_ontology:measurement(uncl_be_t0, unclos_sovereignty_boundary__strict_eez_reading, base_extractiveness, 0, 0.46).
narrative_ontology:measurement(uncl_be_t6, unclos_sovereignty_boundary__strict_eez_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(uncl_be_t12, unclos_sovereignty_boundary__strict_eez_reading, base_extractiveness, 12, 0.54).
narrative_ontology:measurement(uncl_be_t18, unclos_sovereignty_boundary__strict_eez_reading, base_extractiveness, 18, 0.57).
narrative_ontology:measurement(uncl_be_t24, unclos_sovereignty_boundary__strict_eez_reading, base_extractiveness, 24, 0.6).
narrative_ontology:measurement(uncl_be_t30, unclos_sovereignty_boundary__strict_eez_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(uncl_su_t0, unclos_sovereignty_boundary__strict_eez_reading, suppression_requirement, 0, 0.52).
narrative_ontology:measurement(uncl_su_t6, unclos_sovereignty_boundary__strict_eez_reading, suppression_requirement, 6, 0.56).
narrative_ontology:measurement(uncl_su_t12, unclos_sovereignty_boundary__strict_eez_reading, suppression_requirement, 12, 0.6).
narrative_ontology:measurement(uncl_su_t18, unclos_sovereignty_boundary__strict_eez_reading, suppression_requirement, 18, 0.64).
narrative_ontology:measurement(uncl_su_t24, unclos_sovereignty_boundary__strict_eez_reading, suppression_requirement, 24, 0.67).
narrative_ontology:measurement(uncl_su_t30, unclos_sovereignty_boundary__strict_eez_reading, suppression_requirement, 30, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(unclos_sovereignty_boundary__strict_eez_reading, resource_allocation).
narrative_ontology:affects_constraint(unclos_sovereignty_boundary__strict_eez_reading, unclos_sovereignty_boundary__historical_rights_reading).
narrative_ontology:affects_constraint(unclos_sovereignty_boundary__strict_eez_reading, unclos_sovereignty_boundary__non_ratifier_enforcement_reading).

% DUAL FORMULATION NOTE:
% The three stories are one constraint family over the UNCLOS sovereignty-boundary kernel. This strict reading authors epsilon for the standing 200nm allocation; the historical-rights reading authors epsilon for the pre-existing-usage arrangement it would vindicate; the non-ratifier reading authors epsilon for navigation-based customary enforcement. Each reading has a single stable epsilon; they are linked rather than averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(unclos_sovereignty_boundary__strict_eez_reading, moderate, 0.55).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
