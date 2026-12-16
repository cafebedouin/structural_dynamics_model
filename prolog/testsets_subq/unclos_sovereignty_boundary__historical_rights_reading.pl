% ============================================================================
% CONSTRAINT STORY: unclos_sovereignty_boundary__historical_rights_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_unclos_sovereignty_boundary__historical_rights_reading, []).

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
 *   constraint_id: unclos_sovereignty_boundary__historical_rights_reading
 *   human_readable: Historical-Rights Overlay on UNCLOS EEZ Entitlements
 *   domain: international_law/maritime_governance
 *
 * SUMMARY:
 *   This constraint is the historical-rights position on the maritime
 *   sovereignty boundary: the claim that long usage and occupation created
 *   sovereign rights before UNCLOS and that those rights survive the
 *   Convention's EEZ allocation. Its pedigree runs through the
 *   historic-waters and historic-bays doctrines, International Court of
 *   Justice reasoning on acquiescence and effective occupation, and the
 *   practice of states asserting traditional fishing or navigation rights
 *   inside waters others now administer as EEZ. An Annex VII tribunal held
 *   that claims to historic rights are superseded to the extent they are
 *   incompatible with the EEZ regime, but the award carried no enforcement
 *   mechanism and the claimant continues to operate. The metrics describe the
 *   arrangement's actual operation: substantial extraction from coastal
 *   states and navigational users, active enforcement through coast guards
 *   and maritime militia, and a moderate theatrical component where legal
 *   assertion outruns present-day use by the claimant's own communities.
 *
 * KEY AGENTS:
 *   - historic_title_claimant_states: Primary beneficiary and agenda setter (institutional/arbitrage) - asserts, administers, and enforces the historic claim
 *   - claimant_distant_water_fleets: Beneficiary (organized/mobile) - gain access to grounds protected by the claim
 *   - historic_use_communities: Nominal beneficiary (powerless/identity_locked) - the doctrinal object of protection, with no control over the claim
 *   - eez_coastal_states: Primary target (organized/constrained) - lose exclusive control over EEZ resources and jurisdiction
 *   - eez_artisanal_fishers: Target (powerless/trapped) - displaced from grounds with no forum or mobility
 *   - merchant_shipping_operators: Target (organized/constrained) - bear routing, inspection, and insurance costs
 *   - flag_state_navies: Target with mobility (institutional/constrained) - contest the overlay and absorb intercept risk
 *   - unclos_annex_vii_tribunal: Analytical observer (institutional/analytical) - ruled on the overlay without enforcement power
 *   - indigenous_seafaring_peoples: Excluded (powerless/trapped) - historic users whose practice is not cognizable as state practice
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(unclos_sovereignty_boundary__historical_rights_reading, 0.68).
domain_priors:suppression_score(unclos_sovereignty_boundary__historical_rights_reading, 0.66).
domain_priors:theater_ratio(unclos_sovereignty_boundary__historical_rights_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__historical_rights_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__historical_rights_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__historical_rights_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__historical_rights_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(unclos_sovereignty_boundary__historical_rights_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(unclos_sovereignty_boundary__historical_rights_reading, tangled_rope).
narrative_ontology:human_readable(unclos_sovereignty_boundary__historical_rights_reading, "Historical-Rights Overlay on UNCLOS EEZ Entitlements").
narrative_ontology:topic_domain(unclos_sovereignty_boundary__historical_rights_reading, "international_law/maritime_governance").

domain_priors:requires_active_enforcement(unclos_sovereignty_boundary__historical_rights_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(unclos_sovereignty_boundary__historical_rights_reading, '13476b32-20eb-4052-a407-91251e44377d').
narrative_ontology:cs_kernel_codification('13476b32-20eb-4052-a407-91251e44377d', fixed_text).
narrative_ontology:cs_authority_grounding('13476b32-20eb-4052-a407-91251e44377d', practice).
narrative_ontology:cs_interpretation_layer_present('13476b32-20eb-4052-a407-91251e44377d').
narrative_ontology:cs_reading_relation('13476b32-20eb-4052-a407-91251e44377d', unclos_sovereignty_boundary__strict_eez_reading, forecloses).
narrative_ontology:cs_reading_relation('13476b32-20eb-4052-a407-91251e44377d', unclos_sovereignty_boundary__non_ratifier_enforcement_reading, influences).
narrative_ontology:cs_axiom('13476b32-20eb-4052-a407-91251e44377d', foundational, historic_title_predates_unclos_allocation).
narrative_ontology:cs_axiom_status(historic_title_predates_unclos_allocation, holdable).
narrative_ontology:cs_axiom_grounding('13476b32-20eb-4052-a407-91251e44377d', historic_title_predates_unclos_allocation, conventional).
narrative_ontology:cs_axiom('13476b32-20eb-4052-a407-91251e44377d', foundational, continuous_state_practice_generates_maritime_title).
narrative_ontology:cs_axiom_status(continuous_state_practice_generates_maritime_title, holdable).
narrative_ontology:cs_axiom_grounding('13476b32-20eb-4052-a407-91251e44377d', continuous_state_practice_generates_maritime_title, empirically_contingent).
narrative_ontology:cs_reference_frame('13476b32-20eb-4052-a407-91251e44377d', historic_title_primacy_framework).
narrative_ontology:cs_drift_state('13476b32-20eb-4052-a407-91251e44377d', post_unclos_codification, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('13476b32-20eb-4052-a407-91251e44377d', '').
narrative_ontology:cs_kernel_id(unclos_sovereignty_boundary__historical_rights_reading, unclos_sovereignty_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(unclos_sovereignty_boundary__historical_rights_reading, historic_title_claimant_states).
narrative_ontology:constraint_beneficiary(unclos_sovereignty_boundary__historical_rights_reading, claimant_distant_water_fleets).
narrative_ontology:constraint_beneficiary(unclos_sovereignty_boundary__historical_rights_reading, historic_use_communities).
narrative_ontology:constraint_victim(unclos_sovereignty_boundary__historical_rights_reading, eez_coastal_states).
narrative_ontology:constraint_victim(unclos_sovereignty_boundary__historical_rights_reading, eez_artisanal_fishers).
narrative_ontology:constraint_victim(unclos_sovereignty_boundary__historical_rights_reading, merchant_shipping_operators).
narrative_ontology:constraint_victim(unclos_sovereignty_boundary__historical_rights_reading, flag_state_navies).
narrative_ontology:constraint_vindicates(unclos_sovereignty_boundary__historical_rights_reading, historic_title_predates_codification).
narrative_ontology:constraint_vindicates(unclos_sovereignty_boundary__historical_rights_reading, effective_occupation_creates_title).
narrative_ontology:constraint_vindicates(unclos_sovereignty_boundary__historical_rights_reading, customary_practice_survives_treaty_codification).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Assert that long usage and occupation produced title before any codified zonal system, and that the Convention neither mentions nor extinguishes it. They administer the claim through coast-guard patrols, survey notifications, protest notes, and licensing of fishing and seabed concessions inside waters another state holds as EEZ. Their exit is arbitrage: they can press the claim bilaterally, in regional forums, or by physical presence, and they choose where salience is highest.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__historical_rights_reading, historic_title_claimant_states, agenda_setter,
    institutional, generational, arbitrage, regional).
narrative_ontology:stakeholder_secondary_role(unclos_sovereignty_boundary__historical_rights_reading, historic_title_claimant_states, beneficiary).

% Operate in waters protected by the claimant state's patrols; receive subsidies, fuel, and escort that let them fish grounds otherwise administered by the coastal state. They gain from the arrangement directly and can reposition as the state's protection shifts, which makes their stake real but mobile.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__historical_rights_reading, claimant_distant_water_fleets, beneficiary,
    organized, biographical, mobile, regional).

% Are the nominal object of the doctrine: their generations-long fishing and navigation are what historic title purports to protect. They cannot assert or waive the claim themselves; it is asserted on their behalf by whichever state claims the waters, and their benefit depends on whether that state's administrative record happens to match their actual use. Their identity is bound to grounds they cannot leave.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__historical_rights_reading, historic_use_communities, beneficiary,
    powerless, generational, identity_locked, local).

% Hold EEZ entitlements under the Convention and lose exclusive control where a historic-rights overlay is pressed: fisheries administration, seabed licensing, and law-enforcement jurisdiction are all shadowed. They can protest, negotiate, litigate under Annex VII, or patrol; they cannot abandon the entitlement without domestic cost, and unilateral enforcement risks escalation with a stronger claimant.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__historical_rights_reading, eez_coastal_states, payer,
    organized, generational, constrained, regional).

% Are on the water when the overlap is enforced: their grounds are fished by the claimant's fleets, their presence is contested by coast guard and maritime militia, and their catches decline. They have no forum, no mobility, and no legal standing independent of their state; leaving the water means leaving their livelihood.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__historical_rights_reading, eez_artisanal_fishers, payer,
    powerless, biographical, trapped, local).

% Face routing constraints, inspection demands, and shifting risk assessments in the affected waters. They bear insurance premiums and delay costs but are not parties to the sovereignty dispute; their exit is constrained because the routes are commercially determined.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__historical_rights_reading, merchant_shipping_operators, payer,
    organized, biographical, constrained, global).

% Conduct presence and freedom-of-navigation operations to contest the overlay. They face intercepts, unsafe interactions, and the political cost of escalation. Their assets are mobile but the specific mission is constrained by the same gray-zone tactics the claimant uses.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__historical_rights_reading, flag_state_navies, payer,
    institutional, generational, constrained, global).

% Adjudicated that claims to historic rights cannot override EEZ entitlements to the extent they are incompatible with the Convention. It has no enforcement organ; its ruling is resisted by the claimant and cited by the coastal states. It holds an analytical seat with no stake in the transfer itself.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__historical_rights_reading, unclos_annex_vii_tribunal, observer,
    institutional, generational, analytical, global).

% Whose historic use is not cognizable because the doctrine measures state practice rather than community practice. They would object that title is awarded to the very states that displaced them; they have no standing in the proceedings and no mobility relative to the grounds.
narrative_ontology:constraint_stakeholder(unclos_sovereignty_boundary__historical_rights_reading, indigenous_seafaring_peoples, excluded,
    powerless, generational, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(unclos_sovereignty_boundary__historical_rights_reading, historic_title_claimant_states).
narrative_ontology:fixing_cost_class(unclos_sovereignty_boundary__historical_rights_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Stabilizes expectations about maritime jurisdiction where long-established use, occupation, and treaty practice predate the codified zonal system: it supplies a shared vocabulary (effective occupation, acquiescence, historic waters) for allocating fishing grounds, seabed minerals, and navigational rights without continuous renegotiation, and it nominally shields communities whose livelihoods depend on grounds used for generations.
% TRANSFER_FUNCTION: Moves jurisdiction over fisheries, seabed minerals, and regulatory authority from EEZ-holding coastal states (and from the general navigational commons) to the claimant state and its licensed fleets; distributes risk, inspection burden, and insurance cost onto shipping and naval actors; concentrates the proceeds in the claimant's administrative and fishing apparatus.
% ABSENT_VOICES: Indigenous and non-state seafarers, whose historic use is the actual predicate but who have no standing under a doctrine that recognizes only state practice; artisanal fishers inside the claimant state who see grounds closed to them while distant-water fleets are subsidized; distant-water and landlocked states with no historic claim. The tribunal has ruled but has no enforcement organ. If present, they would argue that the historic predicate is community use rather than state occupation, and that the claimant's own record of use is thin compared with those it excludes.
% DISAPPEARANCE_RATIONALE: If historic-title overlays were erased overnight, bilateral negotiations, fishing access agreements, seabed concession blocks, coast-guard deployments, and insurance premiums in the affected seas would all reorganize within months; the claimant's fleets would lose access to grounds and coastal states would reassert exclusive administration. Only the underlying navigational geography would remain unchanged.
% FOUNDING_PROBLEM: Before the 1958 Geneva conventions and UNCLOS there was no codified zonal system allocating maritime space, while states and communities held long-standing, overlapping, and often unilateral practices (fishing, pearling, navigation, occupation). Historic title was the mechanism for recognizing settled expectations and avoiding dispossession at the moment jurisdiction was first written down.
% FOUNDING_PROBLEM_CORROBORATION: The Annex VII tribunal attests, from a seat outside the claimant's beneficiary set, that historic rights are superseded to the extent they are incompatible with the EEZ regime; conference records and International Law Commission commentary attest that codification was meant to displace unilateral historic claims. The claimant state and its legal scholars attest the problem is still live, citing pre-existing title that the Convention neither mentions nor extinguishes. Independent academic commentary is split, which is why the status is contested rather than live or dead.
narrative_ontology:disappearance_verdict(unclos_sovereignty_boundary__historical_rights_reading, world_rearranges).
narrative_ontology:founding_problem_status(unclos_sovereignty_boundary__historical_rights_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(unclos_sovereignty_boundary__historical_rights_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(unclos_sovereignty_boundary__historical_rights_reading, 'none', 1).
narrative_ontology:epsilon_provenance(unclos_sovereignty_boundary__historical_rights_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(unclos_sovereignty_boundary__historical_rights_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(unclos_sovereignty_boundary__historical_rights_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(unclos_sovereignty_boundary__historical_rights_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.68) because the overlay transfers real resources (fisheries, seabed minerals) and jurisdiction, not merely symbolic standing. Suppression (0.66) reflects the active enforcement that holds the arrangement: patrols, maritime militia, and administrative measures that raise the cost of using the waters. Theater (0.42) is moderate rather than low because a substantial share of the doctrine's activity is legal-diplomatic assertion (notes, maps, briefs) while much of the underlying historic use by contemporary communities is thin. Accessibility collapse (0.5) is middling: arbitration, negotiation, bilateral fisheries agreements, and naval balancing remain available, though none is decisive. Resistance (0.72) is high: coastal states, navies, fishers, and shipping all push back, which is why the arrangement requires continuous enforcement rather than relying on acceptance. The temporal series run on one shared time grid so each metric is authored at every examined point: extraction rose as claimant enforcement capacity grew, theater rose as legal assertion increasingly substituted for actual use, and suppression rose with coast-guard and militia presence.
 *
 * PERSPECTIVAL GAP:
 *   From the claimant's seat the arrangement is recognition of pre-existing title and a stable allocation of waters the Convention did not extinguish. From the coastal state's seat the same structure is an unconsented encumbrance on entitlements the Convention awarded. From the shipping and naval seats it is unpredictable risk. From the tribunal's seat it is a question largely answered in law but unanswered in practice. The engine computes these seat types from the same structural data; the divergence is the measured quantity.
 *
 * DIRECTIONALITY LOGIC:
 *   historic_title_claimant_states collects the resource and jurisdictional gains and sets the terms of assertion, so it sits at the beneficiary end with arbitrage-grade exit across forums. claimant_distant_water_fleets gain access directly and can reposition, so they are beneficiaries but mobile. historic_use_communities are beneficiaries in doctrine yet control nothing and cannot leave their grounds, which keeps them near the beneficiary end only because the doctrine's stated function is their protection. eez_coastal_states lose exclusive control and bear the transfer, placing them at the target end; eez_artisanal_fishers are the most exposed targets with no exit; merchant_shipping_operators and flag_state_navies are targets whose mobility damps their effective directionality relative to the fishers. unclos_annex_vii_tribunal is analytical, and indigenous_seafaring_peoples are excluded rather than seated, so they feed no directionality.
 *
 * MANDATROPHY ANALYSIS:
 *   The doctrine's mandate may have outlived its function: historic title was the pre-codification mechanism for allocating maritime space, and UNCLOS now allocates it. The classification prevents two misreadings. Calling the arrangement pure extraction would erase the genuine coordination core: settled expectations and community use really were stabilized by historic title, and erasing every overlay would dispossess users as well as states. Calling it pure coordination would erase the asymmetry: the claimant captures resources and jurisdiction while bearing a fraction of the enforcement cost, and the coastal states lose control without compensation. Tangled rope records both, and the theater ratio records how much of the doctrine's contemporary activity is legal performance rather than protection of actual use.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Is this constraint the same kernel as the strict-EEZ and non-ratifier readings, or a different kernel once the historic-title layer is applied?',
    'Compare the three readings'' structural data on a shared kernel: if the beneficiary and victim sets invert between readings, the kernel is one commitment read differently; if they do not, the decomposition was wrong.',
    'Under the strict_eez_reading the claimant states leave the beneficiary set entirely and navigational actors become beneficiaries of clear rules; under the non_ratifier_enforcement_reading the binding-force question moves from the Convention text to custom and naval presence. This story''s classification holds only for the historical-rights reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'This story is one reading of kernel unclos_sovereignty_boundary; sibling readings restructure the beneficiary and victim sets.').

omega_variable(
    historic_use_vs_state_practice,
    'Is the historic predicate real community use, or state administrative practice that imputes use?',
    'Archival and ethnographic record of who fished, navigated, and occupied the grounds, weighed against state records of administration, compared across claimants.',
    'If the predicate is state practice rather than community use, the doctrine''s coordination function is thinner than claimed and the extraction reading dominates; if it is community use, the coordination core is real but the communities, not the states, should hold the title.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(historic_use_vs_state_practice, empirical, 'Whether historic title rests on community use or on imputed state practice.').

omega_variable(
    coercion_vs_legal_assertion,
    'How much of the measured suppression is gray-zone physical coercion (coast guard, maritime militia, water cannon) versus legal-diplomatic assertion?',
    'Incident records and vessel-presence data in the disputed waters, separated by type of enforcement action.',
    'If mostly physical, the constraint sits nearer pure extraction for the coastal states; if mostly legal, it is a contested allocation dispute with lower effective suppression.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_vs_legal_assertion, empirical, 'The physical-versus-legal composition of suppression.').

omega_variable(
    tribunal_authority_effect,
    'Does the Annex VII award change the constraint''s operation given that no enforcement organ exists?',
    'Observed post-award behavior: whether the claimant''s operations decreased, stayed flat, or increased, and whether other states cite the award in their own negotiations.',
    'If the award has no operational effect, resistance is expressive rather than effective and effective extraction stays high; if it shifts behavior, the coastal states'' exit options are better than the structural data suggest.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(tribunal_authority_effect, empirical, 'Whether legal authority without enforcement changes the arrangement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(unclos_sovereignty_boundary__historical_rights_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(uncl_tr_t0, unclos_sovereignty_boundary__historical_rights_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(uncl_tr_t6, unclos_sovereignty_boundary__historical_rights_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement(uncl_tr_t12, unclos_sovereignty_boundary__historical_rights_reading, theater_ratio, 12, 0.32).
narrative_ontology:measurement(uncl_tr_t18, unclos_sovereignty_boundary__historical_rights_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(uncl_tr_t24, unclos_sovereignty_boundary__historical_rights_reading, theater_ratio, 24, 0.39).
narrative_ontology:measurement(uncl_tr_t30, unclos_sovereignty_boundary__historical_rights_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(uncl_be_t0, unclos_sovereignty_boundary__historical_rights_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(uncl_be_t6, unclos_sovereignty_boundary__historical_rights_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(uncl_be_t12, unclos_sovereignty_boundary__historical_rights_reading, base_extractiveness, 12, 0.55).
narrative_ontology:measurement(uncl_be_t18, unclos_sovereignty_boundary__historical_rights_reading, base_extractiveness, 18, 0.6).
narrative_ontology:measurement(uncl_be_t24, unclos_sovereignty_boundary__historical_rights_reading, base_extractiveness, 24, 0.64).
narrative_ontology:measurement(uncl_be_t30, unclos_sovereignty_boundary__historical_rights_reading, base_extractiveness, 30, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(uncl_su_t0, unclos_sovereignty_boundary__historical_rights_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(uncl_su_t6, unclos_sovereignty_boundary__historical_rights_reading, suppression_requirement, 6, 0.44).
narrative_ontology:measurement(uncl_su_t12, unclos_sovereignty_boundary__historical_rights_reading, suppression_requirement, 12, 0.51).
narrative_ontology:measurement(uncl_su_t18, unclos_sovereignty_boundary__historical_rights_reading, suppression_requirement, 18, 0.56).
narrative_ontology:measurement(uncl_su_t24, unclos_sovereignty_boundary__historical_rights_reading, suppression_requirement, 24, 0.61).
narrative_ontology:measurement(uncl_su_t30, unclos_sovereignty_boundary__historical_rights_reading, suppression_requirement, 30, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(unclos_sovereignty_boundary__historical_rights_reading, resource_allocation).
narrative_ontology:affects_constraint(unclos_sovereignty_boundary__historical_rights_reading, unclos_sovereignty_boundary__strict_eez_reading).
narrative_ontology:affects_constraint(unclos_sovereignty_boundary__historical_rights_reading, unclos_sovereignty_boundary__non_ratifier_enforcement_reading).

% DUAL FORMULATION NOTE:
% Constraint family unclos_sovereignty_boundary. The three readings are separate constraints, not one constraint viewed from three angles: the strict_eez_reading assigns exclusive control to coastal states and negligible extraction to navigational actors, the historical_rights_reading reverses the beneficiary set (expansive claimants benefit, coastal states pay), and the non_ratifier_enforcement_reading locates binding force in custom and naval presence rather than in the Convention text. Their extraction values differ because their beneficiary structures differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
