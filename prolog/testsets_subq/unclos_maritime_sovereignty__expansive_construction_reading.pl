% ============================================================================
% CONSTRAINT STORY: unclos_maritime_sovereignty__expansive_construction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_unclos_maritime_sovereignty__expansive_construction_reading, []).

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
 *   constraint_id: unclos_maritime_sovereignty__expansive_construction_reading
 *   human_readable: Constructed-Feature Maritime Entitlement (Expansive Occupation Reading)
 *   domain: international_law/maritime_governance/geopolitical_strategy
 *
 * SUMMARY:
 *   UNCLOS is a contested kernel: Article 121(1) defines an island as a
 *   naturally formed area of land above water at high tide, Article 60(8)
 *   denies artificial installations a territorial sea of their own, and
 *   Article 13 lets low-tide elevations generate one where they lie within 12
 *   nm of a natural feature. This story instantiates the expansive
 *   construction reading: states that dredge, garrison, and administer
 *   submerged features or low-tide elevations treat effective occupation plus
 *   administrative control as generating de facto territorial waters of 12 nm
 *   or more. On this reading the coast guard, the permit system, and physical
 *   presence are the source of the entitlement; natural formation is read as
 *   satisfied by the substrate or as displaced by prolonged effective
 *   control. The standing arrangement under contest is the de facto
 *   administration of those waters, assessed over 1994-2024 (t=0 is UNCLOS
 *   entry into force, t=30 the post-award present).
 *
 * KEY AGENTS:
 *   - - island_constructing_states: Primary beneficiary and agenda setter (institutional/constrained) - builds, garrisons, and administers the zone; collects the maritime space.
 *   - - neighboring_claimants: Primary target (organized/constrained) - holds overlapping claims; loses access and is physically excluded.
 *   - - freedom_of_navigation_states: Secondary target (powerful/mobile) - asserts transit rights; exposure is episodic.
 *   - - regional_fishing_communities: Target, least powerful (powerless/trapped) - loses fishing grounds; no standing in the dispute.
 *   - - international_arbitration_tribunal: Analytical observer (institutional/analytical) - ruled against the reading; has no enforcement capacity.
 *   - - commercial_shipping_operators: Excluded party (organized/constrained) - must comply with an administration it did not choose.
 *   - - submerged_reef_ecosystems: Non-agent seat (powerless/trapped) - habitat destroyed; no representation.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(unclos_maritime_sovereignty__expansive_construction_reading, 0.78).
domain_priors:suppression_score(unclos_maritime_sovereignty__expansive_construction_reading, 0.82).
domain_priors:theater_ratio(unclos_maritime_sovereignty__expansive_construction_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__expansive_construction_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__expansive_construction_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__expansive_construction_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__expansive_construction_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__expansive_construction_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(unclos_maritime_sovereignty__expansive_construction_reading, tangled_rope).
narrative_ontology:human_readable(unclos_maritime_sovereignty__expansive_construction_reading, "Constructed-Feature Maritime Entitlement (Expansive Occupation Reading)").
narrative_ontology:topic_domain(unclos_maritime_sovereignty__expansive_construction_reading, "international_law/maritime_governance/geopolitical_strategy").

domain_priors:requires_active_enforcement(unclos_maritime_sovereignty__expansive_construction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(unclos_maritime_sovereignty__expansive_construction_reading, '8d2f3330-5a86-443f-be71-c21c21af8f32').
narrative_ontology:cs_kernel_codification('8d2f3330-5a86-443f-be71-c21c21af8f32', fixed_text).
narrative_ontology:cs_authority_grounding('8d2f3330-5a86-443f-be71-c21c21af8f32', practice).
narrative_ontology:cs_interpretation_layer_present('8d2f3330-5a86-443f-be71-c21c21af8f32').
narrative_ontology:cs_reading_relation('8d2f3330-5a86-443f-be71-c21c21af8f32', unclos_maritime_sovereignty__strict_geographic_reading, forecloses).
narrative_ontology:cs_reading_relation('8d2f3330-5a86-443f-be71-c21c21af8f32', unclos_maritime_sovereignty__hybrid_effective_control_reading, influences).
narrative_ontology:cs_axiom('8d2f3330-5a86-443f-be71-c21c21af8f32', foundational, effective_administration_generates_maritime_entitlement).
narrative_ontology:cs_axiom_status(effective_administration_generates_maritime_entitlement, holdable).
narrative_ontology:cs_axiom_grounding('8d2f3330-5a86-443f-be71-c21c21af8f32', effective_administration_generates_maritime_entitlement, conventional).
narrative_ontology:cs_axiom('8d2f3330-5a86-443f-be71-c21c21af8f32', secondary, construction_confers_new_maritime_title).
narrative_ontology:cs_axiom_status(construction_confers_new_maritime_title, overridden).
narrative_ontology:cs_axiom_grounding('8d2f3330-5a86-443f-be71-c21c21af8f32', construction_confers_new_maritime_title, instrumental).
narrative_ontology:cs_reference_frame('8d2f3330-5a86-443f-be71-c21c21af8f32', effective_occupation_entitlement).
narrative_ontology:cs_drift_state('8d2f3330-5a86-443f-be71-c21c21af8f32', post_arbitration_era, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('8d2f3330-5a86-443f-be71-c21c21af8f32', '').
narrative_ontology:cs_kernel_id(unclos_maritime_sovereignty__expansive_construction_reading, unclos_maritime_sovereignty).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(unclos_maritime_sovereignty__expansive_construction_reading, island_constructing_states).
narrative_ontology:constraint_victim(unclos_maritime_sovereignty__expansive_construction_reading, neighboring_claimants).
narrative_ontology:constraint_victim(unclos_maritime_sovereignty__expansive_construction_reading, freedom_of_navigation_states).
narrative_ontology:constraint_victim(unclos_maritime_sovereignty__expansive_construction_reading, regional_fishing_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Dredges sand onto submerged reefs and low-tide elevations, garrisons the resulting features, and administers the surrounding water through coast guard patrols, fishing permits, and vessel-traffic direction. Treats the administered area as its territorial sea and claims the economic zone beyond it. Leaving would forfeit sunk construction costs, strategic depth, and domestic prestige, so it stays even where a tribunal has ruled its claims without legal basis.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__expansive_construction_reading, island_constructing_states, agenda_setter,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(unclos_maritime_sovereignty__expansive_construction_reading, island_constructing_states, beneficiary).

% Hold overlapping claims to the same features and waters. Their fishers are intercepted, their survey vessels are blocked or shadowed, and their own small garrisons sit inside water now administered by another state. They can protest, arbitrate, or build their own features; they cannot leave the maritime area their populations depend on.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__expansive_construction_reading, neighboring_claimants, payer,
    organized, generational, constrained, regional).

% Sail warships and survey ships through water the constructing state treats as its territorial sea, asserting freedom of navigation and innocent passage. They can route around the zone, but routing around concedes it; transiting invites shadowing, warnings, and near-collisions. Their exposure is episodic rather than existential, which is why their stake is real but bounded.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__expansive_construction_reading, freedom_of_navigation_states, payer,
    powerful, generational, mobile, global).

% Whose grounds lie inside the administered water. They are turned away by patrols, lose access to nursery reefs damaged by dredging, and have no standing in the sovereignty dispute that decides their livelihood. The area is where they fish and where their families live; there is no equivalent ground to move to.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__expansive_construction_reading, regional_fishing_communities, payer,
    powerless, biographical, trapped, regional).

% An Annex VII tribunal convened under UNCLOS. It heard a neighboring claimant's case, examined the features at issue, and ruled that artificial installations generate no maritime entitlements and that low-tide elevations and rocks generate limited ones. It has no police power; its award operates only through the willingness of states to treat it as authoritative.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__expansive_construction_reading, international_arbitration_tribunal, observer,
    institutional, generational, analytical, global).

% Carry trade through the wider sea lanes and must deal with whatever administration controls the water: requesting permission, accepting inspections, or rerouting at cost. They are not a party to any sovereignty proceeding and would prefer one predictable navigation regime, but the decision is made above them.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__expansive_construction_reading, commercial_shipping_operators, excluded,
    organized, biographical, constrained, global).

% The coral and reef habitat under and around the dredged features. Dredging, anchoring, and garrison runoff destroy it while the legal question is argued above it; it has no standing in any proceeding, cannot consent, and cannot leave. Its losses are real but it is not an actor that can hold or transfer rights, so it is listed for completeness rather than as a party.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__expansive_construction_reading, submerged_reef_ecosystems, payer,
    powerless, generational, trapped, local).
narrative_ontology:stakeholder_non_agent(unclos_maritime_sovereignty__expansive_construction_reading, submerged_reef_ecosystems).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(unclos_maritime_sovereignty__expansive_construction_reading, island_constructing_states).
narrative_ontology:fixing_cost_class(unclos_maritime_sovereignty__expansive_construction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single administering authority for waters around features that would otherwise be subject to overlapping claims: aids to navigation, search-and-rescue coverage, vessel-traffic management, environmental monitoring, and a determinate issuer of fishing and construction permits.
% TRANSFER_FUNCTION: Moves de facto jurisdiction over up to 12 nm, and claimed economic-zone rights beyond it, from common use or neighboring claimants to the constructing state's administration: fishing access, seabed rights, routing authority, and strategic depth flow to the constructor, and access is withdrawn from neighboring fleets, foreign survey ships, and regional fishing communities.
% ABSENT_VOICES: Regional fishing communities and commercial shipping operators have no standing in the sovereignty proceeding that shapes their water; they would argue for shared access, one predictable navigation regime, and protection of the reef habitat. The submerged ecosystems destroyed by dredging have no representative at all.
% DISAPPEARANCE_RATIONALE: If the administered zone vanished overnight, fishing fleets would re-enter, insurers would reprice the route, navies would re-route, and the constructing state's strategic position would collapse. Neighboring claimants' patrol patterns and fishing communities' livelihoods would reorganize immediately. Only the physical features would remain, and they would generate nothing without the administration that claims them.
% FOUNDING_PROBLEM: Features that are submerged or barely above water at high tide create unresolved jurisdictional ambiguity: no natural feature generates a clear territorial sea, several states claim the same area, and collisions, fishing seizures, and military encounters follow from the absence of a settled administering authority.
% FOUNDING_PROBLEM_CORROBORATION: The constructing state attests that the problem is live and that only administration solves it. No party outside the beneficiary set attests the expansive solution: the Annex VII tribunal held that artificial features generate no entitlements and that the strict geographic rule already resolves the question; neighboring claimants and freedom-of-navigation states corroborate that the ambiguity is real but attest that construction creates the conflict rather than solving it. Independent hydrographic and legal scholarship corroborates the ambiguity of the features themselves, not the expansive reading.
narrative_ontology:disappearance_verdict(unclos_maritime_sovereignty__expansive_construction_reading, world_rearranges).
narrative_ontology:founding_problem_status(unclos_maritime_sovereignty__expansive_construction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(unclos_maritime_sovereignty__expansive_construction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(unclos_maritime_sovereignty__expansive_construction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(unclos_maritime_sovereignty__expansive_construction_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(unclos_maritime_sovereignty__expansive_construction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(unclos_maritime_sovereignty__expansive_construction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(unclos_maritime_sovereignty__expansive_construction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim and the metrics are authored independently. The claim is tangled_rope because a real coordination component (navigation safety, search and rescue, a single permit authority) coexists with asymmetric extraction, but the metrics describe how much of each is actually present. Extractiveness reaches 0.78 because the administered zone transfers exclusive access to fisheries, seabed resources, and strategic depth to the constructing state, and the transfer is largely decoupled from the services rendered: a 500 m safety zone would deliver the navigation-safety component alone. Suppression is higher (0.82) because the zone persists only while coast guard cutters, maritime militia, and garrisons physically turn away fishing boats and shadow foreign ships. Theater ratio (0.45) is substantial: a large share of the activity is performance of island status, including settlements, economic-life claims, and ceremony aimed at Article 121(3) rather than at governing anything. Accessibility collapse (0.60) is moderate: physical alternatives close inside the zone, but legal alternatives (protest, arbitration, reciprocal construction) stay open. Resistance (0.70) is high: protest notes, the award, freedom-of-navigation transits, and competing garrisons. All three measurement series share one time grid (0, 6, 12, 18, 24, 30) so no metric's end state is sampled back onto earlier points; the rise in suppression tracks the post-2013 construction and garrison boom, and the rise in theater tracks the shift from military-only occupation to civilian-administrative claims.
 *
 * PERSPECTIVAL GAP:
 *   From the constructing state's seat the arrangement is a coordination achievement: someone must administer these waters and only the state that built the feature can. From the neighboring claimant's seat it is dispossession enforced by superior presence. From the fishing community's seat it is a fence. From the freedom-of-navigation state's seat it is a unilateral narrowing of the sea. The seats diverge because their exit options diverge, not because they disagree about facts: the fisher is trapped, the claimant is constrained, the navy is mobile. Most claimants also construct features at smaller scale, so the reading is held opportunistically; a state that argues the strict rule today may adopt the expansive one if its own construction matures, which is why the seat classifications rather than the stated legal positions carry the structural information.
 *
 * DIRECTIONALITY LOGIC:
 *   The constructing state is the beneficiary: it collects the zone and sets its rules, and its constrained exit (sunk costs, prestige) keeps its directionality near but not at the beneficiary end. The neighboring claimants are victims with constrained exit, so their directionality sits near the target end. The fishing communities are victims with trapped exit, placing them nearest the full-target end. The freedom-of-navigation states are victims too, but their mobile exit damps their effective extraction: they can avoid the zone at a cost, so their exposure is episodic. The tribunal is an analytical seat with no stake in the extraction. Shipping operators are excluded parties who bear compliance costs with constrained exit. The reef ecosystems are a non-agent entry: they bear real losses but cannot hold or transfer rights, so the agent-hood gate keeps them out of the directionality derivation.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement was founded on jurisdictional ambiguity, and the strict reading resolves that ambiguity de jure; the de facto administration persists because the constructor pays the enforcement cost while the beneficiaries of the alternative (the wider shipping and fishing public) bear no concentrated cost to fix it. That asymmetry is why the claim is tangled_rope and not snare: the coordination component is real and separable from exclusivity. It is also why the claim is not rope: the coordination could be delivered with a safety zone, and the extra distance is appropriation. If the coordination and exclusivity components proved inseparable, the classification would move toward rope; if the administrative performance proved to serve no function at all, toward snare. The theater ratio and the suppression requirement carry that uncertainty.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_disagreement_location,
    'Where is the disagreement among the readings of the unclos_maritime_sovereignty kernel actually located?',
    'Compare the three readings'' structural data (substrate premise, entitlement scope, beneficiary and victim sets) rather than their rhetoric, and check the arbitration record on Articles 13, 60(8), 121(1), and 7(4) to see which premises are genuinely in dispute.',
    'If the disagreement is only about the scope of entitlements from a pre-existing substrate, the readings'' epsilon values converge and the kernel is narrower than it appears; if it is about whether occupation can ever ground title, the readings stay structurally distinct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_disagreement_location, conceptual, 'Locating the actual point of disagreement among the kernel''s readings.').

omega_variable(
    sibling_reading_structural_delta,
    'What would the strict_geographic_reading and hybrid_effective_control_reading change structurally if they governed?',
    'Author the sibling stories and diff their beneficiary and victim sets, exit options, and entitlement scope against this reading.',
    'The strict reading eliminates the constructed zone entirely, moving island-constructing states toward the full-target end; the hybrid reading grants only 500 m safety zones with possible maturation, an intermediate extraction profile. This reading is the most extractive of the three for third parties and the most subsidizing for constructors.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'The structural delta between this reading and its siblings.').

omega_variable(
    de_facto_vs_de_jure_persistence,
    'Does de facto administration survive legal non-recognition?',
    'Track third-party compliance over a decade: transit requests, fishing licenses, insurance practices, and protests inside the administered water after the award.',
    'If the de facto zone persists despite the award, the constraint''s persistence is enforcement-based and the legal regime is not the operative constraint; if compliance erodes, the legal regime constrains and the coordinated component dominates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(de_facto_vs_de_jure_persistence, empirical, 'Whether the administered zone outlives its legal repudiation.').

omega_variable(
    natural_feature_baseline,
    'How much of each constructed feature was naturally above high tide, or within 12 nm of a natural feature, before construction?',
    'Pre-construction bathymetry, satellite archives, and hydrographic surveys, since Article 13 would already generate a territorial sea for low-tide elevations within 12 nm of a natural island.',
    'If the substrate already generated a territorial sea, the extraction attributable to construction alone is small and this reading is close to the strict one; if the feature was fully submerged, construction generates the entire claimed zone and the extraction is fully attributable to the expansive practice.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_feature_baseline, empirical, 'Attributing the claimed zone between substrate entitlement and construction.').

omega_variable(
    gain_capture_incidence,
    'Do the gains of the de facto zone accrue to the constructing state as such, or to specific domestic coalitions such as fishing fleets, energy firms, or the military establishment?',
    'Trace license issuance, contract allocation, garrison budgets, and fishing-fleet access in the administered water.',
    'If capture is concentrated in a domestic coalition, gain_flow should name that seat rather than the state, and the beneficiary analysis shifts from a sovereign to a rentier coalition.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_capture_incidence, empirical, 'Whether the zone''s gains are public or captured by a domestic coalition.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(unclos_maritime_sovereignty__expansive_construction_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(uncl_tr_t0, unclos_maritime_sovereignty__expansive_construction_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(uncl_tr_t6, unclos_maritime_sovereignty__expansive_construction_reading, theater_ratio, 6, 0.25).
narrative_ontology:measurement(uncl_tr_t12, unclos_maritime_sovereignty__expansive_construction_reading, theater_ratio, 12, 0.33).
narrative_ontology:measurement(uncl_tr_t18, unclos_maritime_sovereignty__expansive_construction_reading, theater_ratio, 18, 0.4).
narrative_ontology:measurement(uncl_tr_t24, unclos_maritime_sovereignty__expansive_construction_reading, theater_ratio, 24, 0.43).
narrative_ontology:measurement(uncl_tr_t30, unclos_maritime_sovereignty__expansive_construction_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(uncl_be_t0, unclos_maritime_sovereignty__expansive_construction_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(uncl_be_t6, unclos_maritime_sovereignty__expansive_construction_reading, base_extractiveness, 6, 0.42).
narrative_ontology:measurement(uncl_be_t12, unclos_maritime_sovereignty__expansive_construction_reading, base_extractiveness, 12, 0.55).
narrative_ontology:measurement(uncl_be_t18, unclos_maritime_sovereignty__expansive_construction_reading, base_extractiveness, 18, 0.66).
narrative_ontology:measurement(uncl_be_t24, unclos_maritime_sovereignty__expansive_construction_reading, base_extractiveness, 24, 0.73).
narrative_ontology:measurement(uncl_be_t30, unclos_maritime_sovereignty__expansive_construction_reading, base_extractiveness, 30, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(uncl_su_t0, unclos_maritime_sovereignty__expansive_construction_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(uncl_su_t6, unclos_maritime_sovereignty__expansive_construction_reading, suppression_requirement, 6, 0.45).
narrative_ontology:measurement(uncl_su_t12, unclos_maritime_sovereignty__expansive_construction_reading, suppression_requirement, 12, 0.58).
narrative_ontology:measurement(uncl_su_t18, unclos_maritime_sovereignty__expansive_construction_reading, suppression_requirement, 18, 0.68).
narrative_ontology:measurement(uncl_su_t24, unclos_maritime_sovereignty__expansive_construction_reading, suppression_requirement, 24, 0.76).
narrative_ontology:measurement(uncl_su_t30, unclos_maritime_sovereignty__expansive_construction_reading, suppression_requirement, 30, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(unclos_maritime_sovereignty__expansive_construction_reading, resource_allocation).
narrative_ontology:affects_constraint(unclos_maritime_sovereignty__expansive_construction_reading, unclos_maritime_sovereignty__strict_geographic_reading).
narrative_ontology:affects_constraint(unclos_maritime_sovereignty__expansive_construction_reading, unclos_maritime_sovereignty__hybrid_effective_control_reading).

% DUAL FORMULATION NOTE:
% unclos_maritime_sovereignty is a constraint family of three readings of one kernel. This reading (expansive) has the highest extraction for third parties and the lowest for constructors; the strict reading has the lowest overall extraction but leaves constructors as full targets of the natural-formation rule; the hybrid is intermediate. The stories are linked so contamination can propagate: if the expansive practice erodes, the hybrid's maturation clause loses its factual basis.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
