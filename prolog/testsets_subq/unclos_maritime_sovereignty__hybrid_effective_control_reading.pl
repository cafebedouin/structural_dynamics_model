% ============================================================================
% CONSTRAINT STORY: unclos_maritime_sovereignty__hybrid_effective_control_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_unclos_maritime_sovereignty__hybrid_effective_control_reading, []).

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
 *   constraint_id: unclos_maritime_sovereignty__hybrid_effective_control_reading
 *   human_readable: Hybrid Effective-Control Reading of UNCLOS Maritime Sovereignty
 *   domain: international_law/maritime_governance
 *
 * SUMMARY:
 *   A feature's natural or artificial character determines what maritime
 *   entitlement it generates. A naturally formed island above high tide
 *   carries a territorial sea and an exclusive economic zone. An artificial
 *   installation gets a 500 m safety zone and no zone of its own. But the
 *   safety zone has a maturation path: a state that builds, garrisons,
 *   administers, and is not effectively challenged may convert de facto
 *   control into a territorial claim. This constraint is one reading of the
 *   UNCLOS sovereignty kernel (the hybrid effective-control reading). It
 *   treats the natural/artificial distinction as fixing the INITIAL
 *   entitlement while duration of uncontested administration carries legal
 *   weight. The strict geographic reading denies the maturation path
 *   outright; the expansive construction reading grants de facto waters from
 *   construction alone. The coordination half is real: a decidable baseline
 *   and collision avoidance. The extraction half is also real: 'absent
 *   challenge' is a capacity test, and capacity is unevenly distributed.
 *
 * KEY AGENTS:
 *   - high_capacity_coastal_states: Primary beneficiary and rule-setter (institutional/arbitrage) â builds, garrisons, and administers features; collects the jurisdictional gain
 *   - militarily_weaker_claimants: Primary target (moderate/constrained) â bears the loss of waters it cannot physically contest
 *   - marine_construction_contractors: Secondary beneficiary (organized/mobile) â paid for the physical plant the maturation path requires
 *   - commercial_shipping_operators: Coordination beneficiary (organized/mobile) â gains determinacy and safety, loses routing
 *   - artisanal_coastal_fishers: Target with no mobility (powerless/trapped) â loses access invisibly
 *   - low_lying_island_states: Target (moderate/constrained) â natural-feature entitlements eroded while constructed ones mature
 *   - indigenous_maritime_peoples: Excluded (powerless/trapped) â customary tenure not in the conversation
 *   - arbitral_tribunals_and_itlos: Analytical observer (institutional/analytical) â interprets without enforcement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(unclos_maritime_sovereignty__hybrid_effective_control_reading, 0.52).
domain_priors:suppression_score(unclos_maritime_sovereignty__hybrid_effective_control_reading, 0.68).
domain_priors:theater_ratio(unclos_maritime_sovereignty__hybrid_effective_control_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__hybrid_effective_control_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__hybrid_effective_control_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__hybrid_effective_control_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__hybrid_effective_control_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(unclos_maritime_sovereignty__hybrid_effective_control_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(unclos_maritime_sovereignty__hybrid_effective_control_reading, tangled_rope).
narrative_ontology:human_readable(unclos_maritime_sovereignty__hybrid_effective_control_reading, "Hybrid Effective-Control Reading of UNCLOS Maritime Sovereignty").
narrative_ontology:topic_domain(unclos_maritime_sovereignty__hybrid_effective_control_reading, "international_law/maritime_governance").

domain_priors:requires_active_enforcement(unclos_maritime_sovereignty__hybrid_effective_control_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(unclos_maritime_sovereignty__hybrid_effective_control_reading, '01ca7613-fbb4-4c35-9883-cdb7bb4f52e3').
narrative_ontology:cs_kernel_codification('01ca7613-fbb4-4c35-9883-cdb7bb4f52e3', fixed_text).
narrative_ontology:cs_authority_grounding('01ca7613-fbb4-4c35-9883-cdb7bb4f52e3', distributed).
narrative_ontology:cs_reading_relation('01ca7613-fbb4-4c35-9883-cdb7bb4f52e3', unclos_maritime_sovereignty__strict_geographic_reading, influences).
narrative_ontology:cs_reading_relation('01ca7613-fbb4-4c35-9883-cdb7bb4f52e3', unclos_maritime_sovereignty__expansive_construction_reading, coexists_with).
narrative_ontology:cs_axiom('01ca7613-fbb4-4c35-9883-cdb7bb4f52e3', foundational, feature_character_fixes_initial_entitlement).
narrative_ontology:cs_axiom_status(feature_character_fixes_initial_entitlement, holdable).
narrative_ontology:cs_axiom_grounding('01ca7613-fbb4-4c35-9883-cdb7bb4f52e3', feature_character_fixes_initial_entitlement, conventional).
narrative_ontology:cs_axiom('01ca7613-fbb4-4c35-9883-cdb7bb4f52e3', foundational, uncontested_administration_accrues_legal_effect).
narrative_ontology:cs_axiom_status(uncontested_administration_accrues_legal_effect, holdable).
narrative_ontology:cs_axiom_grounding('01ca7613-fbb4-4c35-9883-cdb7bb4f52e3', uncontested_administration_accrues_legal_effect, conventional).
narrative_ontology:cs_axiom('01ca7613-fbb4-4c35-9883-cdb7bb4f52e3', secondary, safety_zone_is_default_artificial_footprint).
narrative_ontology:cs_axiom_status(safety_zone_is_default_artificial_footprint, holdable).
narrative_ontology:cs_axiom_grounding('01ca7613-fbb4-4c35-9883-cdb7bb4f52e3', safety_zone_is_default_artificial_footprint, conventional).
narrative_ontology:cs_reference_frame('01ca7613-fbb4-4c35-9883-cdb7bb4f52e3', graduated_entitlement_by_feature_character).
narrative_ontology:cs_drift_state('01ca7613-fbb4-4c35-9883-cdb7bb4f52e3', post_large_scale_construction_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('01ca7613-fbb4-4c35-9883-cdb7bb4f52e3', '').
narrative_ontology:cs_kernel_id(unclos_maritime_sovereignty__hybrid_effective_control_reading, unclos_maritime_sovereignty).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(unclos_maritime_sovereignty__hybrid_effective_control_reading, high_capacity_coastal_states).
narrative_ontology:constraint_beneficiary(unclos_maritime_sovereignty__hybrid_effective_control_reading, marine_construction_contractors).
narrative_ontology:constraint_beneficiary(unclos_maritime_sovereignty__hybrid_effective_control_reading, commercial_shipping_operators).
narrative_ontology:constraint_victim(unclos_maritime_sovereignty__hybrid_effective_control_reading, militarily_weaker_claimants).
narrative_ontology:constraint_victim(unclos_maritime_sovereignty__hybrid_effective_control_reading, artisanal_coastal_fishers).
narrative_ontology:constraint_victim(unclos_maritime_sovereignty__hybrid_effective_control_reading, low_lying_island_states).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Build, garrison, survey, and administer features; fund dredging fleets, coast guards, and legal offices that argue the treaty's meaning. Their sustained presence on the water is the fact the maturation path converts into legal effect. They also carry the costs of enforcement, of diplomatic friction, and of the awards that go against them, but they can absorb those costs and continue. Leaving the regime is not a real option: the regime is the arena in which their position is defined.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__hybrid_effective_control_reading, high_capacity_coastal_states, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(unclos_maritime_sovereignty__hybrid_effective_control_reading, high_capacity_coastal_states, beneficiary).

% Dredge, place fill, pour concrete, and install runways, harbors, and radar under state contracts. They are paid per project, hold no territory, and bear none of the legal risk of the claim. Demand for their work rises with every state that decides a feature is worth occupying, and they can move to the next coast or the next client when a project ends.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__hybrid_effective_control_reading, marine_construction_contractors, beneficiary,
    organized, biographical, mobile, global).

% Navigate the waters the regime allocates. They gain from a determinate baseline and from published safety zones around installations, and they lose routing flexibility where zones are drawn or where a state's claimed control is enforced by patrol boats. Because flags, routes, and insurers can be changed, their costs are the ordinary costs of the coordination half rather than the costs of the extraction half.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__hybrid_effective_control_reading, commercial_shipping_operators, beneficiary,
    organized, biographical, mobile, global).

% Hold competing claims, often resting on natural features, proximity, or historic fishing. They protest through diplomatic notes, arbitral proceedings, and the occasional patrol. Their protest is the 'challenge' the maturation clause tests, but sustaining a challenge requires hulls, aircraft, and legal budgets. They watch features that would give them an EEZ under the natural-feature rule get surrounded by another state's installations.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__hybrid_effective_control_reading, militarily_weaker_claimants, payer,
    moderate, generational, constrained, regional).

% Fish the waters that become closed, patrolled, or dangerous as zones expand. They have no standing in the proceedings that fix the boundary and no mobility: gear, knowledge, and markets are tied to a specific coast. The 500 m safety zone is a rounding error next to the practical exclusion they experience.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__hybrid_effective_control_reading, artisanal_coastal_fishers, payer,
    powerless, biographical, trapped, regional).

% Depend on natural-feature entitlements that sea-level rise threatens, while watching states with construction capacity manufacture equivalent or greater entitlements from features that would otherwise be submerged rocks. They litigate, negotiate, and advocate in climate forums. Their exit is limited by the physical fact that their territory is the thing at stake.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__hybrid_effective_control_reading, low_lying_island_states, payer,
    moderate, generational, constrained, global).

% Hold customary tenure and navigational knowledge over the same waters. They are rarely parties to boundary negotiations or arbitrations, rarely consulted about installations, and their customary rights are typically addressed, if at all, after the jurisdictional question is settled. Their absence from the room is structural rather than accidental.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__hybrid_effective_control_reading, indigenous_maritime_peoples, excluded,
    powerless, generational, trapped, local).

% Hear cases, interpret the text, and issue awards with no enforcement power of their own. They read the same articles, weigh state practice, and can declare that a feature generates no entitlement at all. Their awards are legally significant and physically inert; compliance depends on the parties they are ruling about.
narrative_ontology:constraint_stakeholder(unclos_maritime_sovereignty__hybrid_effective_control_reading, arbitral_tribunals_and_itlos, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(unclos_maritime_sovereignty__hybrid_effective_control_reading, high_capacity_coastal_states).
narrative_ontology:fixing_cost_class(unclos_maritime_sovereignty__hybrid_effective_control_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Fixes a decidable baseline for maritime jurisdiction: a feature's natural or artificial character determines the initial entitlement (territorial sea and EEZ for natural islands, a 500 m safety zone for artificial installations), settled administration gives states a predictable path through otherwise intractable disputes about who governs a stretch of ocean and its resources, and the safety zone coordinates collision avoidance around installations.
% TRANSFER_FUNCTION: Moves de facto jurisdiction over maritime space, fisheries, hydrocarbons, and seabed minerals toward states that can build, garrison, and administer features, and away from claimants whose objection cannot be sustained on the water.
% ABSENT_VOICES: Artisanal fishers, indigenous maritime peoples, and low-lying island states would argue that 'absent challenge' measures the capacity to object rather than consent, and that sea-level rise will strip natural-feature entitlements while artificial ones mature. They are absent from arbitral proceedings they cannot afford, from the negotiating table, and often from the waters themselves.
% DISAPPEARANCE_RATIONALE: Without the graduated regime, either every constructed feature would generate full zones (the expansive reading) or none would (the strict reading). Boundary negotiations, fishing access, hydrocarbon licensing, naval patrol patterns, and the legal strategies of every coastal state would reorganize around the alternative rule within a few years.
% FOUNDING_PROBLEM: Before codification, states claimed maritime belts of wildly different widths, conflicts over straits, fisheries, and seabed resources had no decidable forum, and there was no rule at all for installations built at sea. The treaty was built to fix a determinate baseline (the natural feature), give artificial structures a limited functional footprint, and leave room for dispute settlement.
% FOUNDING_PROBLEM_CORROBORATION: The arbitral tribunal in the South China Sea case (2016) attests that the baseline problem is live enough to require adjudication, and it held that construction does not generate entitlements. Several coastal states attest that the maturation path is the operative reality. No source outside the benefiting parties attests that prolonged control legitimately matures title: tribunals deny it, and legal scholars split.
narrative_ontology:disappearance_verdict(unclos_maritime_sovereignty__hybrid_effective_control_reading, world_rearranges).
narrative_ontology:founding_problem_status(unclos_maritime_sovereignty__hybrid_effective_control_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(unclos_maritime_sovereignty__hybrid_effective_control_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(unclos_maritime_sovereignty__hybrid_effective_control_reading, 'none', 1).
narrative_ontology:epsilon_provenance(unclos_maritime_sovereignty__hybrid_effective_control_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(unclos_maritime_sovereignty__hybrid_effective_control_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(unclos_maritime_sovereignty__hybrid_effective_control_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(unclos_maritime_sovereignty__hybrid_effective_control_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is intermediate (0.52 at 2026) because the maturation path converts administration into jurisdiction only when unchallenged, which tempers but does not eliminate the capacity advantage. Suppression is higher (0.68) because the 'absent challenge' condition is enforced by presence: patrols, closures, and the cost of sustaining a legal case. Theater is moderate (0.35): the safety-zone justification is real but increasingly performs a role the practical exclusion zone has outgrown. Accessibility collapse is moderate-low (0.45) because two sibling readings remain live and states can and do exit into alternative legal frames. Resistance is moderate (0.55), driven by arbitral proceedings and protests from weaker claimants. All three measurement series share one time grid (1982, 1994, 2001, 2010, 2016, 2026) so no metric is sampled on a different schedule.
 *
 * PERSPECTIVAL GAP:
 *   From the high-capacity state's seat the arrangement is a sensible doctrine of settled administration: it rewards the state that invests in presence and prevents endless paper claims. From the weaker claimant's seat the same rule is a ratchet: any protest it cannot sustain physically is treated as acquiescence, and its natural-feature entitlements are matched against another state's constructed ones. The tribunal seat sees both and can only issue awards the powerful seat may ignore. The engine computes these per-seat divergences from power and exit data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   high_capacity_coastal_states sits near the beneficiary end: it sets the rules and collects the jurisdictional gain, with arbitrage-grade exit between legal forums. marine_construction_contractors is a pure beneficiary of demand the regime creates, with mobile exit. commercial_shipping_operators is a beneficiary of the coordination half; its routing costs are real but belong to the coordination account, not the extraction account. militarily_weaker_claimants is the target: it pays in lost waters, and constrained exit keeps it nearer the full-target end than a mobile agent would be. artisanal_coastal_fishers is a trapped target (near 1.0): no legal standing, no mobility, no forum. low_lying_island_states is a target with constrained exit. indigenous_maritime_peoples is excluded and trapped, paying without a seat. arbitral_tribunals_and_itlos is an analytical seat, neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of the natural/artificial distinction was to give a decidable baseline. The maturation clause keeps that mandate alive nominally while the operative rule becomes capacity to occupy. The tangled_rope classification rather than snare keeps the coordination output visible: determinate boundaries, collision avoidance, and a forum are real and are consumed by parties who are not beneficiaries, including shipping and weaker claimants. The classification rather than rope keeps the other half visible: the maturation path distributes the coordination good according to naval and construction capacity. Sever the maturation clause and the residual regime scores near rope; sever the coordination half and the maturation clause alone scores as snare. No mandatrophy resolution is declared: the safety-zone function is not dead, only outgrown.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Which reading of the unclos_maritime_sovereignty kernel does this constraint instantiate, and what would each sibling reading change structurally?',
    'Compare against the sibling constraints for strict_geographic_reading and expansive_construction_reading on the single contested element: the legal effect of duration of uncontested administration on an artificial feature''s entitlement.',
    'Under the strict reading the maturation clause is void and this constraint''s extractiveness falls toward the pure safety-zone regime near the coordination floor. Under the expansive reading the 500 m baseline is a fiction and extractiveness rises toward full de facto sovereignty from construction alone. This reading keeps it intermediate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading of the UNCLOS sovereignty kernel; the siblings are other constraints, not other angles on this one.').

omega_variable(
    maturation_versus_estoppel,
    'Is maturation through ''prolonged effective control absent challenge'' a rule of title acquisition, or an estoppel rule that forfeits the objection capacity of a claimant who did not protest?',
    'Examine whether tribunals treat silence as acquiescence or estoppel rather than as evidentiary support for a separate title, and compare protest records (diplomatic notes, arbitrations) against de facto administration by the occupying state.',
    'If estoppel, extractiveness and suppression rise: the outcome turns on the weaker claimant''s capacity to object rather than on the merits, pushing the constraint toward snare. If acquisition, the rule is a genuine time-limited coordination device and extractiveness stays intermediate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(maturation_versus_estoppel, conceptual, 'Whether the maturation clause is a title rule or a forfeiture rule.').

omega_variable(
    feature_character_under_sea_level_rise,
    'How should features whose natural status changes with sea level rise be classified, and does an artificial installation on a drowned feature inherit anything?',
    'Hydrographic survey plus the International Law Commission''s sea-level-rise work and the practice of low-lying island states.',
    'If natural status is time-variable, low-lying states may lose EEZ while constructed features mature, inverting the natural/artificial hierarchy and raising extractiveness for the least powerful.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(feature_character_under_sea_level_rise, empirical, 'Whether ''natural'' is a stable property at all.').

omega_variable(
    safety_zone_functional_adequacy,
    'Does the 500 m safety zone actually coordinate navigation safety, or is it a residual no state relies on?',
    'Collision and near-miss data around installations, shipping-lane usage of safety zones, and insurer practice.',
    'If the safety zone is functionally adequate, the coordination half is genuine and the tangled_rope classification holds. If it is a placeholder, the coordination story is thin cover for capacity-based allocation and the constraint moves toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(safety_zone_functional_adequacy, empirical, 'Whether the coordination function is real or nominal.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(unclos_maritime_sovereignty__hybrid_effective_control_reading, 1982, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(uncl_tr_t1982, unclos_maritime_sovereignty__hybrid_effective_control_reading, theater_ratio, 1982, 0.12).
narrative_ontology:measurement(uncl_tr_t1994, unclos_maritime_sovereignty__hybrid_effective_control_reading, theater_ratio, 1994, 0.18).
narrative_ontology:measurement(uncl_tr_t2001, unclos_maritime_sovereignty__hybrid_effective_control_reading, theater_ratio, 2001, 0.22).
narrative_ontology:measurement(uncl_tr_t2010, unclos_maritime_sovereignty__hybrid_effective_control_reading, theater_ratio, 2010, 0.27).
narrative_ontology:measurement(uncl_tr_t2016, unclos_maritime_sovereignty__hybrid_effective_control_reading, theater_ratio, 2016, 0.32).
narrative_ontology:measurement(uncl_tr_t2026, unclos_maritime_sovereignty__hybrid_effective_control_reading, theater_ratio, 2026, 0.35).

% Extraction over time
narrative_ontology:measurement(uncl_be_t1982, unclos_maritime_sovereignty__hybrid_effective_control_reading, base_extractiveness, 1982, 0.35).
narrative_ontology:measurement(uncl_be_t1994, unclos_maritime_sovereignty__hybrid_effective_control_reading, base_extractiveness, 1994, 0.4).
narrative_ontology:measurement(uncl_be_t2001, unclos_maritime_sovereignty__hybrid_effective_control_reading, base_extractiveness, 2001, 0.44).
narrative_ontology:measurement(uncl_be_t2010, unclos_maritime_sovereignty__hybrid_effective_control_reading, base_extractiveness, 2010, 0.47).
narrative_ontology:measurement(uncl_be_t2016, unclos_maritime_sovereignty__hybrid_effective_control_reading, base_extractiveness, 2016, 0.5).
narrative_ontology:measurement(uncl_be_t2026, unclos_maritime_sovereignty__hybrid_effective_control_reading, base_extractiveness, 2026, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(uncl_su_t1982, unclos_maritime_sovereignty__hybrid_effective_control_reading, suppression_requirement, 1982, 0.4).
narrative_ontology:measurement(uncl_su_t1994, unclos_maritime_sovereignty__hybrid_effective_control_reading, suppression_requirement, 1994, 0.48).
narrative_ontology:measurement(uncl_su_t2001, unclos_maritime_sovereignty__hybrid_effective_control_reading, suppression_requirement, 2001, 0.55).
narrative_ontology:measurement(uncl_su_t2010, unclos_maritime_sovereignty__hybrid_effective_control_reading, suppression_requirement, 2010, 0.62).
narrative_ontology:measurement(uncl_su_t2016, unclos_maritime_sovereignty__hybrid_effective_control_reading, suppression_requirement, 2016, 0.65).
narrative_ontology:measurement(uncl_su_t2026, unclos_maritime_sovereignty__hybrid_effective_control_reading, suppression_requirement, 2026, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(unclos_maritime_sovereignty__hybrid_effective_control_reading, resource_allocation).
narrative_ontology:affects_constraint(unclos_maritime_sovereignty__hybrid_effective_control_reading, strict_geographic_reading).
narrative_ontology:affects_constraint(unclos_maritime_sovereignty__hybrid_effective_control_reading, expansive_construction_reading).

% DUAL FORMULATION NOTE:
% The maritime sovereignty kernel decomposes into three structurally distinct readings rather than one constraint with a 'how much weight does duration of control get' parameter. The strict reading sets extractiveness near the coordination floor (safety zones only, no maturation). The expansive reading sets it high (construction and occupation alone generate de facto sovereignty). This hybrid reading sits between, with intermediate extractiveness that depends entirely on the maturation clause. Same kernel text, three constraints, linked here.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
