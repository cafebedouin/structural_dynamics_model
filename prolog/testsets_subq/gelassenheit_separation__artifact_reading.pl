% ============================================================================
% CONSTRAINT STORY: gelassenheit_separation__artifact_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gelassenheit_separation__artifact_reading, []).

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
 *   constraint_id: gelassenheit_separation__artifact_reading
 *   human_readable: Artifact-Criterion Separation (visible resemblance governs technology)
 *   domain: religious/technology-governance
 *
 * SUMMARY:
 *   A Plain-people district enforces the Ordnung's artifact criterion: a
 *   technology is judged by whether it resembles a worldly artifact, not by
 *   what it does or how it affects the community. An off-grid solar array, a
 *   battery bank, a computer-controlled sewing machine, or a synthetic fabric
 *   is refused on sight, even when it entangles the household in no outside
 *   system and would keep a farm viable. Separation is legible nonconformity:
 *   the marker is the point, and the marker is held in place by the
 *   ministry's rulings and by the shunning relation. This story is one
 *   reading of the gelassenheit_separation kernel (see kernel_context). It is
 *   CLAIMED as a tangled rope with high extractiveness and very high
 *   suppression; claim and metrics are authored independently and the engine
 *   decides the per-seat types.
 *
 * KEY AGENTS:
 *   - ordained_ministry: agenda setter (institutional/constrained) - rules on each artifact and administers the Ordnung
 *   - established_landholding_households: beneficiary (moderate/constrained) - standing stabilized by the boundary, costs absorbed at low marginal rate
 *   - baptized_congregation_members: primary payer (moderate/identity_locked) - bears the marker regime, receives mutual aid
 *   - young_unbaptized_members: payer (powerless/constrained) - no vote in the Ordnung, formed by it
 *   - technology_dependent_operators: payer (moderate/constrained) - competes in outside markets without modern tools
 *   - disfellowshipped_members: payer and enforcement edge (powerless/identity_locked) - lives under shunning
 *   - english_neighbors_and_employers: beneficiary (organized/mobile) - gets reliable labor and the tourism product
 *   - energy_and_material_vendors: excluded (organized/mobile) - refused without standing
 *   - scholars_and_observers: observer (analytical/analytical) - documents without bearing costs
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gelassenheit_separation__artifact_reading, 0.6).
domain_priors:suppression_score(gelassenheit_separation__artifact_reading, 0.82).
domain_priors:theater_ratio(gelassenheit_separation__artifact_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gelassenheit_separation__artifact_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(gelassenheit_separation__artifact_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(gelassenheit_separation__artifact_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gelassenheit_separation__artifact_reading, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(gelassenheit_separation__artifact_reading, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gelassenheit_separation__artifact_reading, tangled_rope).
narrative_ontology:human_readable(gelassenheit_separation__artifact_reading, "Artifact-Criterion Separation (visible resemblance governs technology)").
narrative_ontology:topic_domain(gelassenheit_separation__artifact_reading, "religious/technology-governance").

domain_priors:requires_active_enforcement(gelassenheit_separation__artifact_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gelassenheit_separation__artifact_reading, '28a17cbc-f573-4bc9-9ca3-765630b196e5').
narrative_ontology:cs_kernel_codification('28a17cbc-f573-4bc9-9ca3-765630b196e5', formalized).
narrative_ontology:cs_authority_grounding('28a17cbc-f573-4bc9-9ca3-765630b196e5', lineage).
narrative_ontology:cs_interpretation_layer_present('28a17cbc-f573-4bc9-9ca3-765630b196e5').
narrative_ontology:cs_reading_relation('28a17cbc-f573-4bc9-9ca3-765630b196e5', gelassenheit_separation__principle_reading, coexists_with).
narrative_ontology:cs_reading_relation('28a17cbc-f573-4bc9-9ca3-765630b196e5', gelassenheit_separation__consequence_reading, influences).
narrative_ontology:cs_axiom('28a17cbc-f573-4bc9-9ca3-765630b196e5', foundational, worldly_resemblance_is_harmful_regardless_of_function).
narrative_ontology:cs_axiom_status(worldly_resemblance_is_harmful_regardless_of_function, holdable).
narrative_ontology:cs_axiom_grounding('28a17cbc-f573-4bc9-9ca3-765630b196e5', worldly_resemblance_is_harmful_regardless_of_function, theological).
narrative_ontology:cs_axiom('28a17cbc-f573-4bc9-9ca3-765630b196e5', secondary, visible_conformity_is_the_primary_test_of_obedience).
narrative_ontology:cs_axiom_status(visible_conformity_is_the_primary_test_of_obedience, holdable).
narrative_ontology:cs_axiom_grounding('28a17cbc-f573-4bc9-9ca3-765630b196e5', visible_conformity_is_the_primary_test_of_obedience, conventional).
narrative_ontology:cs_reference_frame('28a17cbc-f573-4bc9-9ca3-765630b196e5', visible_nonconformity_boundary).
narrative_ontology:cs_drift_state('28a17cbc-f573-4bc9-9ca3-765630b196e5', off_grid_technology_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('28a17cbc-f573-4bc9-9ca3-765630b196e5', '').
narrative_ontology:cs_kernel_id(gelassenheit_separation__artifact_reading, gelassenheit_separation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gelassenheit_separation__artifact_reading, ordained_ministry).
narrative_ontology:constraint_beneficiary(gelassenheit_separation__artifact_reading, established_landholding_households).
narrative_ontology:constraint_beneficiary(gelassenheit_separation__artifact_reading, english_neighbors_and_employers).
narrative_ontology:constraint_victim(gelassenheit_separation__artifact_reading, baptized_congregation_members).
narrative_ontology:constraint_victim(gelassenheit_separation__artifact_reading, young_unbaptized_members).
narrative_ontology:constraint_victim(gelassenheit_separation__artifact_reading, technology_dependent_operators).
narrative_ontology:constraint_victim(gelassenheit_separation__artifact_reading, disfellowshipped_members).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(gelassenheit_separation__artifact_reading, baptized_congregation_members).
narrative_ontology:constraint_victim(gelassenheit_separation__artifact_reading, established_landholding_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Bishop, ministers, and deacons of the district, chosen by lot from the baptized membership, interpret and apply the Ordnung and rule on each new device or material a household asks about. They live under the rules they administer - the ministry is unpaid and farms or works alongside the congregation - but they hold the interpretive pen: every novel artifact becomes a case only they can decide. Resigning the office is possible; leaving the community is not cheap. Their standing depends on the congregation continuing to accept their rulings.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__artifact_reading, ordained_ministry, agenda_setter,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(gelassenheit_separation__artifact_reading, ordained_ministry, beneficiary).

% Multigenerational households with land and standing in the district. They absorb the marker rules at low marginal cost because they already live plainly, and their position is stabilized when neighboring competitors cannot adopt labor-saving equipment. They also carry costs: farm viability depends on machinery they may not buy, and the retention of their children depends on the boundary holding.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__artifact_reading, established_landholding_households, beneficiary,
    moderate, generational, constrained, local).
narrative_ontology:stakeholder_secondary_role(gelassenheit_separation__artifact_reading, established_landholding_households, payer).

% Baptized adults in the district. They receive real goods from the community - mutual aid in illness and disaster, elder care, shared schooling, dispute resolution, an economic insurance no commercial policy provides - and they pay for them with compliance: no technology that reads as worldly, off-grid or not, no higher education, no social security participation, dress and housing markers. Exit is legally free but costs family, farm, and standing; baptism is a vow, and leaving enters the shunning relation.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__artifact_reading, baptized_congregation_members, payer,
    moderate, biographical, identity_locked, local).
narrative_ontology:stakeholder_secondary_role(gelassenheit_separation__artifact_reading, baptized_congregation_members, beneficiary).

% Children and unbaptized adolescents, including those in the period when some districts allow considerable latitude. They have no vote in the Ordnung, are schooled into the marker regime, and choose baptism or departure as young adults; departure severs family ties. Their labor is part of the household economy the marker rules govern.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__artifact_reading, young_unbaptized_members, payer,
    powerless, biographical, constrained, local).

% Tradespeople, shop owners, and farm operators who compete in markets outside the district. Their customers use modern equipment and expect modern fabrication and communication; they work with horse-drawn power, hand tools, and no internet while competing on price. This is the seat where the artifact criterion costs the most marginal income and the seat with the clearest motive to argue for a functional test.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__artifact_reading, technology_dependent_operators, payer,
    moderate, biographical, constrained, regional).

% Members who left or were excommunicated and now live under the shunning relation: parents, siblings, spouse, or children may not eat with them or share household goods. They keep the language, the skills, and the family they cannot fully access. Their situation is the enforcement edge that makes every other seat's exit real.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__artifact_reading, disfellowshipped_members, payer,
    powerless, biographical, identity_locked, local).

% Non-member neighbors, employers, and the tourism economy around the settlement. They get reliable labor that works without modern equipment and a visible plain-people product that draws visitors and supports local commerce. They do not administer the rules, and they would lose the product if the markers loosened.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__artifact_reading, english_neighbors_and_employers, beneficiary,
    organized, biographical, mobile, regional).

% Off-grid solar, battery, and textile suppliers who would sell to these households. They are not in the Ordnung conversation: their products are refused on sight, and they have no standing to argue that an off-grid array entangles the household in nothing. They would say the criterion is applied to their product's appearance rather than its use.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__artifact_reading, energy_and_material_vendors, excluded,
    organized, biographical, mobile, national).

% Ethnographers, historians, and journalists who study the settlement. They document retention, mutual-aid provision, and the marker regime's change over time, but they hold no seat in the Ordnung and bear none of its costs.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__artifact_reading, scholars_and_observers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gelassenheit_separation__artifact_reading, diffuse).
narrative_ontology:fixing_cost_class(gelassenheit_separation__artifact_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Makes membership legible without a state: a shared visible standard tells households what conformity requires without negotiation, marks who is inside the mutual-aid and discipline system, and solves a commitment problem - visible plainness is costly to fake, so it certifies who may be trusted with the community's pooled care.
% TRANSFER_FUNCTION: Moves labor, forgone income, and personal latitude from baptized members, young members, and operators to the district's shared boundary and the ministry's interpretive authority; also moves a visible plain product and reliable labor to the surrounding non-member economy.
% ABSENT_VOICES: Energy and material vendors would argue for a functional test and have no standing. Unbaptized youth have no vote until baptism. Disfellowshipped members are literally outside the conversation, under shunning. Where they are: the vendors outside the district's deliberation, the youth inside the household but without a seat, the ex-members beyond the shunning line.
% DISAPPEARANCE_RATIONALE: If the artifact criterion vanished overnight, the visible boundary would erode within a generation: households would adopt labor-saving equipment, the mutual-aid pool would reorganize toward commercial insurance, the ministry would have no rulings to make and its authority no object, the shunning edge would lose its justification, and the surrounding tourism and labor economy would lose the product it depends on. The people would remain; the arrangement would not.
% FOUNDING_PROBLEM: How to sustain a believers' church without a state. Anabaptist congregations needed a standard that identified members, enforced discipline, and made a mutual-aid community credible without police or courts, in a society that would not tolerate their nonconformity.
% FOUNDING_PROBLEM_CORROBORATION: The ordained ministry attests the problem as live, citing worldly pressure, and speaks from inside the beneficiary set. Outside corroboration is mixed: historians of Anabaptism document the persecution-era origin and the boundary function, sociologists document retention and mutual-aid provision, and disfellowshipped members attest that what the regime now serves is social control rather than survival. No one outside the benefiting parties attests that the original problem persists in its original form.
narrative_ontology:disappearance_verdict(gelassenheit_separation__artifact_reading, world_rearranges).
narrative_ontology:founding_problem_status(gelassenheit_separation__artifact_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gelassenheit_separation__artifact_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gelassenheit_separation__artifact_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gelassenheit_separation__artifact_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gelassenheit_separation__artifact_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gelassenheit_separation__artifact_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gelassenheit_separation__artifact_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.60: members forgo higher education, social security participation, business technology, and personal latitude, and receive real goods in return, so the net is substantial but not maximal. Suppression is 0.82: exit is legally free yet costs family, land, and standing, and Gelassenheit internalizes the standard so that many members experience the rule as their own will rather than as force. Theater is 0.42: as the marker criterion is pressed onto newer devices, maintenance shifts toward managing appearance - a panel screened behind a barn, a generator tolerated in a shed while a solar array is refused - so a growing share of enforcement defends how things look rather than what the community does. Accessibility collapse is 0.70 (alternatives are known and visible but socially closed) and resistance is 0.38 (real but muted by internalization and by the cost of voicing it). The three measurement series share one six-point grid so every metric is authored at every examined time point; all three rise across the interval as the criterion is applied to more technologies. gain_flow is authored as diffuse because the compliance extracted is reinvested in a boundary and mutual-aid system that returns to the whole community, and no single seat demonstrably captures it - the ministry gains authority but not material receipts. fixing_cost is prohibitive because any would-be reformer, member or minister, pays in family and standing far more than the reform is worth.
 *
 * PERSPECTIVAL GAP:
 *   From the ministry seat the arrangement is custodial: they are protecting the flock, and they live under the same rules they apply. From the baptized member seat the same rules are both the price of belonging and the source of genuine care. From the operator seat the criterion is a direct tax on income. From the disfellowshipped seat the shunning edge reveals the arrangement as coercive rather than consensual. From the vendor seat the criterion is arbitrary. The engine computes these seat types from the structural data; the divergence between them is the measurement this story exists to take.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit toward the beneficiary end: the ordained ministry collects interpretive authority, landholding households collect stability, and the surrounding non-member economy collects labor and tourism revenue. Victims sit toward the target end with different exit modulation: baptized members are identity_locked (a vow plus family embeddedness, nearest the full-target end), disfellowshipped members are identity_locked and powerless (living under shunning), young members are constrained (latitude before baptism but family cost after), and operators are constrained (economic pressure with a real market exit available). No directionality overrides are authored: the beneficiary and victim declarations plus the exit options already express the structural relationships, including the fact that the ministry is a constrained beneficiary rather than a pure target.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - legibility and mutual-aid credibility under persecution - is contested rather than dead: the persecution is gone, the mutual-aid function is real, and the marker regime now also serves boundary maintenance and ministry authority. The classification prevents two errors. Reading the arrangement as pure coordination (a rope) because it delivers mutual aid would hide the shunning edge and the asymmetric costs borne by the payer seats. Reading it as pure extraction (a snare) would hide the genuine goods and the fact that most members affirm the rules as their own. Status contested plus the world_rearranges verdict means no capture flag should fire: the honest answer is that the founding problem is partly dead and partly re-founded on a different object.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which element of the kernel does the artifact reading treat as the locus of separation, and where would a sibling reading locate it differently?',
    'Compare a district''s stated rationale for a technology ruling against the criteria each sibling reading would apply to the same technology (an off-grid solar array, a modern fabric).',
    'If the disagreement is located at the criterion of evaluation (resemblance vs effect vs entanglement) rather than at the goal of separation itself, the readings are epsilon-distinct constraints over a shared kernel, and this story''s high extractiveness is reading-indexed rather than kernel-indexed.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Locus of the kernel disagreement for the artifact reading.').

omega_variable(
    sibling_reading_structural_delta,
    'What would change structurally under the principle or consequence reading of the same kernel?',
    'Author the sibling constraints with the same party set and re-derive, comparing victim sets and extractiveness.',
    'Under the principle reading an off-grid solar array is permissible and the victim set narrows to members tied into outside supply chains; under the consequence reading technology is judged by its effect on visiting and mutual aid, so the marker victims largely disappear and extractiveness falls substantially. This reading''s high epsilon is one reading''s value, not the kernel''s.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural delta between sibling readings of gelassenheit_separation.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the measured suppression structural or internalized?',
    'Post-exit suppression trajectory: follow members who leave or are shunned and observe whether the constraint''s grip persists after the community''s enforcement mechanism is removed.',
    'If internalized - Gelassenheit as surrendered self-will - then effective suppression is higher than the structural measure suggests and more seats should read identity_locked rather than constrained.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs internalized suppression in the Ordnung.').

omega_variable(
    marker_coordination_vs_authority_extraction,
    'Are the visible markers coordination (a legible boundary supporting mutual aid and dispute resolution) or extraction (the maintenance of ministry authority)?',
    'Compare districts where markers are enforced strictly with districts where they are relaxed, measuring mutual-aid provisioning, retention, and ministry authority across the comparison.',
    'If coordination dominates, the constraint is a tangled rope with a real function; if extraction dominates, the payer seats classify as a snare and gain_flow should name the ministry rather than diffuse.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(marker_coordination_vs_authority_extraction, conceptual, 'Coordination vs extraction in the marker regime.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gelassenheit_separation__artifact_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gela_tr_t0, gelassenheit_separation__artifact_reading, theater_ratio, 0, 0.26).
narrative_ontology:measurement(gela_tr_t6, gelassenheit_separation__artifact_reading, theater_ratio, 6, 0.29).
narrative_ontology:measurement(gela_tr_t12, gelassenheit_separation__artifact_reading, theater_ratio, 12, 0.32).
narrative_ontology:measurement(gela_tr_t18, gelassenheit_separation__artifact_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(gela_tr_t24, gelassenheit_separation__artifact_reading, theater_ratio, 24, 0.39).
narrative_ontology:measurement(gela_tr_t30, gelassenheit_separation__artifact_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(gela_be_t0, gelassenheit_separation__artifact_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(gela_be_t6, gelassenheit_separation__artifact_reading, base_extractiveness, 6, 0.51).
narrative_ontology:measurement(gela_be_t12, gelassenheit_separation__artifact_reading, base_extractiveness, 12, 0.54).
narrative_ontology:measurement(gela_be_t18, gelassenheit_separation__artifact_reading, base_extractiveness, 18, 0.56).
narrative_ontology:measurement(gela_be_t24, gelassenheit_separation__artifact_reading, base_extractiveness, 24, 0.58).
narrative_ontology:measurement(gela_be_t30, gelassenheit_separation__artifact_reading, base_extractiveness, 30, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(gela_su_t0, gelassenheit_separation__artifact_reading, suppression_requirement, 0, 0.64).
narrative_ontology:measurement(gela_su_t6, gelassenheit_separation__artifact_reading, suppression_requirement, 6, 0.68).
narrative_ontology:measurement(gela_su_t12, gelassenheit_separation__artifact_reading, suppression_requirement, 12, 0.72).
narrative_ontology:measurement(gela_su_t18, gelassenheit_separation__artifact_reading, suppression_requirement, 18, 0.76).
narrative_ontology:measurement(gela_su_t24, gelassenheit_separation__artifact_reading, suppression_requirement, 24, 0.79).
narrative_ontology:measurement(gela_su_t30, gelassenheit_separation__artifact_reading, suppression_requirement, 30, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gelassenheit_separation__artifact_reading, identity_coordination).
narrative_ontology:affects_constraint(gelassenheit_separation__artifact_reading, gelassenheit_separation__principle_reading).
narrative_ontology:affects_constraint(gelassenheit_separation__artifact_reading, gelassenheit_separation__consequence_reading).

% DUAL FORMULATION NOTE:
% One kernel, three readings: the artifact reading (this one) judges technology by resemblance, the principle reading by structural entanglement, the consequence reading by effect on community practice. They are epsilon-distinct constraints over one shared commitment. The artifact reading is the most established of the three, and its enforcement shapes the legitimacy conditions under which the other two can be voiced - which is why it is authored as upstream.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
