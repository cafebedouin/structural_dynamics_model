% ============================================================================
% CONSTRAINT STORY: secession_legitimacy_boundary__constitutional_impossibility_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_secession_legitimacy_boundary__constitutional_impossibility_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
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
 *   constraint_id: secession_legitimacy_boundary__constitutional_impossibility_reading
 *   human_readable: Constitutional Prohibition on Unilateral Secession
 *   domain: political_economy/federalism/resource_politics
 *
 * SUMMARY:
 *   A constitutional order forbids a subunit from leaving the union on its
 *   own authority and permits territorial change only through the amendment
 *   process, which requires the agreement of the remainder. This story
 *   instantiates the constitutional-impossibility reading of the
 *   secession-legitimacy kernel: the constitutional text and the amendment
 *   procedure are treated as the exclusive source of legitimate territorial
 *   change, so separatist claims are categorically illegitimate and the claim
 *   that the federal order extracts from a region is asserted to be invalid
 *   because a lawful constitution creates no victims. The metrics are
 *   authored independently of that assertion. The arrangement does coordinate
 *   a real union - one market, currency, defense, fiscal transfers, and an
 *   exit procedure - and it also concentrates the exit decision in the hands
 *   of the parties who benefit from the status quo, so the story is claimed
 *   as a tangled rope and carries a real victim set. The gap between the
 *   reading's no-victim assertion and the authored victim structure is the
 *   measurement this entry records, not an error to reconcile.
 *
 * KEY AGENTS:
 *   - federal_government: agenda setter (institutional/arbitrage) - administers the prohibition and controls federal spending and resource approvals
 *   - apex_constitutional_court: agenda setter (institutional/arbitrage) - adjudicates the boundary between legal and political legitimacy
 *   - remainder_majority_voters: primary beneficiary (organized/mobile) - holds the amendment veto and keeps the union's market and fiscal base
 *   - equalization_recipient_provinces: beneficiary (organized/constrained) - receives transfers financed partly by the producing province
 *   - national_energy_corridor_operators: beneficiary (organized/mobile) - depends on a single national regulatory space
 *   - resource_producing_province: primary payer (organized/constrained) - net contributor whose resource decisions are federally reviewed and whose exit requires the remainder's consent
 *   - secessionist_movement: payer (organized/constrained) - organizes the demand for exit that the order makes legally unavailable
 *   - internal_minority_communities: excluded (moderate/trapped) - bound by a provincial referendum they do not consent to and absent from the amendment process
 *   - comparative_constitutional_scholars: analytical observer (analytical/analytical) - compares exit structures across federations
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(secession_legitimacy_boundary__constitutional_impossibility_reading, 0.55).
domain_priors:suppression_score(secession_legitimacy_boundary__constitutional_impossibility_reading, 0.66).
domain_priors:theater_ratio(secession_legitimacy_boundary__constitutional_impossibility_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(secession_legitimacy_boundary__constitutional_impossibility_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(secession_legitimacy_boundary__constitutional_impossibility_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(secession_legitimacy_boundary__constitutional_impossibility_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(secession_legitimacy_boundary__constitutional_impossibility_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(secession_legitimacy_boundary__constitutional_impossibility_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(secession_legitimacy_boundary__constitutional_impossibility_reading, tangled_rope).
narrative_ontology:human_readable(secession_legitimacy_boundary__constitutional_impossibility_reading, "Constitutional Prohibition on Unilateral Secession").
narrative_ontology:topic_domain(secession_legitimacy_boundary__constitutional_impossibility_reading, "political_economy/federalism/resource_politics").

domain_priors:requires_active_enforcement(secession_legitimacy_boundary__constitutional_impossibility_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(secession_legitimacy_boundary__constitutional_impossibility_reading, 'b835cb89-4423-4c95-8f82-daef5d69ede5').
narrative_ontology:cs_kernel_codification('b835cb89-4423-4c95-8f82-daef5d69ede5', formalized).
narrative_ontology:cs_authority_grounding('b835cb89-4423-4c95-8f82-daef5d69ede5', lineage).
narrative_ontology:cs_interpretation_layer_present('b835cb89-4423-4c95-8f82-daef5d69ede5').
narrative_ontology:cs_reading_relation('b835cb89-4423-4c95-8f82-daef5d69ede5', secession_legitimacy_boundary__popular_sovereignty_reading, forecloses).
narrative_ontology:cs_reading_relation('b835cb89-4423-4c95-8f82-daef5d69ede5', secession_legitimacy_boundary__grievance_threshold_reading, influences).
narrative_ontology:cs_reading_relation('b835cb89-4423-4c95-8f82-daef5d69ede5', secession_legitimacy_boundary__treaty_primacy_reading, coexists_with).
narrative_ontology:cs_axiom('b835cb89-4423-4c95-8f82-daef5d69ede5', foundational, unilateral_secession_categorically_impermissible).
narrative_ontology:cs_axiom_status(unilateral_secession_categorically_impermissible, holdable).
narrative_ontology:cs_axiom_grounding('b835cb89-4423-4c95-8f82-daef5d69ede5', unilateral_secession_categorically_impermissible, conventional).
narrative_ontology:cs_axiom('b835cb89-4423-4c95-8f82-daef5d69ede5', secondary, referendum_majority_confers_no_exit_authority).
narrative_ontology:cs_axiom_status(referendum_majority_confers_no_exit_authority, holdable).
narrative_ontology:cs_axiom_grounding('b835cb89-4423-4c95-8f82-daef5d69ede5', referendum_majority_confers_no_exit_authority, deontological).
narrative_ontology:cs_reference_frame('b835cb89-4423-4c95-8f82-daef5d69ede5', constitutional_amendment_as_exclusive_exit_route).
narrative_ontology:cs_drift_state('b835cb89-4423-4c95-8f82-daef5d69ede5', contemporary_negotiated_exit_jurisprudence, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('b835cb89-4423-4c95-8f82-daef5d69ede5', '').
narrative_ontology:cs_kernel_id(secession_legitimacy_boundary__constitutional_impossibility_reading, secession_legitimacy_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(secession_legitimacy_boundary__constitutional_impossibility_reading, remainder_majority_voters).
narrative_ontology:constraint_beneficiary(secession_legitimacy_boundary__constitutional_impossibility_reading, equalization_recipient_provinces).
narrative_ontology:constraint_beneficiary(secession_legitimacy_boundary__constitutional_impossibility_reading, national_energy_corridor_operators).
narrative_ontology:constraint_victim(secession_legitimacy_boundary__constitutional_impossibility_reading, resource_producing_province).
narrative_ontology:constraint_victim(secession_legitimacy_boundary__constitutional_impossibility_reading, secessionist_movement).
narrative_ontology:constraint_vindicates(secession_legitimacy_boundary__constitutional_impossibility_reading, constitutional_supremacy_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the constitutional order, defends it before the courts, and controls the federal spending and resource-approval powers that the prohibition shelters. It cannot lose by the prohibition's maintenance and can adjust its own interpretation through litigation strategy without ever leaving the arrangement.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__constitutional_impossibility_reading, federal_government, agenda_setter,
    institutional, generational, arbitrage, national).

% Adjudicates whether a provincial exit attempt is constitutional and, under a negotiated-exit framework, what counts as a clear question and a clear majority. Its rulings define the boundary between political and legal legitimacy, and no higher domestic body reviews it.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__constitutional_impossibility_reading, apex_constitutional_court, agenda_setter,
    institutional, generational, arbitrage, national).

% Constitute the majority whose representatives can block an amendment and whose preferences the exit gate protects. They keep the union's market, currency, and transfer base intact without ever having to negotiate with a departing unit; individual members can move anywhere in the union.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__constitutional_impossibility_reading, remainder_majority_voters, beneficiary,
    organized, generational, mobile, national).

% Receive fiscal transfers financed in part by net-contributing regions. A successful exit by a contributor would shrink the transfer pool; the prohibition protects their stream without their having to administer it.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__constitutional_impossibility_reading, equalization_recipient_provinces, beneficiary,
    organized, biographical, constrained, national).

% Operate interprovincial energy infrastructure under a single national regulator. A seceding province would become a foreign jurisdiction controlling the corridor; they gain from the territorial status quo and can relocate capital if it changes.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__constitutional_impossibility_reading, national_energy_corridor_operators, beneficiary,
    organized, biographical, mobile, national).

% Contributes more in federal transfers and resource revenue than it receives in many years, yet its resource projects remain subject to federal approval and its exit requires the remainder's consent. It can pursue negotiation, litigation, and referendum politics; it cannot leave.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__constitutional_impossibility_reading, resource_producing_province, payer,
    organized, generational, constrained, regional).

% Organizes around the claim that the province's political community is a nation whose consent is the source of legitimacy. It bears the prohibition directly: its central demand is legally unavailable, and its campaigns must be reframed as negotiation requests that the remainder may refuse.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__constitutional_impossibility_reading, secessionist_movement, payer,
    organized, generational, constrained, regional).

% Live within the would-be seceding province and would be bound by its referendum outcome without having consented. They have standing in neither the provincial referendum's unit definition nor the federal amendment process; their objections travel through litigation that the constitutional boundary rarely reaches.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__constitutional_impossibility_reading, internal_minority_communities, excluded,
    moderate, generational, trapped, regional).

% Study how federations structure exit and compare the amendment route against negotiated political exits elsewhere. They neither collect from nor pay for the arrangement; their analyses circulate into the court's reasoning and into the movements' justifications.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__constitutional_impossibility_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(secession_legitimacy_boundary__constitutional_impossibility_reading, remainder_majority_voters).
narrative_ontology:fixing_cost_class(secession_legitimacy_boundary__constitutional_impossibility_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single economic and political union across distinct regional communities: one currency, one internal market, interprovincial movement and trade, pooled defense and external representation, redistributive fiscal transfers, and a defined legal procedure for changing the constitutional order. It also prevents strategic and opportunistic exit by subunits that would otherwise hold up the remainder.
% TRANSFER_FUNCTION: Moves money and authority: federal transfers and resource revenue flow from net-contributing regions toward the center and toward equalization-receiving provinces, while authority over resource regulation, territorial questions, and the exit threshold flows from the producing province to federal institutions and to the remainder's amendment majority.
% ABSENT_VOICES: Internal minorities within the would-be seceding province (regional, linguistic, and national communities) have no seat at either table: a province-wide referendum defines them into the departing unit and the federal amendment process does not consult them separately. Also submerged: residents of the province who oppose secession, whose votes disappear inside a provincial majority.
% DISAPPEARANCE_RATIONALE: If the prohibition and its enforcement vanished overnight, producing regions would exit or credibly threaten to, the currency and internal market would fragment into negotiation, fiscal transfers would collapse, energy corridors would become international transit disputes, and every subunit would gain a strategic exit option. The union would reorganize as a treaty arrangement among successor units.
% FOUNDING_PROBLEM: How to hold together distinct regional political communities across a large territory without conceding that any one of them may dissolve the union at will: the risk that a compact among constituent units is revocable by any party, collapsing into fragmentation, debt repudiation, and internal border conflict. It was the problem of the post-independence confederation and of the secession crisis.
% FOUNDING_PROBLEM_CORROBORATION: Comparative constitutional scholarship and the constitutional court's own jurisprudence attest that the dissolution-risk problem is real. The secessionist movement attests a different founding problem (inter-community injustice and resource expropriation) and argues the original problem is dead. The federal government's account is self-serving and is not counted as corroboration.
narrative_ontology:disappearance_verdict(secession_legitimacy_boundary__constitutional_impossibility_reading, world_rearranges).
narrative_ontology:founding_problem_status(secession_legitimacy_boundary__constitutional_impossibility_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(secession_legitimacy_boundary__constitutional_impossibility_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(secession_legitimacy_boundary__constitutional_impossibility_reading, 'none', 1).
narrative_ontology:epsilon_provenance(secession_legitimacy_boundary__constitutional_impossibility_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(secession_legitimacy_boundary__constitutional_impossibility_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(secession_legitimacy_boundary__constitutional_impossibility_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(secession_legitimacy_boundary__constitutional_impossibility_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.55) because the arrangement delivers genuine public goods and does contain an exit procedure, while the producing province's net fiscal contribution and its limited authority over its own resource base are real transfers. Suppression is higher (0.66) because the operative fact is foreclosure of the unilateral alternative: a declaration of independence is not recognized, and negotiated exit requires the consent of the party that benefits from refusing. Theater (0.38) is moderate and rising: the amendment route is the legitimate procedure and is almost never consummated, so an increasing share of negotiated-exit discourse performs legitimacy rather than delivering exit. Accessibility collapse (0.55) and resistance (0.45) are moderate: secessionist politics remains legal and active, but the object of the movement is unavailable. The series run on one shared grid (1869, 1945, 1982, 1995, 1998, 2025). Extraction falls from the post-war coercive baseline as judicial and negotiated frameworks replace force, then ticks up at the end as resource-corridor conflicts revive the producing province's experience of being overridden. Theater rises monotonically as negotiation becomes the official story while exit remains unattained.
 *
 * PERSPECTIVAL GAP:
 *   The seats do not disagree about the clause; they disagree about whether the door it describes is a door. From the remainder's seat the clause is continuity insurance. From the producing province's seat it is a locked door whose key is held by the other side. From the court's seat it is a boundary to interpret. From the movement's seat it is the illegitimacy it exists to contest. The engine computes per-seat types from the authored power and exit data: payer seats with constrained exits carry high directionality toward the constraint, remainder beneficiaries carry low directionality, and the institutional seats sit near the middle because they administer the boundary without bearing its costs.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the remainder majority (keeps the union, holds the amendment veto), equalization recipients (fiscal flow), and energy corridor operators (single regulatory space). Victims: the resource-producing province (net contributor, federally reviewed resources, no exit) and the secessionist movement (its central demand is legally unavailable). Exit options modulate the values: the province and the movement are constrained rather than trapped because they can negotiate, litigate, and hold referendums; internal minorities are trapped in both directions and excluded from the conversation; the federal government and the court have arbitrage exits because they can reinterpret the boundary without leaving.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the amendment route is a live function or a vestige. If no subunit can realistically obtain the remainder's consent, negotiated exit is theater maintained for legitimacy while the operative function is the prohibition itself, and the rising theater ratio measures that drift. Tangled rope is the honest classification because both halves are real: the union delivers genuine coordination, which a snare classification would deny, and the exit gate is controlled by the beneficiaries, which a rope classification would deny. The receipt surface records the asymmetry: gains from blocking exit accrue to the remainder majority, and the cost of fixing the arrangement is prohibitive for the party that wants it fixed, because the fix requires the consent of the party that benefits from refusing.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus,
    'Where is the disagreement between the readings of the secession_legitimacy_boundary kernel actually located?',
    'Compare this constraint against its sibling readings (popular sovereignty, grievance threshold, treaty primacy). No empirical measurement can resolve it, because the disagreement concerns the source of legitimating authority rather than a fact about the arrangement.',
    'If the popular-sovereignty reading is correct, this reading''s legitimate-authority framing inverts: the same arrangement becomes an extractive gate with the provincial electorate as the victim set and the remainder as beneficiary.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'This constraint is one reading of kernel secession_legitimacy_boundary; sibling readings locate legitimating authority in a provincial referendum majority, in a structural-injustice threshold, or in treaty-holder consent, so the disputed structural element is the locus of authority over territorial change.').

omega_variable(
    sibling_structural_delta,
    'What structural features would a sibling reading of the same kernel change?',
    'Generate the sibling readings and diff their base properties, stakeholder roles, and directionality.',
    'The victim set, the directionality of the provincial seat, the axioms, and the claimed type all shift: under the treaty-primacy reading treaty holders join the victim set and the consent requirements change; under the grievance reading the victim set becomes conditional on a demonstrated injustice threshold.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_structural_delta, conceptual, 'Sibling readings reallocate the beneficiary and victim structure rather than changing the underlying arrangement.').

omega_variable(
    amendment_route_availability,
    'Is the constitutional amendment route a live exit or a formal one?',
    'Count successful territorial amendments and negotiated exits across comparable federations and compare them against the stated threshold.',
    'If the route is formal only, the arrangement is more extractive than the reading''s account allows and suppression should rise; if it is live, the coordination function is genuine and extraction is bounded.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(amendment_route_availability, empirical, 'Whether negotiated exit is a functioning procedure or a legitimating performance.').

omega_variable(
    victim_set_validity,
    'Is the seceding unit''s extraction claim valid, or does it misread a net-fiscal position that also buys public goods?',
    'Net fiscal balance accounting for the unit plus an assessment of resource authority. The normative half - whether binding by a legitimate constitution counts as extraction - is not resolvable by data.',
    'If the claim is valid, the constraint moves toward a snare classification with a real victim set; if invalid, toward rope. This reading asserts invalidity, which is an assertion, not a measurement.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_validity, empirical, 'Whether the producing province is a genuine victim or a beneficiary that misreads its position.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(secession_legitimacy_boundary__constitutional_impossibility_reading, 1869, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sece_tr_t1869, secession_legitimacy_boundary__constitutional_impossibility_reading, theater_ratio, 1869, 0.16).
narrative_ontology:measurement(sece_tr_t1945, secession_legitimacy_boundary__constitutional_impossibility_reading, theater_ratio, 1945, 0.22).
narrative_ontology:measurement(sece_tr_t1982, secession_legitimacy_boundary__constitutional_impossibility_reading, theater_ratio, 1982, 0.27).
narrative_ontology:measurement(sece_tr_t1995, secession_legitimacy_boundary__constitutional_impossibility_reading, theater_ratio, 1995, 0.32).
narrative_ontology:measurement(sece_tr_t1998, secession_legitimacy_boundary__constitutional_impossibility_reading, theater_ratio, 1998, 0.35).
narrative_ontology:measurement(sece_tr_t2025, secession_legitimacy_boundary__constitutional_impossibility_reading, theater_ratio, 2025, 0.38).

% Extraction over time
narrative_ontology:measurement(sece_be_t1869, secession_legitimacy_boundary__constitutional_impossibility_reading, base_extractiveness, 1869, 0.72).
narrative_ontology:measurement(sece_be_t1945, secession_legitimacy_boundary__constitutional_impossibility_reading, base_extractiveness, 1945, 0.62).
narrative_ontology:measurement(sece_be_t1982, secession_legitimacy_boundary__constitutional_impossibility_reading, base_extractiveness, 1982, 0.6).
narrative_ontology:measurement(sece_be_t1995, secession_legitimacy_boundary__constitutional_impossibility_reading, base_extractiveness, 1995, 0.57).
narrative_ontology:measurement(sece_be_t1998, secession_legitimacy_boundary__constitutional_impossibility_reading, base_extractiveness, 1998, 0.52).
narrative_ontology:measurement(sece_be_t2025, secession_legitimacy_boundary__constitutional_impossibility_reading, base_extractiveness, 2025, 0.55).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(secession_legitimacy_boundary__constitutional_impossibility_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(secession_legitimacy_boundary__constitutional_impossibility_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(secession_legitimacy_boundary__constitutional_impossibility_reading, secession_legitimacy_boundary__popular_sovereignty_reading).
narrative_ontology:affects_constraint(secession_legitimacy_boundary__constitutional_impossibility_reading, secession_legitimacy_boundary__grievance_threshold_reading).
narrative_ontology:affects_constraint(secession_legitimacy_boundary__constitutional_impossibility_reading, secession_legitimacy_boundary__treaty_primacy_reading).

% DUAL FORMULATION NOTE:
% The secession_legitimacy_boundary kernel is decomposed into four readings of one standing arrangement. Each reading is a separate epsilon-invariant constraint: they share the referent (the constitutional order that governs territorial change) but differ in the locus of legitimating authority, and therefore in beneficiary and victim structure, directionality, and classification. This reading is the constitutional-positivist member of the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
