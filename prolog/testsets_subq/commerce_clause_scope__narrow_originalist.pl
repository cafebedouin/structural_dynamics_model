% ============================================================================
% CONSTRAINT STORY: commerce_clause_scope__narrow_originalist
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-14
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_commerce_clause_scope__narrow_originalist, []).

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
 *   constraint_id: commerce_clause_scope__narrow_originalist
 *   human_readable: Commerce Clause Scope - Narrow Originalist Reading
 *   domain: legal/constitutional/federalism
 *
 * SUMMARY:
 *   Article I, Section 8, clause 3 empowers Congress to regulate commerce
 *   with foreign nations, among the several states, and with the Indian
 *   tribes. This story instantiates one reading of that kernel: narrow
 *   originalism. On this reading commerce among the states means trade and
 *   traffic crossing state lines, regulate means to make regular (facilitate)
 *   rather than to prohibit, and the federal power is exhausted by two tasks:
 *   removing barriers states impose on interstate trade and supplying uniform
 *   commercial rules where transactions need a single law. Manufacturing,
 *   agriculture, mining, and other local activity fall outside the grant
 *   regardless of aggregate economic effect, and federal labor,
 *   environmental, and civil-rights statutes that reach them lack enumerated
 *   basis. The coordination core is genuine (a national market without
 *   internal tariffs, one law of negotiable instruments). The incidence is
 *   also real: the people who need federal reach into local conduct,
 *   historically child laborers and Black Americans excluded from public
 *   accommodations, carry the cost of the limit. The claimed type and the
 *   authored metrics are independent: the claim records what the reading's
 *   structure is, the metrics record how it operates, and the engine measures
 *   the difference.
 *
 * KEY AGENTS:
 *   - congress: agenda_setter (institutional/constrained) - administers barrier removal and uniform rules; barred from other regulation under this reading
 *   - state_governments: primary beneficiary (organized/national) - retains police power over intrastate activity
 *   - intrastate_manufacturing_firms: beneficiary (moderate/mobile) - escape federal compliance burdens
 *   - interstate_shippers: beneficiary (organized/mobile) - get barrier removal and uniform commercial rules
 *   - civil_rights_claimants: primary target (powerless/constrained) - bear the cost of federal incapacity
 *   - industrial_workers: target (powerless/constrained) - lose the commerce route to national labor standards
 *   - federal_courts: boundary administrator (institutional/analytical) - set the operative width case by case
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(commerce_clause_scope__narrow_originalist, 0.38).
domain_priors:suppression_score(commerce_clause_scope__narrow_originalist, 0.3).
domain_priors:theater_ratio(commerce_clause_scope__narrow_originalist, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(commerce_clause_scope__narrow_originalist, extractiveness, 0.38).
narrative_ontology:constraint_metric(commerce_clause_scope__narrow_originalist, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(commerce_clause_scope__narrow_originalist, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(commerce_clause_scope__narrow_originalist, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(commerce_clause_scope__narrow_originalist, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(commerce_clause_scope__narrow_originalist, tangled_rope).
narrative_ontology:human_readable(commerce_clause_scope__narrow_originalist, "Commerce Clause Scope - Narrow Originalist Reading").
narrative_ontology:topic_domain(commerce_clause_scope__narrow_originalist, "legal/constitutional/federalism").

domain_priors:requires_active_enforcement(commerce_clause_scope__narrow_originalist).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(commerce_clause_scope__narrow_originalist, 'a44bf878-5705-48da-a19d-dc01af76c028').
narrative_ontology:cs_kernel_codification('a44bf878-5705-48da-a19d-dc01af76c028', fixed_text).
narrative_ontology:cs_authority_grounding('a44bf878-5705-48da-a19d-dc01af76c028', lineage).
narrative_ontology:cs_interpretation_layer_present('a44bf878-5705-48da-a19d-dc01af76c028').
narrative_ontology:cs_reading_relation('a44bf878-5705-48da-a19d-dc01af76c028', commerce_clause_scope__broad_effects_test, forecloses).
narrative_ontology:cs_reading_relation('a44bf878-5705-48da-a19d-dc01af76c028', commerce_clause_scope__intermediate_channels, influences).
narrative_ontology:cs_axiom('a44bf878-5705-48da-a19d-dc01af76c028', foundational, commerce_among_states_is_trade_crossing_borders).
narrative_ontology:cs_axiom_status(commerce_among_states_is_trade_crossing_borders, holdable).
narrative_ontology:cs_axiom_grounding('a44bf878-5705-48da-a19d-dc01af76c028', commerce_among_states_is_trade_crossing_borders, conventional).
narrative_ontology:cs_axiom('a44bf878-5705-48da-a19d-dc01af76c028', foundational, state_autonomy_over_intrastate_economy_presumed).
narrative_ontology:cs_axiom_status(state_autonomy_over_intrastate_economy_presumed, holdable).
narrative_ontology:cs_axiom_grounding('a44bf878-5705-48da-a19d-dc01af76c028', state_autonomy_over_intrastate_economy_presumed, deontological).
narrative_ontology:cs_reference_frame('a44bf878-5705-48da-a19d-dc01af76c028', enumerated_powers_dual_federalism).
narrative_ontology:cs_drift_state('a44bf878-5705-48da-a19d-dc01af76c028', post_new_deal_administrative_state, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('a44bf878-5705-48da-a19d-dc01af76c028', '').
narrative_ontology:cs_kernel_id(commerce_clause_scope__narrow_originalist, commerce_clause_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(commerce_clause_scope__narrow_originalist, state_governments).
narrative_ontology:constraint_beneficiary(commerce_clause_scope__narrow_originalist, intrastate_manufacturing_firms).
narrative_ontology:constraint_beneficiary(commerce_clause_scope__narrow_originalist, interstate_shippers).
narrative_ontology:constraint_victim(commerce_clause_scope__narrow_originalist, civil_rights_claimants).
narrative_ontology:constraint_victim(commerce_clause_scope__narrow_originalist, industrial_workers).
narrative_ontology:constraint_vindicates(commerce_clause_scope__narrow_originalist, dual_federalism).
narrative_ontology:constraint_vindicates(commerce_clause_scope__narrow_originalist, enumerated_powers_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Enacts the federal statutes at issue and administers the commerce power. Under this reading it may remove state-imposed burdens on interstate trade and supply uniform commercial rules, but it cannot reach manufacturing, agriculture, or other local activity, and it cannot use the commerce power to prohibit rather than regularize. Its agenda is bounded by a scope it does not define unilaterally; the courts police the line.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__narrow_originalist, congress, agenda_setter,
    institutional, generational, constrained, national).

% Hold the general police power over intrastate economic life: labor hours, factory conditions, family law, land use, licensing, and racial policy before other amendments are enforced against them. Each sets its own standards and competes with the others for industry and population. They cannot leave the union, but this reading protects the authority they exercise.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__narrow_originalist, state_governments, beneficiary,
    organized, generational, constrained, national).

% Mine, mill, refine, and assemble goods inside a single state. Under this reading their operations are not commerce, so federal wage, hour, and safety rules do not reach them; they answer to state law and can move plant across state lines toward whichever jurisdiction suits them. Sugar refiners, textile mills, and coal processors have historically sat in this seat.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__narrow_originalist, intrastate_manufacturing_firms, beneficiary,
    moderate, biographical, mobile, national).

% Move goods and paper across state lines. They depend on the two functions this reading permits: states may not tax or discriminate against their traffic, and one set of commercial rules (negotiability, bankruptcy, weights, currency) follows the goods wherever they land. They want the federal power that clears their path and generally do not want the federal power that regulates them.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__narrow_originalist, interstate_shippers, beneficiary,
    organized, biographical, mobile, national).

% Seek federal protection against discrimination practiced by inns, railroads, theaters, employers, and landlords inside a single state. Under this reading those practices are not commerce, so the federal government has no enumerated power to reach them unless another amendment independently supplies one. Their remedies are migration, state-level politics, or the slow construction of new constitutional authority.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__narrow_originalist, civil_rights_claimants, payer,
    powerless, biographical, constrained, national).

% Work in mines, mills, and factories at the hours and ages the state where they live chooses to tolerate. Federal child-labor and hour laws reach them only through commerce (the goods they make must move), and this reading closes that route. They can move to a state with better law, organize locally, or bear the conditions.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__narrow_originalist, industrial_workers, payer,
    powerless, biographical, constrained, national).

% Police the boundary between interstate commerce and local activity case by case: what counts as commerce, when a state burden is discriminatory, whether a uniform rule is necessary. Their interpretive choices set the operative width of the power the other seats live under, and their own doctrinal history is the record of that width changing.
narrative_ontology:constraint_stakeholder(commerce_clause_scope__narrow_originalist, federal_courts, agenda_setter,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(commerce_clause_scope__narrow_originalist, intrastate_manufacturing_firms).
narrative_ontology:fixing_cost_class(commerce_clause_scope__narrow_originalist, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a national market in the narrow sense: it removes state-erected obstacles to trade across borders (tariffs, discriminatory taxes, conflicting commercial rules) and furnishes uniform rules where a transaction needs one law to be enforceable (negotiability, bankruptcy, currency, weights and measures).
% TRANSFER_FUNCTION: Shifts regulatory authority from the federal government to the states, and with it the practical protection of people whose welfare depends on federal reach into local conduct. Where states compete for business, the transfer runs from workers and minorities toward intrastate employers and the states that host them; where the rule merely clears barriers, it runs from protectionist states to interstate shippers.
% ABSENT_VOICES: The people federal regulation would protect but who hold no seat in the argument over its scope: child laborers, Black southerners excluded from accommodations and the polls, factory workers in low-standard states. Their position is represented indirectly by federal regulators and civil-rights organizations, and structurally by nobody, since the reading's beneficiary set has no reason to speak for them.
% DISAPPEARANCE_RATIONALE: If the narrow reading vanished overnight, the enumerated commerce power would widen immediately: labor, environmental, and civil-rights statutes now resting on it would stand without the manufacturing/commerce distinction, states would lose the presumptive autonomy this reading secures, and a century of doctrine policing the state-federal line would have to be rebuilt. Both the seats that benefit and the seats that pay organize their lives around which side of that line they are on.
% FOUNDING_PROBLEM: The commercial disorder of the Confederation period: states laid duties on one another's goods, issued competing currencies, and passed discriminatory trade laws, with no common forum to settle disputes or enforce reciprocity.
% FOUNDING_PROBLEM_CORROBORATION: State governments and interstate shippers, outside the federal beneficiary set, attest that state-erected barriers and non-uniform rules still create commercial friction. Civil-rights organizations, labor economists, and federal regulatory agencies contest that this founding problem remains the operative one, arguing that the modern coordination problem is national-scale protection of workers and minorities and that the barrier problem survives mainly as a justification for limits whose costs fall elsewhere. Legal historians corroborate the original Confederation disorder.
narrative_ontology:disappearance_verdict(commerce_clause_scope__narrow_originalist, world_rearranges).
narrative_ontology:founding_problem_status(commerce_clause_scope__narrow_originalist, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(commerce_clause_scope__narrow_originalist, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(commerce_clause_scope__narrow_originalist, 'none', 1).
narrative_ontology:epsilon_provenance(commerce_clause_scope__narrow_originalist, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(commerce_clause_scope__narrow_originalist_tests).
:- end_tests(commerce_clause_scope__narrow_originalist_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Scores describe the narrow reading's operation, not its popularity. Extractiveness is moderate (0.38): most of what the arrangement does is facilitative and extraction from state sovereignty is low by design, but the limit transfers real protection away from workers and minorities who cannot exit the jurisdictional settlement. Suppression is lower (0.30): the arrangement withholds federal power rather than applying affirmative coercion, and its enforcement is judicial boundary-policing rather than policing of persons. Resistance is high (0.65): Congress, civil-rights litigants, labor advocates, and federal agencies have fought the reading continuously since 1937. Theater is 0.22: the manufacturing/commerce line required characterizing the same productive process as local or interstate depending on the point of the transaction, a formalism even its defenders concede is artificial at the edges. The suppression series tracks enforcement capacity, not static suppression: boundary-policing was most intensive in the Lochner era, collapsed after 1937, and resumed partially after Lopez. All three series share one grid (1887, 1918, 1937, 1964, 1995, 2024), tracing a U-shape. Gain flow is placed at intrastate manufacturing firms rather than at state governments: states receive authority, but the material gain lands where compliance costs are avoided. Fixing cost is prohibitive: sustained widening requires a Court majority willing to overrule Lopez and Morrison plus a supporting coalition, as 1937 itself showed.
 *
 * PERSPECTIVAL GAP:
 *   From the state-government and manufacturing seats the arrangement is self-government: their own legislatures answer for their own economies, and the federal line is a limit they can live with. From the federal-court seat it is a boundary to be administered case by case, its width set by doctrinal choices. From the civil-rights and worker seats the same line is a wall: the harm they suffer is local in form and national in incidence, and the reading leaves them no federal forum precisely because it treats the local form as dispositive. Congress experiences it as a bound on its agenda. The engine computes each seat from power and exit; the divergence is structural rather than a difference of opinion.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats that collect from the arrangement: state governments hold the protected authority, intrastate manufacturing firms avoid federal compliance costs, interstate shippers get barrier removal and uniform rules. Targets are the seats it costs: civil-rights claimants and industrial workers, both powerless with constrained exit, whose remedies are migration, local politics, or eventual constitutional change. Congress sits between: it administers the permitted functions but is itself bounded, so its directionality is nearer symmetric than the states'. Courts administer the boundary with analytical exit and neither collect nor pay.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification separates what a pure reading would fuse. Read only through its victims, the barrier-removal function disappears and the arrangement looks like pure extraction from people who never had a federal forum. Read only through its coordination function, the victims disappear into states' rights. Naming both, with active enforcement and a shared receipt seat, keeps the arrangement where its persistence makes sense: it survives because it still coordinates something real and because the seats that pay cannot mount a coalition at the constitutional level. The mandate has also partly outlived its function: the inter-state tariff problem of the founding generation is largely solved, and the narrow mandate is now invoked mostly against national regulation rather than against state obstruction, which is the drift the temporal series and the contested founding-problem status record.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_narrow_originalist,
    'This constraint is one reading (narrow_originalist) of kernel commerce_clause_scope. Where is the disagreement located, and what would a sibling reading change structurally?',
    'Compare against commerce_clause_scope__broad_effects_test and commerce_clause_scope__intermediate_channels: the readings diverge on the definition of commerce (trade crossing borders vs. any activity substantially affecting commerce in the aggregate), on the meaning of regulate (facilitate vs. prohibit), and on whether the third tier carries internal limiting principles.',
    'Adopting the broad effects test would invert the extraction profile: state sovereignty becomes the payer while national regulators and rights claimants become beneficiaries. The intermediate reading keeps the victim set but shrinks it with jurisdictional elements and anti-aggregation limits.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_narrow_originalist, conceptual, 'Kernel-reading location: narrow_originalist over commerce_clause_scope.').

omega_variable(
    commerce_manufacturing_boundary,
    'Is manufacturing, mining, or agriculture structurally distinct from commerce, so that goods'' eventual movement does not bring production under the commerce power?',
    'Analysis of whether production is separable from the stream of commerce, checked against the Court''s own trajectory from E.C. Knight (1895) through Hammer v. Dagenhart (1918) to Wickard (1942) and the post-Lopez jurisdictional-element requirement.',
    'If production is genuinely distinct, the narrow reading reaches only transport, purchase, and sale, confining the victim set to discrimination and labor abuse in those transactions. If production is integrated into commerce, the protection of local manufacture is a formal artifact and extractiveness rises substantially.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(commerce_manufacturing_boundary, empirical, 'Whether the production/commerce line is real or formal.').

omega_variable(
    autonomy_shield_versus_principled_limit,
    'Does the narrow reading function as a principled limit protecting state experimentation and accountability, or as a shield behind which states extract from vulnerable residents through child labor, segregation, and exploitative hours?',
    'Compare states'' conduct under the narrow regime (labor standards, racial policy) with their conduct where federal pressure is admitted, and audit which interests the doctrine actually served in litigation (E.C. Knight, Hammer, Butler, Carter Coal).',
    'If the shield account dominates, the type shifts toward snare for the victim seats and extractiveness should rise. If the principled-limit account dominates, the extraction is mostly the price of a real allocation of authority and the victim set is incidental.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(autonomy_shield_versus_principled_limit, empirical, 'Whether the narrow rule is a limit or a shield.').

omega_variable(
    civil_rights_dependence_on_commerce_power,
    'How much of national civil-rights and labor protection actually depends on the commerce power rather than on the Thirteenth and Fourteenth Amendments or on state law?',
    'Examine which statutes and enforcement actions rest on commerce alone (public accommodations via Heart of Atlanta, Title VII employment discrimination, the child-labor commerce route) and which have independent support (Section 2 of the Thirteenth Amendment, Section 5 of the Fourteenth, Spending Clause conditions).',
    'If dependence is high, the narrow reading''s victim set is large and its extraction substantial. If other amendments carry the load, the victim set shrinks to what only commerce can reach and the type moves toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(civil_rights_dependence_on_commerce_power, empirical, 'Counterfactual protection if the commerce power is narrowed.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(commerce_clause_scope__narrow_originalist, 1887, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comm_tr_t1887, commerce_clause_scope__narrow_originalist, theater_ratio, 1887, 0.15).
narrative_ontology:measurement(comm_tr_t1918, commerce_clause_scope__narrow_originalist, theater_ratio, 1918, 0.25).
narrative_ontology:measurement(comm_tr_t1937, commerce_clause_scope__narrow_originalist, theater_ratio, 1937, 0.3).
narrative_ontology:measurement(comm_tr_t1964, commerce_clause_scope__narrow_originalist, theater_ratio, 1964, 0.1).
narrative_ontology:measurement(comm_tr_t1995, commerce_clause_scope__narrow_originalist, theater_ratio, 1995, 0.16).
narrative_ontology:measurement(comm_tr_t2024, commerce_clause_scope__narrow_originalist, theater_ratio, 2024, 0.22).

% Extraction over time
narrative_ontology:measurement(comm_be_t1887, commerce_clause_scope__narrow_originalist, base_extractiveness, 1887, 0.52).
narrative_ontology:measurement(comm_be_t1918, commerce_clause_scope__narrow_originalist, base_extractiveness, 1918, 0.58).
narrative_ontology:measurement(comm_be_t1937, commerce_clause_scope__narrow_originalist, base_extractiveness, 1937, 0.48).
narrative_ontology:measurement(comm_be_t1964, commerce_clause_scope__narrow_originalist, base_extractiveness, 1964, 0.2).
narrative_ontology:measurement(comm_be_t1995, commerce_clause_scope__narrow_originalist, base_extractiveness, 1995, 0.3).
narrative_ontology:measurement(comm_be_t2024, commerce_clause_scope__narrow_originalist, base_extractiveness, 2024, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(comm_su_t1887, commerce_clause_scope__narrow_originalist, suppression_requirement, 1887, 0.4).
narrative_ontology:measurement(comm_su_t1918, commerce_clause_scope__narrow_originalist, suppression_requirement, 1918, 0.55).
narrative_ontology:measurement(comm_su_t1937, commerce_clause_scope__narrow_originalist, suppression_requirement, 1937, 0.6).
narrative_ontology:measurement(comm_su_t1964, commerce_clause_scope__narrow_originalist, suppression_requirement, 1964, 0.18).
narrative_ontology:measurement(comm_su_t1995, commerce_clause_scope__narrow_originalist, suppression_requirement, 1995, 0.32).
narrative_ontology:measurement(comm_su_t2024, commerce_clause_scope__narrow_originalist, suppression_requirement, 2024, 0.3).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(commerce_clause_scope__narrow_originalist, resource_allocation).
narrative_ontology:affects_constraint(commerce_clause_scope__narrow_originalist, commerce_clause_scope__broad_effects_test).
narrative_ontology:affects_constraint(commerce_clause_scope__narrow_originalist, commerce_clause_scope__intermediate_channels).

% DUAL FORMULATION NOTE:
% The commerce_clause_scope kernel is decomposed into three readings because one story cannot hold one stable epsilon across them: the narrow reading assigns low extraction to federal power and high autonomy to states, while the broad effects test assigns high extraction from state sovereignty and low extraction from the seats that depend on national uniformity. Each reading is a separate constraint with its own beneficiary and victim sets; the family is linked here so contamination and comparison analyses travel between them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
