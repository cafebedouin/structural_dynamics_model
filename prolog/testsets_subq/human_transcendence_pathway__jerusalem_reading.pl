% ============================================================================
% CONSTRAINT STORY: human_transcendence_pathway__jerusalem_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_human_transcendence_pathway__jerusalem_reading, []).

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
 *   constraint_id: human_transcendence_pathway__jerusalem_reading
 *   human_readable: Participatory Rebuilding of Plural Communion under Blessing
 *   domain: religious/technological/political
 *
 * SUMMARY:
 *   A parish-scale community rebuilds a common life after dispersal.
 *   Households, returning exiles, the neighborhood poor, lay ministers,
 *   clergy, and finance officers share worship, formation, mutual aid, and
 *   the slow work of deciding things together. The arrangement is not a
 *   single institution but a practice: decisions are made in meetings, care
 *   is delivered by volunteers, resources are gathered from members and
 *   distributed to strangers, and the whole is understood by its participants
 *   as undertaken under divine blessing. Plurality is treated as a resource
 *   rather than a defect. The community's unity is supposed to be communion
 *   rather than uniformity, so disagreement, different languages, and
 *   different histories are material for the work rather than obstacles to be
 *   engineered away. The costs are real but diffuse: time, money, patience,
 *   and the sacrifice of efficiency for solidarity.
 *
 * KEY AGENTS:
 *   - participating_households: primary beneficiaries ([organized]/[constrained]) - give time and money, receive belonging and care
 *   - returning_exiles: priority beneficiaries and cost-bearers ([powerless]/[constrained]) - receive welcome but bear the pace of deliberation
 *   - neighborhood_poor_and_strangers: beneficiaries without voice ([powerless]/[trapped]) - receive aid on the community's terms
 *   - parish_leadership: agenda setters ([institutional]/[constrained]) - set priorities, allocate staff and funds
 *   - lay_women_ministers: excluded from governance ([moderate]/[constrained]) - carry formation work, advise without deciding
 *   - diocesan_finance_offices: secondary agenda setters ([institutional]/[mobile]) - allocate assessments by attendance and revenue
 *   - remote_worshippers: thin beneficiaries ([moderate]/[mobile]) - receive the community's content without its obligations
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(human_transcendence_pathway__jerusalem_reading, 0.24).
domain_priors:suppression_score(human_transcendence_pathway__jerusalem_reading, 0.18).
domain_priors:theater_ratio(human_transcendence_pathway__jerusalem_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(human_transcendence_pathway__jerusalem_reading, extractiveness, 0.24).
narrative_ontology:constraint_metric(human_transcendence_pathway__jerusalem_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(human_transcendence_pathway__jerusalem_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(human_transcendence_pathway__jerusalem_reading, accessibility_collapse, 0.32).
narrative_ontology:constraint_metric(human_transcendence_pathway__jerusalem_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(human_transcendence_pathway__jerusalem_reading, rope).
narrative_ontology:human_readable(human_transcendence_pathway__jerusalem_reading, "Participatory Rebuilding of Plural Communion under Blessing").
narrative_ontology:topic_domain(human_transcendence_pathway__jerusalem_reading, "religious/technological/political").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(human_transcendence_pathway__jerusalem_reading, 'dd834162-da0a-4ec7-8b4e-8f538b394a22').
narrative_ontology:cs_kernel_codification('dd834162-da0a-4ec7-8b4e-8f538b394a22', fixed_text).
narrative_ontology:cs_authority_grounding('dd834162-da0a-4ec7-8b4e-8f538b394a22', lineage).
narrative_ontology:cs_interpretation_layer_present('dd834162-da0a-4ec7-8b4e-8f538b394a22').
narrative_ontology:cs_reading_relation('dd834162-da0a-4ec7-8b4e-8f538b394a22', human_transcendence_pathway__babel_reading, coexists_with).
narrative_ontology:cs_reading_relation('dd834162-da0a-4ec7-8b4e-8f538b394a22', human_transcendence_pathway__technocratic_vs_incarnational_reading, influences).
narrative_ontology:cs_axiom('dd834162-da0a-4ec7-8b4e-8f538b394a22', foundational, plurality_preserved_in_communion).
narrative_ontology:cs_axiom_status(plurality_preserved_in_communion, holdable).
narrative_ontology:cs_axiom_grounding('dd834162-da0a-4ec7-8b4e-8f538b394a22', plurality_preserved_in_communion, theological).
narrative_ontology:cs_axiom('dd834162-da0a-4ec7-8b4e-8f538b394a22', secondary, participatory_labor_is_the_medium_of_rebuilding).
narrative_ontology:cs_axiom_status(participatory_labor_is_the_medium_of_rebuilding, holdable).
narrative_ontology:cs_axiom_grounding('dd834162-da0a-4ec7-8b4e-8f538b394a22', participatory_labor_is_the_medium_of_rebuilding, instrumental).
narrative_ontology:cs_axiom('dd834162-da0a-4ec7-8b4e-8f538b394a22', secondary, uniformity_as_precondition_of_unity).
narrative_ontology:cs_axiom_status(uniformity_as_precondition_of_unity, overridden).
narrative_ontology:cs_axiom_grounding('dd834162-da0a-4ec7-8b4e-8f538b394a22', uniformity_as_precondition_of_unity, conventional).
narrative_ontology:cs_reference_frame('dd834162-da0a-4ec7-8b4e-8f538b394a22', plural_communion_under_blessing).
narrative_ontology:cs_drift_state('dd834162-da0a-4ec7-8b4e-8f538b394a22', contemporary_platform_society, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('dd834162-da0a-4ec7-8b4e-8f538b394a22', '').
narrative_ontology:cs_kernel_id(human_transcendence_pathway__jerusalem_reading, human_transcendence_pathway).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(human_transcendence_pathway__jerusalem_reading, participating_households).
narrative_ontology:constraint_beneficiary(human_transcendence_pathway__jerusalem_reading, returning_exiles).
narrative_ontology:constraint_beneficiary(human_transcendence_pathway__jerusalem_reading, neighborhood_poor_and_strangers).
narrative_ontology:constraint_beneficiary(human_transcendence_pathway__jerusalem_reading, remote_worshippers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(human_transcendence_pathway__jerusalem_reading, participating_households).
narrative_ontology:constraint_victim(human_transcendence_pathway__jerusalem_reading, returning_exiles).
narrative_ontology:constraint_vindicates(human_transcendence_pathway__jerusalem_reading, subsidiarity).
narrative_ontology:constraint_vindicates(human_transcendence_pathway__jerusalem_reading, solidarity).
narrative_ontology:constraint_vindicates(human_transcendence_pathway__jerusalem_reading, sensus_fidei).
narrative_ontology:constraint_vindicates(human_transcendence_pathway__jerusalem_reading, option_for_the_poor).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Gather weekly for worship and formation, give money and labor to the community's common work, and receive care in return: the network that shows up after a death, a divorce, or a hospital stay. Their alternative is a thinner, more convenient affiliation elsewhere. Leaving is possible but costs them years of built relationships, so most stay and negotiate the pace of decisions rather than exit.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__jerusalem_reading, participating_households, beneficiary,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(human_transcendence_pathway__jerusalem_reading, participating_households, payer).

% Members returning after migration, divorce, imprisonment, or long illness. They are the stated priority of the community's labor and they receive welcome, material aid, and practical help. They also bear the cost of the process: meetings at hours they cannot attend, decisions taken about them before they arrive, and the risk of being made into a project. Their exit is easy in principle and hard in practice, since the community is one of the few places that expects nothing from them financially.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__jerusalem_reading, returning_exiles, beneficiary,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(human_transcendence_pathway__jerusalem_reading, returning_exiles, payer).

% Come for food, emergency aid, and the occasional attention of volunteers. They hold no standing in the community's decisions and rarely have the capacity to attend them; aid arrives on the community's schedule and terms. Their exit is not to another arrangement but to no arrangement at all, which is why they stay even when the welcome is thin.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__jerusalem_reading, neighborhood_poor_and_strangers, beneficiary,
    powerless, immediate, trapped, local).

% Pastors and diocesan officials who set the agenda, assign staff, and authorize what counts as a legitimate initiative. They answer simultaneously to the local body and to the wider institution, and they are measured on both. They can slow or end a process by withdrawing staff or funds. Leaving is not available to them in the ordinary sense: the office exists for this work, and reassignment moves them along the structure rather than out of it.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__jerusalem_reading, parish_leadership, agenda_setter,
    institutional, generational, constrained, regional).

% Carry much of the formation, catechesis, and pastoral care that keeps the community running, while being structurally excluded from the governance decisions that set priorities and allocate money. They are in every meeting and absent from the seat that decides. Leaving would take their labor away from people they care for; staying means their competence is welcomed while their judgment remains advisory.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__jerusalem_reading, lay_women_ministers, excluded,
    moderate, biographical, constrained, local).

% Evaluate parishes by attendance, revenue, and building utilization, and set the assessments each community must pay. They do not run the community's life, but they set the conditions under which it continues, and a slow participatory process reads as decline on their tables. They are reassigned rather than accountable to the households they measure, and their own standing depends on the numbers.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__jerusalem_reading, diocesan_finance_offices, agenda_setter,
    institutional, generational, mobile, national).

% Follow the community's services online and receive its teaching and its music without its obligations or its meetings. The relationship is thin and easy to end, and that ease is exactly what makes it a live alternative for people deciding whether to take on the slower, costlier form of membership.
narrative_ontology:constraint_stakeholder(human_transcendence_pathway__jerusalem_reading, remote_worshippers, beneficiary,
    moderate, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(human_transcendence_pathway__jerusalem_reading, diffuse).
narrative_ontology:fixing_cost_class(human_transcendence_pathway__jerusalem_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates shared life across difference: worship, formation, mutual aid, care of the sick and the poor, and the transmission of a tradition among people who do not share preferences, languages, or histories. It solves the problem of how to belong together without first becoming the same.
% TRANSFER_FUNCTION: Moves time, money, attention, and care from households into shared institutions and out to the poor and the stranger; moves legitimacy and deference from the community up to its leadership and its finance offices. Returns belonging, ritual, crisis support, and a durable network to participating households, returning exiles, and thin remote affiliates.
% ABSENT_VOICES: Those who left after being sidelined by the pace or by the leadership; women whose competence is used without their judgment counting; the poor who receive aid but never set priorities; the exhausted exiles who cannot make the evening meetings. They would object that the process is more consultative in form than in effect.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, the practical care it carries (food, sick visits, crisis support, the network that catches people after divorce, migration, or prison) would not vanish with it; it would be re-sorted among thinner, faster substitutes: municipal services, online communities, and market-provided belonging. Households would find other affiliations within months. The poor and the returning exiles would lose the one place that asks nothing of them financially. The world would rearrange, and it would rearrange unequally.
% FOUNDING_PROBLEM: Displacement and dispersal: a community scattered by migration, conflict, and economic change must rebuild a common life in one place among people who no longer share expectations, without coercing the uniformity that would make rebuilding fast.
% FOUNDING_PROBLEM_CORROBORATION: Independent sociological research on congregational social capital and on the health effects of religious networks attests that the coordination problem persists and that the care function is real; departing members and the neighborhood poor attest it from outside the beneficiary set. Parish leadership attests it from inside the beneficiary set, which is why its attestation alone would not suffice.
narrative_ontology:disappearance_verdict(human_transcendence_pathway__jerusalem_reading, world_rearranges).
narrative_ontology:founding_problem_status(human_transcendence_pathway__jerusalem_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(human_transcendence_pathway__jerusalem_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(human_transcendence_pathway__jerusalem_reading, 'none', 1).
narrative_ontology:epsilon_provenance(human_transcendence_pathway__jerusalem_reading, 0.24, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(human_transcendence_pathway__jerusalem_reading_tests).
:- end_tests(human_transcendence_pathway__jerusalem_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low but non-zero (0.24): households give money, time, and labor every week, and the giving is not fully reciprocated within the year. Suppression is low (0.18) because the arrangement runs on persuasion, formation, and the standing of the tradition rather than coercion; the exit penalty is social and relational, not legal. Theater is low-moderate (0.22) because the ritual and committee work is mostly constitutive of the community's life, with a visible share that is maintenance for its own sake. Accessibility collapse is moderate-low (0.32): alternatives are plentiful and cheap (other congregations, secular associations, online communities), which is exactly why the arrangement must persuade rather than compel. Resistance is moderate (0.30): members resist the pace and the exclusions, and leadership resists ceding authority. All three metrics share one time grid (0, 6, 12, 18, 24, 30) so no metric is sampled against a stale scalar. The trajectories show mild institutional consolidation: extraction, theater, and normative pressure creep upward as the founding energy is absorbed into staff, committees, and assessments. Rising suppression_requirement records the hardening of consensus norms: early participation is freely chosen, and later conformity to the process becomes expected. The claim (rope) and the metrics are authored independently: the claim is what the arrangement structurally is, the metrics are what it descriptively does, and the upward drift is the measurement rather than a correction to the claim.
 *
 * PERSPECTIVAL GAP:
 *   From the leadership seat, the arrangement is coordination: a voluntary body that must be administered, funded, and protected from its own inefficiency. From the household seats, the same structure is a reciprocal exchange whose benefits exceed its costs, though the balance shifts when a meeting cycle consumes the time it was meant to serve. From the returning exiles and the neighborhood poor, the arrangement looks more asymmetric: decisions about them are made at hours they cannot attend and in registers they were not invited to set, so the welcome arrives with a price denominated in dependence. From the lay women ministers' seat, the gap is sharpest: their labor is load-bearing and their judgment is advisory. The engine computes these divergences from power, exit, and role; this story does not assign them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared for the community as a whole, especially the returning exiles: the arrangement delivers belonging, crisis care, ritual, and material aid, and no seat collects rent from it. The households and the exiles are also cost-bearers, which is why they carry secondary payer roles rather than victim status: their net position is positive but not costless. The leadership and the finance offices have power over the constraint without capturing its gains, so their directionality sits nearer the symmetric middle than the beneficiary end. The poor and the remote worshippers sit at extremes for opposite reasons: the poor receive without power or exit, the remote receive without obligation or cost. No directionality overrides are declared because the beneficiary and cost structure is explicit enough that the derivation should track it.
 *
 * MANDATROPHY ANALYSIS:
 *   The honest classification question is whether this is a rope with a live coordination function or a piton whose function has atrophied into committee theater. The claim is rope because the care function is live: food is distributed, the sick are visited, and the network catches people after divorce, migration, or prison. The piton risk is real and is measured rather than asserted: rising theater_ratio and rising suppression_requirement record drift toward process maintenance. If theater crossed the functional share, the same arrangement would classify as piton, and that verdict would be correct. The reverse mislabeling is also guarded: a snare reading would require identifiable victims and a coordinating story that is mere cover, and victims are absent here precisely because the costs are diffuse and borne by beneficiaries. The omega on agenda capture is where the snare risk is carried, unresolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_disagreement_location,
    'Where do the readings of human_transcendence_pathway actually disagree: at the source of unity (transcendent reference vs. self-sufficient collective power vs. optimization) or at the mode of integration (communion that preserves plurality vs. uniformity that scales)?',
    'Compare the readings'' beneficiary sets and their epsilon values. If the disagreement is at the source, the readings differ on authority_grounding; if it is at the mode, they differ on coordination_type and on whether plurality is declared a resource or a cost.',
    'If the disagreement sits at the mode of integration, the jerusalem_reading and the babel_reading can share institutional forms and differ only in how they treat diversity. If it sits at the source, no shared form is possible and the readings are rival loyalty structures.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_disagreement_location, conceptual, 'Locates the kernel contest between the Jerusalem, Babel, and technocratic/incarnational readings.').

omega_variable(
    sibling_reading_structural_delta,
    'What would change structurally if this constraint were read through a sibling reading of the same kernel?',
    'Re-author this story under the babel_reading''s premise (self-sufficiency without transcendent reference) and under the technocratic pole of the technocratic_vs_incarnational_reading (optimization eliminates limits). Compare beneficiary sets, epsilon, and coordination_type across the three.',
    'Under the technocratic pole the beneficiaries shift from returning exiles to the operators of the optimizing system and epsilon rises with the scale of coordination. Under the babel reading plurality becomes a coordination cost to be engineered away rather than a resource. This story instantiates jerusalem_reading only; sibling values are not folded into its epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'What the sibling readings would change.').

omega_variable(
    participatory_process_vs_agenda_capture,
    'Is the slow participatory process genuine formation of the community''s judgment, or does it function as legitimation for decisions the leadership has already made?',
    'Track whether decisions taken after consultation differ from the leadership''s pre-consultation proposals, and whether participants can place items on the agenda themselves.',
    'If the process is legitimation rather than formation, the effective extraction and suppression are higher than the authored scalars and the constraint moves toward a tangled_rope reading of the same arrangement. If it is formation, the low-extraction rope reading holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(participatory_process_vs_agenda_capture, empirical, 'Whether consultation forms judgment or ratifies it.').

omega_variable(
    efficiency_sacrifice_incidence,
    'Who actually bears the cost of the slower, more deliberative path: the marginalized the process claims to serve, or the leadership and staff whose authority is diffused?',
    'Time-use and participation data across seats: who attends, who speaks, whose proposals survive, and whose work is displaced by meetings.',
    'If the exiles and the poor bear the cost, the declared beneficiary structure is inverted in practice and the low-suppression claim weakens. If the leadership bears it, the sacrifice-for-solidarity account is descriptively accurate.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(efficiency_sacrifice_incidence, empirical, 'The incidence of the efficiency sacrifice.').

omega_variable(
    blessing_as_warrant_or_source,
    'Is the appeal to divine blessing a coordination device that supplies legitimacy, or does it name a real dependence that changes what the community can do?',
    'Compare communities with the same practices and different transcendent claims (religious and secular intentional communities) on durability, care coverage, and exit costs.',
    'If the practices do the coordinating work, the constraint is a rope whose blessing is a conventional warrant. If the transcendent claim is load-bearing, the authority_grounding is lineage in a stronger sense than any secular analogue.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(blessing_as_warrant_or_source, conceptual, 'Whether the divine-blessing claim is a warrant or a source.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(human_transcendence_pathway__jerusalem_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(huma_tr_t0, human_transcendence_pathway__jerusalem_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(huma_tr_t6, human_transcendence_pathway__jerusalem_reading, theater_ratio, 6, 0.13).
narrative_ontology:measurement(huma_tr_t12, human_transcendence_pathway__jerusalem_reading, theater_ratio, 12, 0.16).
narrative_ontology:measurement(huma_tr_t18, human_transcendence_pathway__jerusalem_reading, theater_ratio, 18, 0.19).
narrative_ontology:measurement(huma_tr_t24, human_transcendence_pathway__jerusalem_reading, theater_ratio, 24, 0.21).
narrative_ontology:measurement(huma_tr_t30, human_transcendence_pathway__jerusalem_reading, theater_ratio, 30, 0.22).

% Extraction over time
narrative_ontology:measurement(huma_be_t0, human_transcendence_pathway__jerusalem_reading, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(huma_be_t6, human_transcendence_pathway__jerusalem_reading, base_extractiveness, 6, 0.2).
narrative_ontology:measurement(huma_be_t12, human_transcendence_pathway__jerusalem_reading, base_extractiveness, 12, 0.21).
narrative_ontology:measurement(huma_be_t18, human_transcendence_pathway__jerusalem_reading, base_extractiveness, 18, 0.22).
narrative_ontology:measurement(huma_be_t24, human_transcendence_pathway__jerusalem_reading, base_extractiveness, 24, 0.23).
narrative_ontology:measurement(huma_be_t30, human_transcendence_pathway__jerusalem_reading, base_extractiveness, 30, 0.24).

% Suppression requirement over time
narrative_ontology:measurement(huma_su_t0, human_transcendence_pathway__jerusalem_reading, suppression_requirement, 0, 0.12).
narrative_ontology:measurement(huma_su_t6, human_transcendence_pathway__jerusalem_reading, suppression_requirement, 6, 0.14).
narrative_ontology:measurement(huma_su_t12, human_transcendence_pathway__jerusalem_reading, suppression_requirement, 12, 0.15).
narrative_ontology:measurement(huma_su_t18, human_transcendence_pathway__jerusalem_reading, suppression_requirement, 18, 0.16).
narrative_ontology:measurement(huma_su_t24, human_transcendence_pathway__jerusalem_reading, suppression_requirement, 24, 0.17).
narrative_ontology:measurement(huma_su_t30, human_transcendence_pathway__jerusalem_reading, suppression_requirement, 30, 0.18).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(human_transcendence_pathway__jerusalem_reading, attachment_coordination).
narrative_ontology:affects_constraint(human_transcendence_pathway__jerusalem_reading, babel_reading).
narrative_ontology:affects_constraint(human_transcendence_pathway__jerusalem_reading, technocratic_vs_incarnational_reading).

% DUAL FORMULATION NOTE:
% The human_transcendence_pathway kernel decomposes into rival readings of one question: how human beings are to be raised beyond their given condition. This file is the jerusalem_reading (plurality integrated into communion through patient participatory labor under blessing). Siblings: babel_reading (unified systems secure stability without transcendent reference) and technocratic_vs_incarnational_reading (optimization vs. gift received in vulnerability). The readings share a kernel but not an epsilon: the jerusalem_reading's extraction is low and diffuse, while readings that concentrate coordination in a unified system or an optimizing apparatus author higher extraction and a different beneficiary set. Per the epsilon-invariance principle they are separate constraints, not one constraint viewed from several angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
