% ============================================================================
% CONSTRAINT STORY: ai_risk_governance_priority__bridge_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_risk_governance_priority__bridge_reading, []).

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
 *   constraint_id: ai_risk_governance_priority__bridge_reading
 *   human_readable: Unified AI Risk Governance Bridge (Present Harms and Existential Risk)
 *   domain: AI governance / technology ethics / risk assessment
 *
 * SUMMARY:
 *   This story is one reading of the AI risk governance priority kernel. It
 *   treats the bridge position as the constraint: the commitment that present
 *   harms and existential risk are non-mutually-exclusive and structurally
 *   entangled, so governance must be unified. The arrangement under contest
 *   is the standing governance framework, not the reading's preferred
 *   alternative. Structurally, the bridge is a real coordination device (a
 *   shared risk vocabulary that lets a regulator compare a bias finding with
 *   a model-weight-exfiltration scenario) maintained by a small set of broker
 *   institutions that produce most of the cross-field links. The same
 *   structure distributes costs asymmetrically: the populations currently
 *   bearing AI harms get their concerns folded into a longer-horizon
 *   portfolio, and future humanity gets represented only by proxy advocates
 *   who are funded by many of the same donors. The reading is fragile not
 *   because it is wrong but because its integration function is concentrated
 *   rather than distributed.
 *
 * KEY AGENTS:
 *   - bridging_institutions: primary beneficiary and de facto agenda setter (institutional / arbitrage) - collects the returns to cross-field integration
 *   - present_harmed_populations: primary target (powerless / constrained) - bears present costs deferred by the unified framework
 *   - future_humanity: primary target (powerless / trapped) - represented only by proxy advocates
 *   - existential_risk_research_community and near_term_harms_research_community: pole agenda setters (organized / mobile)
 *   - frontier_ai_developers: technical agenda setter (institutional / arbitrage)
 *   - philanthropic_funders: resource agenda setter (institutional / mobile)
 *   - regulators_and_policymakers: consumer of the risk taxonomy (institutional / constrained)
 *   - global_south_governance_bodies: excluded (organized / constrained)
 *   - science_of_science_researchers: analytical observer (analytical / analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_risk_governance_priority__bridge_reading, 0.48).
domain_priors:suppression_score(ai_risk_governance_priority__bridge_reading, 0.42).
domain_priors:theater_ratio(ai_risk_governance_priority__bridge_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_risk_governance_priority__bridge_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(ai_risk_governance_priority__bridge_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(ai_risk_governance_priority__bridge_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_risk_governance_priority__bridge_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(ai_risk_governance_priority__bridge_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_risk_governance_priority__bridge_reading, tangled_rope).
narrative_ontology:human_readable(ai_risk_governance_priority__bridge_reading, "Unified AI Risk Governance Bridge (Present Harms and Existential Risk)").
narrative_ontology:topic_domain(ai_risk_governance_priority__bridge_reading, "AI governance / technology ethics / risk assessment").

domain_priors:requires_active_enforcement(ai_risk_governance_priority__bridge_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_risk_governance_priority__bridge_reading, 'a937aeff-214a-4b94-899a-632dd601829b').
narrative_ontology:cs_kernel_codification('a937aeff-214a-4b94-899a-632dd601829b', distributed).
narrative_ontology:cs_authority_grounding('a937aeff-214a-4b94-899a-632dd601829b', expertise).
narrative_ontology:cs_interpretation_layer_present('a937aeff-214a-4b94-899a-632dd601829b').
narrative_ontology:cs_reading_relation('a937aeff-214a-4b94-899a-632dd601829b', ai_risk_governance_priority__existential_risk_reading, influences).
narrative_ontology:cs_reading_relation('a937aeff-214a-4b94-899a-632dd601829b', ai_risk_governance_priority__near_term_harms_reading, influences).
narrative_ontology:cs_axiom('a937aeff-214a-4b94-899a-632dd601829b', foundational, entangled_risk_requires_unified_response).
narrative_ontology:cs_axiom_status(entangled_risk_requires_unified_response, holdable).
narrative_ontology:cs_axiom_grounding('a937aeff-214a-4b94-899a-632dd601829b', entangled_risk_requires_unified_response, empirically_contingent).
narrative_ontology:cs_axiom('a937aeff-214a-4b94-899a-632dd601829b', foundational, present_and_future_parties_hold_equal_standing).
narrative_ontology:cs_axiom_status(present_and_future_parties_hold_equal_standing, holdable).
narrative_ontology:cs_axiom_grounding('a937aeff-214a-4b94-899a-632dd601829b', present_and_future_parties_hold_equal_standing, deontological).
narrative_ontology:cs_reference_frame('a937aeff-214a-4b94-899a-632dd601829b', integrated_risk_governance_frame).
narrative_ontology:cs_drift_state('a937aeff-214a-4b94-899a-632dd601829b', contemporary_polarized_funding_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a937aeff-214a-4b94-899a-632dd601829b', '').
narrative_ontology:cs_kernel_id(ai_risk_governance_priority__bridge_reading, ai_risk_governance_priority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_risk_governance_priority__bridge_reading, bridging_institutions).
narrative_ontology:constraint_victim(ai_risk_governance_priority__bridge_reading, present_harmed_populations).
narrative_ontology:constraint_victim(ai_risk_governance_priority__bridge_reading, future_humanity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interdisciplinary centers, labs, and programs that host work citing both the safety and the ethics literatures; a small share of them produce most of the cross-field links. They convene the two communities, translate between their methods, staff the review panels that decide integrated funding, and collect the prestige and resources that come with being the only actors fluent in both languages. Exit is easy for them individually: they can move to a donor, a company, or a government body, and the bridge follows the person.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__bridge_reading, bridging_institutions, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(ai_risk_governance_priority__bridge_reading, bridging_institutions, agenda_setter).

% People currently bearing the costs of deployed AI systems: algorithmic exclusion in hiring and credit, surveillance, labor displacement, degraded information environments. They appear in the unified framework as one risk category among several and compete for attention with speculative catastrophe. They have little formal power over the framework's design; their options are advocacy through intermediaries, litigation after harm, or bearing the cost.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__bridge_reading, present_harmed_populations, payer,
    powerless, biographical, constrained, global).

% People who do not yet exist, whose interests depend on decisions made now about how capable systems are built and governed. They cannot appear in any venue; their standing in the framework is carried by proxy advocates funded by many of the same donors as the institutions they petition. Their exposure is total and hard to reverse, and no exit exists for them.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__bridge_reading, future_humanity, payer,
    powerless, civilizational, trapped, global).

% Researchers and institutes concerned with loss of control, misalignment, and catastrophic misuse. They argue that the scale of possible harm dominates any comparison and that governance should concentrate resources on preventing it. They set much of the technical safety agenda, move between labs and universities, and regard the bridge as either a legitimate coalition or a dilution depending on who is speaking.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__bridge_reading, existential_risk_research_community, agenda_setter,
    organized, generational, mobile, global).

% Researchers, civil society groups, and advocacy organizations documenting present harm: bias audits, labor studies, privacy and surveillance work, misinformation research. They argue that governance should answer to demonstrated harm affecting people now, that the long-horizon framing has absorbed the field's resources, and that affected communities should set priorities. They move across universities, NGOs, and funders.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__bridge_reading, near_term_harms_research_community, agenda_setter,
    organized, biographical, mobile, global).

% Companies building the most capable systems. They produce much of the technical risk assessment, shape the standards the framework adopts, and prefer a unified framework that treats risk as a technical problem amenable to evaluation and staged deployment. They can move people and capital across jurisdictions and staff many of the bridging institutions' advisory bodies.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__bridge_reading, frontier_ai_developers, agenda_setter,
    institutional, biographical, arbitrage, global).

% Foundations and donors allocating the field's resources. Their portfolio choices decide which concerns have staff and which remain volunteer advocacy. They fund the bridge because integration is legible to boards, and they fund the poles because each has passionate constituencies. They can move money between fields quickly, and they are the seat where the priority contest is actually settled.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__bridge_reading, philanthropic_funders, agenda_setter,
    institutional, generational, mobile, global).

% Legislators and agencies who need risk claims they can compare and defend in public. They receive incompatible testimony from the two poles and rely on unified frameworks to produce a usable taxonomy. Their authority is national and their horizon is short; they are constrained by what the field can agree on and by the jurisdictions that host the developers.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__bridge_reading, regulators_and_policymakers, agenda_setter,
    institutional, biographical, constrained, national).

% Governments and civil society bodies from regions where AI harm is concentrated but where governance capacity is limited. They would object that the unified framework's categories, thresholds, and evidence standards were set in a handful of Northern institutions and that integration as practiced seats them as consultees rather than authors. They are not in the room where the priority is drafted.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__bridge_reading, global_south_governance_bodies, excluded,
    organized, generational, constrained, global).

% Researchers who map citation and collaboration networks in the AI risk field. They document the concentration of cross-field links in a small set of institutions and can test whether the bridge survives removing its broker nodes. They neither collect from nor pay the arrangement; their work is the external corroboration available for the beneficiary claim.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__bridge_reading, science_of_science_researchers, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_risk_governance_priority__bridge_reading, bridging_institutions).
narrative_ontology:fixing_cost_class(ai_risk_governance_priority__bridge_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Produces a shared risk vocabulary and comparable evidentiary standards so that findings about present social harm and about catastrophic misalignment can be weighed in one governance conversation, and so that regulators, funders, and researchers do not each solve the comparison problem independently.
% TRANSFER_FUNCTION: Moves funding, publication prestige, policy attention, and agenda control toward the institutions that can operate in both fields, while shifting the cost of the bridge onto present harmed populations (whose claims are folded into a longer-horizon portfolio) and future humanity (whose interests are represented only by proxies).
% ABSENT_VOICES: Global South governance bodies and directly affected communities are largely outside the venues where the unified framework is drafted; they would object that the definition of 'both concerns' is set by Northern institutions and that integration has not changed where the money goes. Future humanity cannot be present at all and appears only through proxies.
% DISAPPEARANCE_RATIONALE: If the bridge vanished overnight, the field would split into two funding and policy tracks with incompatible risk taxonomies: regulators would lose the only language that lets them compare a bias finding against a catastrophe scenario, integrated funding lines would close, and the broker institutions would lose their reason for existing. Both victim classes would lose the venue in which their concerns are at least nominally joint, though present harmed populations might gain attention from a governance regime organized around demonstrated harm. The arrangements genuinely depend on this constraint.
% FOUNDING_PROBLEM: Early AI risk assessment produced incommensurable claims: safety researchers measured model behavior, ethics researchers measured social impact, and policymakers received both without a shared metric for comparing present harm against speculative catastrophe. Resource allocation followed rhetorical force rather than evidence, and each community duplicated the other's governance work.
% FOUNDING_PROBLEM_CORROBORATION: The bridging institutions attest the problem is live because the two literatures still use incompatible evidence standards. Outside the beneficiary set, science-of-science researchers document the concentration of cross-field links (suggesting the integration is thin), regulators report receiving incompatible testimony, and community advocates report that integrated frameworks did not change resource flow to present harms. The two poles dispute the status: each says the real problem is the other's framing.
narrative_ontology:disappearance_verdict(ai_risk_governance_priority__bridge_reading, world_rearranges).
narrative_ontology:founding_problem_status(ai_risk_governance_priority__bridge_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_risk_governance_priority__bridge_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_risk_governance_priority__bridge_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_risk_governance_priority__bridge_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_risk_governance_priority__bridge_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_risk_governance_priority__bridge_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_risk_governance_priority__bridge_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. Claimed type is tangled_rope: the bridge has a genuine coordination function (commensurable risk claims across time horizons) and asymmetric extraction (broker capture of the returns to integration, plus the two victim classes). Extractiveness 0.48 reflects moderate, two-sided extraction rather than the pure-extraction profile of a snare; suppression 0.42 reflects soft exclusion (agenda control, funding criteria, what counts as serious) rather than hard coercion; theater 0.45 reflects the share of integration activity that is statement-writing rather than method-sharing. Accessibility collapse 0.40: alternatives (siloed or single-pole governance) remain available and are actively pursued. Resistance 0.52: both poles push back against the bridge framing, and community advocates push back against its distribution. The temporal series run on one shared grid (0, 4, 8, 12, 16, 20, 24) and show extraction, theater, and enforcement capacity all rising as the bridge institutionalizes: the rhetoric of integration outruns the practice of it, and gatekeeping hardens as the framework becomes the price of admission. Fixing cost is prohibitive because the actors who could redistribute the bridge would have to give up the centrality that makes them the fixers, while building distributed integration capacity is expensive and its benefits diffuse.
 *
 * PERSPECTIVAL GAP:
 *   From the bridging institutions the arrangement looks like pure coordination: they convene, they translate, they produce the only work both communities cite. From present harmed populations it looks like being spoken for in a framework whose time horizon discounts them. From the existential risk community it looks like a dilution of urgency. From future humanity there is no seat at all, only proxies. The engine should compute divergent directions for these seats from the declared roles and exit options; the authored metrics do not adjudicate which seat's experience is correct.
 *
 * DIRECTIONALITY LOGIC:
 *   bridging_institutions collect the returns to integration (funding, agenda control, credibility as the only bilingual actors) and have arbitrage-grade exit because they can move between donor communities, so they sit near the beneficiary end. present_harmed_populations bear present costs while the unified framework defers them, and future_humanity bears the discount rate applied to their interests; both are constrained or trapped, so both sit near the target end. The two research communities, frontier developers, funders, and regulators are agenda setters rather than pure beneficiaries or victims: they set the poles but depend on the bridge for legitimacy. Global South governance bodies are excluded rather than coordinated. No directionality overrides are declared: the beneficiary/victim declarations plus exit options already produce the correct asymmetry.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two mislabels. First, it prevents reading the bridge as a pure rope: the coordination function is real, but the returns are captured by a narrow broker set, so treating it as pure coordination would hide the extraction. Second, it prevents reading the bridge as a pure snare: the shared risk vocabulary genuinely solves a collective-action problem that both victim classes would lose if it vanished, so treating the bridge as extraction cover would misstate what disappears. Tangled rope names exactly the hybrid. Mandatrophy risk: the founding problem (incommensurable risk claims) may be dead for the broker class while still live for regulators, and the bridge persists because its brokers benefit from persisting, not because the problem is unsolved - which is why founding_problem_status is contested rather than live.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'This story instantiates only the bridge reading of kernel ai_risk_governance_priority; would the sibling readings existential_risk_reading and near_term_harms_reading change the victim set or the extraction profile if the same arrangement were read through them?',
    'Generate the sibling readings as separate epsilon-invariant constraints over the same referent (the standing AI risk governance arrangement) and compare their authored victim sets and epsilon values.',
    'If the sibling readings converge on the same victim set and similar epsilon, the kernel contest is rhetorical rather than structural; if they diverge, the bridge reading''s distinctive claim (both victim classes have standing simultaneously) is the structural element under dispute.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Committer structure: one reading of a contested kernel; the disagreement is located in the victim-set boundary and the priority ordering.').

omega_variable(
    bridge_integration_vs_truce,
    'Is the declared non-mutual-exclusivity a working integration (shared methods, shared metrics, joint decisions) or a rhetorical truce that defers to one pole whenever resources are decided?',
    'Trace funding and publication outcomes after bridge statements: measure the share of integrated grants that actually fund present-harm mitigation versus long-horizon safety, and whether integrated review boards change any decision that siloed review would have made.',
    'If the bridge is a truce, the extraction from present harmed populations is higher than authored and the arrangement is closer to pure extraction behind a coordination cover story; if it is a working integration, the measured extraction is mostly coordination cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(bridge_integration_vs_truce, empirical, 'Whether the bridge is functional integration or a truce.').

omega_variable(
    broker_concentration_fragility,
    'How much of the cross-field integration depends on the small set of institutions that produce most cross-field links, and would their removal collapse the bridge?',
    'Citation and co-authorship network analysis with the broker nodes removed (targeted versus random failure), repeated across funding cycles; compare the field''s connectivity before and after the departure of major broker programs.',
    'High dependency would confirm structural fragility: the coordination function is real but not distributed, so the bridge is one retirement or funding cut away from dissolving, which raises the extraction borne by the victim seats relative to a distributed alternative.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(broker_concentration_fragility, empirical, 'Structural fragility from broker dependence.').

omega_variable(
    victim_representation_standing,
    'Do present harmed populations and future humanity have genuine standing in the unified framework, or are they represented only by proxy advocates whose priorities track the funders?',
    'Audit who sits on integrated risk-assessment bodies and whether decisions changed after affected-community testimony; compare resource allocation to present harms with and without direct representation.',
    'If representation is proxy-only, the directionality of the victim seats toward full target is stronger than the declared roles suggest, and the bridge''s coordination function should be discounted accordingly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_representation_standing, empirical, 'Whether the two victim classes have real standing or proxy standing.').

omega_variable(
    suppression_softness,
    'Is the exclusion of Global South governance bodies and polar critics structural (no access, no funding) or internalized by the field as a shared sense of what counts as serious?',
    'Track admission of excluded voices to agenda-setting venues after the barriers are formally removed; if exclusion persists, it is internalized in the field''s criteria of relevance rather than in explicit rules.',
    'If internalized, effective suppression is higher than the authored scalar, since the bridge reproduces exclusion without needing to enforce it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_softness, empirical, 'Structural versus internalized exclusion in the governance field.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_risk_governance_priority__bridge_reading, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_r_tr_t0, ai_risk_governance_priority__bridge_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(ai_r_tr_t4, ai_risk_governance_priority__bridge_reading, theater_ratio, 4, 0.22).
narrative_ontology:measurement(ai_r_tr_t8, ai_risk_governance_priority__bridge_reading, theater_ratio, 8, 0.26).
narrative_ontology:measurement(ai_r_tr_t12, ai_risk_governance_priority__bridge_reading, theater_ratio, 12, 0.31).
narrative_ontology:measurement(ai_r_tr_t16, ai_risk_governance_priority__bridge_reading, theater_ratio, 16, 0.36).
narrative_ontology:measurement(ai_r_tr_t20, ai_risk_governance_priority__bridge_reading, theater_ratio, 20, 0.41).
narrative_ontology:measurement(ai_r_tr_t24, ai_risk_governance_priority__bridge_reading, theater_ratio, 24, 0.45).

% Extraction over time
narrative_ontology:measurement(ai_r_be_t0, ai_risk_governance_priority__bridge_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(ai_r_be_t4, ai_risk_governance_priority__bridge_reading, base_extractiveness, 4, 0.33).
narrative_ontology:measurement(ai_r_be_t8, ai_risk_governance_priority__bridge_reading, base_extractiveness, 8, 0.37).
narrative_ontology:measurement(ai_r_be_t12, ai_risk_governance_priority__bridge_reading, base_extractiveness, 12, 0.4).
narrative_ontology:measurement(ai_r_be_t16, ai_risk_governance_priority__bridge_reading, base_extractiveness, 16, 0.43).
narrative_ontology:measurement(ai_r_be_t20, ai_risk_governance_priority__bridge_reading, base_extractiveness, 20, 0.46).
narrative_ontology:measurement(ai_r_be_t24, ai_risk_governance_priority__bridge_reading, base_extractiveness, 24, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(ai_r_su_t0, ai_risk_governance_priority__bridge_reading, suppression_requirement, 0, 0.24).
narrative_ontology:measurement(ai_r_su_t4, ai_risk_governance_priority__bridge_reading, suppression_requirement, 4, 0.27).
narrative_ontology:measurement(ai_r_su_t8, ai_risk_governance_priority__bridge_reading, suppression_requirement, 8, 0.3).
narrative_ontology:measurement(ai_r_su_t12, ai_risk_governance_priority__bridge_reading, suppression_requirement, 12, 0.33).
narrative_ontology:measurement(ai_r_su_t16, ai_risk_governance_priority__bridge_reading, suppression_requirement, 16, 0.36).
narrative_ontology:measurement(ai_r_su_t20, ai_risk_governance_priority__bridge_reading, suppression_requirement, 20, 0.39).
narrative_ontology:measurement(ai_r_su_t24, ai_risk_governance_priority__bridge_reading, suppression_requirement, 24, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_risk_governance_priority__bridge_reading, information_standard).
narrative_ontology:affects_constraint(ai_risk_governance_priority__bridge_reading, ai_risk_governance_priority__existential_risk_reading).
narrative_ontology:affects_constraint(ai_risk_governance_priority__bridge_reading, ai_risk_governance_priority__near_term_harms_reading).

% DUAL FORMULATION NOTE:
% The three readings of kernel ai_risk_governance_priority form one constraint family: each is a separate epsilon-invariant story over the same referent (the standing AI risk governance arrangement), linked because the bridge reading's institutional success changes the resource and legitimacy environment of both poles. They are never averaged into one story (DP-001).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
