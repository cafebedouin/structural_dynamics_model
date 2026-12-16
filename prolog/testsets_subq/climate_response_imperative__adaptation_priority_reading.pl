% ============================================================================
% CONSTRAINT STORY: climate_response_imperative__adaptation_priority_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_response_imperative__adaptation_priority_reading, []).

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
 *   constraint_id: climate_response_imperative__adaptation_priority_reading
 *   human_readable: Adaptation-First Climate Response Imperative
 *   domain: political/climate/intergenerational
 *
 * SUMMARY:
 *   The climate response imperative read through adaptation priority: the
 *   response is primarily resilience-building and damage reduction in exposed
 *   regions, with mitigation treated as aspirational. The reading is not a
 *   strawman. Adaptation protects people from harm that is already arriving,
 *   and the people least responsible for emissions are the most exposed. The
 *   structural delta is the vicious circle: developing nations enter the
 *   victim set through immediate capital requirements they cannot meet,
 *   borrowing for protection against damages they did not cause while the
 *   mitigation that would reduce future damages is deferred. The interval
 *   0-30 is read as 1992-2022, from the founding of the UNFCCC to the mature
 *   adaptation finance architecture.
 *
 * KEY AGENTS:
 *   - donor_country_governments: agenda setter (institutional/mobile) - funds the architecture, defers mitigation and liability
 *   - multilateral_concessional_lenders: agenda setter and beneficiary (institutional/mobile) - administers the pipeline, holds repayment claims
 *   - resilience_contractor_firms: beneficiary (organized/mobile) - procurement revenue
 *   - humanitarian_resilience_ngos: beneficiary (organized/constrained) - mandate and funding alongside genuine service
 *   - climate_vulnerable_nation_governments: primary target (moderate/constrained) - must borrow for protection
 *   - low_lying_coastal_communities: target (powerless/trapped) - absorbs realized losses
 *   - subsistence_agrarian_households: target (powerless/trapped) - immediate exposure
 *   - future_generations: target (powerless/trapped) - inherits debt and deferred mitigation
 *   - climate_justice_coalitions: excluded (organized/constrained) - would argue for grants, mitigation-first, reparations
 *   - climate_finance_watchdogs: analytical observer (analytical/analytical) - compares stated purpose with recorded terms
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_response_imperative__adaptation_priority_reading, 0.62).
domain_priors:suppression_score(climate_response_imperative__adaptation_priority_reading, 0.48).
domain_priors:theater_ratio(climate_response_imperative__adaptation_priority_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_response_imperative__adaptation_priority_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(climate_response_imperative__adaptation_priority_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(climate_response_imperative__adaptation_priority_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_response_imperative__adaptation_priority_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(climate_response_imperative__adaptation_priority_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_response_imperative__adaptation_priority_reading, tangled_rope).
narrative_ontology:human_readable(climate_response_imperative__adaptation_priority_reading, "Adaptation-First Climate Response Imperative").
narrative_ontology:topic_domain(climate_response_imperative__adaptation_priority_reading, "political/climate/intergenerational").

domain_priors:requires_active_enforcement(climate_response_imperative__adaptation_priority_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_response_imperative__adaptation_priority_reading, '97481429-161e-4d64-a319-6d990fa49998').
narrative_ontology:cs_kernel_codification('97481429-161e-4d64-a319-6d990fa49998', distributed).
narrative_ontology:cs_authority_grounding('97481429-161e-4d64-a319-6d990fa49998', distributed).
narrative_ontology:cs_reading_relation('97481429-161e-4d64-a319-6d990fa49998', climate_response_imperative__mitigation_priority_reading, coexists_with).
narrative_ontology:cs_reading_relation('97481429-161e-4d64-a319-6d990fa49998', climate_response_imperative__degrowth_reading, influences).
narrative_ontology:cs_axiom('97481429-161e-4d64-a319-6d990fa49998', foundational, present_harm_grounds_response_priority).
narrative_ontology:cs_axiom_status(present_harm_grounds_response_priority, holdable).
narrative_ontology:cs_axiom_grounding('97481429-161e-4d64-a319-6d990fa49998', present_harm_grounds_response_priority, deontological).
narrative_ontology:cs_axiom('97481429-161e-4d64-a319-6d990fa49998', secondary, mitigation_commitments_are_non_deliverable).
narrative_ontology:cs_axiom_status(mitigation_commitments_are_non_deliverable, holdable).
narrative_ontology:cs_axiom_grounding('97481429-161e-4d64-a319-6d990fa49998', mitigation_commitments_are_non_deliverable, empirically_contingent).
narrative_ontology:cs_reference_frame('97481429-161e-4d64-a319-6d990fa49998', vulnerability_protection_baseline).
narrative_ontology:cs_drift_state('97481429-161e-4d64-a319-6d990fa49998', post_paris_finance_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('97481429-161e-4d64-a319-6d990fa49998', '').
narrative_ontology:cs_kernel_id(climate_response_imperative__adaptation_priority_reading, climate_response_imperative).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_response_imperative__adaptation_priority_reading, donor_country_governments).
narrative_ontology:constraint_beneficiary(climate_response_imperative__adaptation_priority_reading, multilateral_concessional_lenders).
narrative_ontology:constraint_beneficiary(climate_response_imperative__adaptation_priority_reading, resilience_contractor_firms).
narrative_ontology:constraint_beneficiary(climate_response_imperative__adaptation_priority_reading, humanitarian_resilience_ngos).
narrative_ontology:constraint_victim(climate_response_imperative__adaptation_priority_reading, climate_vulnerable_nation_governments).
narrative_ontology:constraint_victim(climate_response_imperative__adaptation_priority_reading, low_lying_coastal_communities).
narrative_ontology:constraint_victim(climate_response_imperative__adaptation_priority_reading, subsistence_agrarian_households).
narrative_ontology:constraint_victim(climate_response_imperative__adaptation_priority_reading, future_generations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Negotiate and fund the climate finance architecture. Adaptation support is cheaper politically than domestic mitigation commitments or liability for damages, so they steer the response toward resilience projects in exposed regions while mitigation pledges stay aspirational. They set eligibility rules, count loans as climate finance, and can shift terms when the political cost of doing so is low.
narrative_ontology:constraint_stakeholder(climate_response_imperative__adaptation_priority_reading, donor_country_governments, agenda_setter,
    institutional, generational, mobile, global).

% Administer the adaptation finance pipeline: they approve projects, set loan terms, and hold repayment claims on vulnerable-country budgets. Concessional windows are funded by donor governments, but debt service returns to their balance sheets. They present the terms as market discipline under scarce capital, and they can expand grant financing if shareholders direct it.
narrative_ontology:constraint_stakeholder(climate_response_imperative__adaptation_priority_reading, multilateral_concessional_lenders, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(climate_response_imperative__adaptation_priority_reading, multilateral_concessional_lenders, beneficiary).

% Win procurement for sea walls, irrigation, early warning systems, and climate-proofing contracts funded by adaptation finance. Their revenue depends on the pipeline continuing and on projects being designed and managed from donor countries. They have little stake in whether a project reduces long-run vulnerability once it meets contract specifications.
narrative_ontology:constraint_stakeholder(climate_response_imperative__adaptation_priority_reading, resilience_contractor_firms, beneficiary,
    organized, biographical, mobile, global).

% Deliver adaptation and disaster response in exposed regions, funded largely by donor governments and lenders. They genuinely serve affected communities, but their programs depend on the adaptation framing for mandate and money. Criticizing the finance structure risks the funding that lets them operate, so their voice is disciplined by their dependence.
narrative_ontology:constraint_stakeholder(climate_response_imperative__adaptation_priority_reading, humanitarian_resilience_ngos, beneficiary,
    organized, biographical, constrained, global).

% Must protect their populations with capital they do not have. Adaptation finance arrives mostly as loans, so each resilience project adds to sovereign debt service while damages keep rising. They negotiate for grants and mitigation ambition in international fora, but borrowing options are constrained by credit ratings and by donor terms.
narrative_ontology:constraint_stakeholder(climate_response_imperative__adaptation_priority_reading, climate_vulnerable_nation_governments, payer,
    moderate, generational, constrained, national).

% Live where storm surge, erosion, and salinization arrive first. Defense projects are designed elsewhere and may protect some areas while displacing others; when a project is not funded, they relocate or absorb the losses. They have almost no exit: land, kinship networks, and livelihoods are not portable.
narrative_ontology:constraint_stakeholder(climate_response_imperative__adaptation_priority_reading, low_lying_coastal_communities, payer,
    powerless, biographical, trapped, local).

% Face drought, heat, and shifting seasons with little savings or insurance. Adaptation reaches them as pilots, loans, or seed packages whose terms they do not set. Their immediate horizon makes long-run planning a luxury, and leaving the land is the only alternative when a season fails.
narrative_ontology:constraint_stakeholder(climate_response_imperative__adaptation_priority_reading, subsistence_agrarian_households, payer,
    powerless, immediate, trapped, local).

% Cannot speak or negotiate, but they inherit the debt service, the deferred mitigation, and the changed climate. Every loan taken for adaptation today and every ton not mitigated now shows up in their conditions. They have no exit from the arrangement at all.
narrative_ontology:constraint_stakeholder(climate_response_imperative__adaptation_priority_reading, future_generations, payer,
    powerless, civilizational, trapped, universal).

% Organize for grant-based finance, mitigation-first policy, and reparations for historical emissions. They argue that adaptation-first financing converts a responsibility into a debt relationship and that the people least responsible bear the highest costs. They are present at negotiations but outside the finance governance seats that set terms.
narrative_ontology:constraint_stakeholder(climate_response_imperative__adaptation_priority_reading, climate_justice_coalitions, excluded,
    organized, generational, constrained, global).

% Track whether announced adaptation finance is delivered, whether it is grants or loans, and whether it reaches the communities it claims to serve. They publish gap analyses and debt-incidence studies. They neither receive nor pay the flows, which lets them compare the stated purpose with the recorded terms.
narrative_ontology:constraint_stakeholder(climate_response_imperative__adaptation_priority_reading, climate_finance_watchdogs, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_response_imperative__adaptation_priority_reading, multilateral_concessional_lenders).
narrative_ontology:fixing_cost_class(climate_response_imperative__adaptation_priority_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Directs shared resources to reducing harm where climate damage is already occurring: early warning, coastal protection, water systems, drought-resistant agriculture. Adaptation knowledge and infrastructure are shared goods, and someone must organize delivery when damages arrive before mitigation can prevent them.
% TRANSFER_FUNCTION: Moves public and concessional capital from donor countries and lending institutions into adaptation projects in vulnerable countries, mostly as loans and procured contracts. Repayment obligations, procurement margins, and debt service flow back to lenders, contractor firms, and donor governments; the averted damage stays with the exposed populations.
% ABSENT_VOICES: Future generations cannot speak at all; communities whose defenses are designed elsewhere are rarely in the room where terms are set; climate justice coalitions argue for grant finance, mitigation-first policy, and reparations but sit outside the finance governance seats.
% DISAPPEARANCE_RATIONALE: The adaptation finance architecture is institutional: loan agreements, procurement chains, project pipelines, and negotiating blocs would all reorganize if it vanished. Some resilience work would continue through community-led and grant-funded alternatives, the debt relationships would unwind, and the political case for mitigation would face a different landscape. Exposed populations would lose both the protection and the obligations.
% FOUNDING_PROBLEM: Climate damages arrive before mitigation can prevent them, and the people least responsible for emissions have the fewest resources to protect themselves.
% FOUNDING_PROBLEM_CORROBORATION: The IPCC assessment reports and the UNEP Adaptation Gap Report, both outside the benefiting set, attest that damages and the adaptation finance gap are live and growing. No party outside the arrangement attests that adaptation-first financing has resolved the problem; vulnerable-country negotiators and climate justice coalitions attest the opposite, that the financing structure reproduces the vulnerability it addresses.
narrative_ontology:disappearance_verdict(climate_response_imperative__adaptation_priority_reading, world_rearranges).
narrative_ontology:founding_problem_status(climate_response_imperative__adaptation_priority_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_response_imperative__adaptation_priority_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_response_imperative__adaptation_priority_reading, 'none', 1).
narrative_ontology:epsilon_provenance(climate_response_imperative__adaptation_priority_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_response_imperative__adaptation_priority_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_response_imperative__adaptation_priority_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_response_imperative__adaptation_priority_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are independent authored facts. I claim tangled_rope because the arrangement has a real coordination function (protection of the exposed) and a real asymmetric transfer (loan-based finance, deferred mitigation, concentrated procurement). The metrics describe operation at the end of the interval: extractiveness 0.62 because repayment obligations and deferred mitigation fall on the least responsible; suppression 0.48 because compliance runs through debt terms, conditionality, and the absence of grant alternatives rather than overt coercion; theater 0.55 because adaptation finance is routinely counted as loans and branded resilience while delivery lags; accessibility collapse 0.52 because grant-based, community-led, mitigation-first, and reparations alternatives are articulated but not available at scale; resistance 0.55 because vulnerable-country negotiators and justice coalitions contest the terms while still depending on the protection. The three temporal series share one grid (0, 6, 12, 18, 24, 30). Fixing cost is prohibitive: grants plus real mitigation are affordable in absolute terms, but removal would displace the donor, lender, and contractor coalition, so the cost to whoever could fix it exceeds what they would gain.
 *
 * PERSPECTIVAL GAP:
 *   From the donor and lender seats the arrangement is practical coordination under scarce capital: adaptation protects the exposed, and loans discipline projects. From the vulnerable-government and community seats the same arrangement is a requirement to borrow against future damages while the mitigation that would reduce those damages is deferred. Contractor and NGO seats see a pipeline that funds real work and their own continuity. Future generations see only the inheritance. The engine computes these seat differences from power, exit, and role; they are not asserted as types here.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where value flows toward an agent: donor governments (political relief from mitigation commitments and liability), lenders (repayment claims and pipeline administration), contractor firms (procurement revenue), and humanitarian NGOs (mandate and funding). Victims are declared where cost lands: vulnerable nation governments (sovereign debt service), coastal communities and agrarian households (realized damages and displacement), and future generations (deferred mitigation and inherited debt). Exit options modulate the derivation: trapped seats sit nearer the full-target end, while mobile beneficiary seats sit nearer the beneficiary end. No overrides are declared because the structural declarations already distinguish these seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether adaptation-first financing is coordination protecting people or extraction through debt and deferred mitigation. The data support both at once: genuine protection delivered through an architecture that transfers repayment obligations to the victims. Tangled rope names the hybrid instead of collapsing it into pure coordination or pure extraction. The receipt surface records where gains land: the lending institutions' repayment claims, with contractor firms and donor governments as secondary receivers. If the protection were purely theatrical, the case would shift toward snare; if finance were grant-based and mitigation delivered, the same protection would remain without the transfer.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_adaptation_priority,
    'This constraint is the adaptation_priority_reading of the climate_response_imperative kernel. Which structural elements depend on the reading choice, and what would the sibling readings change?',
    'Compare the three readings'' constraint stories: shared kernel, different epsilon referents, different victim and beneficiary sets.',
    'The mitigation_priority_reading would locate the response in emissions reduction and place fossil-exposed communities and clean-technology capital differently in the beneficiary and victim sets; the degrowth_reading would make Global North consumption structure the payer and treat adaptation as conditional on transformation. This story''s epsilon is authored only for the adaptation-priority reading.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_adaptation_priority, conceptual, 'Kernel-reading under-determination: adaptation-priority reading of the climate response imperative.').

omega_variable(
    adaptation_mitigation_substitution,
    'Does adaptation spending substitute for mitigation, raising future damages, or does it complement mitigation?',
    'Compare adaptation-only and mixed pathways in integrated assessment models; measure whether adaptation finance displaces mitigation commitments politically or adds to them.',
    'If substitutive, the arrangement''s extractiveness from future generations is higher than measured; if complementary, the coordination function dominates and the debt structure is the remaining transfer.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(adaptation_mitigation_substitution, empirical, 'Whether adaptation-first response raises or lowers total climate damage.').

omega_variable(
    loan_grant_incidence,
    'Is the loan-based structure of adaptation finance a binding constraint on vulnerable countries or a manageable cost of scarce capital?',
    'Debt-incidence analysis of adaptation loans against sovereign repayment capacity, compared with grant-financed adaptation outcomes.',
    'If binding, the victim set''s debt burden is a primary transfer channel and the arrangement sits closer to a snare; if manageable, the transfer is secondary to the protection delivered.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(loan_grant_incidence, empirical, 'Whether adaptation loans constitute the main cost borne by exposed nations.').

omega_variable(
    intergenerational_weighting,
    'How should averted present harm be weighed against deferred future harm and inherited debt?',
    'None empirically; this is a normative parameter (discount rate, urgency of present harm) that different parties set differently.',
    'High present-harm weight supports the adaptation reading''s priority; high future-harm weight supports mitigation-first or transformation readings.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(intergenerational_weighting, preference, 'Normative weighting of present versus future harm.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_response_imperative__adaptation_priority_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_response_imperative__adaptation_priority_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(clim_tr_t6, climate_response_imperative__adaptation_priority_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement(clim_tr_t12, climate_response_imperative__adaptation_priority_reading, theater_ratio, 12, 0.35).
narrative_ontology:measurement(clim_tr_t18, climate_response_imperative__adaptation_priority_reading, theater_ratio, 18, 0.42).
narrative_ontology:measurement(clim_tr_t24, climate_response_imperative__adaptation_priority_reading, theater_ratio, 24, 0.49).
narrative_ontology:measurement(clim_tr_t30, climate_response_imperative__adaptation_priority_reading, theater_ratio, 30, 0.55).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_response_imperative__adaptation_priority_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(clim_be_t6, climate_response_imperative__adaptation_priority_reading, base_extractiveness, 6, 0.35).
narrative_ontology:measurement(clim_be_t12, climate_response_imperative__adaptation_priority_reading, base_extractiveness, 12, 0.42).
narrative_ontology:measurement(clim_be_t18, climate_response_imperative__adaptation_priority_reading, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(clim_be_t24, climate_response_imperative__adaptation_priority_reading, base_extractiveness, 24, 0.57).
narrative_ontology:measurement(clim_be_t30, climate_response_imperative__adaptation_priority_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_response_imperative__adaptation_priority_reading, suppression_requirement, 0, 0.22).
narrative_ontology:measurement(clim_su_t6, climate_response_imperative__adaptation_priority_reading, suppression_requirement, 6, 0.28).
narrative_ontology:measurement(clim_su_t12, climate_response_imperative__adaptation_priority_reading, suppression_requirement, 12, 0.34).
narrative_ontology:measurement(clim_su_t18, climate_response_imperative__adaptation_priority_reading, suppression_requirement, 18, 0.39).
narrative_ontology:measurement(clim_su_t24, climate_response_imperative__adaptation_priority_reading, suppression_requirement, 24, 0.44).
narrative_ontology:measurement(clim_su_t30, climate_response_imperative__adaptation_priority_reading, suppression_requirement, 30, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_response_imperative__adaptation_priority_reading, resource_allocation).
narrative_ontology:affects_constraint(climate_response_imperative__adaptation_priority_reading, mitigation_priority_reading).
narrative_ontology:affects_constraint(climate_response_imperative__adaptation_priority_reading, degrowth_reading).

% DUAL FORMULATION NOTE:
% Constraint family: climate_response_imperative. The three readings share a kernel but have distinct epsilon referents and victim sets. This adaptation-priority reading is linked to mitigation_priority_reading (competing live position) and degrowth_reading (structural critique it pressures). The decomposition follows the epsilon-invariance principle: the readings differ in what the response is and who bears costs, so they are separate constraints, not measurement variants of one.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
