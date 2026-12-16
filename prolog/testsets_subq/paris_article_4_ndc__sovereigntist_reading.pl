% ============================================================================
% CONSTRAINT STORY: paris_article_4_ndc__sovereigntist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_paris_article_4_ndc__sovereigntist_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: paris_article_4_ndc__sovereigntist_reading
 *   human_readable: Paris Article 4 NDC Pledge Architecture (Sovereigntist Reading)
 *   domain: international_climate_governance
 *
 * SUMMARY:
 *   Article 4 of the Paris Agreement requires each party to prepare,
 *   communicate, and maintain a nationally determined contribution, with a
 *   progression expectation and a five-year cycle, but no binding content. In
 *   the sovereigntist reading this is the design's virtue: the pledge form
 *   preserves each state's authority over its energy mix, development path,
 *   and industrial policy, and the treaty's exit and revision provisions keep
 *   that authority intact. The coordination value is real: a universal
 *   registry, a transparency framework, a global stocktake, and a shared
 *   expectation structure. Enforcement is thin and thinning: the compliance
 *   committee cannot impose consequences, the stocktake produces exhortation,
 *   and major emitters periodically defect. The measured extraction is not a
 *   fee; it is the distribution of residual risk. Preserved discretion for
 *   incumbents means deferred adjustment, and the deferred cost lands on
 *   states with the least capacity to adapt and on generations not yet seated
 *   at the table.
 *
 * KEY AGENTS:
 *   - high_emitting_incumbent_states: Primary beneficiary (institutional/mobile) â set their own NDC content, retain exit and revision rights, avoid near-term adjustment
 *   - fossil_dependent_economies: Beneficiary (organized/arbitrage) â use self-determination to preserve development pathways
 *   - fossil_fuel_incumbents: Beneficiary (powerful/mobile) â no direct obligation, protected by weak content
 *   - climate_vulnerable_states: Primary target (moderate/constrained) â bear residual risk, lack exit from the consequences
 *   - future_generations: Target (powerless/trapped) â inherit deferred adjustment with no seat
 *   - unfccc_secretariat: Administrator (organized/constrained) â runs registry, transparency, stocktake; no authority over content
 *   - domestic_climate_movements: Excluded (moderate/constrained) â object but are mediated through domestic politics
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(paris_article_4_ndc__sovereigntist_reading, 0.3).
domain_priors:suppression_score(paris_article_4_ndc__sovereigntist_reading, 0.18).
domain_priors:theater_ratio(paris_article_4_ndc__sovereigntist_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(paris_article_4_ndc__sovereigntist_reading, extractiveness, 0.3).
narrative_ontology:constraint_metric(paris_article_4_ndc__sovereigntist_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(paris_article_4_ndc__sovereigntist_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(paris_article_4_ndc__sovereigntist_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(paris_article_4_ndc__sovereigntist_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(paris_article_4_ndc__sovereigntist_reading, tangled_rope).
narrative_ontology:human_readable(paris_article_4_ndc__sovereigntist_reading, "Paris Article 4 NDC Pledge Architecture (Sovereigntist Reading)").
narrative_ontology:topic_domain(paris_article_4_ndc__sovereigntist_reading, "international_climate_governance").

domain_priors:requires_active_enforcement(paris_article_4_ndc__sovereigntist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(paris_article_4_ndc__sovereigntist_reading, '85301733-d24f-4302-9372-285404bb8cc8').
narrative_ontology:cs_kernel_codification('85301733-d24f-4302-9372-285404bb8cc8', fixed_text).
narrative_ontology:cs_authority_grounding('85301733-d24f-4302-9372-285404bb8cc8', distributed).
narrative_ontology:cs_reading_relation('85301733-d24f-4302-9372-285404bb8cc8', paris_article_4_ndc__supranational_reading, coexists_with).
narrative_ontology:cs_reading_relation('85301733-d24f-4302-9372-285404bb8cc8', paris_article_4_ndc__equity_reading, influences).
narrative_ontology:cs_axiom('85301733-d24f-4302-9372-285404bb8cc8', foundational, mitigation_content_is_nationally_determined).
narrative_ontology:cs_axiom_status(mitigation_content_is_nationally_determined, holdable).
narrative_ontology:cs_axiom_grounding('85301733-d24f-4302-9372-285404bb8cc8', mitigation_content_is_nationally_determined, deontological).
narrative_ontology:cs_axiom('85301733-d24f-4302-9372-285404bb8cc8', secondary, pledge_transparency_is_sufficient_accountability).
narrative_ontology:cs_axiom_status(pledge_transparency_is_sufficient_accountability, holdable).
narrative_ontology:cs_axiom_grounding('85301733-d24f-4302-9372-285404bb8cc8', pledge_transparency_is_sufficient_accountability, instrumental).
narrative_ontology:cs_reference_frame('85301733-d24f-4302-9372-285404bb8cc8', universal_pledge_and_review_architecture).
narrative_ontology:cs_drift_state('85301733-d24f-4302-9372-285404bb8cc8', post_global_stocktake_ratchet_era, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('85301733-d24f-4302-9372-285404bb8cc8', '').
narrative_ontology:cs_kernel_id(paris_article_4_ndc__sovereigntist_reading, paris_article_4_ndc).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(paris_article_4_ndc__sovereigntist_reading, fossil_dependent_economies).
narrative_ontology:constraint_beneficiary(paris_article_4_ndc__sovereigntist_reading, high_emitting_incumbent_states).
narrative_ontology:constraint_beneficiary(paris_article_4_ndc__sovereigntist_reading, fossil_fuel_incumbents).
narrative_ontology:constraint_victim(paris_article_4_ndc__sovereigntist_reading, climate_vulnerable_states).
narrative_ontology:constraint_victim(paris_article_4_ndc__sovereigntist_reading, future_generations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write their own NDC content and can revise it upward or downward, or withdraw entirely under the treaty's exit article. The non-binding character of the content lets them keep near-term adjustment costs low while appearing cooperative; they collect the deferral benefit and bear little of the physical risk.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__sovereigntist_reading, high_emitting_incumbent_states, beneficiary,
    institutional, generational, mobile, global).

% Use the self-determined pledge form to preserve development pathways built on fossil revenue, conditioning ambition on finance and technology support and pacing their NDC to domestic growth needs. They can exploit the differentiation regime to justify slower schedules without formally defecting.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__sovereigntist_reading, fossil_dependent_economies, beneficiary,
    organized, generational, arbitrage, national).

% Face no direct obligation from the pledge architecture; their exposure runs through domestic policy shaped by NDC targets. Weak content and atrophied enforcement leave their asset base and political access intact, and they can relocate capital and lobbying across jurisdictions.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__sovereigntist_reading, fossil_fuel_incumbents, beneficiary,
    powerful, biographical, mobile, global).

% Submit NDCs with limited capacity, absorb adaptation costs from emissions they did not produce, and press for ambition through moral suasion, stocktake interventions, and advisory litigation. Exiting the arrangement would forfeit the only transparency channel they have; remaining means bearing the residual risk while pledges are not delivered.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__sovereigntist_reading, climate_vulnerable_states, payer,
    moderate, generational, constrained, global).

% Inherit the cumulative emissions and the deferred adjustment. They have no seat when NDC content is registered, no ability to revise it, and no exit from the consequences; their costs are the residual that the pledge architecture leaves unassigned.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__sovereigntist_reading, future_generations, payer,
    powerless, generational, trapped, universal).

% Administers the NDC registry, the transparency framework, and the global stocktake cycle; convenes the process and records pledges. It can shape the agenda and the comparability of pledges but holds no authority over their content and cannot impose consequences for non-delivery.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__sovereigntist_reading, unfccc_secretariat, agenda_setter,
    organized, generational, constrained, global).

% Lobby their own governments to raise NDC ambition and hold them to pledges, and would object that self-determination lets incumbents set the pace. They are not seated where NDC content is determined; their voice is mediated entirely through domestic politics and litigation.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__sovereigntist_reading, domestic_climate_movements, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(paris_article_4_ndc__sovereigntist_reading, high_emitting_incumbent_states).
narrative_ontology:fixing_cost_class(paris_article_4_ndc__sovereigntist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a universal, comparable, regularly revised pledging architecture so states can form expectations about each other's mitigation effort, compare plans transparently, and adjust course without ceding authority over energy mix, industrial policy, or development path.
% TRANSFER_FUNCTION: Moves the burden of adjustment, and the residual climate risk, from high-emitting incumbents and fossil-dependent economies onto climate-vulnerable states and future generations; moves agenda authority to national governments; moves modest and contested finance flows from developed to developing states.
% ABSENT_VOICES: Future generations and populations of low-capacity vulnerable states have no seat when NDC content is registered; constituencies favoring binding commitments are structurally excluded from the self-determination process; domestic climate movements are heard only through their own governments.
% DISAPPEARANCE_RATIONALE: The registry, transparency framework, stocktake cycle, and the diplomatic expectation structure would have to be reassembled from something else, and vulnerable states would lose their only comparability channel. Sovereigntists predict that mitigation behavior itself would barely change, which is precisely the claim that the accountability architecture, not the constraint, is what would rearrange.
% FOUNDING_PROBLEM: The Kyoto Protocol's top-down binding targets failed on participation: the United States never ratified and Canada withdrew, so a universal agreement required a form that major emitters would join while retaining authority over their energy policy.
% FOUNDING_PROBLEM_CORROBORATION: The Paris text and subsequent COP decisions attest the participation design; independent assessments from outside the benefiting parties (UNEP Emissions Gap Reports, IPCC AR6, Climate Action Tracker) attest that the adequacy problem the arrangement was meant to address remains open. Vulnerable-state negotiators attest the founding problem has shifted from participation to delivery, while incumbent parties attest it is still live and the pledge form is the only viable answer.
narrative_ontology:disappearance_verdict(paris_article_4_ndc__sovereigntist_reading, world_rearranges).
narrative_ontology:founding_problem_status(paris_article_4_ndc__sovereigntist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(paris_article_4_ndc__sovereigntist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(paris_article_4_ndc__sovereigntist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(paris_article_4_ndc__sovereigntist_reading, 0.3, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(paris_article_4_ndc__sovereigntist_reading_tests).
:- end_tests(paris_article_4_ndc__sovereigntist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low at the base (0.30) because the arrangement imposes no fee and no binding target; what it extracts is the deferral of adjustment, measured as the gap between pledged and required mitigation. The series rises from 0.10 at adoption to 0.30 as implementation gaps accumulate. Suppression is low (0.18): no state is coerced into a target, and exit is legal. Theater is moderate and rising (0.45): pledge rituals, stocktake communiquÃ©s, and review cycles are functional as information but increasingly substitute for delivery. Accessibility collapse is low (0.30) because revision, withdrawal, and alternative forums remain open. Resistance is moderate (0.35): it comes from vulnerable states and movements demanding more, and from incumbents resisting the ratchet. All three temporal series share one seven-point grid; points after the observation horizon are marked projected rather than observed.
 *
 * PERSPECTIVAL GAP:
 *   From the incumbent-state seat the NDC is a cheap planning and reputational instrument; from the vulnerable-state seat the same instrument is the only comparability channel and delivers far less than the physical risk demands; from the secretariat seat it is a procedural accomplishment; from the fossil-incumbent seat it is a policy risk to be managed through NDC design; from the future-generations seat it is a deferral mechanism. The engine computes these seat differences from power and exit, not from the authored prose.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the low-d end: incumbent states and fossil capital collect discretion and avoided adjustment while controlling the pace of their own pledges. Victims sit near the high-d end: vulnerable states and future generations bear costs they cannot decline and cannot exit, which amplifies effective extraction despite the low base value. The secretariat is a symmetric administrator (procedural gains, no content authority); excluded movements are targets without a seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The NDC mandate was to solve participation, not mitigation directly. If participation is achieved while adequacy is not, the mandate has partly outlived its function: pledges and reviews continue while the problem persists. The classification as tangled_rope rather than piton records that concentrated beneficiaries (incumbent states and fossil capital) still capture real value from the arrangement's weakness, which distinguishes an extractive structure from an inertial vestige. Were those beneficiaries absent, the rising theater ratio and the atrophy of enforcement capacity would read as piton instead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading of the paris_article_4_ndc kernel (the sovereigntist reading). Where is the disagreement with the sibling readings located structurally?',
    'Compare the three reading files: the supranational reading would tighten exit options and raise suppression and accessibility collapse; the equity reading would re-cut the beneficiary and victim sets along developed/developing lines rather than incumbent/vulnerable lines.',
    'If a sibling reading carries the more accurate structural description, this reading''s low extractiveness and mobile exits understate the coercion and the asymmetric burden; if this reading is accurate, the siblings overstate the bindingness of the arrangement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading under-determination among the three readings of Article 4.').

omega_variable(
    voluntary_form_vs_operative_pressure,
    'Is the NDC form genuinely non-coercive, or does the transparency-and-stocktake machinery exert real coercive pressure despite the absence of binding content?',
    'Observe whether parties raise NDCs under naming pressure beyond what domestic politics would have produced; compare NDC revisions after stocktake cycles against counterfactual domestic trajectories.',
    'If the machinery operates as coercion in practice, suppression and accessibility collapse should be higher and the classification shifts toward a more extractive type; if not, the low-suppression profile is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(voluntary_form_vs_operative_pressure, empirical, 'Whether pledge-and-review pressure is coercive in practice.').

omega_variable(
    founding_problem_status_uncertainty,
    'Is the founding problem (universal participation) live, or has it been solved in form while the adequacy problem persists?',
    'Track aggregate emissions against the NDC pledges and against the stocktake''s conclusions over successive cycles.',
    'If dead, the arrangement persists as a form without function and the mismatch consumer should flag capture; if live, the arrangement is still doing its coordinating work.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(founding_problem_status_uncertainty, empirical, 'Whether the NDC''s founding problem is live or outlived.').

omega_variable(
    future_generations_standing,
    'Do future generations count as a party whose costs enter the extraction measure, or as an externality outside the constraint''s scope?',
    'A normative choice about the accounting boundary: whether extraction is measured over those alive and seated, or over all those affected.',
    'Counting future generations raises effective extraction and moves the arrangement''s directionality toward the target end; excluding them makes the arrangement look closer to pure coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(future_generations_standing, preference, 'Accounting boundary for intergenerational costs.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(paris_article_4_ndc__sovereigntist_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pari_tr_t0, paris_article_4_ndc__sovereigntist_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement_basis(pari_tr_t0, observed).
narrative_ontology:measurement(pari_tr_t5, paris_article_4_ndc__sovereigntist_reading, theater_ratio, 5, 0.22).
narrative_ontology:measurement_basis(pari_tr_t5, observed).
narrative_ontology:measurement(pari_tr_t10, paris_article_4_ndc__sovereigntist_reading, theater_ratio, 10, 0.3).
narrative_ontology:measurement_basis(pari_tr_t10, observed).
narrative_ontology:measurement(pari_tr_t15, paris_article_4_ndc__sovereigntist_reading, theater_ratio, 15, 0.36).
narrative_ontology:measurement_basis(pari_tr_t15, projected).
narrative_ontology:measurement(pari_tr_t20, paris_article_4_ndc__sovereigntist_reading, theater_ratio, 20, 0.4).
narrative_ontology:measurement_basis(pari_tr_t20, projected).
narrative_ontology:measurement(pari_tr_t25, paris_article_4_ndc__sovereigntist_reading, theater_ratio, 25, 0.43).
narrative_ontology:measurement_basis(pari_tr_t25, projected).
narrative_ontology:measurement(pari_tr_t30, paris_article_4_ndc__sovereigntist_reading, theater_ratio, 30, 0.45).
narrative_ontology:measurement_basis(pari_tr_t30, projected).

% Extraction over time
narrative_ontology:measurement(pari_be_t0, paris_article_4_ndc__sovereigntist_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement_basis(pari_be_t0, observed).
narrative_ontology:measurement(pari_be_t5, paris_article_4_ndc__sovereigntist_reading, base_extractiveness, 5, 0.14).
narrative_ontology:measurement_basis(pari_be_t5, observed).
narrative_ontology:measurement(pari_be_t10, paris_article_4_ndc__sovereigntist_reading, base_extractiveness, 10, 0.2).
narrative_ontology:measurement_basis(pari_be_t10, observed).
narrative_ontology:measurement(pari_be_t15, paris_article_4_ndc__sovereigntist_reading, base_extractiveness, 15, 0.24).
narrative_ontology:measurement_basis(pari_be_t15, projected).
narrative_ontology:measurement(pari_be_t20, paris_article_4_ndc__sovereigntist_reading, base_extractiveness, 20, 0.27).
narrative_ontology:measurement_basis(pari_be_t20, projected).
narrative_ontology:measurement(pari_be_t25, paris_article_4_ndc__sovereigntist_reading, base_extractiveness, 25, 0.29).
narrative_ontology:measurement_basis(pari_be_t25, projected).
narrative_ontology:measurement(pari_be_t30, paris_article_4_ndc__sovereigntist_reading, base_extractiveness, 30, 0.3).
narrative_ontology:measurement_basis(pari_be_t30, projected).

% Suppression requirement over time
narrative_ontology:measurement(pari_su_t0, paris_article_4_ndc__sovereigntist_reading, suppression_requirement, 0, 0.08).
narrative_ontology:measurement_basis(pari_su_t0, observed).
narrative_ontology:measurement(pari_su_t5, paris_article_4_ndc__sovereigntist_reading, suppression_requirement, 5, 0.14).
narrative_ontology:measurement_basis(pari_su_t5, observed).
narrative_ontology:measurement(pari_su_t10, paris_article_4_ndc__sovereigntist_reading, suppression_requirement, 10, 0.2).
narrative_ontology:measurement_basis(pari_su_t10, observed).
narrative_ontology:measurement(pari_su_t15, paris_article_4_ndc__sovereigntist_reading, suppression_requirement, 15, 0.22).
narrative_ontology:measurement_basis(pari_su_t15, projected).
narrative_ontology:measurement(pari_su_t20, paris_article_4_ndc__sovereigntist_reading, suppression_requirement, 20, 0.2).
narrative_ontology:measurement_basis(pari_su_t20, projected).
narrative_ontology:measurement(pari_su_t25, paris_article_4_ndc__sovereigntist_reading, suppression_requirement, 25, 0.19).
narrative_ontology:measurement_basis(pari_su_t25, projected).
narrative_ontology:measurement(pari_su_t30, paris_article_4_ndc__sovereigntist_reading, suppression_requirement, 30, 0.18).
narrative_ontology:measurement_basis(pari_su_t30, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(paris_article_4_ndc__sovereigntist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(paris_article_4_ndc__sovereigntist_reading, paris_article_4_ndc__supranational_reading).
narrative_ontology:affects_constraint(paris_article_4_ndc__sovereigntist_reading, paris_article_4_ndc__equity_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the paris_article_4_ndc kernel: the sovereigntist, supranational, and equity readings are separate constraints with distinct epsilon values, beneficiary/victim structures, and exit profiles; they are linked because each is cited as evidence in disputes over the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
