% ============================================================================
% CONSTRAINT STORY: wto_dsb_authority__advisory_coordination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_wto_dsb_authority__advisory_coordination_reading, []).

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
 *   constraint_id: wto_dsb_authority__advisory_coordination_reading
 *   human_readable: WTO Dispute Settlement Body as Advisory Coordination (member-state discretion reading)
 *   domain: international_law/trade_governance/institutional_legitimacy
 *
 * SUMMARY:
 *   The WTO Dispute Settlement Body hears complaints that a member has
 *   violated a covered agreement and produces panel (and formerly appellate)
 *   reports that are adopted unless members reverse-consensus reject them.
 *   This story is the advisory-coordination reading of the wto_dsb_authority
 *   kernel: the reports are expert opinions that structure negotiation, and
 *   member states retain ultimate policy discretion. On this reading the
 *   institution is not a court with a bailiff but an information and
 *   focal-point service: it clarifies obligations, shifts the burden of
 *   justification, and gives governments a way to settle without losing face.
 *   The structural claim authored here is tangled rope: genuine coordination
 *   exists, and asymmetric extraction runs through the same machinery,
 *   because a member without retaliation capacity cannot make a favorable
 *   finding stick against a powerful respondent, while a powerful member can
 *   treat the same opinions as optional. KEY AGENTS (by structural
 *   relationship): large_market_member_governments is the primary beneficiary
 *   (powerful/arbitrage) that collects the system's leverage and can route
 *   around adverse findings; small_and_least_developed_member_governments is
 *   the primary target (powerless/constrained) that bears litigation and
 *   adjustment costs without retaliation leverage; dispute_panel_panelists
 *   (moderate/constrained) and wto_secretariat_legal_division
 *   (institutional/constrained) administer the advisory process without
 *   enforcement power; export_oriented_industries (organized/constrained) and
 *   dispute_settlement_practitioner_bar (organized/mobile) collect
 *   market-access and professional returns; civil_society_advocates
 *   (powerless/trapped) are excluded despite bearing effects. The measurement
 *   grid indexes years 1995, 2001, 2007, 2013, 2019, 2025 at time points 0,
 *   6, 12, 18, 24, 30.
 *
 * KEY AGENTS:
 *   - large_market_member_governments: Primary beneficiary (powerful/arbitrage) â collects the system's leverage and can route around adverse findings
 *   - small_and_least_developed_member_governments: Primary target (powerless/constrained) â bears litigation and adjustment costs without retaliation leverage
 *   - dispute_panel_panelists: Agenda-setter (moderate/constrained) â produces the advisory opinions but holds no enforcement power
 *   - wto_secretariat_legal_division: Agenda-setter (institutional/constrained) â administers the process and preserves institutional memory
 *   - export_oriented_industries: Beneficiary (organized/constrained) â uses findings as market-access leverage
 *   - dispute_settlement_practitioner_bar: Beneficiary (organized/mobile) â earns from procedural and interpretive complexity
 *   - civil_society_advocates: Excluded (powerless/trapped) â affected but without standing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(wto_dsb_authority__advisory_coordination_reading, 0.42).
domain_priors:suppression_score(wto_dsb_authority__advisory_coordination_reading, 0.24).
domain_priors:theater_ratio(wto_dsb_authority__advisory_coordination_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(wto_dsb_authority__advisory_coordination_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(wto_dsb_authority__advisory_coordination_reading, suppression_requirement, 0.24).
narrative_ontology:constraint_metric(wto_dsb_authority__advisory_coordination_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(wto_dsb_authority__advisory_coordination_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(wto_dsb_authority__advisory_coordination_reading, resistance, 0.56).

% --- Constraint claim ---
narrative_ontology:constraint_claim(wto_dsb_authority__advisory_coordination_reading, tangled_rope).
narrative_ontology:human_readable(wto_dsb_authority__advisory_coordination_reading, "WTO Dispute Settlement Body as Advisory Coordination (member-state discretion reading)").
narrative_ontology:topic_domain(wto_dsb_authority__advisory_coordination_reading, "international_law/trade_governance/institutional_legitimacy").

domain_priors:requires_active_enforcement(wto_dsb_authority__advisory_coordination_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(wto_dsb_authority__advisory_coordination_reading, 'fa9df8d9-d7ea-4506-9c41-3c662ce1a80d').
narrative_ontology:cs_kernel_codification('fa9df8d9-d7ea-4506-9c41-3c662ce1a80d', formalized).
narrative_ontology:cs_authority_grounding('fa9df8d9-d7ea-4506-9c41-3c662ce1a80d', distributed).
narrative_ontology:cs_reading_relation('fa9df8d9-d7ea-4506-9c41-3c662ce1a80d', wto_dsb_authority__binding_referee_reading, coexists_with).
narrative_ontology:cs_reading_relation('fa9df8d9-d7ea-4506-9c41-3c662ce1a80d', wto_dsb_authority__judicial_activism_reading, influences).
narrative_ontology:cs_axiom('fa9df8d9-d7ea-4506-9c41-3c662ce1a80d', foundational, member_state_ultimate_policy_discretion).
narrative_ontology:cs_axiom_status(member_state_ultimate_policy_discretion, holdable).
narrative_ontology:cs_axiom_grounding('fa9df8d9-d7ea-4506-9c41-3c662ce1a80d', member_state_ultimate_policy_discretion, conventional).
narrative_ontology:cs_axiom('fa9df8d9-d7ea-4506-9c41-3c662ce1a80d', foundational, panel_findings_advisory_not_binding).
narrative_ontology:cs_axiom_status(panel_findings_advisory_not_binding, holdable).
narrative_ontology:cs_axiom_grounding('fa9df8d9-d7ea-4506-9c41-3c662ce1a80d', panel_findings_advisory_not_binding, conventional).
narrative_ontology:cs_axiom('fa9df8d9-d7ea-4506-9c41-3c662ce1a80d', secondary, negotiated_settlement_primacy).
narrative_ontology:cs_axiom_status(negotiated_settlement_primacy, holdable).
narrative_ontology:cs_axiom_grounding('fa9df8d9-d7ea-4506-9c41-3c662ce1a80d', negotiated_settlement_primacy, instrumental).
narrative_ontology:cs_reference_frame('fa9df8d9-d7ea-4506-9c41-3c662ce1a80d', advisory_coordination_member_discretion).
narrative_ontology:cs_drift_state('fa9df8d9-d7ea-4506-9c41-3c662ce1a80d', contemporary_appellate_crisis, gap(revival_pressure, substantial, true)).
narrative_ontology:cs_created_at('fa9df8d9-d7ea-4506-9c41-3c662ce1a80d', '').
narrative_ontology:cs_kernel_id(wto_dsb_authority__advisory_coordination_reading, wto_dsb_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(wto_dsb_authority__advisory_coordination_reading, large_market_member_governments).
narrative_ontology:constraint_beneficiary(wto_dsb_authority__advisory_coordination_reading, export_oriented_industries).
narrative_ontology:constraint_beneficiary(wto_dsb_authority__advisory_coordination_reading, dispute_settlement_practitioner_bar).
narrative_ontology:constraint_victim(wto_dsb_authority__advisory_coordination_reading, small_and_least_developed_member_governments).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(wto_dsb_authority__advisory_coordination_reading, small_and_least_developed_member_governments).
narrative_ontology:constraint_victim(wto_dsb_authority__advisory_coordination_reading, large_market_member_governments).
narrative_ontology:constraint_vindicates(wto_dsb_authority__advisory_coordination_reading, member_state_sovereignty_doctrine).
narrative_ontology:constraint_vindicates(wto_dsb_authority__advisory_coordination_reading, mutually_agreed_solutions_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hear written and oral submissions and issue findings that persuade only through legal reasoning. They have no bailiff and no independent enforcement; their authority rests on governments accepting their reasoning. Their professional standing and future appointments depend on both sides treating their opinions as legitimate.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__advisory_coordination_reading, dispute_panel_panelists, agenda_setter,
    moderate, biographical, constrained, global).

% Administers the dispute process: assigns legal officers to panels, drafts working procedures and reports, and keeps the timetable. It preserves institutional memory of past findings. Its authority is derived from member-state consent and it cannot enforce its own product.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__advisory_coordination_reading, wto_secretariat_legal_division, agenda_setter,
    institutional, generational, constrained, global).

% Bring complaints when it suits them and absorb or set aside adverse findings when it does not. Their market size makes authorized retaliation credible, so settlements tend to move toward their preferred terms. They fund and staff the system but can route around it with unilateral measures or by blocking appointments.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__advisory_coordination_reading, large_market_member_governments, beneficiary,
    powerful, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(wto_dsb_authority__advisory_coordination_reading, large_market_member_governments, payer).

% Use the system to defend export interests, but litigate with thin legal capacity and cannot retaliate against a large respondent. A favorable finding can be ignored by a powerful member at little cost; an adverse finding forces adjustment or settlement on the other side's terms. Leaving the system means losing the only rules-based forum they have.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__advisory_coordination_reading, small_and_least_developed_member_governments, payer,
    powerless, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(wto_dsb_authority__advisory_coordination_reading, small_and_least_developed_member_governments, beneficiary).

% Push their governments to bring cases and use findings as leverage for market access. They gain from legal clarification that opens foreign markets, but they also bear adjustment costs when their own government is the respondent and lose access when a case settles short of their interest.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__advisory_coordination_reading, export_oriented_industries, beneficiary,
    organized, biographical, constrained, global).

% Law firms, consultants, academics, and the panelist pool earn fees and prestige from each proceeding, from the growth of interpretive complexity, and from demand for advisory opinions. They can move to other international tribunals if this forum contracts.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__advisory_coordination_reading, dispute_settlement_practitioner_bar, beneficiary,
    organized, biographical, mobile, global).

% Public-interest groups, unions, and environmental coalitions affected by trade findings but without standing in the panel process. Amicus submissions are accepted only at panel discretion. They cannot appeal an interpretation and their objections are registered outside the room where settlements are negotiated.
narrative_ontology:constraint_stakeholder(wto_dsb_authority__advisory_coordination_reading, civil_society_advocates, excluded,
    powerless, biographical, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(wto_dsb_authority__advisory_coordination_reading, large_market_member_governments).
narrative_ontology:fixing_cost_class(wto_dsb_authority__advisory_coordination_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared interpretation of WTO obligations on request, reducing uncertainty about what the agreements require and giving governments a neutral focal point around which negotiated settlements can form without either side losing face.
% TRANSFER_FUNCTION: Moves legal legitimacy, negotiating leverage, and adjustment pressure: a finding shifts the burden of justification onto the respondent and hands the complainant a bargaining chip; litigation cost and compliance burden flow disproportionately to members with thin legal capacity and no retaliation leverage.
% ABSENT_VOICES: Civil society, affected workers, and public-interest coalitions have no standing and appear only through discretionary amicus briefs; small delegations without legal capacity are often absent from the table even when their trade is at stake. They would argue that interpretations and settlements are negotiated over their heads.
% DISAPPEARANCE_RATIONALE: Without the panel process, trade disputes would be resolved bilaterally or through unilateral measures, and the shared interpretive reference points that make settlement possible would disappear. The practitioner bar would disperse to other tribunals and smaller members would lose their only forum. The rearrangement is real, but it would mostly return disputes to the bilateral power dynamics this reading already treats as decisive.
% FOUNDING_PROBLEM: Postwar trade relations lacked a rules-based forum for interpreting commitments, so disputes were settled by unilateral retaliation and tit-for-tat escalation.
% FOUNDING_PROBLEM_CORROBORATION: Trade-law scholars and smaller member governments attest that the problem remains live because enforcement is weak; large-market members attest that it is solved enough that they can bypass the system; the WTO Secretariat documents the caseload without adjudicating liveness. No source outside the benefiting parties settles the question.
narrative_ontology:disappearance_verdict(wto_dsb_authority__advisory_coordination_reading, world_rearranges).
narrative_ontology:founding_problem_status(wto_dsb_authority__advisory_coordination_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(wto_dsb_authority__advisory_coordination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(wto_dsb_authority__advisory_coordination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(wto_dsb_authority__advisory_coordination_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(wto_dsb_authority__advisory_coordination_reading_tests).
:- end_tests(wto_dsb_authority__advisory_coordination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. Extractiveness is 0.42: the advisory service is real, but the process is slow, expensive, and its returns are skewed by enforcement capacity; this is neither a pure snare nor a pure rope. Suppression is 0.24 and is a raw structural value: members openly ignore findings, block appointments, and use unilateral measures, and the system has no coercive apparatus of its own. The theater ratio is 0.38: legal argumentation and report adoption continue ritually while enforcement is bilateral, and the ratio rises over the interval as the gap between judicial form and negotiated reality widens. Accessibility collapse is 0.30 because alternatives (bilateral negotiation, regional tribunals, power-based measures, forum switching) remain available; resistance is 0.56 because members actively contest the interpretations and the institution's authority. The temporal series use one shared grid: extractiveness and theater rise as jurisprudence professionalizes, suppression rises to a 2013 peak and then falls sharply after the 2019 appellate blockage, modeling enforcement decay rather than normalization. The final grid values equal the story-level scalars.
 *
 * PERSPECTIVAL GAP:
 *   From the panelist or secretariat seat the process is a good-faith advisory service whose authority is persuasion. From the large-market government seat it is one instrument among many, usable or ignorable. From the small-member seat the same advisory opinion is leverage for the other side unless a powerful respondent chooses to honor it. Excluded civil-society advocates see a settlement machine they cannot address. The engine computes these per-seat types from power, exit, and role data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (large-market governments, export industries, practitioner bar) sit near the beneficiary end (low d) because the arrangement's returns flow to them and their exits are real (arbitrage for governments, mobile for the bar). Small and least-developed members sit near the target end (high d): they bear litigation and adjustment costs and lack the retaliation leverage that would make exit credible. Excluded civil-society advocates bear effects without a seat, so their directionality is high despite holding no formal position. Panelists and the Secretariat are service providers rather than net beneficiaries or targets, so their directionality sits symmetric.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is rules-based settlement of trade disputes. Whether that founding problem is live is contested: smaller members and trade scholars say enforcement remains weak and unilateralism has returned; large-market members say the system has become over-legalized and should return to negotiation. The advisory reading keeps both possibilities open: it refuses the pure-snare label (there is real coordination and information production) and the pure-rope label (the returns are asymmetric and the powerful can opt out). Because founding_problem_status is contested rather than dead, the R5 mismatch consumer does not register a capture/zombie flag; if evidence established that the founding problem was dead while arrangements still depended on the body, that flag would fire and rewire has_mandatrophy_declaration.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Is the DSB''s output best read as advisory input to member-state negotiation or as binding legal ruling within covered domains?',
    'Compare compliance behavior and member-state statements against the DSU text (Articles 3.7, 16, 17, 19, 22) and appellate jurisprudence; test whether members treat reports as dispositive or as bargaining material.',
    'If binding, the extraction and suppression profile shifts toward the binding_referee_reading and the coordination function is more rule-enforcing than advisory.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Which reading of the wto_dsb_authority kernel observed behavior supports; this story instantiates the advisory_coordination_reading.').

omega_variable(
    compliance_pull_vs_power,
    'Does compliance with adverse DSB findings depend more on the respondent''s market size and retaliation exposure than on the legal quality of the finding?',
    'Systematic data on compliance rates and settlement terms by respondent market power and complainant retaliation capacity; paired comparison of same-merits findings against large and small respondents.',
    'If compliance tracks power, the advisory reading is confirmed and the coordination benefit is asymmetric (tangled rope); if compliance tracks legal merit, the system is more rule-like than the reading claims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compliance_pull_vs_power, empirical, 'Whether the DSB''s advisory force is legal persuasion or bilateral leverage.').

omega_variable(
    rope_or_tangled_rope,
    'Is the DSB a genuine coordination mechanism whose extraction is incidental, or a hybrid that transfers leverage to powerful members through the same structure?',
    'Counterfactual and distributional analysis: whether weaker members'' participation and outcomes would persist if asymmetric enforcement capacities were equalized, and who captures the gains of settlement.',
    'Chooses between rope and tangled_rope and changes the beneficiary set; if pure coordination, the victim declaration is overstated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(rope_or_tangled_rope, conceptual, 'Whether asymmetric extraction is intrinsic to the DSB''s coordination or incidental to it.').

omega_variable(
    precedent_in_practice,
    'Do panel and appellate reports function as de facto precedent even if the arrangement is formally advisory?',
    'Citation-network analysis of panel reports and measurement of how often adopted findings are followed without adoption of the binding reading.',
    'Strong precedent effects would raise the theater ratio (advisory form, rule-like practice) and support the judicial_activism_reading''s concerns.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(precedent_in_practice, empirical, 'Whether advisory form conceals rule-like practice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(wto_dsb_authority__advisory_coordination_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(wto__tr_t0, wto_dsb_authority__advisory_coordination_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(wto__tr_t6, wto_dsb_authority__advisory_coordination_reading, theater_ratio, 6, 0.21).
narrative_ontology:measurement(wto__tr_t12, wto_dsb_authority__advisory_coordination_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(wto__tr_t18, wto_dsb_authority__advisory_coordination_reading, theater_ratio, 18, 0.3).
narrative_ontology:measurement(wto__tr_t24, wto_dsb_authority__advisory_coordination_reading, theater_ratio, 24, 0.34).
narrative_ontology:measurement(wto__tr_t30, wto_dsb_authority__advisory_coordination_reading, theater_ratio, 30, 0.38).

% Extraction over time
narrative_ontology:measurement(wto__be_t0, wto_dsb_authority__advisory_coordination_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(wto__be_t6, wto_dsb_authority__advisory_coordination_reading, base_extractiveness, 6, 0.32).
narrative_ontology:measurement(wto__be_t12, wto_dsb_authority__advisory_coordination_reading, base_extractiveness, 12, 0.36).
narrative_ontology:measurement(wto__be_t18, wto_dsb_authority__advisory_coordination_reading, base_extractiveness, 18, 0.39).
narrative_ontology:measurement(wto__be_t24, wto_dsb_authority__advisory_coordination_reading, base_extractiveness, 24, 0.41).
narrative_ontology:measurement(wto__be_t30, wto_dsb_authority__advisory_coordination_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(wto__su_t0, wto_dsb_authority__advisory_coordination_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(wto__su_t6, wto_dsb_authority__advisory_coordination_reading, suppression_requirement, 6, 0.32).
narrative_ontology:measurement(wto__su_t12, wto_dsb_authority__advisory_coordination_reading, suppression_requirement, 12, 0.34).
narrative_ontology:measurement(wto__su_t18, wto_dsb_authority__advisory_coordination_reading, suppression_requirement, 18, 0.35).
narrative_ontology:measurement(wto__su_t24, wto_dsb_authority__advisory_coordination_reading, suppression_requirement, 24, 0.27).
narrative_ontology:measurement(wto__su_t30, wto_dsb_authority__advisory_coordination_reading, suppression_requirement, 30, 0.24).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(wto_dsb_authority__advisory_coordination_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(wto_dsb_authority__advisory_coordination_reading, wto_dsb_authority__binding_referee_reading).
narrative_ontology:affects_constraint(wto_dsb_authority__advisory_coordination_reading, wto_dsb_authority__judicial_activism_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the wto_dsb_authority kernel is decomposed into three readings. This story (advisory_coordination) describes a low-enforcement, negotiation-centered arrangement; the binding_referee reading describes rule-governed adjudication; the judicial_activism reading describes interpretive drift beyond mandate. Their extractiveness profiles differ because they locate authority in different places (members, treaty, panels), and each story links to the others so contamination analysis can propagate across the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
