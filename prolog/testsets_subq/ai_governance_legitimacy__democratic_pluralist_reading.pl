% ============================================================================
% CONSTRAINT STORY: ai_governance_legitimacy__democratic_pluralist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_governance_legitimacy__democratic_pluralist_reading, []).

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
 *   constraint_id: ai_governance_legitimacy__democratic_pluralist_reading
 *   human_readable: Democratic-Pluralist Legitimation of AI Governance
 *   domain: theological_ethics/technology_governance/political_theology
 *
 * SUMMARY:
 *   This constraint is the democratic-pluralist reading of the
 *   ai_governance_legitimacy kernel: the claim that AI governance is
 *   legitimate when it arises from inclusive public deliberation and the
 *   consent of the governed, with no single tradition, religious or
 *   technical, holding interpretive monopoly. The arrangement it describes is
 *   the participatory infrastructure of democratic AI governance:
 *   legislatures, courts, civil-society consultation, rights protections, and
 *   the public-reason norms that let people who disagree on ultimate premises
 *   accept shared rules. The encyclical's dignity claims enter this
 *   arrangement as one voice among many; the reading accepts them while
 *   denying that the Magisterium is their authoritative interpreter. This is
 *   one reading of a contested kernel, generated alone per the
 *   epsilon-invariance principle: the sibling readings are separate
 *   constraints linked through the network, not perspectives folded into this
 *   one. The constraint is claimed as a scaffold (participatory
 *   infrastructure meant to be provisional and revisable) while the authored
 *   metrics describe its actual operation: genuine coordination, real
 *   exclusion, and rising performative consultation. The claim and the
 *   metrics are independent authored facts; the engine measures the
 *   divergence.
 *
 * KEY AGENTS:
 *   - democratic_institutions: agenda setter and beneficiary (institutional/constrained) - administers deliberation and holds the authority consent produces
 *   - constitutional_courts: enforcement seat (institutional/constrained) - reviews AI rules against rights commitments
 *   - civil_society_organizations: beneficiary (organized/constrained) - gains standing and influence through the deliberative infrastructure
 *   - minority_rights_holders: beneficiary (moderate/constrained) - protected by rights review, dependent on the process for voice
 *   - excluded_deliberative_populations: target (powerless/trapped) - governed without consent, bears the costs
 *   - populations_under_authoritarian_regimes: target (powerless/trapped) - subject to AI governance decided elsewhere
 *   - ai_technology_firms: regulated party (powerful/mobile) - bears compliance costs, shapes the rules, can relocate
 *   - magisterial_teaching_authority: voice without monopoly (institutional/constrained) - contributes the encyclical's dignity claims while its claimed interpretive authority is denied
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_governance_legitimacy__democratic_pluralist_reading, 0.42).
domain_priors:suppression_score(ai_governance_legitimacy__democratic_pluralist_reading, 0.32).
domain_priors:theater_ratio(ai_governance_legitimacy__democratic_pluralist_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_governance_legitimacy__democratic_pluralist_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(ai_governance_legitimacy__democratic_pluralist_reading, suppression_requirement, 0.32).
narrative_ontology:constraint_metric(ai_governance_legitimacy__democratic_pluralist_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_governance_legitimacy__democratic_pluralist_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(ai_governance_legitimacy__democratic_pluralist_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_governance_legitimacy__democratic_pluralist_reading, scaffold).
narrative_ontology:human_readable(ai_governance_legitimacy__democratic_pluralist_reading, "Democratic-Pluralist Legitimation of AI Governance").
narrative_ontology:topic_domain(ai_governance_legitimacy__democratic_pluralist_reading, "theological_ethics/technology_governance/political_theology").

domain_priors:requires_active_enforcement(ai_governance_legitimacy__democratic_pluralist_reading).
narrative_ontology:has_sunset_clause(ai_governance_legitimacy__democratic_pluralist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_governance_legitimacy__democratic_pluralist_reading, '2afd4eb4-c9df-45fc-a7a7-b32a287ddaba').
narrative_ontology:cs_kernel_codification('2afd4eb4-c9df-45fc-a7a7-b32a287ddaba', distributed).
narrative_ontology:cs_authority_grounding('2afd4eb4-c9df-45fc-a7a7-b32a287ddaba', distributed).
narrative_ontology:cs_reading_relation('2afd4eb4-c9df-45fc-a7a7-b32a287ddaba', ai_governance_legitimacy__magisterial_subsidiarity_reading, influences).
narrative_ontology:cs_reading_relation('2afd4eb4-c9df-45fc-a7a7-b32a287ddaba', ai_governance_legitimacy__technocratic_optimization_reading, coexists_with).
narrative_ontology:cs_reading_relation('2afd4eb4-c9df-45fc-a7a7-b32a287ddaba', ai_governance_legitimacy__market_libertarian_reading, coexists_with).
narrative_ontology:cs_axiom('2afd4eb4-c9df-45fc-a7a7-b32a287ddaba', foundational, no_interpretive_monopoly_over_ai_legitimacy).
narrative_ontology:cs_axiom_status(no_interpretive_monopoly_over_ai_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('2afd4eb4-c9df-45fc-a7a7-b32a287ddaba', no_interpretive_monopoly_over_ai_legitimacy, conventional).
narrative_ontology:cs_axiom('2afd4eb4-c9df-45fc-a7a7-b32a287ddaba', foundational, consent_of_the_governed_grounds_authority).
narrative_ontology:cs_axiom_status(consent_of_the_governed_grounds_authority, holdable).
narrative_ontology:cs_axiom_grounding('2afd4eb4-c9df-45fc-a7a7-b32a287ddaba', consent_of_the_governed_grounds_authority, deontological).
narrative_ontology:cs_reference_frame('2afd4eb4-c9df-45fc-a7a7-b32a287ddaba', deliberative_public_reason).
narrative_ontology:cs_drift_state('2afd4eb4-c9df-45fc-a7a7-b32a287ddaba', contemporary_ai_governance_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('2afd4eb4-c9df-45fc-a7a7-b32a287ddaba', '').
narrative_ontology:cs_kernel_id(ai_governance_legitimacy__democratic_pluralist_reading, ai_governance_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__democratic_pluralist_reading, civil_society_organizations).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__democratic_pluralist_reading, democratic_institutions).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__democratic_pluralist_reading, minority_rights_holders).
narrative_ontology:constraint_victim(ai_governance_legitimacy__democratic_pluralist_reading, excluded_deliberative_populations).
narrative_ontology:constraint_victim(ai_governance_legitimacy__democratic_pluralist_reading, populations_under_authoritarian_regimes).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__democratic_pluralist_reading, magisterial_teaching_authority).
narrative_ontology:constraint_victim(ai_governance_legitimacy__democratic_pluralist_reading, ai_technology_firms).
narrative_ontology:constraint_victim(ai_governance_legitimacy__democratic_pluralist_reading, magisterial_teaching_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Legislatures, agencies, and executives that write and enforce AI rules. They convene consultations, commission expert advice, vote on statutes, and claim authority because the process produced it. What flows to them is legitimacy: consent converted into a mandate they can spend. What flows from them is obligation: compliance duties on developers, rights on the governed. They could share decision power more widely, but the current arrangement gives them speed and control.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__democratic_pluralist_reading, democratic_institutions, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(ai_governance_legitimacy__democratic_pluralist_reading, democratic_institutions, beneficiary).

% Review AI statutes and agency actions against constitutional rights, hear challenges from affected parties, and can strike down or narrow rules. They do not set the policy agenda but they enforce the conditions under which it is legitimate. Their exit from the arrangement is not practical: they are constituted by it, and their authority depends on the other branches' and the public's acceptance.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__democratic_pluralist_reading, constitutional_courts, agenda_setter,
    institutional, generational, constrained, national).

% Research and advocate inside the consultation process, submit comments, litigate, and broker between affected communities and decision-makers. They gain standing, funding, and influence from the deliberative infrastructure, and they are among its most reliable defenders. Their exit is constrained: leaving the process means abandoning influence, while staying means accepting outcomes they often oppose.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__democratic_pluralist_reading, civil_society_organizations, beneficiary,
    organized, biographical, constrained, global).

% Rely on rights review, consultation access, and advocacy to be heard in decisions about AI systems that classify, police, employ, and serve them. They are protected by the arrangement but outnumbered within it; their voice depends on procedures they do not control and on courts they cannot convene.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__democratic_pluralist_reading, minority_rights_holders, beneficiary,
    moderate, biographical, constrained, national).

% People affected by AI decisions who have no effective seat in the deliberation: imprisoned, disabled, stateless, and low-income communities, and future generations. Rules are made about them without them, and their objections enter only through proxies. They bear the costs of decisions they did not make, and their exit from the reach of these systems is largely closed.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__democratic_pluralist_reading, excluded_deliberative_populations, payer,
    powerless, generational, trapped, global).

% Live under governments that are not parties to the deliberation, while AI systems developed and governed elsewhere are deployed across their borders, through supply chains, and by their own states. They have no representation in the processes that set the standards, and they cannot exit the systems' reach. Their interests are invoked by advocates, but never decided by them.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__democratic_pluralist_reading, populations_under_authoritarian_regimes, payer,
    powerless, generational, trapped, global).

% Develop and deploy the systems being governed. They bear compliance costs (audits, documentation, licensing) and lobby intensively to shape rules. Because they can relocate operations and their expertise is scarce, they have real bargaining power: they experience the arrangement as a cost they can partly arbitrage across jurisdictions, and as an opportunity to have their preferences written into standards.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__democratic_pluralist_reading, ai_technology_firms, payer,
    powerful, biographical, mobile, global).

% Publishes the encyclical and claims authority to interpret the moral principles that should govern AI. In this arrangement it is heard as one voice in public reason: its dignity claims are cited and its institutional presence is protected by free-exercise guarantees, but its interpretation is weighed rather than obeyed. It can withdraw into its own institutions, but that exit costs it influence over the very governance it addresses.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__democratic_pluralist_reading, magisterial_teaching_authority, beneficiary,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(ai_governance_legitimacy__democratic_pluralist_reading, magisterial_teaching_authority, payer).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_governance_legitimacy__democratic_pluralist_reading, diffuse).
narrative_ontology:fixing_cost_class(ai_governance_legitimacy__democratic_pluralist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles competing value claims about AI through a shared process: deliberation, voting, rights adjudication, and public justification produce rules that can be accepted by people who disagree on ultimate moral premises, without requiring agreement on any single authoritative interpreter.
% TRANSFER_FUNCTION: Moves decision authority from the governed to institutions through consent, and moves obligations from AI developers to affected publics. It transfers standing to civil society organizations and minority rights holders, and it transfers the costs of decisions to those outside the deliberative circle, whose absence makes agreement cheaper.
% ABSENT_VOICES: Populations under authoritarian regimes, future generations, imprisoned and stateless people, and non-human affected parties would object that AI rules are made without them. Authoritarian-regime populations are absent because their governments are not parties to the deliberation; future generations because they cannot speak; domestic excluded groups have proxies but few direct seats. Their objections enter, when at all, through advocacy rather than decision.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, AI rules would not disappear: they would be set by technical standards bodies, firms, or executive agencies without public justification, or by the strongest states. Rights review, electoral accountability, and the avenues of contestation that depend on the arrangement would vanish with it; the excluded would lose even indirect voice; the encyclical would become an unheeded document. What remains is governance without the consent machinery, so the world rearranges around a different legitimacy source.
% FOUNDING_PROBLEM: AI systems concentrate control over information, labor, and decision-making in a few hands, and some authority must set rules for their development and use. That authority needs a ground that does not require agreement on a single moral or technical authority.
% FOUNDING_PROBLEM_CORROBORATION: AI technology firms (regulated parties), the magisterial teaching authority (which rejects the democratic answer while affirming the need for legitimate authority), and authoritarian governments (which reject the question's premise) all attest that the problem of who decides is live: they disagree about the answer, not the problem. Peer-reviewed work in political theory and AI ethics, and the public record of contested AI regulation, corroborate from outside the benefiting parties. The beneficiaries themselves attest that the problem is being solved; that attestation is not counted.
narrative_ontology:disappearance_verdict(ai_governance_legitimacy__democratic_pluralist_reading, world_rearranges).
narrative_ontology:founding_problem_status(ai_governance_legitimacy__democratic_pluralist_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_governance_legitimacy__democratic_pluralist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_governance_legitimacy__democratic_pluralist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_governance_legitimacy__democratic_pluralist_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_governance_legitimacy__democratic_pluralist_reading_tests).
:- end_tests(ai_governance_legitimacy__democratic_pluralist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42): the arrangement imposes compliance costs, decides for populations who are not in the deliberation, and its outputs are shaped by organized interests, but it also protects rights and enables contestation. Suppression is lower (0.32): alternatives (exit jurisdictions, contestation, civil disobedience, competing governance models) are burdened but not closed. Theater is substantial (0.42) and rising: consultation processes whose outcomes are substantially determined before input, ethics boards without authority, and participatory rituals around decisions taken in technical committees. Accessibility collapse (0.38) and resistance (0.52) place the arrangement between a working coordination mechanism and a defended institution: it is actively contested by authoritarian states, industry, technocrats, and the excluded themselves. The sunset is real rather than decorative: statutory review clauses, electoral turnover, judicial review, and the reading's own principle that no settlement is final. The measurement series runs on a single shared time grid (0, 6, 12, 18, 24, 30) so every tracked metric is authored at every point: base_extractiveness rises as AI concentrates power faster than deliberation can respond; theater_ratio rises as the forms of participation outpace their effect; suppression_requirement rises with the build-out of binding enforcement (audits, licensing, statutory duties) after the voluntary-principles era.
 *
 * PERSPECTIVAL GAP:
 *   From the seats of democratic institutions and civil society, the arrangement is coordination that produces legitimate rules. From the excluded populations' seat, the same arrangement is rule without consent: they bear decisions made without them, and their exclusion is what makes the deliberation tractable. AI firms experience it as a compliance burden they can partially arbitrage across jurisdictions. The magisterial authority experiences it as a hearing granted while its claimed authority is denied. The engine computes these divergences from the seats' structural data; the reading does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: civil society organizations, democratic institutions, and minority rights holders receive standing, protection, and influence without bearing the arrangement's main costs - derived d sits near the beneficiary end, modulated upward where exit is constrained. The declared victims (excluded deliberative populations, populations under authoritarian regimes) pay the costs - rule without consent - with no exit: d near the full-target end. AI firms are payers with mobile exit (jurisdiction arbitrage), so their effective extraction is damped relative to the trapped populations. The magisterial teaching authority is a beneficiary of voice with a secondary payer position: it is heard but not obeyed, and the constraint demotes the authority it claims. No directionality overrides are declared: the beneficiary/victim declarations plus exit options already differentiate the seats, and the coarse power-atom override could not separate the institutional seats from each other.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification problem here is the one the family exists to measure: the arrangement's own account (pure coordination) and its critics' account (pure extraction with participatory cover) both fail against the structural data. There is genuine coordination (rights protection, value aggregation, non-violent transfer of authority) and genuine asymmetric extraction (the excluded pay for the deliberation's speed), held together by active enforcement (courts, elections, statutory duties). Reading it as a scaffold rather than a tangled rope turns on the transition question: is the participatory infrastructure provisional, justified by the inclusion it is building, or has it become a steady-state arrangement that reproduces its exclusions? The omega records that this is unresolved. Mandatrophy would be the case where the founding problem (who decides) were dead and the arrangement persisted; the evidence is the opposite: the problem is live and the arrangement is contested. The receipt fields (diffuse gain, prohibitive fixing cost) should not be read as the inert-remnant cell: the coordination product is a public good rather than a private rent, and the prohibitive cost is the structural distance of the excluded (future generations, populations under non-democratic regimes), not the absence of anyone who cares - resistance and active enforcement are both high.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_authority_locus,
    'Which authority legitimately interprets the principles governing AI: the Magisterium, technical expertise, market outcomes, or ongoing democratic deliberation?',
    'Kernel-level comparison across the four readings; no single empirical test resolves it, because each reading is indexed to a different account of who is authoritative. Evidence would come from whether the deliberation, expertise, market, and magisterial arrangements produce different outcomes for the people they govern.',
    'This constraint instantiates the democratic_pluralist_reading. A sibling reading would relocate authority (to the Magisterium, to experts, or to markets) and change the beneficiary set, the victim set, and epsilon for the same populations.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_authority_locus, conceptual, 'Committer structure: which reading of the ai_governance_legitimacy kernel is instantiated; the disagreement is located at the locus of interpretive authority.').

omega_variable(
    deliberation_versus_capture,
    'Is the deliberative process genuine value aggregation, or industry capture with participatory theater?',
    'Compare the distribution of public comments and testimony with the distribution of outcomes; test whether regulated firms'' stated preferences predict rule content better than public input does.',
    'If capture dominates, extractiveness rises toward the snare band and the coordination story is cover; if deliberation is genuine, extractiveness stays in the scaffold band and the theater ratio is a liveness problem rather than a function problem.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(deliberation_versus_capture, empirical, 'Whether democratic AI governance aggregates values or launders organized preferences.').

omega_variable(
    transition_or_steady_state,
    'Is the participatory infrastructure a transitional scaffold justified by the inclusion it is building, or a steady-state arrangement that reproduces its exclusions?',
    'Track whether successive revisions expand the effective decision set of the excluded populations, or whether participation remains consultative while decisions stay with the same seats.',
    'If transitional, the claimed scaffold type holds and the extraction is a transition cost; if steady-state, the arrangement is a tangled rope whose scaffold justification is cover.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(transition_or_steady_state, conceptual, 'Whether the arrangement''s justification is transition or steady state.').

omega_variable(
    exclusion_reachability,
    'Can the excluded populations (future generations, people under authoritarian regimes, marginalized communities) be included by this arrangement, or is their exclusion structural?',
    'Assess whether trusteeship, global consultation, and future-generation councils change any decision, and whether the arrangement''s own revision mechanisms can bind decisions on behalf of those who cannot be present.',
    'If structural, fixing cost is prohibitive and the costs borne by the excluded are permanent; if tractable, the scaffold can complete its transition.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(exclusion_reachability, conceptual, 'Whether the excluded can be included by the arrangement itself.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_governance_legitimacy__democratic_pluralist_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_g_tr_t0, ai_governance_legitimacy__democratic_pluralist_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(ai_g_tr_t6, ai_governance_legitimacy__democratic_pluralist_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(ai_g_tr_t12, ai_governance_legitimacy__democratic_pluralist_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(ai_g_tr_t18, ai_governance_legitimacy__democratic_pluralist_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(ai_g_tr_t24, ai_governance_legitimacy__democratic_pluralist_reading, theater_ratio, 24, 0.39).
narrative_ontology:measurement(ai_g_tr_t30, ai_governance_legitimacy__democratic_pluralist_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(ai_g_be_t0, ai_governance_legitimacy__democratic_pluralist_reading, base_extractiveness, 0, 0.22).
narrative_ontology:measurement(ai_g_be_t6, ai_governance_legitimacy__democratic_pluralist_reading, base_extractiveness, 6, 0.28).
narrative_ontology:measurement(ai_g_be_t12, ai_governance_legitimacy__democratic_pluralist_reading, base_extractiveness, 12, 0.33).
narrative_ontology:measurement(ai_g_be_t18, ai_governance_legitimacy__democratic_pluralist_reading, base_extractiveness, 18, 0.37).
narrative_ontology:measurement(ai_g_be_t24, ai_governance_legitimacy__democratic_pluralist_reading, base_extractiveness, 24, 0.4).
narrative_ontology:measurement(ai_g_be_t30, ai_governance_legitimacy__democratic_pluralist_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(ai_g_su_t0, ai_governance_legitimacy__democratic_pluralist_reading, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(ai_g_su_t6, ai_governance_legitimacy__democratic_pluralist_reading, suppression_requirement, 6, 0.18).
narrative_ontology:measurement(ai_g_su_t12, ai_governance_legitimacy__democratic_pluralist_reading, suppression_requirement, 12, 0.22).
narrative_ontology:measurement(ai_g_su_t18, ai_governance_legitimacy__democratic_pluralist_reading, suppression_requirement, 18, 0.26).
narrative_ontology:measurement(ai_g_su_t24, ai_governance_legitimacy__democratic_pluralist_reading, suppression_requirement, 24, 0.29).
narrative_ontology:measurement(ai_g_su_t30, ai_governance_legitimacy__democratic_pluralist_reading, suppression_requirement, 30, 0.32).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_governance_legitimacy__democratic_pluralist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(ai_governance_legitimacy__democratic_pluralist_reading, ai_governance_legitimacy__magisterial_subsidiarity_reading).
narrative_ontology:affects_constraint(ai_governance_legitimacy__democratic_pluralist_reading, ai_governance_legitimacy__technocratic_optimization_reading).
narrative_ontology:affects_constraint(ai_governance_legitimacy__democratic_pluralist_reading, ai_governance_legitimacy__market_libertarian_reading).

% DUAL FORMULATION NOTE:
% This constraint is one of four readings of the ai_governance_legitimacy kernel. Each reading instantiates a different constraint: the democratic-pluralist reading grounds legitimacy in inclusive public reason and consent; the magisterial-subsidiarity reading in the Magisterium's authoritative interpretation of Catholic Social Doctrine; the technocratic-optimization reading in expertise and aggregate performance; the market-libertarian reading in voluntary exchange and property rights. The readings share a referent (AI governance) but differ in epsilon, beneficiary sets, and authority grounding; they are linked rather than merged so each keeps a stable epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
