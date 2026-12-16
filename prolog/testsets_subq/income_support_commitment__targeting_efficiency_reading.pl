% ============================================================================
% CONSTRAINT STORY: income_support_commitment__targeting_efficiency_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_income_support_commitment__targeting_efficiency_reading, []).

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
 *   constraint_id: income_support_commitment__targeting_efficiency_reading
 *   human_readable: Universal Cash Income Support Replacing Need-Tested Transfers
 *   domain: political_economy/social_policy
 *
 * SUMMARY:
 *   This constraint is the targeting-efficiency reading of the
 *   income_support_commitment kernel: income support should be concentrated
 *   on demonstrated need rather than distributed universally. The arrangement
 *   it assesses is the universal-cash income support commitment: a single
 *   unconditional transfer paid to every household, financed in the scenario
 *   the reading cares about by consolidating the needs-tested programs that
 *   currently serve high-need households. The reading's central example is a
 *   single parent in Queens whose targeted package is worth about $31,100 a
 *   year and who would receive about $12,000 under the universal replacement:
 *   a net loss of $19,100. The reading does not deny that the universal check
 *   is simple, unconditional, and stigma-free; it denies that these
 *   coordination virtues are the arrangement's dominant function. Its epsilon
 *   is high because the transfer moves income from the neediest households to
 *   households already above need, and because the arrangement's political
 *   durability rests on the majority who gain. The referent is the
 *   universal-distribution arrangement as it stands in partial forms and as
 *   it is proposed to be extended; the reading's endorsed alternative
 *   (needs-tested support) is not the referent. The kernel's other readings
 *   assess the same referent differently: the freedom_floor reading places
 *   the recipient in the beneficiary seat of an unconditional floor and
 *   treats the targeted system's conditionality as the extraction; the
 *   dependency_trap reading treats unconditional support as the source of
 *   long-run dependence. Same kernel, different constraints: the readings do
 *   not share an epsilon.
 *
 * KEY AGENTS:
 *   - need_tested_recipients: primary target (powerless/trapped) - bears the net loss of the universal replacement, nominally a recipient
 *   - universal_recipients_above_need: primary beneficiary (moderate/mobile) - collects the transfer without losing anything
 *   - low_wage_employers: secondary beneficiary (organized/mobile) - captures part of the transfer through wage adjustment
 *   - previously_ineligible_poor: beneficiary (powerless/constrained) - gains the check without a prior package to lose
 *   - universalist_political_coalition: agenda setter (organized/mobile) - designs and defends the universal program
 *   - cash_transfer_agency: agenda setter (institutional/constrained) - collects revenue and disburses the checks
 *   - targeted_program_administrators: excluded (moderate/constrained) - administers the programs being retired
 *   - policy_economists: analytical observer - models both readings under different budget baselines
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(income_support_commitment__targeting_efficiency_reading, 0.72).
domain_priors:suppression_score(income_support_commitment__targeting_efficiency_reading, 0.58).
domain_priors:theater_ratio(income_support_commitment__targeting_efficiency_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(income_support_commitment__targeting_efficiency_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(income_support_commitment__targeting_efficiency_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(income_support_commitment__targeting_efficiency_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(income_support_commitment__targeting_efficiency_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(income_support_commitment__targeting_efficiency_reading, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(income_support_commitment__targeting_efficiency_reading, tangled_rope).
narrative_ontology:human_readable(income_support_commitment__targeting_efficiency_reading, "Universal Cash Income Support Replacing Need-Tested Transfers").
narrative_ontology:topic_domain(income_support_commitment__targeting_efficiency_reading, "political_economy/social_policy").

domain_priors:requires_active_enforcement(income_support_commitment__targeting_efficiency_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(income_support_commitment__targeting_efficiency_reading, '36043b0d-d129-4212-952b-45e7116cd9a1').
narrative_ontology:cs_kernel_codification('36043b0d-d129-4212-952b-45e7116cd9a1', distributed).
narrative_ontology:cs_authority_grounding('36043b0d-d129-4212-952b-45e7116cd9a1', distributed).
narrative_ontology:cs_reading_relation('36043b0d-d129-4212-952b-45e7116cd9a1', income_support_commitment__freedom_floor_reading, influences).
narrative_ontology:cs_reading_relation('36043b0d-d129-4212-952b-45e7116cd9a1', income_support_commitment__dependency_trap_reading, coexists_with).
narrative_ontology:cs_axiom('36043b0d-d129-4212-952b-45e7116cd9a1', foundational, demonstrated_need_priority).
narrative_ontology:cs_axiom_status(demonstrated_need_priority, holdable).
narrative_ontology:cs_axiom_grounding('36043b0d-d129-4212-952b-45e7116cd9a1', demonstrated_need_priority, deontological).
narrative_ontology:cs_axiom('36043b0d-d129-4212-952b-45e7116cd9a1', secondary, closed_budget_universalism_displaces_need_support).
narrative_ontology:cs_axiom_status(closed_budget_universalism_displaces_need_support, holdable).
narrative_ontology:cs_axiom_grounding('36043b0d-d129-4212-952b-45e7116cd9a1', closed_budget_universalism_displaces_need_support, empirically_contingent).
narrative_ontology:cs_axiom('36043b0d-d129-4212-952b-45e7116cd9a1', secondary, targeted_programs_reach_all_the_poor).
narrative_ontology:cs_axiom_status(targeted_programs_reach_all_the_poor, overridden).
narrative_ontology:cs_axiom_grounding('36043b0d-d129-4212-952b-45e7116cd9a1', targeted_programs_reach_all_the_poor, empirically_contingent).
narrative_ontology:cs_reference_frame('36043b0d-d129-4212-952b-45e7116cd9a1', demonstrated_need_standard).
narrative_ontology:cs_drift_state('36043b0d-d129-4212-952b-45e7116cd9a1', contemporary_universal_cash_debate, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('36043b0d-d129-4212-952b-45e7116cd9a1', '').
narrative_ontology:cs_kernel_id(income_support_commitment__targeting_efficiency_reading, income_support_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(income_support_commitment__targeting_efficiency_reading, universal_recipients_above_need).
narrative_ontology:constraint_beneficiary(income_support_commitment__targeting_efficiency_reading, low_wage_employers).
narrative_ontology:constraint_beneficiary(income_support_commitment__targeting_efficiency_reading, universalist_political_coalition).
narrative_ontology:constraint_beneficiary(income_support_commitment__targeting_efficiency_reading, previously_ineligible_poor).
narrative_ontology:constraint_victim(income_support_commitment__targeting_efficiency_reading, need_tested_recipients).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(income_support_commitment__targeting_efficiency_reading, need_tested_recipients).
narrative_ontology:constraint_vindicates(income_support_commitment__targeting_efficiency_reading, universal_cash_entitlement_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% A single parent in Queens whose combined package of rental assistance, child-care subsidy, food benefits, and medical coverage comes to about $31,100 a year. Under the universal cash replacement she receives one unconditional check of roughly $12,000 while the targeted programs close, leaving her about $19,100 worse off, and her rent and child-care costs do not fall. She is told she benefits because the check carries no conditions and no paperwork, and she has no formal route to claim the difference or to remain in the old programs.
narrative_ontology:constraint_stakeholder(income_support_commitment__targeting_efficiency_reading, need_tested_recipients, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(income_support_commitment__targeting_efficiency_reading, need_tested_recipients, beneficiary).

% Median- and upper-income households who receive the same unconditional check while losing nothing. For them the transfer is a straightforward net gain, and because they are the electoral majority, the program's durability rests on their receipt. Their gain is the arithmetic counterpart of the need-tested household's loss when the budget is closed.
narrative_ontology:constraint_stakeholder(income_support_commitment__targeting_efficiency_reading, universal_recipients_above_need, beneficiary,
    moderate, biographical, mobile, national).

% Employers of low-wage labor who capture part of the transfer through wage adjustment: when every worker has an unconditional income, the wage needed to attract labor falls, and the difference accrues to the employer rather than the worker. They do not run the program; they collect part of its value in the labor market.
narrative_ontology:constraint_stakeholder(income_support_commitment__targeting_efficiency_reading, low_wage_employers, beneficiary,
    organized, generational, mobile, national).

% Childless adults, informal and gig workers, and people who never cleared a targeted program's eligibility screens. They received little or nothing before and now receive the universal check, so they gain outright. Their gain is the strongest case for the arrangement and the reason the households that lose are a subset of the poor rather than all of them.
narrative_ontology:constraint_stakeholder(income_support_commitment__targeting_efficiency_reading, previously_ineligible_poor, beneficiary,
    powerless, biographical, constrained, local).

% The parties, advocacy networks, and policy entrepreneurs who design and defend the universal transfer. Universal receipt gives them a broad popular base and a simple message; they write the legislation that consolidates the targeted programs and frame the change as expanding support for the poor. They maintain the arrangement politically rather than administering its payments.
narrative_ontology:constraint_stakeholder(income_support_commitment__targeting_efficiency_reading, universalist_political_coalition, agenda_setter,
    organized, generational, mobile, national).

% The revenue and disbursement agencies that collect the taxes and send the checks. Their task is simpler than running a needs-tested system (no casework, no eligibility determinations), and their institutional mission grows with the program's scale; they can be repurposed only by legislation.
narrative_ontology:constraint_stakeholder(income_support_commitment__targeting_efficiency_reading, cash_transfer_agency, agenda_setter,
    institutional, generational, constrained, national).

% Caseworkers and program staff in the offices that administer needs-tested benefits. They see the actual needs and the net losses household by household, but the consolidation is designed elsewhere and their testimony is not part of the design conversation; their programs and jobs are being retired.
narrative_ontology:constraint_stakeholder(income_support_commitment__targeting_efficiency_reading, targeted_program_administrators, excluded,
    moderate, biographical, constrained, local).

% Researchers who model distributional effects. The literature supports both readings depending on assumptions: need-tested programs reduce poverty more per budget dollar in static incidence, while universal programs may sustain a larger coalition and a higher total transfer in political equilibrium. They can produce either conclusion by choosing the budget baseline.
narrative_ontology:constraint_stakeholder(income_support_commitment__targeting_efficiency_reading, policy_economists, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(income_support_commitment__targeting_efficiency_reading, universal_recipients_above_need).
narrative_ontology:fixing_cost_class(income_support_commitment__targeting_efficiency_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one unconditional cash floor for every household: no eligibility screens, no conditions, no benefit cliffs, no stigma, and a single administrative channel. It also coordinates the welfare state's political coalition by making every household a recipient.
% TRANSFER_FUNCTION: Moves income from need-tested recipients (whose targeted packages are consolidated into the universal check) and from taxpayers to all households, with the largest net gains to households already above need and to employers of low-wage labor through wage adjustment.
% ABSENT_VOICES: Need-tested recipients are formally recipients but are not in the design conversation; the caseworkers who administer the programs being retired are excluded; undocumented and homeless people left outside the transfer are absent. The Queens parent would object that her rent and child-care costs do not shrink with her check.
% DISAPPEARANCE_RATIONALE: If the universal transfer vanished and the needs-tested programs were restored overnight, the non-poor majority would lose a transfer they had come to treat as income, low-wage employers would have to raise wages, and the political coalition built on universal receipt would collapse. The child-care and housing subsidies the Queens parent lost would have to be rebuilt from nothing.
% FOUNDING_PROBLEM: The needs-tested welfare state produced cliffs, stigma, paperwork burdens, and coverage holes: many poor people (childless adults, informal workers) got nothing, and those who qualified faced intrusive conditions. A universal floor was meant to be simple, dignified, and complete.
% FOUNDING_PROBLEM_CORROBORATION: The universalist coalition attests the problem is live. Outside the benefiting parties, policy analysts using administrative data document the Queens household's net loss, and labor economists document employer wage capture; no organization representing need-tested households attests that the founding problem is solved by the replacement, and the targeted-program administrators who would testify are excluded from the design process.
narrative_ontology:disappearance_verdict(income_support_commitment__targeting_efficiency_reading, world_rearranges).
narrative_ontology:founding_problem_status(income_support_commitment__targeting_efficiency_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(income_support_commitment__targeting_efficiency_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(income_support_commitment__targeting_efficiency_reading, 'none', 1).
narrative_ontology:epsilon_provenance(income_support_commitment__targeting_efficiency_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(income_support_commitment__targeting_efficiency_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(income_support_commitment__targeting_efficiency_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(income_support_commitment__targeting_efficiency_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics describe the universal-cash arrangement at the end of the interval. Extractiveness is high (0.72) because the transfer's net incidence runs upward: a need-tested household with a $31,100 package receives roughly $12,000 and loses the rest, while households already above need receive the same check without losing anything, and low-wage employers capture part of the transfer through wage adjustment. Suppression (0.58) is carried less by caseworker coercion than by foreclosure: once the targeted programs are consolidated, a recipient cannot choose the old package, and the 'everyone benefits' framing makes objection read as opposing cash for everyone. Theater (0.42) is the gap between the anti-stigma and simplicity functions that are real and the claim that the arrangement is poverty policy: the performative share is the assertion that universal receipt serves the neediest. Accessibility collapse (0.55) is moderate because the legislative exit is gone but market, family, and charitable alternatives remain. Resistance (0.48) comes from recipient advocates, targeting researchers, and some labor organizations. The temporal series run on one shared grid: extractiveness rises as universalization proceeds, the theater ratio rises with the framing, and suppression requirement falls as the conditionality apparatus is retired while the foreclosure of alternatives deepens. The fall in suppression is not a fall in the arrangement's force: it is a migration of coercion from casework to program elimination.
 *
 * PERSPECTIVAL GAP:
 *   From the universalist seat the arrangement is a dignified, simple floor that covers everyone; from the Queens household's seat it is a $19,100 annual loss dressed as a benefit; from the low-wage employer's seat it is a wage subsidy; from the caseworker's seat it is the retirement of the only machinery that actually delivered housing and child care to people who need them. The engine computes these seats from the same structural data; the divergence is not noise but the arrangement's signature.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiaries are declared where the gains land: above-need recipients (mobile exit, low d), employers (organized but receiving, low d), the political coalition (agenda setter and beneficiary), and the previously ineligible poor (constrained but gaining, low-to-moderate d). The need-tested recipients are the declared victims: powerless, trapped because the old programs are gone, and carrying a biographical horizon, which puts their d near the target end and amplifies their effective extraction. The same household is nominally a recipient (secondary role beneficiary) and structurally a payer; the derivation reads the net position, not the framing.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the universal arrangement is coordination with extraction (tangled rope) or extraction with a coordination story (snare). The structural data support the hybrid: the simplicity, non-stigma, and coverage functions are genuine, and the asymmetric transfer to above-need households is equally genuine. It is not a piton: nothing about it is inert or theatrical maintenance of an atrophied function, since it is actively expanding. It is not a scaffold: no sunset clause exists, and its justification is the steady state, not a transition. It is not a mountain: the arrangement is a legislative choice with live alternatives. If the coordination component were shown to be cover (the coordination_extraction_separability omega), the extraction would dominate and the snare reading would be correct; if the extraction were shown to be the price of a durable floor, the rope reading would be correct. The classification keeps both components visible instead of collapsing them into one label.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus,
    'This constraint is one reading of the income_support_commitment kernel; where exactly do the sibling readings (freedom_floor_reading, dependency_trap_reading) disagree structurally?',
    'Hold the referent fixed and compare each reading''s beneficiary/victim assignment for the same household: the freedom-floor reading seats the recipient as a beneficiary of an unconditional floor, the dependency-trap reading seats them as a victim of long-run dependence, and this reading seats them as a victim of the universal replacement''s net loss. Compare the epsilon values over the same referent.',
    'If the freedom-floor reading is correct that the targeted system is the extraction, this reading''s epsilon is inverted: the universal arrangement would be low-epsilon coordination and the targeted arrangement extractive.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'Reading-locus omega: this story is the targeting-efficiency reading of a contested kernel; sibling readings invert the seat assignment.').

omega_variable(
    coordination_extraction_separability,
    'Is the universal floor''s coordination benefit (no stigma, no cliffs, administrative simplicity, political durability) genuine and larger than the targeting gains it displaces?',
    'Cross-jurisdiction comparison of universal versus needs-tested child benefits on take-up, stigma, cliff effects, and poverty; political-equilibrium models of transfer size; budget-incidence analysis under the actual political response rather than a fixed budget.',
    'If the coordination is genuine and large, the tangled-rope characterization stands (real coordination plus asymmetric extraction); if the ''everyone benefits'' framing is pure cover for an upward transfer, the arrangement is a snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, empirical, 'Whether the universal floor''s coordination function is genuine or cover.').

omega_variable(
    victim_set_heterogeneity,
    'Among poor households, how many lose under the universal replacement versus gain?',
    'Distributional microsimulation on a real population with real benefit packages: the Queens household at $31,100 is one point; childless adults and informal workers with little prior eligibility are the other end.',
    'If most current poor households gain, the victim set is narrow (high-benefit single parents and disabled people) and the snare reading weakens; if the neediest lose most, it strengthens.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(victim_set_heterogeneity, empirical, 'How the poor split between net losers and net gainers under universalization.').

omega_variable(
    financing_counterfactual,
    'Is the comparison made under a closed budget (the universal check must cannibalize targeted programs) or under new revenue (the check is added without cuts)?',
    'Specify the financing assumption explicitly: the $19,100 net loss depends on the consolidation assumption, not on universal cash as such.',
    'Under cannibalization the need-tested household is a victim and epsilon is high; under new revenue the household gains the check without losing the package and the arrangement is a different constraint with much lower epsilon.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(financing_counterfactual, preference, 'The financing assumption that determines whether the poor are victims at all.').

omega_variable(
    employer_incidence,
    'How much of the universal transfer is captured by employers through wage adjustment?',
    'Quasi-experimental estimates from existing universal dividends and cash-transfer expansions; labor demand elasticity estimates for low-wage sectors.',
    'If capture is large, the gains named for above-need recipients understate the employer seat and the gain_flow direction changes; if small, the recipient majority is the main recipient.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(employer_incidence, empirical, 'Wage-incidence capture of the transfer by low-wage employers.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(income_support_commitment__targeting_efficiency_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(inco_tr_t0, income_support_commitment__targeting_efficiency_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(inco_tr_t6, income_support_commitment__targeting_efficiency_reading, theater_ratio, 6, 0.25).
narrative_ontology:measurement(inco_tr_t12, income_support_commitment__targeting_efficiency_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(inco_tr_t18, income_support_commitment__targeting_efficiency_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(inco_tr_t24, income_support_commitment__targeting_efficiency_reading, theater_ratio, 24, 0.39).
narrative_ontology:measurement(inco_tr_t30, income_support_commitment__targeting_efficiency_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(inco_be_t0, income_support_commitment__targeting_efficiency_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(inco_be_t6, income_support_commitment__targeting_efficiency_reading, base_extractiveness, 6, 0.52).
narrative_ontology:measurement(inco_be_t12, income_support_commitment__targeting_efficiency_reading, base_extractiveness, 12, 0.58).
narrative_ontology:measurement(inco_be_t18, income_support_commitment__targeting_efficiency_reading, base_extractiveness, 18, 0.64).
narrative_ontology:measurement(inco_be_t24, income_support_commitment__targeting_efficiency_reading, base_extractiveness, 24, 0.69).
narrative_ontology:measurement(inco_be_t30, income_support_commitment__targeting_efficiency_reading, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(inco_su_t0, income_support_commitment__targeting_efficiency_reading, suppression_requirement, 0, 0.7).
narrative_ontology:measurement(inco_su_t6, income_support_commitment__targeting_efficiency_reading, suppression_requirement, 6, 0.66).
narrative_ontology:measurement(inco_su_t12, income_support_commitment__targeting_efficiency_reading, suppression_requirement, 12, 0.63).
narrative_ontology:measurement(inco_su_t18, income_support_commitment__targeting_efficiency_reading, suppression_requirement, 18, 0.61).
narrative_ontology:measurement(inco_su_t24, income_support_commitment__targeting_efficiency_reading, suppression_requirement, 24, 0.59).
narrative_ontology:measurement(inco_su_t30, income_support_commitment__targeting_efficiency_reading, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(income_support_commitment__targeting_efficiency_reading, resource_allocation).
narrative_ontology:affects_constraint(income_support_commitment__targeting_efficiency_reading, income_support_commitment__freedom_floor_reading).
narrative_ontology:affects_constraint(income_support_commitment__targeting_efficiency_reading, income_support_commitment__dependency_trap_reading).

% DUAL FORMULATION NOTE:
% The income_support_commitment kernel decomposes into three linked readings sharing one referent. The freedom_floor reading assigns the recipient to the beneficiary seat of an unconditional floor; the dependency_trap reading assigns them to the victim seat of long-run dependence; the targeting reading assigns them to the victim seat of universalization's cannibalization of need-tested support, with the nominal-beneficiary framing as a secondary role. Each reading has its own epsilon over the same referent; none is a measurement parameter of another.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
