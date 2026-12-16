% ============================================================================
% CONSTRAINT STORY: unconditional_income_support__freedom_floor_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_unconditional_income_support__freedom_floor_reading, []).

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
    narrative_ontology:measurement_basis/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: unconditional_income_support__freedom_floor_reading
 *   human_readable: Unconditional Income Floor as Autonomy Guarantee
 *   domain: political_economy/social_policy
 *
 * SUMMARY:
 *   The unconditional income floor is a single persisting commitment that
 *   different parties read as an autonomy guarantee, as an
 *   incentive-distorting subsidy, or as a politically ambiguous Trojan horse.
 *   This story instantiates one reading: the floor as an autonomy-enabling
 *   guarantee that decommodifies labor, removes the stigma and policing of
 *   means-testing, and insures every household against market shocks. The
 *   reading's structural account is that everyone is a net beneficiary (a
 *   Pareto improvement via autonomy), so no victim group is declared; the
 *   fiscal-incidence question is carried as an omega rather than adjudicated
 *   in the declarations. The reading is authored as its own constraint with
 *   its own epsilon because a reading that treats the floor as coordination
 *   and a reading that treats it as extraction cannot share one extraction
 *   value (epsilon-invariance, DP-001). The other readings are separate
 *   constraints linked through network.affects_constraints and are not
 *   described here.
 *
 * KEY AGENTS:
 *   - precarious_workers: primary beneficiary (powerless/constrained) â gains a reservation option against bad employers
 *   - unpaid_caregivers: beneficiary (powerless/constrained) â paid as persons rather than as dependents
 *   - artists_and_creative_workers: beneficiary (moderate/mobile) â absorbs income variance without abandoning the practice
 *   - abuse_survivors: beneficiary (powerless/constrained) â cash exit ramp that requires no proof of abuse
 *   - net_contributor_households: dual-positioned beneficiary/payer (organized/constrained) â funds the floor, receives it, net position contested
 *   - federal_fiscal_authority: agenda setter (institutional/arbitrage) â raises revenue, sets the level, administers the payment
 *   - high_need_transfer_recipients: excluded (powerless/trapped) â needs above the floor, not at the table
 *   - policy_evaluation_researchers: analytical observer (analytical/analytical) â supplies the shared evidence base
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(unconditional_income_support__freedom_floor_reading, 0.32).
domain_priors:suppression_score(unconditional_income_support__freedom_floor_reading, 0.15).
domain_priors:theater_ratio(unconditional_income_support__freedom_floor_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(unconditional_income_support__freedom_floor_reading, extractiveness, 0.32).
narrative_ontology:constraint_metric(unconditional_income_support__freedom_floor_reading, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(unconditional_income_support__freedom_floor_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(unconditional_income_support__freedom_floor_reading, accessibility_collapse, 0.28).
narrative_ontology:constraint_metric(unconditional_income_support__freedom_floor_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(unconditional_income_support__freedom_floor_reading, rope).
narrative_ontology:human_readable(unconditional_income_support__freedom_floor_reading, "Unconditional Income Floor as Autonomy Guarantee").
narrative_ontology:topic_domain(unconditional_income_support__freedom_floor_reading, "political_economy/social_policy").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(unconditional_income_support__freedom_floor_reading, 'a36fdd8e-1963-4d01-b755-cbb358667099').
narrative_ontology:cs_kernel_codification('a36fdd8e-1963-4d01-b755-cbb358667099', distributed).
narrative_ontology:cs_authority_grounding('a36fdd8e-1963-4d01-b755-cbb358667099', distributed).
narrative_ontology:cs_reading_relation('a36fdd8e-1963-4d01-b755-cbb358667099', unconditional_income_support__dependency_trap_reading, coexists_with).
narrative_ontology:cs_reading_relation('a36fdd8e-1963-4d01-b755-cbb358667099', unconditional_income_support__universality_paradox_reading, influences).
narrative_ontology:cs_axiom('a36fdd8e-1963-4d01-b755-cbb358667099', foundational, unconditional_floor_expands_effective_liberty).
narrative_ontology:cs_axiom_status(unconditional_floor_expands_effective_liberty, holdable).
narrative_ontology:cs_axiom_grounding('a36fdd8e-1963-4d01-b755-cbb358667099', unconditional_floor_expands_effective_liberty, deontological).
narrative_ontology:cs_axiom('a36fdd8e-1963-4d01-b755-cbb358667099', secondary, labor_supply_response_is_second_order).
narrative_ontology:cs_axiom_status(labor_supply_response_is_second_order, holdable).
narrative_ontology:cs_axiom_grounding('a36fdd8e-1963-4d01-b755-cbb358667099', labor_supply_response_is_second_order, empirically_contingent).
narrative_ontology:cs_reference_frame('a36fdd8e-1963-4d01-b755-cbb358667099', autonomy_floor_framework).
narrative_ontology:cs_drift_state('a36fdd8e-1963-4d01-b755-cbb358667099', contemporary_automation_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('a36fdd8e-1963-4d01-b755-cbb358667099', '').
narrative_ontology:cs_kernel_id(unconditional_income_support__freedom_floor_reading, unconditional_income_support).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(unconditional_income_support__freedom_floor_reading, precarious_workers).
narrative_ontology:constraint_beneficiary(unconditional_income_support__freedom_floor_reading, unpaid_caregivers).
narrative_ontology:constraint_beneficiary(unconditional_income_support__freedom_floor_reading, artists_and_creative_workers).
narrative_ontology:constraint_beneficiary(unconditional_income_support__freedom_floor_reading, abuse_survivors).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(unconditional_income_support__freedom_floor_reading, net_contributor_households).
narrative_ontology:constraint_victim(unconditional_income_support__freedom_floor_reading, net_contributor_households).
narrative_ontology:constraint_vindicates(unconditional_income_support__freedom_floor_reading, income_floor_is_a_condition_of_effective_liberty).
narrative_ontology:constraint_vindicates(unconditional_income_support__freedom_floor_reading, unconditionality_reduces_administered_stigma).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Work gig, seasonal, temp, and minimum-wage jobs where the next shift is not guaranteed and the cost of refusing a bad one is immediate. The floor gives them a reservation option: they can decline a dangerous or degrading job without losing rent money. Exit from the arrangement is not the point; the arrangement is what widens their exit from bad employers. They have little individual political power and depend on the payment's universality for its durability.
narrative_ontology:constraint_stakeholder(unconditional_income_support__freedom_floor_reading, precarious_workers, beneficiary,
    powerless, biographical, constrained, national).

% Spend years raising children or caring for disabled and elderly relatives without wages, supported only through a partner's income or means-tested programs that require proof of need and often impose work obligations. The floor pays them as persons rather than as dependents. Leaving care work is not realistically available to them, but leaving a dependency relationship becomes available.
narrative_ontology:constraint_stakeholder(unconditional_income_support__freedom_floor_reading, unpaid_caregivers, beneficiary,
    powerless, biographical, constrained, national).

% Have lumpy, uncertain income and often take flexible day jobs to fund the work. The floor lets them absorb a year of low sales without abandoning the practice or taking a full-time job that ends it. They are more mobile than the other beneficiary seats and are the most visible advocacy constituency for the arrangement.
narrative_ontology:constraint_stakeholder(unconditional_income_support__freedom_floor_reading, artists_and_creative_workers, beneficiary,
    moderate, biographical, mobile, national).

% Often cannot leave a violent or controlling household because leaving means losing housing, income, or children. The floor is a cash exit ramp that requires no proof of abuse to an administrator and no shelter bed. Their stake is the most concentrated and time-critical of any beneficiary seat, and they are the least able to advocate for it publicly without risk.
narrative_ontology:constraint_stakeholder(unconditional_income_support__freedom_floor_reading, abuse_survivors, beneficiary,
    powerless, immediate, constrained, local).

% Receive the same unconditional payment as everyone but pay more in tax than they receive. Whether their net position is a loss depends on how they value the insurance (their own future job loss, illness, or care obligations), the floor's effect on wages and rents, and what the revenue would otherwise do. They have real political exit: voting, jurisdiction shopping, capital mobility. The reading treats them as insured participants rather than a victim class; the fiscal-incidence omega records that this is contested, not settled.
narrative_ontology:constraint_stakeholder(unconditional_income_support__freedom_floor_reading, net_contributor_households, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(unconditional_income_support__freedom_floor_reading, net_contributor_households, payer).

% Raises the revenue, sets the payment level, and administers disbursement (or delegates it to the tax authority). It bears the political cost of taxation and gains the credit for the payment, and it can change the level or the funding formula. Its exit is analytical rather than personal: it can shift the design toward conditional or targeted variants if the coalition demands it.
narrative_ontology:constraint_stakeholder(unconditional_income_support__freedom_floor_reading, federal_fiscal_authority, agenda_setter,
    institutional, generational, arbitrage, national).

% Receive more than a flat floor would pay through disability, housing, or medical programs, and often need services rather than cash. A universal floor funded partly by consolidating targeted programs could leave them worse off while making their needs less politically visible. They are not at the bargaining table in most floor proposals; advocacy organizations and administrators speak for them, if anyone does.
narrative_ontology:constraint_stakeholder(unconditional_income_support__freedom_floor_reading, high_need_transfer_recipients, excluded,
    powerless, immediate, trapped, national).

% Study the natural experiments (Alaska's dividend, Kenya's long-term transfers, Finland's pilot, pandemic stimulus checks) and the older negative-income-tax trials. They neither receive nor pay the transfer in any special measure; their influence runs through the empirical claims each reading cites, and their findings on labor supply, hardship, and health form the shared evidence base over which the readings disagree.
narrative_ontology:constraint_stakeholder(unconditional_income_support__freedom_floor_reading, policy_evaluation_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(unconditional_income_support__freedom_floor_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates a common assurance baseline: every person knows a minimum income exists regardless of employer, partner, or household, so work, care, and exit from bad relationships can be chosen rather than compelled by the alternative of destitution. It also socializes market risk (unemployment, illness, caregiving, automation) across the whole population instead of concentrating it on those least able to bear it.
% TRANSFER_FUNCTION: Moves a share of economy-wide income and resource rents to every resident as an unconditional payment. The direct flow runs from net contributors (raised through progressive taxation or rent capture) to all residents, including those contributors; the indirect flow runs from employers' wage-setting power to workers' reservation options, and from means-tested administrators to recipients, since conditionality and its stigma are what the floor displaces.
% ABSENT_VOICES: Recipients whose needs exceed the floor (disability, chronic illness, housing insecurity in expensive metros) would object that a flat payment can be a cut relative to targeted aid and that their coalition weakens once everyone receives something. Future taxpayers, and non-citizens excluded by residency rules in most proposals, are also absent. Employers who rely on a labor surplus and administrators of the conditional apparatus speak through proxy organizations rather than as named seats.
% DISAPPEARANCE_RATIONALE: Remove the floor overnight and the reservation wage falls back to whatever a bad employer, a bad partner, or an unpaid care obligation allows; caregivers and abuse survivors return to dependency; the conditional apparatus with work requirements and eligibility policing re-expands. The arrangement it displaces is a real one, so the world does not stay the same. Whether it rearranges for the better is the contested part, not whether it rearranges.
% FOUNDING_PROBLEM: Industrial-era destitution without a provider: unemployment, injury, old age, and care work left people with no income unless an employer or a household head supplied it. The poor-law and means-tested apparatus built to answer that problem administered it through stigma, conditionality, and traps that punished work and saving.
% FOUNDING_PROBLEM_CORROBORATION: Social historians of the poor laws and the welfare state, outside any beneficiary set, document the founding problem. Empirical corroboration on labor supply and hardship comes from the Alaska Permanent Fund Dividend, the Kenya GiveDirectly experiment, Finland's pilot, and pandemic stimulus checks, analyzed by researchers who do not administer the program. No one attests the founding problem on behalf of those who would administer the floor; critics attest that the problem has been replaced by a new one (dependency), which is a disputed empirical claim rather than an account of the origin.
narrative_ontology:disappearance_verdict(unconditional_income_support__freedom_floor_reading, world_rearranges).
narrative_ontology:founding_problem_status(unconditional_income_support__freedom_floor_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(unconditional_income_support__freedom_floor_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(unconditional_income_support__freedom_floor_reading, 'none', 1).
narrative_ontology:epsilon_provenance(unconditional_income_support__freedom_floor_reading, 0.32, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(unconditional_income_support__freedom_floor_reading_tests).
:- end_tests(unconditional_income_support__freedom_floor_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.32: the floor moves a real share of income from net contributors to all residents, so it is not free, but recipients are not policed, sanctioned, or trapped, and the transfer is a broad risk pool rather than a rent. Suppression is low (0.15) because unconditionality removes the eligibility machinery that makes means-tested support coercive: no work requirements, no reporting, no caseworker discretion over the payment. Accessibility collapse is low (0.28): the floor does not close alternatives off, it opens them, since work, care, education, and saving all remain available and become more reachable. Resistance is substantial (0.62): the arrangement faces organized opposition from fiscal conservatives, workfare administrators, and the incentive-based reading, and has never been implemented at national scale in a high-income economy. Theater ratio (0.30) reflects that much activity around the floor is advocacy and pilot announcement rather than delivery, while the delivered pilots and dividends are real. The measurement series run on one shared time grid so both tracked metrics are authored at every examined point, and the final values equal the authored scalar metrics.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary seats the arrangement is a shared guarantee: it widens options and asks nothing in return. From the fiscal seat it is a priced commitment: a payment level, a revenue formula, and a political cost that must be defended every cycle. From the high-need excluded seat it can look like a downgrade dressed as generosity, since a flat payment may replace larger targeted benefits. The engine computes each seat's type from power, exit, and directionality; the authored claim does not adjudicate between the seats.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared for the four recipient seats: precarious workers, unpaid caregivers, creative workers, and abuse survivors. Their directionality sits toward the beneficiary end because the constraint subsidizes them, giving them a payment plus an option they did not have. No victim group is declared under this reading's account. Net contributor households are authored as dual-positioned (beneficiary primary, payer secondary): they receive the payment and fund it, and their net directionality depends on the funding schedule and on how they value the insurance, which is exactly what the fiscal-incidence omega leaves open. The fiscal authority is the agenda setter, not a target: it administers and can redesign. High-need recipients are excluded rather than targeted, so no directionality is asserted for them by declaration.
 *
 * MANDATROPHY ANALYSIS:
 *   The floor's founding problem (income insecurity without a provider) is live, while the means-tested apparatus built around it has visibly outlived parts of its mandate: work requirements, eligibility policing, and stigma persist long after the poverty they were meant to address was shown to persist alongside them. The reading prevents two mislabelings. First, it prevents reading the conditional apparatus as coordination: the paperwork and the sanctions are extraction that the floor would remove. Second, it prevents reading the payment as pure gift: the floor is a risk pool that net contributors also draw on, which is why the incidence question is kept open rather than resolved by declaring a victim class. The mandate is durable in the other direction too: once a floor exists it is politically costly to remove, which is why such arrangements tend to persist even when the founding problem is contested.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'This story is one reading of the kernel ''unconditional income support''. Where exactly do the readings disagree structurally, and would the classification change if the kernel were instantiated under a sibling''s account?',
    'Compare the readings'' authored beneficiary/victim structures and their empirical premises against the same evidence base (Alaska, Kenya, Finland, pandemic stimulus checks); the disagreement resolves only where that evidence distinguishes incentive effects from autonomy effects.',
    'Under a dependency-trap account the net contributors would be declared victims and the arrangement would compute as tangled rope or snare; under a universality-paradox account the political coalition rather than the transfer would be the constraint. This story instantiates the freedom-floor reading only.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'The kernel is read differently by each reading; only one reading is generated here.').

omega_variable(
    fiscal_incidence_net_loser,
    'Does the floor produce concentrated net losers once funding is counted, and who are they?',
    'Distributional incidence analysis of a specific funding schedule against the universal payment, including behavioral responses in wages, rents, and labor supply.',
    'If a concentrated, non-exiting net-loser class exists, the arrangement is a tangled rope rather than the coordination rope this reading claims; if the net burden is diffuse and progressive, the reading''s Pareto account holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fiscal_incidence_net_loser, empirical, 'Whether the floor has net losers and whether they are concentrated.').

omega_variable(
    labor_supply_generalization,
    'Do the small labor-supply responses observed in Alaska, Kenya, Finland, and the pandemic stimulus checks generalize to a permanent national floor at a subsistence-level payment?',
    'Long-run evidence from a large permanent implementation, or meta-analysis across pilot durations and payment levels; the pilots differ from a national scheme in duration, funding, and surrounding means-tested provision.',
    'Large labor-supply reductions would raise measured extraction (more net contributors per recipient) and strengthen the dependency-trap reading; small responses keep this reading''s moderate epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(labor_supply_generalization, empirical, 'External validity of the pilot evidence on work effort.').

omega_variable(
    targeted_aid_displacement,
    'Does a universal floor crowd out targeted aid for people whose needs exceed the floor?',
    'Cross-jurisdiction comparison of program mix after universal benefits expand, plus budget-incidence modeling of the political-economy feedback between universal and targeted coalitions.',
    'Substantial crowding-out would move high-need recipients from the excluded margin into the victim set and shift that seat toward extraction; no crowding-out leaves the reading''s beneficiary account intact.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(targeted_aid_displacement, empirical, 'Whether universality protects or erodes targeted provision.').

omega_variable(
    transfer_vs_financing_framing,
    'Is the kernel best framed as the transfer (the payment side) or as the financing regime (the tax side that makes it sustainable)?',
    'Author both framings as separate constraints and compare their classifications; the framing that reproduces the readings'' disagreement is the better kernel description.',
    'The transfer framing yields a coordination structure with a diffuse beneficiary set; the financing framing yields an extraction structure with concentrated payers. This story adopts the transfer framing, which is the freedom-floor reading''s own frame.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(transfer_vs_financing_framing, conceptual, 'Which side of the arrangement the kernel names.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(unconditional_income_support__freedom_floor_reading, 1968, 2030).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(unco_tr_t1968, unconditional_income_support__freedom_floor_reading, theater_ratio, 1968, 0.6).
narrative_ontology:measurement_basis(unco_tr_t1968, observed).
narrative_ontology:measurement(unco_tr_t1982, unconditional_income_support__freedom_floor_reading, theater_ratio, 1982, 0.45).
narrative_ontology:measurement_basis(unco_tr_t1982, observed).
narrative_ontology:measurement(unco_tr_t1996, unconditional_income_support__freedom_floor_reading, theater_ratio, 1996, 0.42).
narrative_ontology:measurement_basis(unco_tr_t1996, observed).
narrative_ontology:measurement(unco_tr_t2008, unconditional_income_support__freedom_floor_reading, theater_ratio, 2008, 0.38).
narrative_ontology:measurement_basis(unco_tr_t2008, observed).
narrative_ontology:measurement(unco_tr_t2020, unconditional_income_support__freedom_floor_reading, theater_ratio, 2020, 0.34).
narrative_ontology:measurement_basis(unco_tr_t2020, observed).
narrative_ontology:measurement(unco_tr_t2025, unconditional_income_support__freedom_floor_reading, theater_ratio, 2025, 0.32).
narrative_ontology:measurement_basis(unco_tr_t2025, observed).
narrative_ontology:measurement(unco_tr_t2030, unconditional_income_support__freedom_floor_reading, theater_ratio, 2030, 0.3).
narrative_ontology:measurement_basis(unco_tr_t2030, projected).

% Extraction over time
narrative_ontology:measurement(unco_be_t1968, unconditional_income_support__freedom_floor_reading, base_extractiveness, 1968, 0.08).
narrative_ontology:measurement_basis(unco_be_t1968, observed).
narrative_ontology:measurement(unco_be_t1982, unconditional_income_support__freedom_floor_reading, base_extractiveness, 1982, 0.1).
narrative_ontology:measurement_basis(unco_be_t1982, observed).
narrative_ontology:measurement(unco_be_t1996, unconditional_income_support__freedom_floor_reading, base_extractiveness, 1996, 0.14).
narrative_ontology:measurement_basis(unco_be_t1996, observed).
narrative_ontology:measurement(unco_be_t2008, unconditional_income_support__freedom_floor_reading, base_extractiveness, 2008, 0.18).
narrative_ontology:measurement_basis(unco_be_t2008, observed).
narrative_ontology:measurement(unco_be_t2020, unconditional_income_support__freedom_floor_reading, base_extractiveness, 2020, 0.24).
narrative_ontology:measurement_basis(unco_be_t2020, observed).
narrative_ontology:measurement(unco_be_t2025, unconditional_income_support__freedom_floor_reading, base_extractiveness, 2025, 0.28).
narrative_ontology:measurement_basis(unco_be_t2025, observed).
narrative_ontology:measurement(unco_be_t2030, unconditional_income_support__freedom_floor_reading, base_extractiveness, 2030, 0.32).
narrative_ontology:measurement_basis(unco_be_t2030, projected).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(unconditional_income_support__freedom_floor_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(unconditional_income_support__freedom_floor_reading, resource_allocation).
narrative_ontology:affects_constraint(unconditional_income_support__freedom_floor_reading, unconditional_income_support__dependency_trap_reading).
narrative_ontology:affects_constraint(unconditional_income_support__freedom_floor_reading, unconditional_income_support__universality_paradox_reading).

% DUAL FORMULATION NOTE:
% The three stories form one constraint family: they share a kernel (unconditional income support) and a referent (the standing arrangement of an unconditional cash floor), but differ in epsilon, beneficiary/victim structure, and type because each reading locates the disagreement at a different structural element. This reading's epsilon is moderate with no declared victim class; the dependency-trap reading's is higher with net contributors and the poor as victims; the universality-paradox reading's is ambiguous because its claim concerns the political path rather than the transfer. Per the epsilon-invariance principle they are separate constraints linked by network edges, not one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
