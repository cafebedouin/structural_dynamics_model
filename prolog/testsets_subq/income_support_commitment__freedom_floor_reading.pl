% ============================================================================
% CONSTRAINT STORY: income_support_commitment__freedom_floor_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_income_support_commitment__freedom_floor_reading, []).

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
 *   constraint_id: income_support_commitment__freedom_floor_reading
 *   human_readable: Unconditional Income Floor as Freedom-Enabling Exit Capacity
 *   domain: political_economy/social_policy
 *
 * SUMMARY:
 *   The income support commitment is the standing arrangement through which a
 *   polity pools income risk: taxes are collected broadly and paid out as
 *   transfers that keep people from zero income when work is unavailable,
 *   unsafe, or incompatible with care. This reading assesses that arrangement
 *   as a freedom floor. On its account the transfer is coordination (risk
 *   pooling, insurance, and a reservation wage that limits employer
 *   wage-setting power), while the extraction sits in the conditionality
 *   layer that has grown over the floor: work requirements, sanctions,
 *   eligibility gates, and time limits that convert support into labor-market
 *   discipline. The reading therefore authors a mostly-coordinating
 *   constraint with a real and increasing extractive margin, and it locates
 *   the promise of unconditionality exactly at that margin: an income that
 *   cannot be withdrawn for refusing a bad job or leaving a bad household is
 *   what turns support into an exit option.
 *
 * KEY AGENTS:
 *   - caregivers: Primary beneficiary (powerless/constrained) â the floor pays for care work that markets do not
 *   - precarious_workers: Primary beneficiary and residual payer (powerless/constrained) â the floor raises the reservation wage; conditionality still extracts from them
 *   - abuse_survivors: Beneficiary (powerless/constrained) â the floor is the material basis of household exit
 *   - artists_and_entrepreneurs: Beneficiary (moderate/mobile) â the floor absorbs income risk
 *   - low_wage_employers: Agenda setter and conditionality beneficiary (organized/mobile) â push work requirements and collect labor discipline
 *   - net_tax_contributors: Funding payer (powerful/arbitrage) â bear the tax cost and can move income and residence
 *   - welfare_administration: Agenda setter (institutional/constrained) â administers the gates
 *   - undocumented_residents: Excluded (powerless/trapped) â outside the membership boundary
 *   - social_policy_researchers: Analytical observer (analytical/analytical) â measure the effects
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(income_support_commitment__freedom_floor_reading, 0.22).
domain_priors:suppression_score(income_support_commitment__freedom_floor_reading, 0.32).
domain_priors:theater_ratio(income_support_commitment__freedom_floor_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(income_support_commitment__freedom_floor_reading, extractiveness, 0.22).
narrative_ontology:constraint_metric(income_support_commitment__freedom_floor_reading, suppression_requirement, 0.32).
narrative_ontology:constraint_metric(income_support_commitment__freedom_floor_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(income_support_commitment__freedom_floor_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(income_support_commitment__freedom_floor_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(income_support_commitment__freedom_floor_reading, rope).
narrative_ontology:human_readable(income_support_commitment__freedom_floor_reading, "Unconditional Income Floor as Freedom-Enabling Exit Capacity").
narrative_ontology:topic_domain(income_support_commitment__freedom_floor_reading, "political_economy/social_policy").

domain_priors:requires_active_enforcement(income_support_commitment__freedom_floor_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(income_support_commitment__freedom_floor_reading, '3efa8668-8d04-4c4d-8a17-15ad4b9df432').
narrative_ontology:cs_kernel_codification('3efa8668-8d04-4c4d-8a17-15ad4b9df432', formalized).
narrative_ontology:cs_authority_grounding('3efa8668-8d04-4c4d-8a17-15ad4b9df432', distributed).
narrative_ontology:cs_reading_relation('3efa8668-8d04-4c4d-8a17-15ad4b9df432', income_support_commitment__dependency_trap_reading, coexists_with).
narrative_ontology:cs_reading_relation('3efa8668-8d04-4c4d-8a17-15ad4b9df432', income_support_commitment__targeting_efficiency_reading, influences).
narrative_ontology:cs_axiom('3efa8668-8d04-4c4d-8a17-15ad4b9df432', foundational, universal_floor_preserves_dignity_without_stigma).
narrative_ontology:cs_axiom_status(universal_floor_preserves_dignity_without_stigma, holdable).
narrative_ontology:cs_axiom_grounding('3efa8668-8d04-4c4d-8a17-15ad4b9df432', universal_floor_preserves_dignity_without_stigma, deontological).
narrative_ontology:cs_axiom('3efa8668-8d04-4c4d-8a17-15ad4b9df432', foundational, unconditional_transfer_expands_exit_capacity).
narrative_ontology:cs_axiom_status(unconditional_transfer_expands_exit_capacity, holdable).
narrative_ontology:cs_axiom_grounding('3efa8668-8d04-4c4d-8a17-15ad4b9df432', unconditional_transfer_expands_exit_capacity, empirically_contingent).
narrative_ontology:cs_reference_frame('3efa8668-8d04-4c4d-8a17-15ad4b9df432', universal_social_citizenship_floor).
narrative_ontology:cs_drift_state('3efa8668-8d04-4c4d-8a17-15ad4b9df432', contemporary_activation_policy_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('3efa8668-8d04-4c4d-8a17-15ad4b9df432', '').
narrative_ontology:cs_kernel_id(income_support_commitment__freedom_floor_reading, income_support_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(income_support_commitment__freedom_floor_reading, caregivers).
narrative_ontology:constraint_beneficiary(income_support_commitment__freedom_floor_reading, precarious_workers).
narrative_ontology:constraint_beneficiary(income_support_commitment__freedom_floor_reading, abuse_survivors).
narrative_ontology:constraint_beneficiary(income_support_commitment__freedom_floor_reading, artists_and_entrepreneurs).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(income_support_commitment__freedom_floor_reading, low_wage_employers).
narrative_ontology:constraint_victim(income_support_commitment__freedom_floor_reading, precarious_workers).
narrative_ontology:constraint_victim(income_support_commitment__freedom_floor_reading, net_tax_contributors).
narrative_ontology:constraint_vindicates(income_support_commitment__freedom_floor_reading, social_citizenship_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Provide unpaid care for children, elders, or disabled relatives. The floor pays them an income independent of a wage or a partner, so care work does not have to be purchased with poverty or dependence. Their exit from paid work is often not a choice; what the floor changes is whether they can return without destitution.
narrative_ontology:constraint_stakeholder(income_support_commitment__freedom_floor_reading, caregivers, beneficiary,
    powerless, biographical, constrained, national).

% Move between insecure, low-wage jobs. The floor raises the wage they can refuse and carries them between jobs; in the conditioned system they still face work requirements, paperwork, and sanctions, which is the margin where the arrangement takes from them rather than gives.
narrative_ontology:constraint_stakeholder(income_support_commitment__freedom_floor_reading, precarious_workers, beneficiary,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(income_support_commitment__freedom_floor_reading, precarious_workers, payer).

% The floor is the material basis for leaving a violent partner: an income that does not depend on the partner's wage or on proving abuse to a caseworker. Means-tested or conditioned support keeps them tied to the household or to an administrative gatekeeper, and benefit cliffs penalize leaving.
narrative_ontology:constraint_stakeholder(income_support_commitment__freedom_floor_reading, abuse_survivors, beneficiary,
    powerless, biographical, constrained, national).

% Take income risk for creative or venture work. The floor absorbs a bad year without forcing them to abandon the work or take a job that ends it. They are a small share of claimants but the clearest case of the floor as risk capital; they can also move countries, so their political voice is weaker than their dependence suggests.
narrative_ontology:constraint_stakeholder(income_support_commitment__freedom_floor_reading, artists_and_entrepreneurs, beneficiary,
    moderate, biographical, mobile, national).

% Set wages and working conditions in low-wage sectors and lobby on the design of income support. A conditioned floor is a labor subsidy: the threat of losing benefits disciplines workers and lowers the reservation wage. An unconditional floor does the opposite, which is why they support work requirements while opposing universality. They can relocate or reincorporate, so they carry little of the tax cost and much of the labor-discipline benefit.
narrative_ontology:constraint_stakeholder(income_support_commitment__freedom_floor_reading, low_wage_employers, agenda_setter,
    organized, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(income_support_commitment__freedom_floor_reading, low_wage_employers, beneficiary).

% Fund the transfer through progressive taxation of income, capital, and consumption. They can shift income and residence across borders, so their exit is credible and caps the floor's generosity. Their cost is real; whether it is extraction or the price of coordination is the kernel's question.
narrative_ontology:constraint_stakeholder(income_support_commitment__freedom_floor_reading, net_tax_contributors, payer,
    powerful, biographical, arbitrage, global).

% Runs eligibility, work requirements, sanctions, and casework. Its discretion, headcount, and mandate grow with conditionality and shrink under a universal floor. It attests that conditions protect claimants and preserve public support, while administering the gates the reading treats as extraction.
narrative_ontology:constraint_stakeholder(income_support_commitment__freedom_floor_reading, welfare_administration, agenda_setter,
    institutional, generational, constrained, national).

% Work and pay consumption taxes in the same labor market but sit outside the entitlement. A universal floor defined by citizenship still excludes them, so the membership boundary survives the shift from means-testing to universality. They would have something to say about who counts.
narrative_ontology:constraint_stakeholder(income_support_commitment__freedom_floor_reading, undocumented_residents, excluded,
    powerless, biographical, trapped, national).

% Measure labor supply, poverty, health, and caregiver outcomes of transfers. Their estimates are the empirical field on which the readings contest one another; they neither collect the transfer nor set its terms.
narrative_ontology:constraint_stakeholder(income_support_commitment__freedom_floor_reading, social_policy_researchers, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(income_support_commitment__freedom_floor_reading, low_wage_employers).
narrative_ontology:fixing_cost_class(income_support_commitment__freedom_floor_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Pools income risk across the life course with a broad tax base, so no resident must face unemployment, illness, caregiving, or leaving a household at zero income; as a standing floor it also sets a reservation wage, which is how it coordinates the labor market's bargaining structure.
% TRANSFER_FUNCTION: Moves income from the tax base (progressive taxation of wages, capital, and consumption) to residents as a floor; because the floor is unconditional, it also moves bargaining power from employers to workers by making the refusal of a bad job survivable.
% ABSENT_VOICES: Undocumented residents, who pay consumption taxes and work in the same labor market but are outside the entitlement; people whose need is for services (disability support, housing, care infrastructure) rather than cash; and future taxpayers who inherit the funding obligation. None is at the table, which is why the members' agreement on universality should not be read as consensus about the boundary.
% DISAPPEARANCE_RATIONALE: If the floor vanished overnight, caregivers would be pushed into paid work or a partner's income, abuse survivors would lose the material basis for leaving, artists and founders would abandon risky work, and the reservation wage would fall, shifting bargaining power to employers. Households and the labor market both reorganize; the coordination function would be rebuilt in some other form, badly.
% FOUNDING_PROBLEM: Wage dependence without a buffer: unemployment, illness, old age, and caregiving left households destitute, and family and charitable support failed in coverage and in dignity.
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the benefiting parties by public health research on poverty and ill health, by international bodies (ILO, UN special rapporteurs on poverty and human rights), and backhandedly by employers, whose lobbying against unconditional floors attests that the floor changes the wage-setting relationship they depend on. The conditionality administration attests a different status: that the live problem is work incentives rather than income security.
narrative_ontology:disappearance_verdict(income_support_commitment__freedom_floor_reading, world_rearranges).
narrative_ontology:founding_problem_status(income_support_commitment__freedom_floor_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(income_support_commitment__freedom_floor_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(income_support_commitment__freedom_floor_reading, 'none', 1).
narrative_ontology:epsilon_provenance(income_support_commitment__freedom_floor_reading, 0.22, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(income_support_commitment__freedom_floor_reading_tests).
:- end_tests(income_support_commitment__freedom_floor_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.22 at the end of the interval) because the transfer itself moves money to the people the constraint governs; what is extracted is the conditionality margin (paperwork, sanctions, time limits, and the wage discipline they produce), not the transfer. Suppression is somewhat higher (0.32) because that margin is actively enforced. Theater is 0.30: activation rhetoric ('supporting work') has grown faster than the employment outcomes it claims, the classic substitution of a proxy goal for the floor's function. Accessibility collapse is 0.38: alternatives (savings, family, charity, employer benefits, other countries) exist but are unreliable and often triggered by the same events that create need. Resistance is 0.42: taxpayers and employers resist expansion while claimants resist conditionality, so the constraint meets opposition from both directions. All three series share one time grid (1945-2025, seven points) so every metric is authored at every examined point; they rise together as conditionality accumulated after the postwar expansion.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute very differently. For caregivers, survivors, and precarious workers the arrangement is a subsidy (d near 0) that gives them an exit option, and the conditionality margin is the part that hurts. For low-wage employers the unconditioned floor is a cost (a higher reservation wage) while the conditioned floor is a benefit (labor discipline), so their relationship to the same constraint flips with its design. For net taxpayers the cost is direct and their exit is credible (arbitrage), which is why the floor's level is contested in a way its principle is not. The administration's discretion shrinks under universality, so it is an agenda setter with an institutional interest in the gates. Undocumented residents are outside the membership boundary and experience none of the benefit.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared for the four groups the floor actually subsidizes: caregivers, precarious workers, abuse survivors, and artists/entrepreneurs. They have different exits (constrained for the first three, mobile for the fourth), which differentiates their d values: a survivor who cannot leave a household sits nearer the target end than a founder who can move. No victim group is declared: claimants are net beneficiaries of a transfer that exceeds the conditionality burden, even though the conditionality margin extracts from them. Employers appear as an agenda setter with a secondary beneficiary role because they collect labor discipline from conditionality, not from the floor; under universality their relationship reverses. Taxpayers bear the funding cost with arbitrage-grade exit, the structural reason the floor is capped.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's founding function, income pooling, is live: destitution without a wage has not gone away, and the disappearance verdict is world_rearranges. The conditionality layer is a different matter. Its original justification was moral-hazard administration in an era of tight labor markets and paternalist casework; it persisted while the labor market that justified it changed, and it now delivers labor discipline more reliably than it delivers employment. That is a mandatrophic profile for the gates, not for the transfer. Keeping the two separate is what prevents the whole arrangement from being mislabeled as extraction: the money moves as coordination, the gates move as extraction, and only the margin is captured. The reading predicts that removing the gates would rearrange the labor market (higher reservation wage) without collapsing the pooling function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Which structural element of the income support commitment do the readings disagree about, and what would a sibling reading change?',
    'Compare the readings'' authored structural data over the same kernel: the dependency-trap reading locates the effect in the transfer''s unconditionality; the targeting reading locates it in the universal eligibility boundary; this reading locates it in the conditionality layer and the adequacy of the floor.',
    'If the labor-supply effects are caused by unconditionality itself, the dependency-trap reading''s beneficiary/victim structure is correct and this reading''s is wrong; if they are caused by conditionality, the reverse. The readings cannot both be right about the same referent, though each can be right about a different margin.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this story is the freedom_floor_reading of kernel income_support_commitment.').

omega_variable(
    labor_supply_response,
    'Does an unconditional floor reduce paid work, as the dependency-trap reading predicts, or increase matching quality and risk-taking, as this reading predicts?',
    'Randomized and quasi-experimental evidence from cash transfer, dividend, and basic income pilots: labor force participation, hours, job quality, caregiving, entrepreneurship, and household separations.',
    'Large aggregate withdrawal supports the dependency-trap reading; improved matching, caregiving, and risk-taking without large withdrawal supports this reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(labor_supply_response, empirical, 'Labor supply and matching effects of unconditionality.').

omega_variable(
    stigma_relocation,
    'Does universality eliminate stigma, or relocate it to the membership boundary?',
    'Survey and qualitative comparisons of perceived stigma under universal versus means-tested programs, together with the treatment of non-citizens at the boundary.',
    'If stigma merely relocates, the reading''s dignity claim is weaker and the beneficiary set overstates the elimination of stigma.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(stigma_relocation, empirical, 'Whether universality eliminates stigma or relocates it.').

omega_variable(
    tax_base_sustainability,
    'Can the funding base sustain an adequate floor given capital mobility and the elasticity of high incomes?',
    'Incidence analysis and cross-country comparison of revenue from progressive taxation under different capital mobility regimes.',
    'If the base is highly elastic, the floor''s level is capped by taxpayers'' exit option and the reading''s promise is limited to a low floor.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(tax_base_sustainability, empirical, 'Funding sustainability under capital mobility.').

omega_variable(
    referent_conditionality_layer,
    'Is the arrangement under contest the unconditional commitment or the conditioned implementation?',
    'Fix the referent by the reading''s own lights: assess the standing arrangement as the reading sees it (a floor with a conditionality layer), not the reading''s endorsed alternative (a fully universal floor), and compare extraction under both framings to see how much of the measured extraction is the conditionality layer.',
    'If most of the measured extraction is conditionality, this reading''s extraction is stable at the commitment level and the extraction is a policy variable; if extraction persists under universality, the commitment itself is extractive and the rope claim fails.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(referent_conditionality_layer, conceptual, 'Whether extraction measures the commitment or its conditioned implementation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(income_support_commitment__freedom_floor_reading, 1945, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(inco_tr_t1945, income_support_commitment__freedom_floor_reading, theater_ratio, 1945, 0.06).
narrative_ontology:measurement(inco_tr_t1960, income_support_commitment__freedom_floor_reading, theater_ratio, 1960, 0.08).
narrative_ontology:measurement(inco_tr_t1975, income_support_commitment__freedom_floor_reading, theater_ratio, 1975, 0.12).
narrative_ontology:measurement(inco_tr_t1990, income_support_commitment__freedom_floor_reading, theater_ratio, 1990, 0.2).
narrative_ontology:measurement(inco_tr_t2005, income_support_commitment__freedom_floor_reading, theater_ratio, 2005, 0.26).
narrative_ontology:measurement(inco_tr_t2018, income_support_commitment__freedom_floor_reading, theater_ratio, 2018, 0.28).
narrative_ontology:measurement(inco_tr_t2025, income_support_commitment__freedom_floor_reading, theater_ratio, 2025, 0.3).

% Extraction over time
narrative_ontology:measurement(inco_be_t1945, income_support_commitment__freedom_floor_reading, base_extractiveness, 1945, 0.12).
narrative_ontology:measurement(inco_be_t1960, income_support_commitment__freedom_floor_reading, base_extractiveness, 1960, 0.13).
narrative_ontology:measurement(inco_be_t1975, income_support_commitment__freedom_floor_reading, base_extractiveness, 1975, 0.15).
narrative_ontology:measurement(inco_be_t1990, income_support_commitment__freedom_floor_reading, base_extractiveness, 1990, 0.18).
narrative_ontology:measurement(inco_be_t2005, income_support_commitment__freedom_floor_reading, base_extractiveness, 2005, 0.2).
narrative_ontology:measurement(inco_be_t2018, income_support_commitment__freedom_floor_reading, base_extractiveness, 2018, 0.21).
narrative_ontology:measurement(inco_be_t2025, income_support_commitment__freedom_floor_reading, base_extractiveness, 2025, 0.22).

% Suppression requirement over time
narrative_ontology:measurement(inco_su_t1945, income_support_commitment__freedom_floor_reading, suppression_requirement, 1945, 0.14).
narrative_ontology:measurement(inco_su_t1960, income_support_commitment__freedom_floor_reading, suppression_requirement, 1960, 0.14).
narrative_ontology:measurement(inco_su_t1975, income_support_commitment__freedom_floor_reading, suppression_requirement, 1975, 0.17).
narrative_ontology:measurement(inco_su_t1990, income_support_commitment__freedom_floor_reading, suppression_requirement, 1990, 0.24).
narrative_ontology:measurement(inco_su_t2005, income_support_commitment__freedom_floor_reading, suppression_requirement, 2005, 0.29).
narrative_ontology:measurement(inco_su_t2018, income_support_commitment__freedom_floor_reading, suppression_requirement, 2018, 0.31).
narrative_ontology:measurement(inco_su_t2025, income_support_commitment__freedom_floor_reading, suppression_requirement, 2025, 0.32).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(income_support_commitment__freedom_floor_reading, resource_allocation).
narrative_ontology:affects_constraint(income_support_commitment__freedom_floor_reading, income_support_commitment__dependency_trap_reading).
narrative_ontology:affects_constraint(income_support_commitment__freedom_floor_reading, income_support_commitment__targeting_efficiency_reading).

% DUAL FORMULATION NOTE:
% The income support commitment decomposes into three readings of one kernel: dependency_trap (unconditionality distorts work incentives), freedom_floor (unconditionality enables exit), targeting_efficiency (universality misallocates). Each is a separate constraint with its own extraction over the same referent; they are linked here as a family, not merged into one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
