% ============================================================================
% CONSTRAINT STORY: climate_response_obligation__adaptation_priority
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_response_obligation__adaptation_priority, []).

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
 *   constraint_id: climate_response_obligation__adaptation_priority
 *   human_readable: Adaptation-Priority Climate Response (accept 2-3C warming, invest in resilience)
 *   domain: climate_policy/political_economy/intergenerational_ethics
 *
 * SUMMARY:
 *   This story instantiates the adaptation_priority reading of the
 *   climate_response_obligation kernel: the claim that 2-3C of warming is now
 *   inevitable, so the rational response is resilience investment rather than
 *   costly prevention. The reading has a genuine coordination core --
 *   protective works, early warning, insurance, and water management are real
 *   public goods -- and an asymmetric extraction core: the inevitability
 *   premise lowers the perceived value of mitigation, preserves the asset
 *   base of fossil capital, spares the present generation transition costs,
 *   and routes adaptation finance to where projects are bankable rather than
 *   where exposure is greatest. Future generations and low-emitting Global
 *   South communities enter the victim set: they inherit the warming without
 *   having chosen it and without the preventing investment. Wealthy adapting
 *   regions and infrastructure contractors cluster on the receiving side. The
 *   claim and the metrics are authored independently -- the reading is not
 *   pure extraction (it protects real people) and not pure coordination
 *   either.
 *
 * KEY AGENTS:
 *   - industrialized_state_governments: agenda setter (institutional/mobile) -- set the warming target policy plans against and allocate adaptation finance
 *   - fossil_capital: primary beneficiary (powerful/mobile) -- asset value protected by the transition's perceived infeasibility; the seat the gains accrue to
 *   - affluent_present_generation: beneficiary (organized/mobile) -- avoids near-term transition costs, keeps protective spending for its own infrastructure
 *   - adaptation_infrastructure_contractors: beneficiary (organized/mobile) -- revenue scales with adaptation budgets, not with avoided warming
 *   - wealthy_adapting_regions: beneficiary (institutional/mobile) -- absorb the bankable share of adaptation investment
 *   - future_generations: primary target (powerless/trapped) -- inherit the warming with no voice and no exit
 *   - global_south_communities: primary target (powerless/trapped) -- bear impacts with a fraction of the finance
 *   - climate_vulnerable_households: target (powerless/constrained) -- local and immediate exposure, thin protection
 *   - climate_justice_movement: excluded (organized/constrained) -- contests the inevitability premise from outside the table
 *   - integrated_assessment_modelers: analytical observer (analytical/analytical) -- produce the cost-benefit comparisons that make the pathway look optimal
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_response_obligation__adaptation_priority, 0.72).
domain_priors:suppression_score(climate_response_obligation__adaptation_priority, 0.58).
domain_priors:theater_ratio(climate_response_obligation__adaptation_priority, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_response_obligation__adaptation_priority, extractiveness, 0.72).
narrative_ontology:constraint_metric(climate_response_obligation__adaptation_priority, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(climate_response_obligation__adaptation_priority, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_response_obligation__adaptation_priority, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(climate_response_obligation__adaptation_priority, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_response_obligation__adaptation_priority, tangled_rope).
narrative_ontology:human_readable(climate_response_obligation__adaptation_priority, "Adaptation-Priority Climate Response (accept 2-3C warming, invest in resilience)").
narrative_ontology:topic_domain(climate_response_obligation__adaptation_priority, "climate_policy/political_economy/intergenerational_ethics").

domain_priors:requires_active_enforcement(climate_response_obligation__adaptation_priority).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_response_obligation__adaptation_priority, '7b53b62a-db08-47b0-8888-d17c974a9c02').
narrative_ontology:cs_kernel_codification('7b53b62a-db08-47b0-8888-d17c974a9c02', fixed_text).
narrative_ontology:cs_authority_grounding('7b53b62a-db08-47b0-8888-d17c974a9c02', distributed).
narrative_ontology:cs_reading_relation('7b53b62a-db08-47b0-8888-d17c974a9c02', climate_response_obligation__mitigation_priority, influences).
narrative_ontology:cs_reading_relation('7b53b62a-db08-47b0-8888-d17c974a9c02', climate_response_obligation__degrowth_reading, coexists_with).
narrative_ontology:cs_axiom('7b53b62a-db08-47b0-8888-d17c974a9c02', foundational, committed_warming_makes_prevention_marginal).
narrative_ontology:cs_axiom_status(committed_warming_makes_prevention_marginal, holdable).
narrative_ontology:cs_axiom_grounding('7b53b62a-db08-47b0-8888-d17c974a9c02', committed_warming_makes_prevention_marginal, empirically_contingent).
narrative_ontology:cs_axiom('7b53b62a-db08-47b0-8888-d17c974a9c02', foundational, near_term_protection_of_existing_people_is_the_primary_climate_duty).
narrative_ontology:cs_axiom_status(near_term_protection_of_existing_people_is_the_primary_climate_duty, holdable).
narrative_ontology:cs_axiom_grounding('7b53b62a-db08-47b0-8888-d17c974a9c02', near_term_protection_of_existing_people_is_the_primary_climate_duty, deontological).
narrative_ontology:cs_axiom('7b53b62a-db08-47b0-8888-d17c974a9c02', secondary, resilience_spending_outperforms_prevention_spending).
narrative_ontology:cs_axiom_status(resilience_spending_outperforms_prevention_spending, holdable).
narrative_ontology:cs_axiom_grounding('7b53b62a-db08-47b0-8888-d17c974a9c02', resilience_spending_outperforms_prevention_spending, instrumental).
narrative_ontology:cs_reference_frame('7b53b62a-db08-47b0-8888-d17c974a9c02', committed_warming_risk_management).
narrative_ontology:cs_drift_state('7b53b62a-db08-47b0-8888-d17c974a9c02', contemporary_post_paris_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('7b53b62a-db08-47b0-8888-d17c974a9c02', '').
narrative_ontology:cs_kernel_id(climate_response_obligation__adaptation_priority, climate_response_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_response_obligation__adaptation_priority, fossil_capital).
narrative_ontology:constraint_beneficiary(climate_response_obligation__adaptation_priority, affluent_present_generation).
narrative_ontology:constraint_beneficiary(climate_response_obligation__adaptation_priority, adaptation_infrastructure_contractors).
narrative_ontology:constraint_beneficiary(climate_response_obligation__adaptation_priority, wealthy_adapting_regions).
narrative_ontology:constraint_victim(climate_response_obligation__adaptation_priority, future_generations).
narrative_ontology:constraint_victim(climate_response_obligation__adaptation_priority, global_south_communities).
narrative_ontology:constraint_victim(climate_response_obligation__adaptation_priority, climate_vulnerable_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Set the warming level that policy plans against and decide how adaptation finance is allocated. Their fiscal capacity lets them protect their own territory while pledging support abroad, and their electorates reward visible protective spending over diffuse prevention costs. They can shift posture between regimes, but they answer to present voters rather than to the people who will bear the warming.
narrative_ontology:constraint_stakeholder(climate_response_obligation__adaptation_priority, industrialized_state_governments, agenda_setter,
    institutional, generational, mobile, global).

% Holds reserves, plants, pipelines, and the financial claims built on them. The premise that the warming level is settled protects the value of those assets: if prevention were treated as the primary response, a large share of them would be written down. Its financial capital can move between jurisdictions, so no single regulator can hold it in place, and it works the policy process through trade associations and direct advocacy.
narrative_ontology:constraint_stakeholder(climate_response_obligation__adaptation_priority, fossil_capital, beneficiary,
    powerful, biographical, mobile, global).

% Consumes the bulk of global energy and goods and would pay the near-term costs of rapid decarbonization -- higher energy prices, retooling, changed consumption -- inside its own lifetime. Adaptation spending protects its infrastructure and property, while the warming that remains falls mostly on people elsewhere and later. Its members are mobile as consumers, voters, and investors.
narrative_ontology:constraint_stakeholder(climate_response_obligation__adaptation_priority, affluent_present_generation, beneficiary,
    organized, biographical, mobile, national).

% Design and build flood defenses, water systems, cooling infrastructure, and crop-adaptation projects. Revenue tracks the size of adaptation budgets rather than the amount of warming avoided, so their interest lies in more adaptation spending, and their work is sited where contracts can be financed and delivered.
narrative_ontology:constraint_stakeholder(climate_response_obligation__adaptation_priority, adaptation_infrastructure_contractors, beneficiary,
    organized, biographical, mobile, national).

% Possess the tax base, credit ratings, and engineering capacity to co-finance protective works. Adaptation money concentrates in their jurisdictions because projects there are bankable and insurable, so they receive protection disproportionate to their exposure, and their administrations sit in the room where the allocation is decided.
narrative_ontology:constraint_stakeholder(climate_response_obligation__adaptation_priority, wealthy_adapting_regions, beneficiary,
    institutional, generational, mobile, national).

% Inherit whatever climate the present path delivers. They hold no seat at the decision, no vote, and no market relationship that would give them leverage; advocacy groups and legal guardianship claims are the only parties speaking for them. They cannot leave the climate they inherit, and works built now will have depreciated long before their need peaks.
narrative_ontology:constraint_stakeholder(climate_response_obligation__adaptation_priority, future_generations, payer,
    powerless, generational, trapped, global).

% Face the storms, droughts, heat, and sea-level rise that the 2-3C path delivers while having emitted the least. They receive a small share of adaptation finance, much of it as loans and project grants rather than budget support, and their governments negotiate loss and damage from a weak position. Leaving their exposure is not an option for most households.
narrative_ontology:constraint_stakeholder(climate_response_obligation__adaptation_priority, global_south_communities, payer,
    powerless, generational, trapped, global).

% Live in flood plains, deltas, drylands, and heat islands in both rich and poor countries. They experience the impacts immediately, depend on local protective works that are funded after the fact, and are constrained by income, tenure, and insurance cost. Moving is possible for some, but the property they would leave is often their main asset.
narrative_ontology:constraint_stakeholder(climate_response_obligation__adaptation_priority, climate_vulnerable_households, payer,
    powerless, biographical, constrained, local).

% Argues that the 2-3C premise is a policy choice presented as fate and that prevention is cheaper than adaptation. It organizes outside the formal negotiations, holds moral authority with some governments, and is honored in rhetoric but not seated where targets and finance are set. It can change strategy, but it cannot leave the climate it is exposed to.
narrative_ontology:constraint_stakeholder(climate_response_obligation__adaptation_priority, climate_justice_movement, excluded,
    organized, generational, constrained, global).

% Produce the cost-benefit comparisons in which a 2-3C pathway appears optimal under conventional discount rates. Their models compress future welfare into present-value terms, so the discount rate they choose largely decides whether prevention or adaptation looks cheaper. They neither collect the transfer nor bear it.
narrative_ontology:constraint_stakeholder(climate_response_obligation__adaptation_priority, integrated_assessment_modelers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_response_obligation__adaptation_priority, fossil_capital).
narrative_ontology:fixing_cost_class(climate_response_obligation__adaptation_priority, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Pools risk and coordinates protective investment against impacts that arrive regardless of how fast emissions fall: flood defense, early warning, water storage, heat response, insurance, and crop adaptation are built once for many people instead of household by household.
% TRANSFER_FUNCTION: Moves the residual cost of warming onto those who experience it most and emitted least (future generations, Global South communities, vulnerable households), moves public adaptation budgets toward infrastructure contractors and wealthy adapting regions, and preserves fossil asset value by treating the transition as infeasible.
% ABSENT_VOICES: Future generations, low-emitting Global South communities, and the climate justice movement would argue that the 2-3C premise is a policy choice dressed as physics and that prevention is cheaper than adaptation. They are outside the table where realistic policy is defined and appear only as advocacy, loss-and-damage claims, and guardianship arguments.
% DISAPPEARANCE_RATIONALE: Adaptation budgets, insurance markets, engineering contracts, regional land-use planning, and multilateral finance all rest on this frame. If it vanished overnight, resilience spending would not stop -- impacts remain -- but its allocation and justification would reorganize sharply toward prevention, and the asset values now protected by the inevitability premise would be marked down.
% FOUNDING_PROBLEM: Impacts arrive before mitigation can remove them: communities facing sea-level rise, heat, drought, and extreme weather need protection, and protection requires pooled investment no household can provide alone.
% FOUNDING_PROBLEM_CORROBORATION: Climate-impact science and adaptation practitioners outside the benefiting parties attest that the protection problem is live and independent of the 2-3C premise. No party outside the fossil-capital and present-generation beneficiary set attests that 2-3C is unavoidable: mitigation-pathway analysts, Global South negotiators, and the climate justice movement attest it is a policy choice. Loss-and-damage negotiations document that the communities bearing the warming receive a fraction of the finance.
narrative_ontology:disappearance_verdict(climate_response_obligation__adaptation_priority, world_rearranges).
narrative_ontology:founding_problem_status(climate_response_obligation__adaptation_priority, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_response_obligation__adaptation_priority, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_response_obligation__adaptation_priority, 'none', 1).
narrative_ontology:epsilon_provenance(climate_response_obligation__adaptation_priority, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_response_obligation__adaptation_priority_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_response_obligation__adaptation_priority, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_response_obligation__adaptation_priority_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The constraint is claimed as tangled rope because both halves are structurally present: real protective coordination (shared works, pooled risk) and asymmetric extraction (cost transfer to parties who did not choose the path, plus protected incumbency). Extractiveness is authored high (0.72 at interval end) because the reading's central operation -- declaring the warming level settled -- converts what is partly a policy choice into a planning premise, and the costs of that conversion land on seats not present at the decision. Suppression is 0.58, not higher, because the mitigation alternative is not legally forbidden; it is discursively demoted as unrealistic or too costly, which is real suppression without coercion. Accessibility collapse 0.55: alternatives stay open to specialists and some governments but are largely closed inside the space labeled realistic policy. Resistance 0.60: Global South negotiators, the climate justice movement, and mitigation analysts actively contest the premise. Theater 0.42: adaptation works are mostly real, yet a substantial share of activity is performative -- feasibility studies, resilience branding, and projects sited for bankability rather than exposure. The temporal series run on one shared grid (1992, 2000, 2008, 2016, 2024, 2032) so every metric is authored at every examined point; 2032 endpoints are marked projected. Extractiveness rises as adaptation moved from a peripheral concern to a central budget line and as the 2-3C band moved from contested projection to de facto planning assumption. Suppression requirement rises more slowly as the frame hardened -- each negotiating cycle re-justified adaptation spending while mitigation pledges slipped -- which is why that series is authored at all: the enforcement capacity of the inevitability frame is the dynamic being traced. Theater rises with the volume of declared resilience activity.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter's seat the constraint is prudent risk management: warming is committed, protection is a duty, and prevention spending that does not change the outcome is waste. From the victim seats the same structure is a cost transfer: the warming level is asserted rather than accepted as fate, the finance that would protect them is thin, and the asset values preserved by the premise belong to the parties that produced the exposure. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Fossil capital, the affluent present generation, infrastructure contractors, and wealthy adapting regions are declared beneficiaries; each collects something specific -- preserved asset value, avoided transition costs, adaptation revenue, concentrated investment -- and each holds mobility or institutional capacity that keeps it near the beneficiary end of the directionality scale. Future generations, Global South communities, and vulnerable households are declared victims, and they are the seats with the least exit: future generations cannot leave the climate they inherit, Global South communities cannot leave their exposure, and vulnerable households are constrained by income and tenure. The derivation should therefore place the beneficiary seats near d of 0 and the victim seats near d of 1. No override is authored: the organized power atom is held by the present generation, the contractors, and the excluded movement at once, so a per-atom override would be applied to seats with opposite structural relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification keeps the two halves separate rather than collapsing them. If the protection half were doing the work, the constraint would compute as rope: broad beneficiaries, low extraction, no victims carrying asymmetric costs. If the inevitability claim were pure cover, it would compute as snare: victims without any coordinated protection. The tangled rope claim holds both visible -- adaptation is not nothing, and 2-3C is not physics. The R5 mismatch test is the relevant check: if the founding problem (protection from impacts) were attested dead while the world would plainly rearrange without the arrangement, that would be a capture flag. Here the founding problem is attested contested: protection remains live, and so does the charge that the frame has become transition avoidance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_adaptation_priority,
    'This constraint is one reading of the climate_response_obligation kernel: what would the sibling readings (mitigation_priority, degrowth_reading) change structurally?',
    'Compare the three readings'' beneficiary and victim sets and their epsilon values over the same standing arrangement: mitigation_priority shifts the victim set toward present fossil capital and moves future generations toward beneficiary; degrowth_reading relocates the constraint from warming targets to throughput limits.',
    'If the readings converge on the same beneficiary and victim structure, the kernel contest is rhetorical rather than structural; if they diverge, each reading''s classification stands independently and the family decomposition is justified.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_adaptation_priority, conceptual, 'Kernel-reading under-determination across adaptation_priority, mitigation_priority, and degrowth_reading.').

omega_variable(
    two_to_three_degrees_inevitability,
    'Is 2-3C warming a physically committed outcome, or a policy outcome that the adaptation frame makes self-fulfilling?',
    'Compare committed warming from past emissions, aerosols, and Earth-system feedbacks against the warming distribution of current policy trajectories; if current-policy warming lands in the 2-3C band, the inevitability claim is policy-shaped rather than physical.',
    'If physically committed, the reading describes a real constraint and extraction falls; if policy-shaped, the inevitability premise is an enforcement device that suppresses mitigation alternatives and extraction rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(two_to_three_degrees_inevitability, empirical, 'Whether the 2-3C premise is physical commitment or policy lock-in.').

omega_variable(
    adaptation_finance_incidence,
    'Does adaptation investment reach the households and regions bearing the warming, or does it concentrate where projects are bankable?',
    'Track adaptation finance by recipient: multilateral and bilateral flows against privately co-financed projects in high-credit jurisdictions, and measure the exposure of the receiving population against the money received.',
    'If most finance lands in wealthy adapting regions, the coordination half is thin and the extraction half dominates; if it reaches vulnerable populations, the tangled rope reading is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(adaptation_finance_incidence, empirical, 'Where adaptation money actually lands relative to where exposure sits.').

omega_variable(
    future_welfare_discounting,
    'What discount rate and welfare weighting should decide how much the present generation spends on prevention versus adaptation for distant future people?',
    'Explicit normative argument over the consumption discount rate and its pure-time-preference component; no empirical measurement can settle it.',
    'Low discounting makes prevention look far cheaper than adaptation and would make this reading substantially extractive; high discounting reverses the comparison.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(future_welfare_discounting, preference, 'The normative discounting choice behind present-versus-future welfare comparisons.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_response_obligation__adaptation_priority, 1992, 2032).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t1992, climate_response_obligation__adaptation_priority, theater_ratio, 1992, 0.2).
narrative_ontology:measurement(clim_tr_t2000, climate_response_obligation__adaptation_priority, theater_ratio, 2000, 0.26).
narrative_ontology:measurement(clim_tr_t2008, climate_response_obligation__adaptation_priority, theater_ratio, 2008, 0.32).
narrative_ontology:measurement(clim_tr_t2016, climate_response_obligation__adaptation_priority, theater_ratio, 2016, 0.36).
narrative_ontology:measurement(clim_tr_t2024, climate_response_obligation__adaptation_priority, theater_ratio, 2024, 0.4).
narrative_ontology:measurement(clim_tr_t2032, climate_response_obligation__adaptation_priority, theater_ratio, 2032, 0.42).
narrative_ontology:measurement_basis(clim_tr_t2032, projected).

% Extraction over time
narrative_ontology:measurement(clim_be_t1992, climate_response_obligation__adaptation_priority, base_extractiveness, 1992, 0.35).
narrative_ontology:measurement(clim_be_t2000, climate_response_obligation__adaptation_priority, base_extractiveness, 2000, 0.45).
narrative_ontology:measurement(clim_be_t2008, climate_response_obligation__adaptation_priority, base_extractiveness, 2008, 0.55).
narrative_ontology:measurement(clim_be_t2016, climate_response_obligation__adaptation_priority, base_extractiveness, 2016, 0.63).
narrative_ontology:measurement(clim_be_t2024, climate_response_obligation__adaptation_priority, base_extractiveness, 2024, 0.7).
narrative_ontology:measurement(clim_be_t2032, climate_response_obligation__adaptation_priority, base_extractiveness, 2032, 0.72).
narrative_ontology:measurement_basis(clim_be_t2032, projected).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t1992, climate_response_obligation__adaptation_priority, suppression_requirement, 1992, 0.35).
narrative_ontology:measurement(clim_su_t2000, climate_response_obligation__adaptation_priority, suppression_requirement, 2000, 0.42).
narrative_ontology:measurement(clim_su_t2008, climate_response_obligation__adaptation_priority, suppression_requirement, 2008, 0.48).
narrative_ontology:measurement(clim_su_t2016, climate_response_obligation__adaptation_priority, suppression_requirement, 2016, 0.52).
narrative_ontology:measurement(clim_su_t2024, climate_response_obligation__adaptation_priority, suppression_requirement, 2024, 0.56).
narrative_ontology:measurement(clim_su_t2032, climate_response_obligation__adaptation_priority, suppression_requirement, 2032, 0.58).
narrative_ontology:measurement_basis(clim_su_t2032, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_response_obligation__adaptation_priority, resource_allocation).
narrative_ontology:affects_constraint(climate_response_obligation__adaptation_priority, climate_response_obligation__mitigation_priority).
narrative_ontology:affects_constraint(climate_response_obligation__adaptation_priority, climate_response_obligation__degrowth_reading).

% DUAL FORMULATION NOTE:
% climate_response_obligation decomposes into three readings of one kernel commitment: adaptation_priority (this story), mitigation_priority, and degrowth_reading. Their epsilon values differ because the readings allocate the obligation differently -- protection of existing people, prevention for future people, throughput reduction -- and each allocates costs to different seats. They are linked rather than merged because no single story can carry three different beneficiary and victim structures at one stable epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
