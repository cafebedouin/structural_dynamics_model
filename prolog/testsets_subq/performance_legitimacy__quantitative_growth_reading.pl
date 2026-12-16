% ============================================================================
% CONSTRAINT STORY: performance_legitimacy__quantitative_growth_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_performance_legitimacy__quantitative_growth_reading, []).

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
 *   constraint_id: performance_legitimacy__quantitative_growth_reading
 *   human_readable: Growth-Rate Performance Legitimacy (quantitative GDP reading)
 *   domain: political_economy/development_planning/state_capitalism
 *
 * SUMMARY:
 *   This constraint is the quantitative-growth reading of the
 *   performance_legitimacy kernel: the claim that a governing authority earns
 *   and keeps legitimacy by delivering a rising GDP number that demonstrates
 *   expansion and job creation. Structurally the arrangement is a
 *   coordination mechanism with a real function (one commensurable signal for
 *   a vast investment and credit apparatus, plus a legible public claim)
 *   fused to asymmetric extraction: land requisition, migrant labor,
 *   financial repression of depositors, and preferential credit all feed the
 *   aggregate while the returns concentrate in the industrial-export complex
 *   and in local governments scored on the number. The claimed type is
 *   tangled_rope because both halves are genuinely present and the structure
 *   requires active enforcement to hold. The metrics are authored
 *   independently of the claim: extractiveness rises across the interval as
 *   the investment-driven model accumulates debt and overcapacity, and
 *   theater_ratio rises as the 'growth creates jobs' rationale is
 *   increasingly performed (targets announced, statistics published,
 *   quality-of-growth language appended) rather than delivered in household
 *   income. The other readings of the kernel (qualitative_development,
 *   techno_nationalist, livelihood_security) are separate constraints, not
 *   part of this one.
 *
 * KEY AGENTS:
 *   - central_party_leadership: agenda setter (institutional/constrained) â sets and enforces the target
 *   - industrial_export_complex: primary beneficiary (organized/constrained) â receives directed credit, land, and export support; its output is the number
 *   - local_government_officials: beneficiary and secondary agenda setter (organized/constrained) â promoted on GDP, controls land and project approval
 *   - migrant_construction_workers: primary target (powerless/trapped) â builds the counted capital, excluded from urban services
 *   - displaced_local_residents: target (powerless/constrained) â land taken for counted projects, compensation set by the beneficiary
 *   - private_smes: target (moderate/constrained) â systematically secondary credit and regulatory access
 *   - household_depositors: target (powerless/constrained) â suppressed returns finance the investment model
 *   - macroeconomic_analysts: analytical observer (analytical/analytical) â can model the series, cannot alter the target
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(performance_legitimacy__quantitative_growth_reading, 0.66).
domain_priors:suppression_score(performance_legitimacy__quantitative_growth_reading, 0.76).
domain_priors:theater_ratio(performance_legitimacy__quantitative_growth_reading, 0.56).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(performance_legitimacy__quantitative_growth_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(performance_legitimacy__quantitative_growth_reading, suppression_requirement, 0.76).
narrative_ontology:constraint_metric(performance_legitimacy__quantitative_growth_reading, theater_ratio, 0.56).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(performance_legitimacy__quantitative_growth_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(performance_legitimacy__quantitative_growth_reading, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(performance_legitimacy__quantitative_growth_reading, tangled_rope).
narrative_ontology:human_readable(performance_legitimacy__quantitative_growth_reading, "Growth-Rate Performance Legitimacy (quantitative GDP reading)").
narrative_ontology:topic_domain(performance_legitimacy__quantitative_growth_reading, "political_economy/development_planning/state_capitalism").

domain_priors:requires_active_enforcement(performance_legitimacy__quantitative_growth_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(performance_legitimacy__quantitative_growth_reading, 'f7cf87da-5ab3-4f53-a1ab-0016a5cbe4f3').
narrative_ontology:cs_kernel_codification('f7cf87da-5ab3-4f53-a1ab-0016a5cbe4f3', formalized).
narrative_ontology:cs_authority_grounding('f7cf87da-5ab3-4f53-a1ab-0016a5cbe4f3', extraction).
narrative_ontology:cs_interpretation_layer_present('f7cf87da-5ab3-4f53-a1ab-0016a5cbe4f3').
narrative_ontology:cs_reading_relation('f7cf87da-5ab3-4f53-a1ab-0016a5cbe4f3', performance_legitimacy__qualitative_development_reading, influences).
narrative_ontology:cs_reading_relation('f7cf87da-5ab3-4f53-a1ab-0016a5cbe4f3', performance_legitimacy__techno_nationalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('f7cf87da-5ab3-4f53-a1ab-0016a5cbe4f3', performance_legitimacy__livelihood_security_reading, coexists_with).
narrative_ontology:cs_axiom('f7cf87da-5ab3-4f53-a1ab-0016a5cbe4f3', foundational, gdp_growth_rate_is_the_primary_legitimacy_metric).
narrative_ontology:cs_axiom_status(gdp_growth_rate_is_the_primary_legitimacy_metric, holdable).
narrative_ontology:cs_axiom_grounding('f7cf87da-5ab3-4f53-a1ab-0016a5cbe4f3', gdp_growth_rate_is_the_primary_legitimacy_metric, empirically_contingent).
narrative_ontology:cs_axiom('f7cf87da-5ab3-4f53-a1ab-0016a5cbe4f3', secondary, investment_led_expansion_absorbs_employment).
narrative_ontology:cs_axiom_status(investment_led_expansion_absorbs_employment, holdable).
narrative_ontology:cs_axiom_grounding('f7cf87da-5ab3-4f53-a1ab-0016a5cbe4f3', investment_led_expansion_absorbs_employment, instrumental).
narrative_ontology:cs_reference_frame('f7cf87da-5ab3-4f53-a1ab-0016a5cbe4f3', gdp_growth_as_performance_mandate).
narrative_ontology:cs_drift_state('f7cf87da-5ab3-4f53-a1ab-0016a5cbe4f3', contemporary_post_export_boom, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('f7cf87da-5ab3-4f53-a1ab-0016a5cbe4f3', '').
narrative_ontology:cs_kernel_id(performance_legitimacy__quantitative_growth_reading, performance_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(performance_legitimacy__quantitative_growth_reading, industrial_export_complex).
narrative_ontology:constraint_beneficiary(performance_legitimacy__quantitative_growth_reading, local_government_officials).
narrative_ontology:constraint_victim(performance_legitimacy__quantitative_growth_reading, migrant_construction_workers).
narrative_ontology:constraint_victim(performance_legitimacy__quantitative_growth_reading, displaced_local_residents).
narrative_ontology:constraint_victim(performance_legitimacy__quantitative_growth_reading, private_smes).
narrative_ontology:constraint_victim(performance_legitimacy__quantitative_growth_reading, household_depositors).
narrative_ontology:constraint_vindicates(performance_legitimacy__quantitative_growth_reading, growth_first_legitimation_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the annual growth target, publishes it as the year's headline commitment, and evaluates the entire administrative hierarchy against it. Derives its claim to rule from continuous demonstrated expansion; cannot easily repudiate the number without repudiating the basis of its own authority, though it has periodically revised the language surrounding the target.
narrative_ontology:constraint_stakeholder(performance_legitimacy__quantitative_growth_reading, central_party_leadership, agenda_setter,
    institutional, generational, constrained, national).

% State-linked manufacturers, exporters, and their financing arms receive directed credit, cheap land, infrastructure priority, and export tax treatment because their output is what the headline number is built from. Tolerated overcapacity and export dependency are absorbed as the cost of keeping the aggregate rising; the sector's own balance sheets are frequently protected from the losses that the aggregate masks.
narrative_ontology:constraint_stakeholder(performance_legitimacy__quantitative_growth_reading, industrial_export_complex, beneficiary,
    organized, biographical, constrained, global).

% Promotion and tenure are tied to their jurisdiction's GDP performance, so they compete to attract investment, sell land, and start construction projects. They capture career advancement, project authority, and land-revenue discretion; they also carry the debt those projects create, which binds them to continued expansion.
narrative_ontology:constraint_stakeholder(performance_legitimacy__quantitative_growth_reading, local_government_officials, beneficiary,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(performance_legitimacy__quantitative_growth_reading, local_government_officials, agenda_setter).

% Build the physical capital the number counts. Household registration restricts their access to urban services and their children's schooling in the cities whose output they produce, wages are frequently delayed by project-financing problems, and returning home means abandoning the income their family depends on. They have no channel to contest the metric under which their labor is allocated.
narrative_ontology:constraint_stakeholder(performance_legitimacy__quantitative_growth_reading, migrant_construction_workers, payer,
    powerless, biographical, trapped, regional).

% Lose land and housing to development zones and infrastructure projects that count toward the target. Compensation is set through negotiation with the same local government that profits from the project and evaluates its own success by its completion; petitioning is routed back through that government.
narrative_ontology:constraint_stakeholder(performance_legitimacy__quantitative_growth_reading, displaced_local_residents, payer,
    powerless, biographical, constrained, local).

% Compete for credit that the banking system preferentially directs to state-linked and locally sponsored projects, and for regulatory forbearance that larger or officially connected firms more reliably obtain. Their growth is welcome statistically but their access to capital, land, and legal predictability is systematically secondary.
narrative_ontology:constraint_stakeholder(performance_legitimacy__quantitative_growth_reading, private_smes, payer,
    moderate, biographical, constrained, national).

% Hold savings in regulated bank accounts and property, earning returns suppressed below the real return on the capital their deposits finance. The investment-driven model depends on this cheap funding; consumption share remains depressed relative to the output they helped create.
narrative_ontology:constraint_stakeholder(performance_legitimacy__quantitative_growth_reading, household_depositors, payer,
    powerless, biographical, constrained, national).

% Study the growth series, its composition, and its relationship to employment and household income. They can publish, dispute, and model, but they cannot alter the target, and their access to the underlying statistics is limited by what is published.
narrative_ontology:constraint_stakeholder(performance_legitimacy__quantitative_growth_reading, macroeconomic_analysts, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(performance_legitimacy__quantitative_growth_reading, industrial_export_complex).
narrative_ontology:fixing_cost_class(performance_legitimacy__quantitative_growth_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single commensurable performance signal that lets a very large administrative apparatus, a state-dominated banking system, and dozens of provincial governments coordinate investment priorities, credit allocation, and cadre evaluation on one number, while giving citizens a legible claim about how the country is doing in the absence of electoral feedback.
% TRANSFER_FUNCTION: Moves land, directed credit, migrant labor, and household savings into investment- and export-oriented production; tax revenue, project authority, and career advancement flow to the industrial-export complex and to local governments whose officials are scored on GDP; displaced residents, migrants, small firms, and depositors absorb the costs.
% ABSENT_VOICES: Migrant workers, displaced residents, and depositor households have no seat in the process that defines the target. Their objections are filtered through petition systems staffed by the same officials whose promotion depends on the metric, through underfunded local courts, and through the household registration system that limits urban political standing. Independent economists sit outside the target-setting apparatus and speak with no binding effect.
% DISAPPEARANCE_RATIONALE: If the growth target and the cadre evaluation tied to it vanished overnight, provincial investment competition, land finance, the directed-credit pipeline, and the export-promotion apparatus would reorganize within a budget cycle: local governments would lose their promotion criterion, banks would reprice credit, and the leadership would lose its primary public performance claim. The construction and manufacturing base would not vanish, but the allocation logic that organizes them would.
% FOUNDING_PROBLEM: Early-reform governance needed a measurable performance criterion to replace ideological mobilization, to legitimate a state without electoral mandate, and to mobilize capital for industrialization and employment absorption.
% FOUNDING_PROBLEM_CORROBORATION: The leadership attests the problem is still live, citing the target's role in employment and stability. Outside the benefiting parties, independent economists and international institutions attest that the conversion from investment-driven growth to employment and household income has weakened with diminishing returns, property-sector drag, and high youth unemployment; no source outside the beneficiary set attests that the original problem is being solved in its original form, though several attest that the coordination function remains real.
narrative_ontology:disappearance_verdict(performance_legitimacy__quantitative_growth_reading, world_rearranges).
narrative_ontology:founding_problem_status(performance_legitimacy__quantitative_growth_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(performance_legitimacy__quantitative_growth_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(performance_legitimacy__quantitative_growth_reading, 'none', 1).
narrative_ontology:epsilon_provenance(performance_legitimacy__quantitative_growth_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(performance_legitimacy__quantitative_growth_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(performance_legitimacy__quantitative_growth_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(performance_legitimacy__quantitative_growth_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is set at 0.66 at the interval end: substantial and real, but not pure extraction, since the growth signal genuinely coordinates credit allocation and gives the state an operational performance criterion. Suppression is 0.76 because persistence depends on active enforcement: petition channels routed through the same officials, household registration limiting migrant claims, banking regulations channeling deposits, and the cadre system rewarding compliance. Theater is 0.56: the founding rationale (growth converts into employment and household welfare) is increasingly asserted rather than demonstrated, while the statistical and target-setting apparatus continues to perform its full ritual; growth-language revisions ('high quality development') are appended to the target rather than replacing it. Accessibility collapse 0.52 reflects that alternatives (a consumption-led model, a quality-of-life metric) are discussed openly but not institutionally reachable; resistance 0.38 reflects dispersed, largely administrative rather than organized opposition. The three temporal series share one grid (0, 6, 12, 18, 24, 30) so every metric is authored at every examined point; the rising trajectory reflects the shift from a high-return, employment-absorbing expansion to a debt-financed, overcapacity-heavy one where the number is maintained with more enforcement and more performance per unit of delivered welfare.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural, not rhetorical. The leadership and the industrial-export complex experience the constraint as a working coordination device they built: for them the target is a planner's tool and a stabilizing public claim. Local officials experience it as a tournament they can win, with promotion as the prize and project debt as the stake. Migrant workers, displaced residents, and depositors experience the identical structure as a transfer they cannot refuse: their labor, land, and savings are the inputs, and the appeals process runs through the party that benefits from denial. Because the powerless seats have trapped or constrained exits and the beneficiary seats have arbitrage-grade access to credit and land, the engine's directionality derivation should push the payer seats well toward the target end and the beneficiary seats toward the subsidy end, even though all parties are governed by the same published number.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries were declared as the industrial-export complex and local-government officials: both collect something real (credit access, land revenue, promotion, protection from losses) without bearing the aggregate risk. Victims were declared as migrant construction workers, displaced residents, private SMEs, and household depositors: each supplies an input the aggregate consumes (labor, land, credit priority foregone, cheap funding) and each has constrained or trapped exit. The excluded seat is the dissenting household whose interests the livelihood_security reading would represent; the observer seat is the analyst who can see the composition but not change it. The derivation should therefore produce near-1.0 d for migrant workers and displaced residents (trapped, powerless), middling-high d for SMEs and depositors, and low d for the export complex and local officials.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether growth-rate legitimation has outlived the problem it was built to solve. The founding problem was real: an early-reform state needed a measurable performance criterion to replace ideological mobilization and to mobilize capital for industrialization and employment absorption. The R5 status is authored as contested rather than dead, because the arrangement still delivers aggregate output and still coordinates a genuine apparatus; but the conversion premise (growth into employment and household security) is what has degraded, and the increasing theater ratio plus rising extractiveness are the signature of a mandate whose justification is drifting from its operation. Reading this as a pure snare would mislabel a real coordination function; reading it as a pure rope would ignore that the costs land on identifiable parties who cannot exit. Tangled rope is the structurally honest claim, and the engine may compute a snare-flavored classification at the powerless seats, which is the measurement the corpus exists to take.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading of the performance_legitimacy kernel (reading: quantitative_growth_reading). Where exactly do the sibling readings diverge structurally?',
    'Compare the readings'' beneficiary and victim sets: the quantitative reading locates performance in the aggregate rate and rewards the industrial-export complex and GDP-scored officials; the livelihood reading would locate it in household-experienced services and shift the beneficiary set toward service providers and households; the qualitative reading shifts it toward innovation and efficiency constituencies; the techno-nationalist reading toward strategic-industry and security constituencies.',
    'If the sibling reading were adopted, the victims set would change substantially (migrant workers and depositors might move toward beneficiary status under a livelihood framing), and the claimed type could shift from tangled_rope toward rope for the qualitative reading or toward snare for the livelihood reading''s assessment of this same arrangement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: one reading of a contested kernel; sibling readings differ on where legitimacy is located.').

omega_variable(
    growth_constraint_natural_or_constructed,
    'Is the requirement of continuous GDP growth a natural constraint of a monetary, debt-financed economy, or a constructed political commitment that identifiable parties benefit from maintaining?',
    'Comparative cases of states that dropped growth-first legitimation (democratic transitions, post-crisis policy shifts) and of states that kept the target while changing its composition; also whether debt dynamics alone compel expansion independent of any political choice.',
    'If natural, the constraint approaches a mountain and the extraction attributed to it is really the price of economic arithmetic; if constructed, the beneficiary structure is decisive and the extraction is a political distribution.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(growth_constraint_natural_or_constructed, conceptual, 'Whether continuous growth is an economic necessity or a maintained political arrangement.').

omega_variable(
    statistical_composition_ambiguity,
    'How much of the reported growth is genuine value creation versus counted investment in projects that will not earn returns?',
    'Independent audit of local-government financing vehicles'' balance sheets, capital-return estimates, and reconciliation of provincial with national figures (local totals have historically exceeded the national number).',
    'A large non-earning share would raise effective extractiveness and support a snare-flavored classification at the payer seats; a small share would support the coordination reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(statistical_composition_ambiguity, empirical, 'Whether the metric measures output or counts debt-financed activity.').

omega_variable(
    suppression_mechanism,
    'Is the suppression borne by migrant workers, residents, and depositors primarily structural (registration, credit regulation, petition routing) or internalized (acceptance of growth as the overriding national good)?',
    'Post-exit or post-liberalization trajectories: whether grievances surface immediately when channels open, or whether consent persists after barriers are removed.',
    'If largely internalized, the effective suppression is higher than the structural measure and the theater ratio at the payer seats would be understated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression of dissent from the growth metric.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(performance_legitimacy__quantitative_growth_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(perf_tr_t0, performance_legitimacy__quantitative_growth_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(perf_tr_t6, performance_legitimacy__quantitative_growth_reading, theater_ratio, 6, 0.27).
narrative_ontology:measurement(perf_tr_t12, performance_legitimacy__quantitative_growth_reading, theater_ratio, 12, 0.34).
narrative_ontology:measurement(perf_tr_t18, performance_legitimacy__quantitative_growth_reading, theater_ratio, 18, 0.42).
narrative_ontology:measurement(perf_tr_t24, performance_legitimacy__quantitative_growth_reading, theater_ratio, 24, 0.5).
narrative_ontology:measurement(perf_tr_t30, performance_legitimacy__quantitative_growth_reading, theater_ratio, 30, 0.56).

% Extraction over time
narrative_ontology:measurement(perf_be_t0, performance_legitimacy__quantitative_growth_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(perf_be_t6, performance_legitimacy__quantitative_growth_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(perf_be_t12, performance_legitimacy__quantitative_growth_reading, base_extractiveness, 12, 0.55).
narrative_ontology:measurement(perf_be_t18, performance_legitimacy__quantitative_growth_reading, base_extractiveness, 18, 0.6).
narrative_ontology:measurement(perf_be_t24, performance_legitimacy__quantitative_growth_reading, base_extractiveness, 24, 0.64).
narrative_ontology:measurement(perf_be_t30, performance_legitimacy__quantitative_growth_reading, base_extractiveness, 30, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(perf_su_t0, performance_legitimacy__quantitative_growth_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(perf_su_t6, performance_legitimacy__quantitative_growth_reading, suppression_requirement, 6, 0.56).
narrative_ontology:measurement(perf_su_t12, performance_legitimacy__quantitative_growth_reading, suppression_requirement, 12, 0.62).
narrative_ontology:measurement(perf_su_t18, performance_legitimacy__quantitative_growth_reading, suppression_requirement, 18, 0.68).
narrative_ontology:measurement(perf_su_t24, performance_legitimacy__quantitative_growth_reading, suppression_requirement, 24, 0.73).
narrative_ontology:measurement(perf_su_t30, performance_legitimacy__quantitative_growth_reading, suppression_requirement, 30, 0.76).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(performance_legitimacy__quantitative_growth_reading, resource_allocation).
narrative_ontology:affects_constraint(performance_legitimacy__quantitative_growth_reading, performance_legitimacy__qualitative_development_reading).
narrative_ontology:affects_constraint(performance_legitimacy__quantitative_growth_reading, performance_legitimacy__techno_nationalist_reading).
narrative_ontology:affects_constraint(performance_legitimacy__quantitative_growth_reading, performance_legitimacy__livelihood_security_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the performance_legitimacy kernel decomposes into four readings, each a separate constraint with its own Îµ, beneficiary set, and type. This quantitative_growth reading is the baseline against which the other three are defined: the qualitative-development reading is a revision of what counts inside the number, the techno-nationalist reading is a revision of what the number is for, and the livelihood-security reading is a rejection of the number as the legitimacy measure. They are linked rather than merged because measuring legitimacy by the aggregate rate versus by experienced daily life yields structurally different constraints with different victims and different extractiveness.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
