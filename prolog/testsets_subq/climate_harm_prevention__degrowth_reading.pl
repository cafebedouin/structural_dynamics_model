% ============================================================================
% CONSTRAINT STORY: climate_harm_prevention__degrowth_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_climate_harm_prevention__degrowth_reading, []).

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
 *   constraint_id: climate_harm_prevention__degrowth_reading
 *   human_readable: Growth-Compatible Climate Mitigation Framework, read through the degrowth reading of climate harm prevention
 *   domain: climate_policy/political_economy/intergenerational_ethics
 *
 * SUMMARY:
 *   This constraint is one reading of the climate_harm_prevention kernel. The
 *   standing arrangement under contest is the growth-compatible climate
 *   response architecture: the treaty-and-pledge system, national
 *   decarbonization programs, corporate net-zero commitments, and the finance
 *   connecting them, all organized around the premise that decarbonization
 *   must remain compatible with economic growth. The degrowth reading
 *   assesses that arrangement and finds it structurally inadequate: on this
 *   reading, mitigation within a growth framework is physically and
 *   politically impossible, and legitimate response requires planned
 *   contraction in the Global North. The story measures the standing
 *   arrangement by this reading's lights, not the reading's own program:
 *   extractiveness is high because the arrangement displaces costs onto
 *   southern populations and future generations while protecting northern
 *   consumption and incumbent capital. The reading's program would invert
 *   that flow, making Global South populations and future generations the
 *   primary beneficiaries and Global North present consumption the
 *   cost-bearer. That inversion is the reading's claim about what a
 *   legitimate arrangement would look like, not the current operation of the
 *   one measured here, and it is carried in the omegas rather than assumed in
 *   the metrics.
 *
 * KEY AGENTS:
 *   - global_north_governments: agenda setter (institutional/mobile) - set targets and accounting rules; depend on growth-compatible coalitions
 *   - fossil_capital: beneficiary (powerful/mobile) - incumbent assets protected by the pace of the transition
 *   - green_growth_capital: beneficiary (powerful/mobile) - captures transition investment; its case rests on decoupling
 *   - global_north_consumers: beneficiary and cost-bearer (organized/constrained) - receive the consumption; would pay under contraction
 *   - global_south_populations: payer (organized/constrained) - bear atmospheric loading with little leverage
 *   - frontline_vulnerable_communities: payer (powerless/trapped) - face displacement and loss now
 *   - future_generations: payer (powerless/trapped) - inherit the atmospheric stock and the commitments
 *   - degrowth_movement: excluded (moderate/constrained) - holds the contraction position outside the policy window
 *   - northern_labor_unions: payer (organized/constrained) - transition exposure and coalition partner
 *   - ipcc_assessment_process: observer (institutional/analytical) - synthesizes the literature that defines feasible pathways
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(climate_harm_prevention__degrowth_reading, 0.72).
domain_priors:suppression_score(climate_harm_prevention__degrowth_reading, 0.66).
domain_priors:theater_ratio(climate_harm_prevention__degrowth_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(climate_harm_prevention__degrowth_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(climate_harm_prevention__degrowth_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(climate_harm_prevention__degrowth_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(climate_harm_prevention__degrowth_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(climate_harm_prevention__degrowth_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(climate_harm_prevention__degrowth_reading, tangled_rope).
narrative_ontology:human_readable(climate_harm_prevention__degrowth_reading, "Growth-Compatible Climate Mitigation Framework, read through the degrowth reading of climate harm prevention").
narrative_ontology:topic_domain(climate_harm_prevention__degrowth_reading, "climate_policy/political_economy/intergenerational_ethics").

domain_priors:requires_active_enforcement(climate_harm_prevention__degrowth_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(climate_harm_prevention__degrowth_reading, '71b2c02a-89a8-404d-810e-4af47836da5c').
narrative_ontology:cs_kernel_codification('71b2c02a-89a8-404d-810e-4af47836da5c', formalized).
narrative_ontology:cs_authority_grounding('71b2c02a-89a8-404d-810e-4af47836da5c', extraction).
narrative_ontology:cs_interpretation_layer_present('71b2c02a-89a8-404d-810e-4af47836da5c').
narrative_ontology:cs_reading_relation('71b2c02a-89a8-404d-810e-4af47836da5c', climate_harm_prevention__mitigation_priority, influences).
narrative_ontology:cs_reading_relation('71b2c02a-89a8-404d-810e-4af47836da5c', climate_harm_prevention__adaptation_priority, coexists_with).
narrative_ontology:cs_axiom('71b2c02a-89a8-404d-810e-4af47836da5c', foundational, mitigation_within_growth_is_infeasible).
narrative_ontology:cs_axiom_status(mitigation_within_growth_is_infeasible, holdable).
narrative_ontology:cs_axiom_grounding('71b2c02a-89a8-404d-810e-4af47836da5c', mitigation_within_growth_is_infeasible, empirically_contingent).
narrative_ontology:cs_axiom('71b2c02a-89a8-404d-810e-4af47836da5c', foundational, contraction_burden_falls_first_on_global_north).
narrative_ontology:cs_axiom_status(contraction_burden_falls_first_on_global_north, holdable).
narrative_ontology:cs_axiom_grounding('71b2c02a-89a8-404d-810e-4af47836da5c', contraction_burden_falls_first_on_global_north, deontological).
narrative_ontology:cs_reference_frame('71b2c02a-89a8-404d-810e-4af47836da5c', sufficiency_within_planetary_boundaries).
narrative_ontology:cs_drift_state('71b2c02a-89a8-404d-810e-4af47836da5c', post_paris_growth_era, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('71b2c02a-89a8-404d-810e-4af47836da5c', '').
narrative_ontology:cs_kernel_id(climate_harm_prevention__degrowth_reading, climate_harm_prevention).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(climate_harm_prevention__degrowth_reading, fossil_capital).
narrative_ontology:constraint_beneficiary(climate_harm_prevention__degrowth_reading, green_growth_capital).
narrative_ontology:constraint_beneficiary(climate_harm_prevention__degrowth_reading, global_north_consumers).
narrative_ontology:constraint_victim(climate_harm_prevention__degrowth_reading, global_south_populations).
narrative_ontology:constraint_victim(climate_harm_prevention__degrowth_reading, frontline_vulnerable_communities).
narrative_ontology:constraint_victim(climate_harm_prevention__degrowth_reading, future_generations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(climate_harm_prevention__degrowth_reading, global_north_consumers).
narrative_ontology:constraint_victim(climate_harm_prevention__degrowth_reading, northern_labor_unions).
narrative_ontology:constraint_vindicates(climate_harm_prevention__degrowth_reading, growth_as_precondition_of_political_stability).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Negotiate the targets and accounting rules, chair the conferences, and carry a policy package that must survive elections in which consumption restraint is a liability. Their standing depends on promising that decarbonization and growth are compatible, and they control the finance channels and the definition of what counts as a feasible pathway. They can change position, baseline, and accounting method with relative freedom, but each is bound by the same growth-coalition politics.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__degrowth_reading, global_north_governments, agenda_setter,
    institutional, generational, mobile, global).

% Owns and operates the incumbent energy and industrial assets whose value depends on the pace of the transition. It takes part in standard-setting and negotiations, funds advocacy for balanced and realistic pathways, and gains from the delay that the growth premise licenses. Its capital moves across jurisdictions and asset classes, and the arrangement protects its book values against a fast contraction pathway.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__degrowth_reading, fossil_capital, beneficiary,
    powerful, generational, mobile, global).

% Builds and finances renewables, electric vehicles, offset schemes, and carbon-market intermediaries. Its business case rests on the claim that growth can be decoupled from emissions; it receives the subsidy and investment flows the arrangement channels, and it loses the growth narrative if contraction becomes policy.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__degrowth_reading, green_growth_capital, beneficiary,
    powerful, biographical, mobile, global).

% Live in the high-consumption economies whose material throughput the arrangement protects. They receive stable energy services, growth-linked employment, and the promise that no sacrifice is required; they also pay carbon prices and cost-of-living pressure, and their jobs are exposed to any contraction. Under this reading's program they would be the primary cost-bearers; under the standing arrangement they are among the primary recipients. They cannot individually exit the terms of the arrangement.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__degrowth_reading, global_north_consumers, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(climate_harm_prevention__degrowth_reading, global_north_consumers, payer).

% Live with the consequences of atmospheric loading they had little part in producing. Their governments negotiate as blocs for finance and ambition, but they hold no vote over northern consumption. They experience loss and damage now and receive small, slow climate finance. Their leverage is moral and diplomatic rather than economic, and there is no exit from the climate system.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__degrowth_reading, global_south_populations, payer,
    organized, generational, constrained, global).

% Small island, delta, dryland, and subsistence communities facing sea-level rise, crop failure, and displacement. They are not at the table; they receive adaptation support and loss-and-damage promises. Their horizon is generational, and their alternatives are migration or staying. They would gain from faster mitigation of any kind and from contraction, but they need adaptation resources now.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__degrowth_reading, frontline_vulnerable_communities, payer,
    powerless, generational, trapped, regional).

% Have no voice, no property, no vote, and no exit. They inherit the atmospheric stock and the institutional commitments made now. The arrangement's accounting discounts their welfare through positive discount rates and through the assumption that growth will make them richer and better able to adapt. Under every reading they bear the residual harm.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__degrowth_reading, future_generations, payer,
    powerless, generational, trapped, universal).

% Advocates contraction, sufficiency, and redistribution. It is kept outside the negotiating text and outside the modeling assumptions that define what counts as a feasible pathway, and its proposals are treated as unserious in ministerial discourse. It would argue for a contraction pathway, a cap on throughput, and a just transition. It has some access through academic and civil-society channels and almost none through the policy window.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__degrowth_reading, degrowth_movement, excluded,
    moderate, generational, constrained, national).

% Represent workers in emission-intensive and transition-exposed sectors. They support the transition conditional on employment guarantees and are wary of contraction that does not include working-time reduction and job security. They bear transition costs and are a necessary coalition partner for the growth framework and for any contraction program.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__degrowth_reading, northern_labor_unions, payer,
    organized, biographical, constrained, national).

% Synthesizes the peer-reviewed literature for governments. It reports scenario ranges, including growth-based pathways with heavy negative-emissions assumptions, and its mandate is to be policy-relevant without being policy-prescriptive, which means the scenario set it reviews defines the range of options treated as feasible. It neither collects from nor pays into the arrangement.
narrative_ontology:constraint_stakeholder(climate_harm_prevention__degrowth_reading, ipcc_assessment_process, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(climate_harm_prevention__degrowth_reading, fossil_capital).
narrative_ontology:fixing_cost_class(climate_harm_prevention__degrowth_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared emissions-accounting system, a negotiating forum where burden-sharing claims can be made, a finance channel, and a transition coalition stable enough to invest in decarbonization without destabilizing the macroeconomic order.
% TRANSFER_FUNCTION: Moves the cost of continued atmospheric loading from the high-consumption economies to southern populations and future generations; moves public subsidy and investment toward fossil and green-growth capital; and moves compliance costs to consumers and workers as prices and transition exposure.
% ABSENT_VOICES: Contraction advocates in the degrowth movement are absent from the negotiating text and from the modeling assumptions that define feasible pathways; future generations and frontline communities have no seat at all. If present they would argue that sufficiency and contraction belong on the table, that the burden should fall first on northern consumption, and that adaptation finance is owed now rather than promised.
% DISAPPEARANCE_RATIONALE: Without the arrangement there is no shared accounting standard, no negotiated burden-sharing venue, and no transition coalition: investment would reorganize around unilateral measures, corporate pledges, or a different frame such as contraction or adaptation, and the burden-sharing claims now made inside it would be made outside it. It is load-bearing even for the parties who contest it.
% FOUNDING_PROBLEM: Industrial emissions impose transboundary and intergenerational harm on parties who cannot consent or defend themselves, and governments needed a mechanism to coordinate reductions while keeping their economies stable and their coalitions intact.
% FOUNDING_PROBLEM_CORROBORATION: Governments, fossil capital, and green-growth capital attest that the framework is handling the problem and that growth compatibility is what makes ambition politically survivable. Outside that set, no one attests that the growth boundary is the right frame: IPCC working-group assessments, UNEP emissions-gap reports, G77 statements, and degrowth scholarship attest instead that the framework has not delivered, and the historical record shows emissions rising alongside GDP.
narrative_ontology:disappearance_verdict(climate_harm_prevention__degrowth_reading, world_rearranges).
narrative_ontology:founding_problem_status(climate_harm_prevention__degrowth_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(climate_harm_prevention__degrowth_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(climate_harm_prevention__degrowth_reading, 'none', 1).
narrative_ontology:epsilon_provenance(climate_harm_prevention__degrowth_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(climate_harm_prevention__degrowth_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(climate_harm_prevention__degrowth_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(climate_harm_prevention__degrowth_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics are authored for the standing arrangement, not for the contraction program. Extractiveness is high (0.72 at the end of the interval) because the arrangement's costs are displaced onto parties outside the negotiating room - deferred mitigation, loss and damage, and adaptation that cannot be financed at the scale of the harm - while its receipts concentrate inside the room as consumption, asset protection, and subsidy. Suppression is higher than a voluntary arrangement would need (0.66) because the contraction pathway is not merely unpriced but excluded from the scenario set that defines feasibility, and because compliance is administered through accounting rules, conditional finance, and trade measures. Theater is moderate (0.58) and rising: pledges, offsets, and net-zero bookkeeping are increasingly decoupled from emissions, while the security and accounting functions they wrap remain real. Accessibility collapse is moderate (0.45): contraction is conceivable, modeled, and advocated, but institutionally unreachable for the states that would have to adopt it. Resistance is moderate (0.50): opposition is real but fragmented among degrowth movements, southern blocs, youth litigation, and parts of labor, without a shared program. The claimed type is a tangled rope: the arrangement performs a genuine coordination function on a transboundary problem and distributes the costs asymmetrically, the combination that requires active enforcement to hold. The measurement series share a single six-point grid so that every tracked metric is authored at every examined time point.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is a hard-won coordination achievement: it kept a universal forum alive, moved large investment into the transition, and made decarbonization politically survivable. From the southern payer seat the same machinery is slow, conditional, and financed at a fraction of the harm it fails to prevent. From the future-generation seat no perspective is available at all. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries - fossil capital, green-growth capital, northern consumers - sit nearer the beneficiary end, since the arrangement's receipts flow to them. Victims - southern populations, frontline communities, future generations - sit nearer the target end, with future generations and frontline communities nearest full-target because their exit is trapped and their costs are not compensable. Northern consumers are the mixed seat: beneficiaries of the current flow and the party that would bear the contraction burden, so their position should read as closer to symmetric than to either extreme, which is why they carry a secondary payer role. The degrowth reading's program would move southern and future seats toward the beneficiary end and northern consumption toward the target end. That is the program's claim, recorded in the omegas, not a measurement of the present arrangement.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy is the central question here: the arrangement was built for coordination in a world of cheap fossil energy and is maintained after its mechanism increasingly serves the growth boundary. Classifying it as a piton would require that no party profits enough to maintain it and no party is hurt enough to fix it; that is false here, since fossil and green capital profit and the southern and future victims are hurt but cannot act. Classifying it as a snare would deny the genuine coordination it still performs: accounting, negotiation, finance. The tangled-rope classification keeps both facts - a real coordination function and asymmetric extraction requiring active enforcement - and leaves the R5 genealogy to record that the founding problem is contested rather than settled.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'Which reading of the climate harm prevention kernel is this constraint, and what would the sibling readings change structurally?',
    'Compare the constraint family across readings. This story is the degrowth reading. The mitigation_priority reading assesses the same standing arrangement as an underperforming coordination mechanism whose fix lies inside the growth framework; the adaptation_priority reading accepts a higher warming trajectory on the ground that mitigation is politically and economically infeasible and shifts attention to near-term resilience. The disagreement is located on two structural elements: the growth boundary (feasibility constraint versus the thing to be removed) and the beneficiary class (northern consumption and capital under the standing arrangement, versus Global South populations and future generations under this reading''s program, with Global North present consumption as the cost-bearer).',
    'If the growth boundary is a genuine feasibility constraint, this reading''s program cannot be implemented and the arrangement is closer to a coordination mechanism; if the boundary is a political construction, the arrangement is closer to pure extraction.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer structure of the degrowth reading against its siblings mitigation_priority and adaptation_priority.').

omega_variable(
    decoupling_feasibility,
    'Can absolute decoupling of emissions and material throughput from GDP deliver the required reductions at the required rate?',
    'Examine two decades of national and global material-footprint data alongside territorial and consumption-based emissions, and the observed gap between GDP growth and both emissions and resource use.',
    'If decoupling is feasible at scale, the reading''s foundational claim fails and the arrangement reads as an underpowered coordination mechanism; if it is not, the growth boundary is the binding constraint and the arrangement is substantially extractive.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(decoupling_feasibility, empirical, 'Whether mitigation within a growth framework is physically feasible.').

omega_variable(
    contraction_incidence,
    'Who would bear the costs of contraction within the Global North, and would Global South populations be net beneficiaries of it?',
    'Distributional modeling of contraction scenarios with and without finance transfer, working-time reduction, and job guarantees, compared against historical episodes of output contraction.',
    'If contraction concentrates costs on northern workers and reduces the finance available to the South, then the reading''s claim that Global South populations and future generations are the primary beneficiaries holds only with redistribution attached; without it, the program would reproduce the existing burden-sharing pattern at lower output.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(contraction_incidence, preference, 'Distribution of contraction costs and benefits across classes and regions.').

omega_variable(
    suppression_mechanism,
    'Is the exclusion of contraction from the policy window structural, or internalized?',
    'Post-crisis policy experiments and discourse studies: does contraction advocacy re-enter when institutional gatekeepers relax, or does it remain self-suppressed even where it is permitted?',
    'If internalized, effective suppression is higher than the structural measure suggests and exit from the arrangement requires changing preferences as well as institutions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, conceptual, 'Structural versus internalized suppression of the contraction pathway.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(climate_harm_prevention__degrowth_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clim_tr_t0, climate_harm_prevention__degrowth_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(clim_tr_t6, climate_harm_prevention__degrowth_reading, theater_ratio, 6, 0.36).
narrative_ontology:measurement(clim_tr_t12, climate_harm_prevention__degrowth_reading, theater_ratio, 12, 0.42).
narrative_ontology:measurement(clim_tr_t18, climate_harm_prevention__degrowth_reading, theater_ratio, 18, 0.48).
narrative_ontology:measurement(clim_tr_t24, climate_harm_prevention__degrowth_reading, theater_ratio, 24, 0.54).
narrative_ontology:measurement(clim_tr_t30, climate_harm_prevention__degrowth_reading, theater_ratio, 30, 0.58).

% Extraction over time
narrative_ontology:measurement(clim_be_t0, climate_harm_prevention__degrowth_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(clim_be_t6, climate_harm_prevention__degrowth_reading, base_extractiveness, 6, 0.6).
narrative_ontology:measurement(clim_be_t12, climate_harm_prevention__degrowth_reading, base_extractiveness, 12, 0.63).
narrative_ontology:measurement(clim_be_t18, climate_harm_prevention__degrowth_reading, base_extractiveness, 18, 0.66).
narrative_ontology:measurement(clim_be_t24, climate_harm_prevention__degrowth_reading, base_extractiveness, 24, 0.69).
narrative_ontology:measurement(clim_be_t30, climate_harm_prevention__degrowth_reading, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(clim_su_t0, climate_harm_prevention__degrowth_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(clim_su_t6, climate_harm_prevention__degrowth_reading, suppression_requirement, 6, 0.54).
narrative_ontology:measurement(clim_su_t12, climate_harm_prevention__degrowth_reading, suppression_requirement, 12, 0.58).
narrative_ontology:measurement(clim_su_t18, climate_harm_prevention__degrowth_reading, suppression_requirement, 18, 0.61).
narrative_ontology:measurement(clim_su_t24, climate_harm_prevention__degrowth_reading, suppression_requirement, 24, 0.64).
narrative_ontology:measurement(clim_su_t30, climate_harm_prevention__degrowth_reading, suppression_requirement, 30, 0.66).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(climate_harm_prevention__degrowth_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(climate_harm_prevention__degrowth_reading, climate_harm_prevention__mitigation_priority).
narrative_ontology:affects_constraint(climate_harm_prevention__degrowth_reading, climate_harm_prevention__adaptation_priority).

% DUAL FORMULATION NOTE:
% Constraint family for the climate_harm_prevention kernel. This reading shares the kernel with mitigation_priority and adaptation_priority but differs on the growth boundary and on the beneficiary class, so epsilon is not averaged across readings: each reading authors its own value for the same standing arrangement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
