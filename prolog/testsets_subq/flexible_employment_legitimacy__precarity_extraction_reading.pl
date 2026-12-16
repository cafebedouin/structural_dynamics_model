% ============================================================================
% CONSTRAINT STORY: flexible_employment_legitimacy__precarity_extraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_flexible_employment_legitimacy__precarity_extraction_reading, []).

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
 *   constraint_id: flexible_employment_legitimacy__precarity_extraction_reading
 *   human_readable: Platform-Mediated Flexible Employment Regime
 *   domain: economic/social/labor
 *
 * SUMMARY:
 *   This constraint is the precarity_extraction_reading of the contested
 *   kernel flexible_employment_legitimacy. Its Îµ referent is the standing
 *   arrangement under contest: platform-mediated flexible employment, in
 *   which a software intermediary matches workers to short-notice tasks while
 *   classifying them as independent contractors. Assessed by this reading's
 *   lights, the arrangement extracts. Workers supply vehicles, devices, and
 *   unpaid waiting time; they absorb injury, income volatility, and the
 *   administrative burden of self-employment; they are assigned, monitored,
 *   and deactivated by algorithms whose criteria they cannot inspect; and the
 *   surplus that the matching produces accrues to the platform. The reading
 *   does not deny that matching happens. It denies that the matching requires
 *   the risk allocation that accompanies it. What is real in the arrangement
 *   (fast entry, schedule control, low search costs) is coordination; what is
 *   layered on top (take rates, avoided employer obligations,
 *   classification-driven exclusion from labor law) is extraction, and both
 *   run through the same structure. That is why the claimed type is
 *   tangled_rope rather than snare: the coordination is genuine and the
 *   extraction is asymmetric within one mechanism.
 *
 * KEY AGENTS:
 *   - platform_operators: agenda setter and surplus collector, institutional power, arbitrage-grade legal mobility
 *   - gig_workers: primary cost bearer, powerless, constrained exit across platforms that share one structure
 *   - subcontracted_warehouse_workers: cost bearer through an intermediary chain, powerless, effectively trapped
 *   - on_demand_consumers: incidental beneficiary of subsidized prices, mobile demand
 *   - labor_regulators: adjudicating observer with thin enforcement capacity
 *   - platform_worker_organizations: excluded voice, organized but without a seat at the terms
 *   - social_insurance_funds: institutional payer of the shifted costs
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(flexible_employment_legitimacy__precarity_extraction_reading, 0.72).
domain_priors:suppression_score(flexible_employment_legitimacy__precarity_extraction_reading, 0.68).
domain_priors:theater_ratio(flexible_employment_legitimacy__precarity_extraction_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(flexible_employment_legitimacy__precarity_extraction_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(flexible_employment_legitimacy__precarity_extraction_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(flexible_employment_legitimacy__precarity_extraction_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(flexible_employment_legitimacy__precarity_extraction_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(flexible_employment_legitimacy__precarity_extraction_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(flexible_employment_legitimacy__precarity_extraction_reading, tangled_rope).
narrative_ontology:human_readable(flexible_employment_legitimacy__precarity_extraction_reading, "Platform-Mediated Flexible Employment Regime").
narrative_ontology:topic_domain(flexible_employment_legitimacy__precarity_extraction_reading, "economic/social/labor").

domain_priors:requires_active_enforcement(flexible_employment_legitimacy__precarity_extraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(flexible_employment_legitimacy__precarity_extraction_reading, '62460166-0c23-4566-99e6-87fbde25548d').
narrative_ontology:cs_kernel_codification('62460166-0c23-4566-99e6-87fbde25548d', formalized).
narrative_ontology:cs_authority_grounding('62460166-0c23-4566-99e6-87fbde25548d', extraction).
narrative_ontology:cs_interpretation_layer_present('62460166-0c23-4566-99e6-87fbde25548d').
narrative_ontology:cs_reading_relation('62460166-0c23-4566-99e6-87fbde25548d', flexible_employment_legitimacy__market_efficiency_reading, coexists_with).
narrative_ontology:cs_reading_relation('62460166-0c23-4566-99e6-87fbde25548d', flexible_employment_legitimacy__developmental_state_reading, influences).
narrative_ontology:cs_axiom('62460166-0c23-4566-99e6-87fbde25548d', foundational, risk_externalization_is_surplus_extraction).
narrative_ontology:cs_axiom_status(risk_externalization_is_surplus_extraction, holdable).
narrative_ontology:cs_axiom_grounding('62460166-0c23-4566-99e6-87fbde25548d', risk_externalization_is_surplus_extraction, empirically_contingent).
narrative_ontology:cs_axiom('62460166-0c23-4566-99e6-87fbde25548d', secondary, algorithmic_control_is_managerial_subordination).
narrative_ontology:cs_axiom_status(algorithmic_control_is_managerial_subordination, holdable).
narrative_ontology:cs_axiom_grounding('62460166-0c23-4566-99e6-87fbde25548d', algorithmic_control_is_managerial_subordination, conventional).
narrative_ontology:cs_reference_frame('62460166-0c23-4566-99e6-87fbde25548d', standard_employment_relationship_baseline).
narrative_ontology:cs_drift_state('62460166-0c23-4566-99e6-87fbde25548d', contemporary_platform_economy, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('62460166-0c23-4566-99e6-87fbde25548d', '').
narrative_ontology:cs_kernel_id(flexible_employment_legitimacy__precarity_extraction_reading, flexible_employment_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(flexible_employment_legitimacy__precarity_extraction_reading, platform_operators).
narrative_ontology:constraint_beneficiary(flexible_employment_legitimacy__precarity_extraction_reading, on_demand_consumers).
narrative_ontology:constraint_victim(flexible_employment_legitimacy__precarity_extraction_reading, gig_workers).
narrative_ontology:constraint_victim(flexible_employment_legitimacy__precarity_extraction_reading, subcontracted_warehouse_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(flexible_employment_legitimacy__precarity_extraction_reading, social_insurance_funds).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write the terms of engagement, own the matching algorithm, set the take rate, and classify workers as independent contractors. They can shift legal entities, pricing, and arbitration terms across jurisdictions faster than any single regulator can respond, and they do not carry the wage, benefit, capital, or injury costs of the work they dispatch. The surplus produced by the matching and by the avoided employer obligations accrues to them.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__precarity_extraction_reading, platform_operators, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(flexible_employment_legitimacy__precarity_extraction_reading, platform_operators, beneficiary).

% Supply vehicles or devices, wait unpaid between assignments, absorb accident and health risk, and administer their own taxes and benefits. They are assigned, monitored, and can be deactivated by criteria they cannot inspect, and disputes typically run through individual arbitration. Exit means moving to another platform organized the same way, or leaving the sector and losing the income they currently rely on.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__precarity_extraction_reading, gig_workers, payer,
    powerless, biographical, constrained, national).

% Are hired through staffing intermediaries that absorb the legal employer role while the platform sets pace, productivity targets, and termination through the intermediary. They carry the same precarity as gig workers without the nominal independence, and the chain of employers makes it unclear whom to contest. Geographic and shift dependency leave them with little practical exit.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__precarity_extraction_reading, subcontracted_warehouse_workers, payer,
    powerless, biographical, trapped, national).

% Receive fast, cheap service at a price below what a directly employed workforce with benefits and equipment provided by the employer would require. Their alternatives are close substitutes, so they can shift demand easily, and they carry almost none of the arrangement's costs or risks.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__precarity_extraction_reading, on_demand_consumers, beneficiary,
    organized, immediate, mobile, local).

% Adjudicate employment classification, enforce wage and safety statutes, and administer social insurance. Their enforcement capacity is thin relative to the number of dispersed workplaces, they face sustained litigation and lobbying from platforms, and their classification tests differ across jurisdictions, so the same work can be employment in one place and contracting in another.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__precarity_extraction_reading, labor_regulators, observer,
    institutional, generational, analytical, national).

% Seek collective bargaining and visibility into dispatch, pay formulas, and deactivation, but hold no seat where those terms are set because the workforce is classified as independent contractors. They can litigate, campaign, and testify, and they speak for workers who are not otherwise in the room.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__precarity_extraction_reading, platform_worker_organizations, excluded,
    organized, generational, constrained, national).

% Absorb the cost-shifting: unpaid payroll contributions, uncompensated injury and health care, and safety-net claims from workers whose earnings are too low or too volatile to self-insure. They administer rules they did not design and cannot decline the claims that arrive.
narrative_ontology:constraint_stakeholder(flexible_employment_legitimacy__precarity_extraction_reading, social_insurance_funds, payer,
    institutional, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(flexible_employment_legitimacy__precarity_extraction_reading, platform_operators).
narrative_ontology:fixing_cost_class(flexible_employment_legitimacy__precarity_extraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Matches fragmented, time-varying demand for labor with people who need income at short notice: entry is fast, scheduling is flexible on both sides, and search and payment are handled at scale by software. The arrangement also transfers capital costs (vehicles, devices, maintenance) to the party who supplies the labor.
% TRANSFER_FUNCTION: Moves the surplus produced by labor from workers to platform operators through take rates, data capture, and the avoidance of wages, benefits, and capital costs, and to consumers through subsidized prices. Residual risk travels the other way, to workers and to public social insurance.
% ABSENT_VOICES: Workers are absent from the design of dispatch, pay formulas, and deactivation criteria; platform_worker_organizations speak for them but hold no formal seat. Migrant workers with the least exit capacity are the least represented of all. Would-be rival platforms are kept out by network effects and capital requirements rather than by worker preference.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, platform operators would lose a matching asset and a surplus stream, consumers would lose on-demand service at current prices, workers would lose fast-entry income but regain the protections bundled into employment, and social insurance funds would see claims and contributions shift. The matching function would be rebuilt in some form, but the allocation of risk and surplus would reorganize, which is exactly what the parties dispute.
% FOUNDING_PROBLEM: Fragmented, low-skill, time-varying demand for labor could not be matched cheaply to workers who needed flexible income, and rigid employment forms excluded people from paid work entirely.
% FOUNDING_PROBLEM_CORROBORATION: Platform operators attest the matching problem is still live and cite worker preference for flexibility. Worker organizations, independent labor economists, and several labor agencies attest that matching without precarity is feasible (sectoral bargaining, portable benefits, wage boards, presumption-of-employment rules), and that the flexibility claim is undermined by algorithmic control over hours and acceptance rates. The dispute is not about whether matching happens but about whether precarity is necessary to it.
narrative_ontology:disappearance_verdict(flexible_employment_legitimacy__precarity_extraction_reading, world_rearranges).
narrative_ontology:founding_problem_status(flexible_employment_legitimacy__precarity_extraction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(flexible_employment_legitimacy__precarity_extraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(flexible_employment_legitimacy__precarity_extraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(flexible_employment_legitimacy__precarity_extraction_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(flexible_employment_legitimacy__precarity_extraction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(flexible_employment_legitimacy__precarity_extraction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(flexible_employment_legitimacy__precarity_extraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored descriptively and independently of the tangled_rope claim. Extractiveness 0.72: take rates plus uncompensated capital costs, waiting time, injury exposure, and forgone benefits exceed the coordination value delivered to workers. Suppression 0.68: deactivation authority, acceptance-rate pressure, mandatory individual arbitration, classification litigation, and the difficulty of organizing a dispersed contractor workforce. Theater 0.42: the flexibility and entrepreneurship vocabulary is partly real (workers do value schedule control) and partly a legitimating performance that coexists with algorithmic control of hours, prices, and termination. Accessibility collapse 0.48: workers can switch platforms, but every platform reproduces the structure, so switching is not an exit from the constraint. Resistance 0.58: litigation, unionization drives, and platform-work legislation are real and ongoing. The measurement grid is shared: every metric is authored at t = 0, 4, 8, 12, 16, 20, 24. The series drift monotonically rather than cyclically: extractiveness rises with take rates and data capture, theater rises as the flexibility narrative is elaborated against a growing control apparatus, and suppression_requirement rises as arbitration clauses and automated deactivation spread. Suppression is a raw structural property and is not scaled; the engine applies directionality and scope to extractiveness only.
 *
 * PERSPECTIVAL GAP:
 *   From the operator's seat the arrangement is a marketplace it built and maintains, with workers as free suppliers who accept or decline assignments; directionality sits near the beneficiary end and the constraint reads as coordination. From the worker seat the same arrangement is a supervisor that sets pay, pace, and termination without the obligations of a supervisor; directionality sits near the target end and the constraint reads as extraction. Consumers sit near the beneficiary end with almost no exposure. Social insurance funds sit on the paying side without a beneficiary's compensating gain. The engine computes these divergences from the declared seats; this story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: platform_operators collect the surplus (take rates, data, avoided wage and benefit costs) and on_demand_consumers receive subsidized service, which drives low d for both. Victims: gig_workers bear capital costs, risk, and administrative burden; subcontracted_warehouse_workers bear the same precarity through an intermediary chain, which drives high d. Exit modulates the worker seats: gig_workers are constrained rather than trapped, since they can move between platforms that share the structure, so their d is slightly below maximal; warehouse workers are trapped by geography and shift dependency and sit at the target end. No overrides are declared: the derivation from beneficiary and victim declarations plus exit options already distinguishes the seats, and a power-atom override would hit every institutional agent at once.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading must not be mislabeled in either direction. If the matching problem is genuinely solved and the precarity persists only because platforms collect rents, the constraint is a snare wearing a coordination story, and the R5 genealogy would show founding_problem_status = dead with disappearance_verdict = world_rearranges, which is a capture flag. If the matching problem is still live and the extraction is the price of solving it, the constraint is a tangled_rope whose extraction is partly coordination cost. The story authors founding_problem_status = contested because the evidence genuinely splits: platform entry is fast and schedule control is valued by many workers, while the wage premium for the risks borne remains unestablished (see the kernel omegas). Keeping the coordination function and the extraction in one structure, rather than resolving the dispute by fiat, is what prevents the classification from collapsing into either a false rope or a false snare.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_market_efficiency_alternative,
    'Do the wage gains available in flexible employment compensate the risks workers bear? This constraint is one reading of kernel flexible_employment_legitimacy; the market_efficiency_reading holds the same arrangement is a legitimate market-clearing mechanism matching labor supply to demand.',
    'Compare earnings in flexible arrangements against the actuarial cost of the risks borne (equipment, injury, idle time, tax administration, forgone benefits and insurance) within matched skill and hours groups.',
    'If a compensating premium covers the risk, this reading''s foundational axiom (risk_externalization_is_surplus_extraction) is substantially weakened and Îµ should move toward the market-efficiency reading''s low value. If the premium falls short or is negative, the extraction claim is corroborated and Îµ stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_market_efficiency_alternative, empirical, 'Compensating differentials versus uncompensated risk transfer across the two readings.').

omega_variable(
    kernel_reading_developmental_state_alternative,
    'Does state management toward formalization remove the precarity or merely relocate it? The developmental_state_reading treats flexible employment as a transitional form requiring state guidance into formal employment.',
    'Compare jurisdictions that adopted sectoral bargaining, portable benefits, or presumption-of-employment rules against those that did not, on earnings stability, injury rates, and who bears employer costs.',
    'If formalization reduces extraction while preserving matching, the developmental reading''s program is validated and this reading''s extraction is remediable rather than structural. If formalization is absorbed by reclassification and subcontracting chains, this reading''s structural claim is strengthened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_developmental_state_alternative, conceptual, 'Whether state formalization displaces or relocates platform precarity.').

omega_variable(
    worker_consent_versus_constrained_choice,
    'Is the flexibility workers cite a genuine preference or a choice among constrained alternatives?',
    'Stated and revealed preference data on what workers choose when equivalent schedule control is available with employment protections attached.',
    'If flexibility is preferred on its own terms, part of the measured extraction is a price willingly paid and the worker seat''s directionality moves toward symmetric. If it is a constrained choice, the worker seat stays near the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(worker_consent_versus_constrained_choice, preference, 'Whether worker preference for flexibility is autonomous or constrained.').

omega_variable(
    algorithmic_control_employment_boundary,
    'Does algorithmic assignment, monitoring, and deactivation constitute managerial control, or is it a neutral matching service?',
    'Legal and empirical analysis of platform control over hours, acceptance, price, and termination relative to a conventional supervisor, plus the outcomes of classification litigation under different tests.',
    'If it constitutes control, the contractor classification on which the cost-shifting rests is a legal artifact and effective suppression is higher than the scalar suggests. If it is matching, the classification stands and the measured extraction is a market outcome rather than an imposed one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(algorithmic_control_employment_boundary, conceptual, 'Whether algorithmic management is employment subordination.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(flexible_employment_legitimacy__precarity_extraction_reading, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(flex_tr_t0, flexible_employment_legitimacy__precarity_extraction_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(flex_tr_t4, flexible_employment_legitimacy__precarity_extraction_reading, theater_ratio, 4, 0.24).
narrative_ontology:measurement(flex_tr_t8, flexible_employment_legitimacy__precarity_extraction_reading, theater_ratio, 8, 0.28).
narrative_ontology:measurement(flex_tr_t12, flexible_employment_legitimacy__precarity_extraction_reading, theater_ratio, 12, 0.33).
narrative_ontology:measurement(flex_tr_t16, flexible_employment_legitimacy__precarity_extraction_reading, theater_ratio, 16, 0.36).
narrative_ontology:measurement(flex_tr_t20, flexible_employment_legitimacy__precarity_extraction_reading, theater_ratio, 20, 0.39).
narrative_ontology:measurement(flex_tr_t24, flexible_employment_legitimacy__precarity_extraction_reading, theater_ratio, 24, 0.42).

% Extraction over time
narrative_ontology:measurement(flex_be_t0, flexible_employment_legitimacy__precarity_extraction_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(flex_be_t4, flexible_employment_legitimacy__precarity_extraction_reading, base_extractiveness, 4, 0.52).
narrative_ontology:measurement(flex_be_t8, flexible_employment_legitimacy__precarity_extraction_reading, base_extractiveness, 8, 0.58).
narrative_ontology:measurement(flex_be_t12, flexible_employment_legitimacy__precarity_extraction_reading, base_extractiveness, 12, 0.63).
narrative_ontology:measurement(flex_be_t16, flexible_employment_legitimacy__precarity_extraction_reading, base_extractiveness, 16, 0.67).
narrative_ontology:measurement(flex_be_t20, flexible_employment_legitimacy__precarity_extraction_reading, base_extractiveness, 20, 0.7).
narrative_ontology:measurement(flex_be_t24, flexible_employment_legitimacy__precarity_extraction_reading, base_extractiveness, 24, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(flex_su_t0, flexible_employment_legitimacy__precarity_extraction_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(flex_su_t4, flexible_employment_legitimacy__precarity_extraction_reading, suppression_requirement, 4, 0.44).
narrative_ontology:measurement(flex_su_t8, flexible_employment_legitimacy__precarity_extraction_reading, suppression_requirement, 8, 0.5).
narrative_ontology:measurement(flex_su_t12, flexible_employment_legitimacy__precarity_extraction_reading, suppression_requirement, 12, 0.55).
narrative_ontology:measurement(flex_su_t16, flexible_employment_legitimacy__precarity_extraction_reading, suppression_requirement, 16, 0.6).
narrative_ontology:measurement(flex_su_t20, flexible_employment_legitimacy__precarity_extraction_reading, suppression_requirement, 20, 0.64).
narrative_ontology:measurement(flex_su_t24, flexible_employment_legitimacy__precarity_extraction_reading, suppression_requirement, 24, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(flexible_employment_legitimacy__precarity_extraction_reading, resource_allocation).
narrative_ontology:affects_constraint(flexible_employment_legitimacy__precarity_extraction_reading, flexible_employment_legitimacy__market_efficiency_reading).
narrative_ontology:affects_constraint(flexible_employment_legitimacy__precarity_extraction_reading, flexible_employment_legitimacy__developmental_state_reading).

% DUAL FORMULATION NOTE:
% Constraint family: flexible_employment_legitimacy. Three readings of one kernel share a referent (the standing arrangement) and differ in reading-indexed Îµ: market_efficiency (low), developmental_state (intermediate), precarity_extraction (high). They are separate constraints, not one constraint with a measurement parameter, and the edges carry contamination between them: a finding that wages do not compensate risk propagates into the market_efficiency reading's Îµ, and a finding that formalization is absorbed by reclassification propagates into the developmental_state reading's.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
