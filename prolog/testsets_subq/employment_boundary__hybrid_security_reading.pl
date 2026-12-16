% ============================================================================
% CONSTRAINT STORY: employment_boundary__hybrid_security_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_employment_boundary__hybrid_security_reading, []).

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
 *   constraint_id: employment_boundary__hybrid_security_reading
 *   human_readable: Third-Category Platform Work Status (Hybrid Security Regime)
 *   domain: economic/social/labor
 *
 * SUMMARY:
 *   This constraint is the hybrid_security_reading of the employment_boundary
 *   kernel: platform workers should occupy a third category carrying tailored
 *   protections rather than being forced into either employment or
 *   independent contracting. The arrangement under contest is the
 *   third-category regime as it now operates across several jurisdictions
 *   (contractor-status statutes with mandated benefits and wage floors,
 *   portable-benefit accounts, sectoral ordinances) together with the binary
 *   it supplements. The regime delivers real coverage on its strong side:
 *   large majorities of covered workers report medical coverage and injury
 *   insurance. On its weak side it withholds what employment carries:
 *   unemployment insurance, employer retirement contributions, overtime, most
 *   wage-floor guarantees, and collective bargaining rights. The reading's
 *   claim is protective; its metrics record a hybrid that institutionalizes
 *   precarity while claiming protection. Per the kernel-reading referent
 *   rule, Îµ is assessed on the standing arrangement under contest as this
 *   reading sees it, not on the reading's ideal version of that arrangement.
 *
 * KEY AGENTS:
 *   - platform_workers: primary target (powerless/constrained) â receive the basic protections, bear the missing ones
 *   - older_platform_workers: target at the hardest end (powerless/trapped) â retirement gap with no realistic exit
 *   - platform_operators: agenda setter and primary beneficiary (institutional/arbitrage) â set the terms, collect the labor-cost margin
 *   - insurance_and_benefits_administrators: secondary beneficiary (organized/mobile) â administer the mandated benefit flows
 *   - service_consumers: beneficiary (organized/mobile) â get availability and low prices, pay part of the mandate
 *   - labor_agencies_and_legislatures: rule setter (institutional/constrained) â define and administer the category
 *   - courts_and_arbitration_forums: enforcement seat (institutional/analytical) â adjudicate status and enforce arbitration
 *   - worker_advocacy_organizations: excluded claimant (organized/constrained) â contest the category from outside its drafting rooms
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(employment_boundary__hybrid_security_reading, 0.55).
domain_priors:suppression_score(employment_boundary__hybrid_security_reading, 0.45).
domain_priors:theater_ratio(employment_boundary__hybrid_security_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(employment_boundary__hybrid_security_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(employment_boundary__hybrid_security_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(employment_boundary__hybrid_security_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(employment_boundary__hybrid_security_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(employment_boundary__hybrid_security_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(employment_boundary__hybrid_security_reading, tangled_rope).
narrative_ontology:human_readable(employment_boundary__hybrid_security_reading, "Third-Category Platform Work Status (Hybrid Security Regime)").
narrative_ontology:topic_domain(employment_boundary__hybrid_security_reading, "economic/social/labor").

domain_priors:requires_active_enforcement(employment_boundary__hybrid_security_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(employment_boundary__hybrid_security_reading, '50db5798-57f3-43f4-af7d-ed8c33b221af').
narrative_ontology:cs_kernel_codification('50db5798-57f3-43f4-af7d-ed8c33b221af', formalized).
narrative_ontology:cs_authority_grounding('50db5798-57f3-43f4-af7d-ed8c33b221af', practice).
narrative_ontology:cs_interpretation_layer_present('50db5798-57f3-43f4-af7d-ed8c33b221af').
narrative_ontology:cs_reading_relation('50db5798-57f3-43f4-af7d-ed8c33b221af', employment_boundary__formalist_employment_reading, coexists_with).
narrative_ontology:cs_reading_relation('50db5798-57f3-43f4-af7d-ed8c33b221af', employment_boundary__substantive_employment_reading, influences).
narrative_ontology:cs_axiom('50db5798-57f3-43f4-af7d-ed8c33b221af', foundational, protection_attaches_to_work_not_employment_status).
narrative_ontology:cs_axiom_status(protection_attaches_to_work_not_employment_status, holdable).
narrative_ontology:cs_axiom_grounding('50db5798-57f3-43f4-af7d-ed8c33b221af', protection_attaches_to_work_not_employment_status, deontological).
narrative_ontology:cs_axiom('50db5798-57f3-43f4-af7d-ed8c33b221af', foundational, tailored_third_category_superior_to_reclassification).
narrative_ontology:cs_axiom_status(tailored_third_category_superior_to_reclassification, holdable).
narrative_ontology:cs_axiom_grounding('50db5798-57f3-43f4-af7d-ed8c33b221af', tailored_third_category_superior_to_reclassification, instrumental).
narrative_ontology:cs_reference_frame('50db5798-57f3-43f4-af7d-ed8c33b221af', functional_protection_boundary).
narrative_ontology:cs_drift_state('50db5798-57f3-43f4-af7d-ed8c33b221af', post_platform_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('50db5798-57f3-43f4-af7d-ed8c33b221af', '').
narrative_ontology:cs_kernel_id(employment_boundary__hybrid_security_reading, employment_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(employment_boundary__hybrid_security_reading, platform_operators).
narrative_ontology:constraint_beneficiary(employment_boundary__hybrid_security_reading, insurance_and_benefits_administrators).
narrative_ontology:constraint_beneficiary(employment_boundary__hybrid_security_reading, service_consumers).
narrative_ontology:constraint_victim(employment_boundary__hybrid_security_reading, platform_workers).
narrative_ontology:constraint_victim(employment_boundary__hybrid_security_reading, older_platform_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(employment_boundary__hybrid_security_reading, platform_workers).
narrative_ontology:constraint_vindicates(employment_boundary__hybrid_security_reading, protection_without_employment_hypothesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Drive, deliver, or perform tasks through apps that set pay, assignment, and deactivation. Under the third category they receive medical cost sharing and injury insurance through the platform, and mandated wage floors in some cities, but no unemployment insurance, no employer retirement contribution, and no bargaining rights over their terms. Exit means switching platforms (the work follows the app) or leaving the sector; protections are tied to continued engagement, so a worker who stops loses them.
narrative_ontology:constraint_stakeholder(employment_boundary__hybrid_security_reading, platform_workers, payer,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(employment_boundary__hybrid_security_reading, platform_workers, beneficiary).

% Have driven or delivered for years and are nearing retirement without an employer-funded pension or employer Social Security contribution. Their injury coverage ends with the work; their retirement savings are only what they set aside themselves. Exit is effectively closed: age and platform-specific skills make a move to conventional employment unlikely, and the retirement gap cannot be made up by continuing to work.
narrative_ontology:constraint_stakeholder(employment_boundary__hybrid_security_reading, older_platform_workers, payer,
    powerless, generational, trapped, national).

% Set the terms of engagement, per-task rates, and classification posture; lobby for statutes that codify contractor status with mandates; and shift operations between jurisdictions with different regimes. They pay the mandated benefit contributions, pass part of them through to workers and consumers, and retain the labor-cost margin relative to an employment model.
narrative_ontology:constraint_stakeholder(employment_boundary__hybrid_security_reading, platform_operators, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(employment_boundary__hybrid_security_reading, platform_operators, beneficiary).

% Design and administer the portable benefit accounts, insurance products, and claims systems through which mandated protections reach workers. They collect an administrative share of the mandated flows and depend on the third category continuing: an employment regime would route the same money through employer plans, and a pure contractor regime through individual markets.
narrative_ontology:constraint_stakeholder(employment_boundary__hybrid_security_reading, insurance_and_benefits_administrators, beneficiary,
    organized, biographical, mobile, regional).

% Buy rides and deliveries at prices that reflect platform labor costs and gain from availability and speed. They pay part of the mandate through fees and surcharges, and they carry the risk that the worker serving them is injured or uninsured.
narrative_ontology:constraint_stakeholder(employment_boundary__hybrid_security_reading, service_consumers, beneficiary,
    organized, biographical, mobile, national).

% Write and administer the statutes and ordinances that define the third category, set benefit levels, and decide whether local rules are preempted. They face organized pressure from platforms and from worker groups, and their choices determine how much of the protective language becomes an actual obligation.
narrative_ontology:constraint_stakeholder(employment_boundary__hybrid_security_reading, labor_agencies_and_legislatures, agenda_setter,
    institutional, generational, constrained, national).

% Adjudicate classification disputes, enforce arbitration clauses with class-action waivers, and review agency rules. Their rulings determine whether workers can contest their status collectively or only one at a time, and whether local protective ordinances survive preemption.
narrative_ontology:constraint_stakeholder(employment_boundary__hybrid_security_reading, courts_and_arbitration_forums, agenda_setter,
    institutional, generational, analytical, national).

% Litigate, testify, and organize on behalf of platform workers, arguing for reclassification or sectoral bargaining rather than a third category. They are consulted in some rulemakings but shut out of the platform-sponsored negotiations that draft the category's statutes, and their preferences are not uniform with those of the workers they claim to represent.
narrative_ontology:constraint_stakeholder(employment_boundary__hybrid_security_reading, worker_advocacy_organizations, excluded,
    organized, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(employment_boundary__hybrid_security_reading, platform_operators).
narrative_ontology:fixing_cost_class(employment_boundary__hybrid_security_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Delivers a protective floor to work that falls outside employment: injury coverage, medical cost sharing, paid leave, and portable benefit accounts that follow the worker across platforms rather than the firm. It solves the real problem that a strict employee/contractor binary assigns platform workers to the contractor side, where no employer duty attaches at all.
% TRANSFER_FUNCTION: Moves a share of platform bookings into mandated insurance and benefit contributions administered through intermediaries, partly absorbed by platforms and partly passed through to workers (per-task rates) and consumers (fees). It simultaneously withholds the transfers employment would make mandatory: unemployment insurance, employer retirement contributions, overtime, most wage-floor guarantees, and collective bargaining rights.
% ABSENT_VOICES: Workers routed into individual arbitration, workers who prefer contractor flexibility and object to mandates, and future cohorts who will age into the retirement gap are absent from the design table. Worker organizations arguing for sectoral bargaining are excluded from the drafting rooms. The covered workers appear as testimony, not as negotiating parties; the category's terms are set among platforms, insurers, and legislators.
% DISAPPEARANCE_RATIONALE: If the third category vanished overnight, workers would fall back to one of the two poles: pure contractor status, losing the injury and medical coverage now held by large majorities, or employment, gaining retirement, unemployment insurance, and bargaining rights while losing schedule flexibility and platform entry. Platforms would lose their labor-cost advantage, benefits administrators would lose the mandated-benefit book, and consumers would see prices and availability shift. Every seat's situation changes.
% FOUNDING_PROBLEM: Platform work escaped both the employment safety net and any bargaining framework: injury and medical costs fell entirely on the worker while the platform controlled the terms of the work. The third category was meant to attach basic protections to the work without forcing full reclassification.
% FOUNDING_PROBLEM_CORROBORATION: Platforms and benefits administrators attest the problem is live and that the hybrid category solves it without destroying flexibility. Worker advocacy organizations, labor economists, and some labor agencies outside the benefiting set attest that protections are partial, that retirement and unemployment coverage were left out, and that mandate costs have been partly shifted onto per-task pay. Cross-platform earnings-volatility and retirement-coverage research corroborates from outside both camps.
narrative_ontology:disappearance_verdict(employment_boundary__hybrid_security_reading, world_rearranges).
narrative_ontology:founding_problem_status(employment_boundary__hybrid_security_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(employment_boundary__hybrid_security_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(employment_boundary__hybrid_security_reading, 'none', 1).
narrative_ontology:epsilon_provenance(employment_boundary__hybrid_security_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(employment_boundary__hybrid_security_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(employment_boundary__hybrid_security_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(employment_boundary__hybrid_security_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Îµ is moderate (0.55) rather than high because the mandated benefits are actually delivered, not merely announced; it is not low because what is delivered is the cheaper half of the employment package and the cost is partly shifted onto per-task pay. Suppression (0.45) comes from the legal architecture rather than physical coercion: arbitration clauses with class-action waivers, classification statutes that preempt local ordinances, and deactivation. Theater (0.40, rising across the series) tracks the widening gap between the protective language used to market the category and the static content of the protections. Accessibility collapse is moderate (0.40): workers can switch platforms and a few jurisdictions still reclassify, so exit is costly but real. Resistance (0.60) is substantial: organizing, litigation, and several successful reclassification and minimum-pay ordinances. All three tracked metrics are authored on one shared time grid (2010, 2013, 2016, 2019, 2022, 2026) so no metric is sampled at a time the others are not. The claim (tangled_rope) and the metrics are authored independently: the claim rests on the delivered coordination function, the metrics on what the delivered protections leave out.
 *
 * PERSPECTIVAL GAP:
 *   From the platform and insurer seats the third category is a well-targeted coordination instrument: benefits are portable, risk is pooled, and the alternative of reclassification would raise prices and cut schedule flexibility. From the worker seat the same arrangement grants the visible protections (medical, injury) while withholding the ones that compound over a career (retirement, unemployment insurance, bargaining). From the older-worker seat it is a retirement trap: injury coverage is worth little against the absence of any pension contribution. The same statutory text therefore reads as protection, as second-class status, or as deferred poverty depending on the seat.
 *
 * DIRECTIONALITY LOGIC:
 *   Platforms sit near the beneficiary end: they set the terms, hold arbitrage exit across jurisdictions, and collect the labor-cost margin. Benefits administrators are beneficiaries with only partial capture, taking an administrative share of mandated flows (tracked by an omega). Consumers are modest beneficiaries: availability and low prices, with part of the mandate paid through fees. Platform workers are targets: they bear the excluded protections with constrained exit. Older workers are the most fully targeted seat: trapped by age and by the absence of a portable retirement vehicle, on a generational horizon. Labor agencies and courts sit near symmetric-to-analytical: they neither collect nor pay, and their relation to the arrangement is interpretive rather than extractive.
 *
 * MANDATROPHY ANALYSIS:
 *   Reading only Îµ would mislabel the third category. Its coordination function is real and delivered, which is why it is not pure extraction; but its protective content has not grown with its protective rhetoric, which is why it is not simple coordination either. The kernel decomposition does the rest: the same platform-work arrangement assessed under the substantive reading yields a higher Îµ (full employment rights withheld) and under the formalist reading a lower one (none of the protections were ever owed). Keeping the readings as separate constraints, each with its own Îµ over the same referent, prevents the average of the three from being mistaken for a measurement of any one. The mandatrophy question is whether the protective function is atrophying while the 'innovation with protection' narrative is maintained; the retirement gap and the wage-offset evidence are the indicators.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_location_in_employment_boundary_kernel,
    'This constraint is the hybrid_security_reading of the employment_boundary kernel; where exactly do the sibling readings disagree, and what would they change structurally?',
    'Hold the referent fixed and compare: formalist_employment_reading assigns contractor status with no protective duty; substantive_employment_reading assigns the full employment package on economic-dependence grounds. The difference is the classification criterion, not the facts about platform work.',
    'If the kernel resolves toward substantive employment, the third category collapses into a sub-standard employee class and Îµ rises; if toward formalism, the mandated benefits are vulnerable to preemption and Îµ rises further for workers.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_location_in_employment_boundary_kernel, conceptual, 'Where the three readings of the employment_boundary kernel diverge.').

omega_variable(
    wage_offset_of_mandates,
    'Do mandated benefits raise worker welfare net of wage offsets, or do platforms pass the cost through by lowering per-task pay?',
    'Quasi-experimental comparison of earnings, hours, and fees before and after minimum-pay and paid-leave ordinances.',
    'Full pass-through would make the protective content largely theatrical and move Îµ toward the snare range; partial pass-through would leave a real protective gain.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(wage_offset_of_mandates, empirical, 'Whether mandated protections are net gains or offset in pay.').

omega_variable(
    suppression_mechanism_arbitration_vs_internalized,
    'Is the measured suppression structural (arbitration clauses, classification statutes, deactivation) or internalized (workers accepting precarity as entrepreneurial choice)?',
    'Post-barrier trajectory: measure claims and organizing rates where class-action waivers are unenforceable or banned.',
    'If internalized, effective suppression is higher than the scalar suggests and coalition potential is understated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_mechanism_arbitration_vs_internalized, empirical, 'Structural vs internalized suppression mechanism.').

omega_variable(
    benefit_intermediary_capture,
    'How much of the mandated benefit spending is retained by insurance and benefits administrators rather than reaching workers?',
    'Administrative cost ratios from portable-benefit account filings and state insurance rate reviews.',
    'If retention is high, the named receipt seat should shift from platform_operators to insurance_and_benefits_administrators and the protective half of the arrangement shrinks.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(benefit_intermediary_capture, empirical, 'Whether the protective flows are captured in administration.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(employment_boundary__hybrid_security_reading, 2010, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(empl_tr_t2010, employment_boundary__hybrid_security_reading, theater_ratio, 2010, 0.1).
narrative_ontology:measurement(empl_tr_t2013, employment_boundary__hybrid_security_reading, theater_ratio, 2013, 0.16).
narrative_ontology:measurement(empl_tr_t2016, employment_boundary__hybrid_security_reading, theater_ratio, 2016, 0.22).
narrative_ontology:measurement(empl_tr_t2019, employment_boundary__hybrid_security_reading, theater_ratio, 2019, 0.29).
narrative_ontology:measurement(empl_tr_t2022, employment_boundary__hybrid_security_reading, theater_ratio, 2022, 0.35).
narrative_ontology:measurement(empl_tr_t2026, employment_boundary__hybrid_security_reading, theater_ratio, 2026, 0.4).

% Extraction over time
narrative_ontology:measurement(empl_be_t2010, employment_boundary__hybrid_security_reading, base_extractiveness, 2010, 0.38).
narrative_ontology:measurement(empl_be_t2013, employment_boundary__hybrid_security_reading, base_extractiveness, 2013, 0.43).
narrative_ontology:measurement(empl_be_t2016, employment_boundary__hybrid_security_reading, base_extractiveness, 2016, 0.48).
narrative_ontology:measurement(empl_be_t2019, employment_boundary__hybrid_security_reading, base_extractiveness, 2019, 0.52).
narrative_ontology:measurement(empl_be_t2022, employment_boundary__hybrid_security_reading, base_extractiveness, 2022, 0.54).
narrative_ontology:measurement(empl_be_t2026, employment_boundary__hybrid_security_reading, base_extractiveness, 2026, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(empl_su_t2010, employment_boundary__hybrid_security_reading, suppression_requirement, 2010, 0.28).
narrative_ontology:measurement(empl_su_t2013, employment_boundary__hybrid_security_reading, suppression_requirement, 2013, 0.33).
narrative_ontology:measurement(empl_su_t2016, employment_boundary__hybrid_security_reading, suppression_requirement, 2016, 0.38).
narrative_ontology:measurement(empl_su_t2019, employment_boundary__hybrid_security_reading, suppression_requirement, 2019, 0.42).
narrative_ontology:measurement(empl_su_t2022, employment_boundary__hybrid_security_reading, suppression_requirement, 2022, 0.44).
narrative_ontology:measurement(empl_su_t2026, employment_boundary__hybrid_security_reading, suppression_requirement, 2026, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(employment_boundary__hybrid_security_reading, resource_allocation).
narrative_ontology:affects_constraint(employment_boundary__hybrid_security_reading, employment_boundary__formalist_employment_reading).
narrative_ontology:affects_constraint(employment_boundary__hybrid_security_reading, employment_boundary__substantive_employment_reading).

% DUAL FORMULATION NOTE:
% This story is one of three readings of the employment_boundary kernel, linked as a constraint family. The formalist reading keeps the binary and assigns platform workers contractor status with no protective duty (low Îµ for the arrangement as the platform sees it, high for the worker); the substantive reading assigns the full employment package on economic-dependence grounds (high Îµ for the arrangement under contest); the hybrid reading here assigns tailored protections (moderate Îµ). They are not the same constraint viewed from different angles: each has a different classification criterion, a different victim set, and a different failure mode.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
