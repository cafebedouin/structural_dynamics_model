% ============================================================================
% CONSTRAINT STORY: article_9_war_renunciation__inherent_right_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article_9_war_renunciation__inherent_right_reading, []).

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
 *   constraint_id: article_9_war_renunciation__inherent_right_reading
 *   human_readable: Article 9 War Renunciation - Inherent Self-Defense Right Reading (Japan)
 *   domain: constitutional_law/security_policy/institutional_legitimacy
 *
 * SUMMARY:
 *   Article 9 of the Japanese Constitution renounces war and the threat or
 *   use of force as a means of settling international disputes and provides
 *   that war potential will never be maintained. This story instantiates the
 *   inherent-right reading: the sovereign state's inherent right of
 *   self-defense was not renounced, so forces kept to the minimum necessary
 *   for territorial defense are constitutional, and paragraph 2's 'war
 *   potential' means forces exceeding that minimum. The reading turns a
 *   textual prohibition into a proportionality threshold, administered by the
 *   Cabinet Legislation Bureau and unreviewed by courts, and embodied in a
 *   military of roughly a quarter million people with a budget near two
 *   percent of GDP. The story assesses that standing arrangement: genuine
 *   security coordination that concentrates costs on trapped base-host
 *   communities and risk-bearing personnel, while the body that certifies
 *   compliance with the threshold is the body that expands the force.
 *
 * KEY AGENTS:
 *   - cabinet_legislation_bureau: Primary agenda setter (institutional/arbitrage) - authors the operative meaning of Article 9 and polices the threshold
 *   - ministry_of_defense_and_sdf: Primary beneficiary (institutional/constrained) - exists because the reading holds it constitutional and consumes the budget the threshold authorizes
 *   - okinawa_base_communities: Primary target (organized/trapped) - bears the concentrated physical and social costs of the arrangement
 *   - sdf_service_members: Target (moderate/constrained) - bear deployment risk under the expanding interpretation
 *   - us_forces_japan_alliance: Beneficiary (institutional/mobile) - receives basing, host-nation support, and strategic depth
 *   - defense_industrial_base: Beneficiary (powerful/mobile) - captures procurement from budget expansion
 *   - japanese_taxpayers: Symmetric seat (moderate/constrained) - fund the arrangement and receive deterrence
 *   - courts_of_japan: Analytical observer (institutional/analytical) - hold review power and decline to use it
 *   - regional_counterpart_governments: Excluded (institutional/mobile) - affected by force posture, seated nowhere in the constitutional process
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article_9_war_renunciation__inherent_right_reading, 0.44).
domain_priors:suppression_score(article_9_war_renunciation__inherent_right_reading, 0.55).
domain_priors:theater_ratio(article_9_war_renunciation__inherent_right_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article_9_war_renunciation__inherent_right_reading, extractiveness, 0.44).
narrative_ontology:constraint_metric(article_9_war_renunciation__inherent_right_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(article_9_war_renunciation__inherent_right_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article_9_war_renunciation__inherent_right_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(article_9_war_renunciation__inherent_right_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article_9_war_renunciation__inherent_right_reading, tangled_rope).
narrative_ontology:human_readable(article_9_war_renunciation__inherent_right_reading, "Article 9 War Renunciation - Inherent Self-Defense Right Reading (Japan)").
narrative_ontology:topic_domain(article_9_war_renunciation__inherent_right_reading, "constitutional_law/security_policy/institutional_legitimacy").

domain_priors:requires_active_enforcement(article_9_war_renunciation__inherent_right_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article_9_war_renunciation__inherent_right_reading, '2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9').
narrative_ontology:cs_kernel_codification('2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9', fixed_text).
narrative_ontology:cs_authority_grounding('2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9', practice).
narrative_ontology:cs_interpretation_layer_present('2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9').
narrative_ontology:cs_reading_relation('2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9', article_9_war_renunciation__strict_pacifist_reading, forecloses).
narrative_ontology:cs_reading_relation('2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9', article_9_war_renunciation__collective_self_defense_reading, influences).
narrative_ontology:cs_axiom('2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9', foundational, inherent_self_defense_right_survives_renunciation).
narrative_ontology:cs_axiom_status(inherent_self_defense_right_survives_renunciation, holdable).
narrative_ontology:cs_axiom_grounding('2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9', inherent_self_defense_right_survives_renunciation, deontological).
narrative_ontology:cs_axiom('2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9', foundational, minimum_necessary_capacity_is_not_war_potential).
narrative_ontology:cs_axiom_status(minimum_necessary_capacity_is_not_war_potential, holdable).
narrative_ontology:cs_axiom_grounding('2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9', minimum_necessary_capacity_is_not_war_potential, conventional).
narrative_ontology:cs_axiom('2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9', secondary, collective_self_defense_unconstitutional).
narrative_ontology:cs_axiom_status(collective_self_defense_unconstitutional, overridden).
narrative_ontology:cs_axiom_grounding('2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9', collective_self_defense_unconstitutional, conventional).
narrative_ontology:cs_reference_frame('2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9', renunciation_with_inherent_self_defense_reservation).
narrative_ontology:cs_drift_state('2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9', contemporary_rearmament_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('2e2c7318-cab7-42c5-be4b-7f8b1f82f4b9', '').
narrative_ontology:cs_kernel_id(article_9_war_renunciation__inherent_right_reading, article_9_war_renunciation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article_9_war_renunciation__inherent_right_reading, ministry_of_defense_and_sdf).
narrative_ontology:constraint_beneficiary(article_9_war_renunciation__inherent_right_reading, defense_industrial_base).
narrative_ontology:constraint_beneficiary(article_9_war_renunciation__inherent_right_reading, us_forces_japan_alliance).
narrative_ontology:constraint_victim(article_9_war_renunciation__inherent_right_reading, okinawa_base_communities).
narrative_ontology:constraint_victim(article_9_war_renunciation__inherent_right_reading, sdf_service_members).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(article_9_war_renunciation__inherent_right_reading, japanese_taxpayers).
narrative_ontology:constraint_victim(article_9_war_renunciation__inherent_right_reading, japanese_taxpayers).
narrative_ontology:constraint_vindicates(article_9_war_renunciation__inherent_right_reading, inherent_self_defense_right_of_sovereign_states).
narrative_ontology:constraint_vindicates(article_9_war_renunciation__inherent_right_reading, proportionality_standard_for_defensive_force).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Reviews every bill and treaty for constitutional compatibility and has authored the operative meaning of Article 9 since the 1950s: in 1972 it concluded that forces kept to the minimum necessary for self-defense are not 'war potential', and in 2014 it changed that interpretation to permit limited collective self-defense without amending the text. Its conclusions are not appealable to any court. Its staff are career officials whose standing depends on the coherence of the interpretations they maintain, and it holds the choice among available readings.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__inherent_right_reading, cabinet_legislation_bureau, agenda_setter,
    institutional, generational, arbitrage, national).

% Exists because the interpretation holds it constitutional. It has grown from a police-reserve-like force into a unified military with a budget near two percent of GDP, long-range strike munitions, and deep integration with US forces. It drafts the policy documents that consume the 'minimum necessary' allowance and supplies the expertise that certifies the allowance is respected. Its institutional identity depends on the interpretation's survival; its budget depends on its expansion.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__inherent_right_reading, ministry_of_defense_and_sdf, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(article_9_war_renunciation__inherent_right_reading, ministry_of_defense_and_sdf, agenda_setter).

% Operates dozens of facilities across Japan under the security treaty and receives host-nation financial support and strategic depth without bearing the constitutional ambiguity. Every expansion of Japanese capability reduces the alliance's cost of maintaining the regional posture. It can reposition forces globally if the arrangement changes, so it is never trapped by a Japanese interpretation.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__inherent_right_reading, us_forces_japan_alliance, beneficiary,
    institutional, civilizational, mobile, global).

% Receives procurement contracts from budget expansion, with strike-munitions, missile-defense, and naval programs concentrating gains in a few prime contractors. It lobbies for larger budgets and for arms exports through industry federations. Its gains depend on procurement volume rather than on which constitutional reading prevails, and it can redirect capital to civilian production or other markets.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__inherent_right_reading, defense_industrial_base, beneficiary,
    powerful, biographical, mobile, national).

% Host about seventy percent of US military facilities on under one percent of Japan's land, and bear aircraft noise, accident risk, environmental contamination, and crimes by service members; in a conflict they would be hit first. A 2019 prefectural referendum voted 72 percent against the Henoko landfill and construction continued; courts have ruled against the prefecture on land requisition. Residents cannot move the bases or themselves, and the burden is inherited rather than chosen.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__inherent_right_reading, okinawa_base_communities, payer,
    organized, generational, trapped, local).

% Serve in the force whose constitutional basis is the interpretation, under military discipline with restricted political activity. New missions - collective-defense logistics, strike support, cyber and space roles - enlarge what they may be ordered to do, and recruitment runs below authorized strength. Exit is possible but costly: it means abandoning career, pension, and a service identity. They carry the physical risk that the interpretation's expansion distributes.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__inherent_right_reading, sdf_service_members, payer,
    moderate, biographical, constrained, national).

% Fund the defense budget through general taxation while receiving deterrence, disaster relief, and alliance services. Their exposure is financial and, in a conflict, physical. They can vote, and budget expansion has proceeded with broad electoral tolerance, so their position is closer to symmetric than to one-sided cost-bearing; they inherit a posture they do not directly control.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__inherent_right_reading, japanese_taxpayers, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(article_9_war_renunciation__inherent_right_reading, japanese_taxpayers, beneficiary).

% Hold the power to review the forces' constitutionality and have declined to use it: the Supreme Court called security-treaty questions inherently political in 1959, remanded the Naganuma appeal in 1971, and saw the Sapporo District Court's 1973 holding of unconstitutionality reversed on appeal. The abstention is what leaves the 'minimum necessary' allowance administered solely by the cabinet. The judiciary bears no cost from the arrangement and faces no exit question.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__inherent_right_reading, courts_of_japan, observer,
    institutional, generational, analytical, national).

% Governments of China, the Republic of Korea, and Russia experience Japan's force posture as an input to their own planning and would have substantial things to say about what 'minimum necessary' means, but hold no seat in the Japanese constitutional process. Their military expansion is reciprocally cited by the agenda-setter as justification. They are shaped by the interpretation's expansion without being parties to it.
narrative_ontology:constraint_stakeholder(article_9_war_renunciation__inherent_right_reading, regional_counterpart_governments, excluded,
    institutional, civilizational, mobile, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article_9_war_renunciation__inherent_right_reading, ministry_of_defense_and_sdf).
narrative_ontology:fixing_cost_class(article_9_war_renunciation__inherent_right_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides territorial security and alliance management: a force kept within a proportionality standard supplies deterrence, disaster relief, and maritime and air monitoring that no individual, firm, or local government can supply alone, while the renunciation preserves a constitutional commitment against wars of aggression.
% TRANSFER_FUNCTION: Moves tax revenue (about two percent of GDP), risk-bearing (to service members and base-host communities), and interpretive authority (from the constitutional text and the electorate to the cabinet's legislation bureau) toward the defense ministry, the industrial base, and the alliance partner.
% ABSENT_VOICES: Regional counterpart governments bear the security-dilemma consequences and hold no seat in the constitutional process; future generations inherit the force posture, the debt, and the risk; residents of base-host communities outside Okinawa are thinly represented; and the US alliance operates with no constitutional standing of its own.
% DISAPPEARANCE_RATIONALE: If the interpretation vanished overnight, the SDF's legal basis, the roughly eleven-trillion-yen budget, the US basing structure, and the Cabinet Legislation Bureau's interpretive monopoly would all have to be reorganized within days. Okinawa's burden would not vanish but would become renegotiable rather than inherited.
% FOUNDING_PROBLEM: The 1946 settlement renounced war but left the legal status of self-defense unstated; the end of occupation, the Korean War, and the Cold War alliance created immediate pressure to organize armed forces without amending the text.
% FOUNDING_PROBLEM_CORROBORATION: The government (Cabinet Legislation Bureau, Ministry of Defense) attests that the problem is live, citing the regional security environment; outside the benefiting parties, US alliance documents and independent security scholars corroborate the external threat picture, while the Okinawa prefectural government and constitutional scholars attest that the problem is used to justify an arrangement larger than the problem requires. No external party attests both the problem and the government's remedy.
narrative_ontology:disappearance_verdict(article_9_war_renunciation__inherent_right_reading, world_rearranges).
narrative_ontology:founding_problem_status(article_9_war_renunciation__inherent_right_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article_9_war_renunciation__inherent_right_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article_9_war_renunciation__inherent_right_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article_9_war_renunciation__inherent_right_reading, 0.44, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article_9_war_renunciation__inherent_right_reading_tests).
:- end_tests(article_9_war_renunciation__inherent_right_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.44, not near zero, because this reading supplies its own measuring device - the 'minimum necessary' standard - and a substantial part of the standing arrangement is either beyond the minimum (long-range strike, two percent of GDP, collective-defense integration) or unverified against it by anyone independent of the body that expands it. The coordination function is real: territorial defense, disaster relief, and sea-lane monitoring are public goods no private actor supplies. Suppression is 0.55, less the coercion of dissent than the absence of alternatives: courts abstain, base construction proceeds against local referenda, and no alternative security framework receives institutional articulation. Theater is 0.40: the exclusively defense-oriented formula persists while the capability it described has changed. Resistance (0.55) and accessibility collapse (0.60) reflect real organized opposition inside a still-narrowed but not closed alternative space. The measurement series shares one time grid (1946, 1954, 1960, 1972, 1990, 2015, 2019, 2025) so that each metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the Cabinet Legislation Bureau's seat the arrangement is disciplined legal interpretation: the text renounces war, not defense, and the threshold is applied in good faith. From Okinawa's seat the same structure is an inherited, uncompensated, court-enforced burden. From the service member's seat it is a career whose risk is set by others. From the court's seat it is a political question. The engine computes these per-seat classifications from the same structural data; the divergence is not a disagreement about facts but about which facts count as the constraint.
 *
 * DIRECTIONALITY LOGIC:
 *   The SDF institution, the industrial base, and the US alliance sit near the beneficiary end: the arrangement subsidizes their existence, revenue, and posture. Okinawa sits nearest the full-target end: costs are concentrated, exit is absent, and the burden is inherited. Service members sit mid-high: employment and identity on one side, expanding physical risk on the other. Taxpayers sit near symmetric: they fund the budget and receive deterrence, with constrained but real electoral voice. Regional counterpart governments sit outside the relation entirely: affected, but neither collecting nor paying through this constraint. Note the same-level pair: US forces and regional counterpart governments share a power atom and exit option but occupy opposite structural relationships, because the alliance is inside the arrangement and the neighbors are outside it.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy question is whether the 1946 renunciation's mandate has outlived the arrangement built on it. The classification prevents two mislabels. Pure coordination would ignore the trapped base-host communities, the risk-bearing personnel, and the self-administered threshold. Pure extraction would ignore that Japanese defense is a genuine public good constrained for seven decades to non-combat roles. The tangled-rope classification records both: real coordination held by active enforcement and carrying asymmetric cost. If the threshold were administered externally, extraction would fall toward rope; if the force were deployed in offensive combat abroad, it would rise toward snare. The drift state records that the authority does not acknowledge the gap: contemporary practice has departed substantially from the reading's own proportionality frame while the cabinet maintains that compliance holds.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'What would the sibling readings of this kernel change structurally, and does this story''s classification depend on which reading is chosen?',
    'Generate the same referent under article_9_war_renunciation__strict_pacifist_reading and article_9_war_renunciation__collective_self_defense_reading, then compare extractiveness, victim sets, and claimed types across the three.',
    'If the strict reading''s extractiveness is much higher, the divergence localizes in whether the force may exist at all; if the collective reading''s is higher, it localizes in whether the minimum-necessary scope binds.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer structure: this constraint is one reading of the article_9_war_renunciation kernel and classification is reading-indexed.').

omega_variable(
    threshold_administration,
    'Can the ''minimum necessary'' threshold be checked by anyone other than the body that expands the force?',
    'Justiciable review, an independent defense review body, or constitutional amendment; the 1973 Sapporo District Court holding and its reversal is the closest natural experiment.',
    'If the threshold cannot be checked, it is self-certified and the extraction is higher than the reading''s own standard suggests; if it can, the tangled-rope component shrinks toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(threshold_administration, empirical, 'Whether the proportionality threshold has any external administrator.').

omega_variable(
    counterstrike_within_minimum,
    'Is the 2022 long-range strike capability within minimum necessary self-defense or beyond the threshold this reading asserts?',
    'Doctrinal analysis against the government''s own criteria (no alternative means, necessary and minimum degree of force, limited to missile-launch sites) plus capability assessment of the munitions, command-and-control, and targeting structures procured.',
    'If it exceeds the threshold, the reading''s own standard classifies part of the arrangement as extraction; if within, the arrangement is closer to coordination than the authored metrics suggest.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(counterstrike_within_minimum, empirical, 'Whether strike capability is proportionate defense or threshold overrun.').

omega_variable(
    security_dilemma_direction,
    'Does the arrangement increase net security or feed regional arms competition?',
    'Comparative strategic analysis of Chinese, Korean, and Russian posture responses to Japanese build-up against Japan''s threat assessments of their posture.',
    'If net-negative, the coordination function is partly illusory and the risk borne by Okinawa, service members, and taxpayers buys less security than claimed; if net-positive, the beneficiary-side directionality is more defensible.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(security_dilemma_direction, empirical, 'Whether the security coordination is net-productive or self-defeating.').

omega_variable(
    alliance_rent_or_service,
    'Is the US alliance a coordination service providing extended deterrence Japan cannot supply, or a rent paid for basing access?',
    'Compare host-nation support and facility costs against the market value of basing access and the cost of an independent deterrence posture.',
    'If it is mainly rent, the US seat is a stronger beneficiary and the extraction score is more plausible; if it is mainly service, the alliance belongs on the coordination side.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(alliance_rent_or_service, preference, 'Whether alliance transfers are coordination payments or rents.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article_9_war_renunciation__inherent_right_reading, 1946, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(arti_tr_t1946, article_9_war_renunciation__inherent_right_reading, theater_ratio, 1946, 0.05).
narrative_ontology:measurement(arti_tr_t1954, article_9_war_renunciation__inherent_right_reading, theater_ratio, 1954, 0.18).
narrative_ontology:measurement(arti_tr_t1960, article_9_war_renunciation__inherent_right_reading, theater_ratio, 1960, 0.22).
narrative_ontology:measurement(arti_tr_t1972, article_9_war_renunciation__inherent_right_reading, theater_ratio, 1972, 0.28).
narrative_ontology:measurement(arti_tr_t1990, article_9_war_renunciation__inherent_right_reading, theater_ratio, 1990, 0.32).
narrative_ontology:measurement(arti_tr_t2015, article_9_war_renunciation__inherent_right_reading, theater_ratio, 2015, 0.38).
narrative_ontology:measurement(arti_tr_t2019, article_9_war_renunciation__inherent_right_reading, theater_ratio, 2019, 0.4).
narrative_ontology:measurement(arti_tr_t2025, article_9_war_renunciation__inherent_right_reading, theater_ratio, 2025, 0.4).

% Extraction over time
narrative_ontology:measurement(arti_be_t1946, article_9_war_renunciation__inherent_right_reading, base_extractiveness, 1946, 0.08).
narrative_ontology:measurement(arti_be_t1954, article_9_war_renunciation__inherent_right_reading, base_extractiveness, 1954, 0.22).
narrative_ontology:measurement(arti_be_t1960, article_9_war_renunciation__inherent_right_reading, base_extractiveness, 1960, 0.28).
narrative_ontology:measurement(arti_be_t1972, article_9_war_renunciation__inherent_right_reading, base_extractiveness, 1972, 0.3).
narrative_ontology:measurement(arti_be_t1990, article_9_war_renunciation__inherent_right_reading, base_extractiveness, 1990, 0.34).
narrative_ontology:measurement(arti_be_t2015, article_9_war_renunciation__inherent_right_reading, base_extractiveness, 2015, 0.39).
narrative_ontology:measurement(arti_be_t2019, article_9_war_renunciation__inherent_right_reading, base_extractiveness, 2019, 0.41).
narrative_ontology:measurement(arti_be_t2025, article_9_war_renunciation__inherent_right_reading, base_extractiveness, 2025, 0.44).

% Suppression requirement over time
narrative_ontology:measurement(arti_su_t1946, article_9_war_renunciation__inherent_right_reading, suppression_requirement, 1946, 0.1).
narrative_ontology:measurement(arti_su_t1954, article_9_war_renunciation__inherent_right_reading, suppression_requirement, 1954, 0.18).
narrative_ontology:measurement(arti_su_t1960, article_9_war_renunciation__inherent_right_reading, suppression_requirement, 1960, 0.3).
narrative_ontology:measurement(arti_su_t1972, article_9_war_renunciation__inherent_right_reading, suppression_requirement, 1972, 0.34).
narrative_ontology:measurement(arti_su_t1990, article_9_war_renunciation__inherent_right_reading, suppression_requirement, 1990, 0.38).
narrative_ontology:measurement(arti_su_t2015, article_9_war_renunciation__inherent_right_reading, suppression_requirement, 2015, 0.5).
narrative_ontology:measurement(arti_su_t2019, article_9_war_renunciation__inherent_right_reading, suppression_requirement, 2019, 0.58).
narrative_ontology:measurement(arti_su_t2025, article_9_war_renunciation__inherent_right_reading, suppression_requirement, 2025, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article_9_war_renunciation__inherent_right_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article_9_war_renunciation__inherent_right_reading, article_9_war_renunciation__strict_pacifist_reading).
narrative_ontology:affects_constraint(article_9_war_renunciation__inherent_right_reading, article_9_war_renunciation__collective_self_defense_reading).

% DUAL FORMULATION NOTE:
% Article 9 family: three readings of one kernel. This reading is the official postwar interpretation (inherent right, individual minimum defense). Each reading assesses the same standing arrangement by a different standard of what the arrangement may do, so each carries its own extractiveness.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
