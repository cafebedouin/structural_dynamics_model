% ============================================================================
% CONSTRAINT STORY: jcpoa_treaty_bindingness__graduated_compliance_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jcpoa_treaty_bindingness__graduated_compliance_reading, []).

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
 *   constraint_id: jcpoa_treaty_bindingness__graduated_compliance_reading
 *   human_readable: JCPOA Graduated Compliance and Proportional Enforcement Regime
 *   domain: international_law/nuclear_nonproliferation/treaty_compliance
 *
 * SUMMARY:
 *   The JCPOA exchanged verified limits on Iran's nuclear program for
 *   sanctions relief, administered through a Joint Commission and IAEA
 *   verification. This story is the graduated_compliance_reading of the
 *   jcpoa_treaty_bindingness kernel: it reads the agreement as a scaled
 *   reciprocal commitment in which relief is withdrawn and restored in
 *   proportion to assessed compliance, and in which dispute resolution aims
 *   at de-escalation rather than formal legal closure. Structurally the
 *   arrangement coordinates assurance (Iran gets economic normalization, the
 *   P5+1 gets transparency) while extracting through sanctions pressure that
 *   falls hardest on Iranian civilians; active enforcement is what holds it
 *   together. The claim is tangled_rope; the metrics describe a calibration
 *   that operated between 2016 and 2018 and then degraded into performative
 *   Joint Commission maintenance as binary pressure returned. Following the
 *   epsilon-invariance principle, this file is one reading only: it does not
 *   hedge across its siblings, and the disagreement between readings is
 *   routed to omega variables and to cs_structure rather than folded into
 *   this constraint's metrics.
 *
 * KEY AGENTS:
 *   - p5_plus_one_states: Primary agenda setter and institutional beneficiary (institutional/mobile) - administers assessment and relief
 *   - iranian_government: Primary target-beneficiary (organized/constrained) - receives relief, bears enforcement
 *   - european_economic_operators: Beneficiary with constrained exit (organized/constrained) - trade access exposed to snapback
 *   - iranian_civilian_population: Primary payer (powerless/trapped) - bears sanctions incidence without a seat
 *   - iaea_secretariat: Analytical observer (institutional/analytical) - verification as the factual trigger for proportionality
 *   - united_states_government: Agenda setter and unilateral sanctions power (powerful/mobile) - withdrew in 2018
 *   - israeli_government: Excluded regional party (powerful/constrained) - opposed, not seated
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jcpoa_treaty_bindingness__graduated_compliance_reading, 0.66).
domain_priors:suppression_score(jcpoa_treaty_bindingness__graduated_compliance_reading, 0.78).
domain_priors:theater_ratio(jcpoa_treaty_bindingness__graduated_compliance_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__graduated_compliance_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__graduated_compliance_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__graduated_compliance_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__graduated_compliance_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(jcpoa_treaty_bindingness__graduated_compliance_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jcpoa_treaty_bindingness__graduated_compliance_reading, tangled_rope).
narrative_ontology:human_readable(jcpoa_treaty_bindingness__graduated_compliance_reading, "JCPOA Graduated Compliance and Proportional Enforcement Regime").
narrative_ontology:topic_domain(jcpoa_treaty_bindingness__graduated_compliance_reading, "international_law/nuclear_nonproliferation/treaty_compliance").

domain_priors:requires_active_enforcement(jcpoa_treaty_bindingness__graduated_compliance_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jcpoa_treaty_bindingness__graduated_compliance_reading, 'cb23b53b-5f29-45d4-9c99-2eeffcba6a26').
narrative_ontology:cs_kernel_codification('cb23b53b-5f29-45d4-9c99-2eeffcba6a26', fixed_text).
narrative_ontology:cs_authority_grounding('cb23b53b-5f29-45d4-9c99-2eeffcba6a26', practice).
narrative_ontology:cs_interpretation_layer_present('cb23b53b-5f29-45d4-9c99-2eeffcba6a26').
narrative_ontology:cs_reading_relation('cb23b53b-5f29-45d4-9c99-2eeffcba6a26', jcpoa_treaty_bindingness__binding_multilateral_reading, influences).
narrative_ontology:cs_reading_relation('cb23b53b-5f29-45d4-9c99-2eeffcba6a26', jcpoa_treaty_bindingness__transactional_provisional_reading, coexists_with).
narrative_ontology:cs_axiom('cb23b53b-5f29-45d4-9c99-2eeffcba6a26', foundational, proportional_remedy_requires_verified_violation).
narrative_ontology:cs_axiom_status(proportional_remedy_requires_verified_violation, holdable).
narrative_ontology:cs_axiom_grounding('cb23b53b-5f29-45d4-9c99-2eeffcba6a26', proportional_remedy_requires_verified_violation, instrumental).
narrative_ontology:cs_axiom('cb23b53b-5f29-45d4-9c99-2eeffcba6a26', secondary, deescalation_priority_over_legal_closure).
narrative_ontology:cs_axiom_status(deescalation_priority_over_legal_closure, holdable).
narrative_ontology:cs_axiom_grounding('cb23b53b-5f29-45d4-9c99-2eeffcba6a26', deescalation_priority_over_legal_closure, conventional).
narrative_ontology:cs_reference_frame('cb23b53b-5f29-45d4-9c99-2eeffcba6a26', calibrated_reciprocal_exchange_framework).
narrative_ontology:cs_drift_state('cb23b53b-5f29-45d4-9c99-2eeffcba6a26', post_withdrawal_maximum_pressure_era, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('cb23b53b-5f29-45d4-9c99-2eeffcba6a26', '').
narrative_ontology:cs_kernel_id(jcpoa_treaty_bindingness__graduated_compliance_reading, jcpoa_treaty_bindingness).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jcpoa_treaty_bindingness__graduated_compliance_reading, iranian_government).
narrative_ontology:constraint_beneficiary(jcpoa_treaty_bindingness__graduated_compliance_reading, european_economic_operators).
narrative_ontology:constraint_beneficiary(jcpoa_treaty_bindingness__graduated_compliance_reading, p5_plus_one_states).
narrative_ontology:constraint_victim(jcpoa_treaty_bindingness__graduated_compliance_reading, iranian_civilian_population).
narrative_ontology:constraint_vindicates(jcpoa_treaty_bindingness__graduated_compliance_reading, proportional_countermeasure_norm).
narrative_ontology:constraint_vindicates(jcpoa_treaty_bindingness__graduated_compliance_reading, continuous_verification_primacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Negotiated the arrangement and jointly administer it: they read IAEA findings, judge whether Iran is in compliance, and withdraw or restore relief accordingly while keeping the sanctions architecture available as leverage. Nonproliferation assurance is what they collect; diplomatic and enforcement costs are what they bear. Each member retains the practical option to leave the calibrated framework, as the United States did in 2018.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__graduated_compliance_reading, p5_plus_one_states, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(jcpoa_treaty_bindingness__graduated_compliance_reading, p5_plus_one_states, beneficiary).

% Accept verified limits on enrichment, stockpile, and centrifuge numbers in exchange for relief and access to frozen assets. It can move the compliance dial to draw a proportional response, and it disputes who measures proportionality and in what unit. Leaving means snapback and the loss of relief; staying preserves partial economic access but also preserves the verification intrusion.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__graduated_compliance_reading, iranian_government, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(jcpoa_treaty_bindingness__graduated_compliance_reading, iranian_government, agenda_setter).

% Gain trade and investment access during relief phases, but stay exposed to secondary sanctions and dollar-clearing dependencies if measures are reimposed. They favor partial engagement and calibrated enforcement because binary snapback destroys exactly the exposure they hold; their exit is constrained by correspondent banking rather than by formal prohibition.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__graduated_compliance_reading, european_economic_operators, beneficiary,
    organized, biographical, constrained, continental).

% Bears the sanctions incidence through inflation, currency depreciation, and shortages of medicines and inputs during enforcement phases, while relief benefits are uneven and often routed through state-connected actors. They have no seat in the assessment that decides whether pressure rises or falls, and they cannot leave the jurisdiction; their welfare is the stake over which proportionality is nominally measured.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__graduated_compliance_reading, iranian_civilian_population, payer,
    powerless, biographical, trapped, national).

% Performs verification and reports enrichment levels, centrifuge counts, and access conditions. In this reading its technical findings are the factual trigger for proportional response rather than a legal verdict; it grants no relief and imposes no sanction, but every party cites its reports.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__graduated_compliance_reading, iaea_secretariat, observer,
    institutional, generational, analytical, global).

% Holds the dominant financial sanctions architecture and retains snapback capacity. In 2018 it left the calibrated framework and reimposed measures, treating the arrangement as provisional; its leverage sets the practical ceiling on relief regardless of IAEA findings, and its own performance of relief obligations is not assessed by any body with power over it.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__graduated_compliance_reading, united_states_government, agenda_setter,
    powerful, generational, mobile, global).

% Is directly affected by Iranian enrichment but holds no seat in the Joint Commission or the assessment process. It argues that proportional response legitimizes incremental enrichment and that relief resources regional proxies, and it lobbies the P5+1 legislatures for maximal enforcement. It cannot exit the region, and its objections enter through allies rather than through the table.
narrative_ontology:constraint_stakeholder(jcpoa_treaty_bindingness__graduated_compliance_reading, israeli_government, excluded,
    powerful, generational, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jcpoa_treaty_bindingness__graduated_compliance_reading, p5_plus_one_states).
narrative_ontology:fixing_cost_class(jcpoa_treaty_bindingness__graduated_compliance_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a bilateral assurance problem: Iran cannot credibly demonstrate the absence of a weapons program except through verified restrictions, and the P5+1 cannot deliver economic normalization except in exchange for those restrictions. Graduated assessment lets both sides adjust step by step instead of collapsing into binary war-or-sanctions outcomes.
% TRANSFER_FUNCTION: Moves nuclear restrictions, inspection access, and transparency from Iran to the P5+1, and moves sanctions relief, frozen assets, and trade access from the P5+1 to Iran. When proportionality is judged violated, the flow reverses: economic pressure and enforcement costs are transferred back onto Iran and, disproportionately, onto its civilian population.
% ABSENT_VOICES: The Iranian civilian population, which bears the sanctions burden but has no seat in the compliance assessment; the Israeli government and other regional states, which are affected but not parties; and Iranian political factions excluded from the negotiations. Their objections enter through non-party channels rather than through the Joint Commission.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished overnight, IAEA access would lapse, enrichment would proceed with less monitoring, the sanctions architecture would either collapse into free trade or escalate into blockade or military confrontation, and oil markets and regional security calculations would reprice. The verification-and-relief exchange organizes the behavior of every seat in the story.
% FOUNDING_PROBLEM: Prevent Iran from acquiring nuclear weapons while offering a path out of the sanctions-war binary: verified limitations in exchange for phased economic normalization.
% FOUNDING_PROBLEM_CORROBORATION: No party outside the beneficiary set attests that the graduated mechanism is still live. IAEA safeguards reports attest that Iranian enrichment and stockpiles advanced well beyond the JCPOA's limits after 2018; the Iranian government attests that US withdrawal and reimposed sanctions destroyed the reciprocal basis; P5+1 foreign ministries and independent nonproliferation analysts dispute whether the founding problem is being managed, delayed, or abandoned. Each party corroborates its own reading of the same record.
narrative_ontology:disappearance_verdict(jcpoa_treaty_bindingness__graduated_compliance_reading, world_rearranges).
narrative_ontology:founding_problem_status(jcpoa_treaty_bindingness__graduated_compliance_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jcpoa_treaty_bindingness__graduated_compliance_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jcpoa_treaty_bindingness__graduated_compliance_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jcpoa_treaty_bindingness__graduated_compliance_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jcpoa_treaty_bindingness__graduated_compliance_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jcpoa_treaty_bindingness__graduated_compliance_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jcpoa_treaty_bindingness__graduated_compliance_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.66: relief phases genuinely transfer resources (frozen assets, oil exports, trade), which keeps the constraint from being pure extraction, but enforcement phases re-take more than they give, and the 2016 trough (0.42) versus the 2020 peak (0.78) is the measured arc of calibration collapsing into maximum pressure. Suppression is higher (0.78) because the financial architecture, secondary sanctions, and snapback capacity do not depend on Iranian consent; the 2016 dip to 0.45 is the only period in which the coercive machinery was partially dismantled. Theater ratio rises from 0.18 to 0.45 as the Joint Commission continued to convene and compliance language continued to be drafted while no proportional relief or withdrawal actually governed; the remaining IAEA safeguards work is the functional residue that keeps the ratio from approaching 1. Accessibility collapse (0.5) and resistance (0.62) are authored honestly: military, bilateral, and regime-change alternatives to the arrangement remain available but costly, and the arrangement meets active resistance from both the United States and Iran at different times. All three temporal series share one time grid (2015, 2016, 2018, 2019, 2020, 2021, 2023, 2025) so no metric is sampled at a point where another is missing. Claim and metrics are independent authored facts: the claim reflects the structure of a calibrated exchange, the metrics reflect how it actually operated. On the receipt surface: the enforcement leverage and the assurance benefit accrue to the P5+1 seat (relief accrues to the Iranian government only conditionally), and fixing cost is prohibitive because restoring calibrated implementation would require renegotiation under hardened domestic constraints on all sides while abandoning it risks unmonitored breakout or war.
 *
 * PERSPECTIVAL GAP:
 *   The same mechanism reads differently by seat: from the P5+1 position, calibrated assessment is what keeps a verifiable deal alive without war; from the Iranian government position, calibration was unilaterally converted into binary pressure in 2018, so the graduated reading describes a promise rather than an operation; from the European operator position, the arrangement is a market access window with catastrophic tail risk; from the Iranian civilian position, the proportionality debate is conducted over their welfare by parties none of whom they elected. The engine computes per-seat classifications from these structural positions; this prose does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The P5+1 are declared beneficiaries because nonproliferation assurance accrues to them, but they also administer the arrangement, so their seat is agenda_setter with beneficiary as secondary role; with mobile exit their directionality sits near the beneficiary end. The Iranian government receives relief when assessed compliant and is constrained by snapback and frozen assets, so its directionality is nearer the middle than a pure beneficiary's. European operators are beneficiaries with constrained exit: they gain trade access but can be cut off by secondary sanctions, so they sit between beneficiary and target. The Iranian civilian population is powerless, trapped, and bears the sanctions burden with no seat at the assessment table, which puts it at the full-target end. The IAEA is analytical; the Israeli government is excluded and neither collects nor pays, though it is affected.
 *
 * MANDATROPHY ANALYSIS:
 *   The calibrated mechanism has substantially atrophied since 2018: the Joint Commission still meets, the JCPOA is still cited as the reference framework, but no proportional assessment has governed relief since the United States reimposed sanctions wholesale. The reading prevents mislabeling in both directions: it does not call the remaining verification regime pure coordination (the coercion is real and relief is not delivered), and it does not call it pure extraction (the assurance exchange and IAEA access are real functions that would vanish with the arrangement). The rising theater series is the signature of the atrophy; whether the residual is inertia rather than function is left to the engine.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the graduated_compliance_reading and its siblings actually located structurally?',
    'Compare the three readings'' constraints: if they differ only in the justification attached to the same relief-withdrawal trigger, they are one constraint with different narratives; if they differ in the conditions under which withdrawal is authorized (consensus, proportionality assessment, unilateral determination), they are structurally distinct.',
    'If the readings share the same structural trigger, the kernel decomposition is over-specified and the readings should collapse; if they differ in the authorization condition, each remains a separate constraint with its own epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the disagreement between this reading and its siblings.').

omega_variable(
    proportionality_metric_ambiguity,
    'What unit measures proportionality between Iranian enrichment growth and sanctions relief withdrawal?',
    'An agreed technical schedule mapping enrichment level, centrifuge count, and stockpile to relief tranches; the JCPOA annexes approximated this but left discretion to the assessing parties.',
    'If no measurable proportionality exists, the graduated reading degenerates into either the binding reading (formal consensus) or the transactional reading (unilateral determination); if it exists, the reading is structurally distinct.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(proportionality_metric_ambiguity, empirical, 'Whether proportional response can be measured or is discretionary.').

omega_variable(
    civilian_incidence_of_sanctions,
    'Does the enforcement pressure fall on the Iranian government''s decision-makers or on the civilian population that is named as the protected interest?',
    'Disaggregated data on sanctions incidence: currency, medicine, and household consumption versus state revenue and elite rents.',
    'If incidence falls mainly on civilians, the reading''s claimed calibrated pressure is extraction against a powerless seat, raising effective extraction and shifting classification toward snare; if it falls on the government, the calibration story holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(civilian_incidence_of_sanctions, empirical, 'Incidence of sanctions between government and civilians.').

omega_variable(
    graduation_coordination_vs_cover,
    'Is graduated enforcement a genuine coordination improvement over binary sanctions, or a cover story for economic actors seeking partial engagement?',
    'Compare compliance trajectories under calibrated versus binary regimes; if calibration delays breakout more than binary pressure at equal civilian cost, it is coordination; if it mainly sustains trade flows, it is cover.',
    'If cover, the coordination component is thinner than claimed and the extraction accrues to European operators and Iranian state-connected actors rather than to nonproliferation assurance.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(graduation_coordination_vs_cover, conceptual, 'Whether graduated enforcement coordinates or covers partial engagement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jcpoa_treaty_bindingness__graduated_compliance_reading, 2015, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jcpo_tr_t2015, jcpoa_treaty_bindingness__graduated_compliance_reading, theater_ratio, 2015, 0.2).
narrative_ontology:measurement(jcpo_tr_t2016, jcpoa_treaty_bindingness__graduated_compliance_reading, theater_ratio, 2016, 0.18).
narrative_ontology:measurement(jcpo_tr_t2018, jcpoa_treaty_bindingness__graduated_compliance_reading, theater_ratio, 2018, 0.28).
narrative_ontology:measurement(jcpo_tr_t2019, jcpoa_treaty_bindingness__graduated_compliance_reading, theater_ratio, 2019, 0.32).
narrative_ontology:measurement(jcpo_tr_t2020, jcpoa_treaty_bindingness__graduated_compliance_reading, theater_ratio, 2020, 0.35).
narrative_ontology:measurement(jcpo_tr_t2021, jcpoa_treaty_bindingness__graduated_compliance_reading, theater_ratio, 2021, 0.38).
narrative_ontology:measurement(jcpo_tr_t2023, jcpoa_treaty_bindingness__graduated_compliance_reading, theater_ratio, 2023, 0.42).
narrative_ontology:measurement(jcpo_tr_t2025, jcpoa_treaty_bindingness__graduated_compliance_reading, theater_ratio, 2025, 0.45).

% Extraction over time
narrative_ontology:measurement(jcpo_be_t2015, jcpoa_treaty_bindingness__graduated_compliance_reading, base_extractiveness, 2015, 0.55).
narrative_ontology:measurement(jcpo_be_t2016, jcpoa_treaty_bindingness__graduated_compliance_reading, base_extractiveness, 2016, 0.42).
narrative_ontology:measurement(jcpo_be_t2018, jcpoa_treaty_bindingness__graduated_compliance_reading, base_extractiveness, 2018, 0.63).
narrative_ontology:measurement(jcpo_be_t2019, jcpoa_treaty_bindingness__graduated_compliance_reading, base_extractiveness, 2019, 0.7).
narrative_ontology:measurement(jcpo_be_t2020, jcpoa_treaty_bindingness__graduated_compliance_reading, base_extractiveness, 2020, 0.78).
narrative_ontology:measurement(jcpo_be_t2021, jcpoa_treaty_bindingness__graduated_compliance_reading, base_extractiveness, 2021, 0.74).
narrative_ontology:measurement(jcpo_be_t2023, jcpoa_treaty_bindingness__graduated_compliance_reading, base_extractiveness, 2023, 0.7).
narrative_ontology:measurement(jcpo_be_t2025, jcpoa_treaty_bindingness__graduated_compliance_reading, base_extractiveness, 2025, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(jcpo_su_t2015, jcpoa_treaty_bindingness__graduated_compliance_reading, suppression_requirement, 2015, 0.6).
narrative_ontology:measurement(jcpo_su_t2016, jcpoa_treaty_bindingness__graduated_compliance_reading, suppression_requirement, 2016, 0.45).
narrative_ontology:measurement(jcpo_su_t2018, jcpoa_treaty_bindingness__graduated_compliance_reading, suppression_requirement, 2018, 0.68).
narrative_ontology:measurement(jcpo_su_t2019, jcpoa_treaty_bindingness__graduated_compliance_reading, suppression_requirement, 2019, 0.74).
narrative_ontology:measurement(jcpo_su_t2020, jcpoa_treaty_bindingness__graduated_compliance_reading, suppression_requirement, 2020, 0.85).
narrative_ontology:measurement(jcpo_su_t2021, jcpoa_treaty_bindingness__graduated_compliance_reading, suppression_requirement, 2021, 0.8).
narrative_ontology:measurement(jcpo_su_t2023, jcpoa_treaty_bindingness__graduated_compliance_reading, suppression_requirement, 2023, 0.76).
narrative_ontology:measurement(jcpo_su_t2025, jcpoa_treaty_bindingness__graduated_compliance_reading, suppression_requirement, 2025, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jcpoa_treaty_bindingness__graduated_compliance_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(jcpoa_treaty_bindingness__graduated_compliance_reading, jcpoa_treaty_bindingness__binding_multilateral_reading).
narrative_ontology:affects_constraint(jcpoa_treaty_bindingness__graduated_compliance_reading, jcpoa_treaty_bindingness__transactional_provisional_reading).

% DUAL FORMULATION NOTE:
% The jcpoa_treaty_bindingness kernel decomposes into three readings that share a referent (the JCPOA text and its implementation record) but differ in what authorizes relief withdrawal: consensus-bound multilateral modification (binding_multilateral_reading), proportional response to verified noncompliance (this reading), and unilateral determination of bad faith (transactional_provisional_reading). The readings coexist as live positions held by different parties; none is the same constraint measured under a different observable, so each carries its own epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
