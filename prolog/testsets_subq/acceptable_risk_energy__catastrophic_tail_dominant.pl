% ============================================================================
% CONSTRAINT STORY: acceptable_risk_energy__catastrophic_tail_dominant
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_acceptable_risk_energy__catastrophic_tail_dominant, []).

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
 *   constraint_id: acceptable_risk_energy__catastrophic_tail_dominant
 *   human_readable: Acceptable-Risk Standard for Energy Pathways (Catastrophic-Tail-Dominant Reading)
 *   domain: risk_assessment/energy_policy/decision_theory
 *
 * SUMMARY:
 *   The acceptable-risk standard for energy decides which technologies may be
 *   built, under what burdens, and who absorbs the residual. In this reading
 *   the standard is lexicographic: a low-probability outcome with unbounded,
 *   irreversible loss outranks any quantity of expected aggregate harm.
 *   Nuclear accidents enter the victim set with effectively infinite weight;
 *   the continuous mortality of combustion is booked as distributed and
 *   reversible and enters near zero. This is not a regulator's fiction. It is
 *   the operative logic of threshold-free dose assumptions, defense in depth,
 *   emergency planning zones, and liability caps that only make sense if the
 *   worst case exceeds any private balance sheet. It is also an arrangement
 *   with a distribution: the stringency concentrated on one pathway is
 *   stringency withheld from another, and the withheld stringency is
 *   collected by incumbents whose harm is diffuse enough to be called
 *   reversible. The same criterion that guards against a contained
 *   catastrophe declines to notice an uncontained one that arrives as a
 *   gradient.
 *
 * KEY AGENTS:
 *   - energy_safety_regulators: agenda setter (institutional/constrained) â define which failure modes carry weight
 *   - fossil_generation_incumbents: primary beneficiary (institutional/mobile) â collect the withheld stringency
 *   - catastrophic_risk_insurers_and_reinsurers: beneficiary (institutional/mobile) â supply the actuarial authority for the tail frame
 *   - nuclear_operators: primary payer (organized/constrained) â bear concentrated tail-weighted compliance
 *   - communities_near_fossil_plants: payer (powerless/trapped) â carry the harm the standard discounts as reversible
 *   - nuclear_accident_survivors_and_evacuees: payer (powerless/trapped) â the empirical referent of the infinite weight
 *   - future_generations_climate_exposed: payer and excluded (powerless/trapped) â inherit the discounted residual
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(acceptable_risk_energy__catastrophic_tail_dominant, 0.68).
domain_priors:suppression_score(acceptable_risk_energy__catastrophic_tail_dominant, 0.82).
domain_priors:theater_ratio(acceptable_risk_energy__catastrophic_tail_dominant, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(acceptable_risk_energy__catastrophic_tail_dominant, extractiveness, 0.68).
narrative_ontology:constraint_metric(acceptable_risk_energy__catastrophic_tail_dominant, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(acceptable_risk_energy__catastrophic_tail_dominant, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(acceptable_risk_energy__catastrophic_tail_dominant, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(acceptable_risk_energy__catastrophic_tail_dominant, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(acceptable_risk_energy__catastrophic_tail_dominant, tangled_rope).
narrative_ontology:human_readable(acceptable_risk_energy__catastrophic_tail_dominant, "Acceptable-Risk Standard for Energy Pathways (Catastrophic-Tail-Dominant Reading)").
narrative_ontology:topic_domain(acceptable_risk_energy__catastrophic_tail_dominant, "risk_assessment/energy_policy/decision_theory").

domain_priors:requires_active_enforcement(acceptable_risk_energy__catastrophic_tail_dominant).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(acceptable_risk_energy__catastrophic_tail_dominant, '6b0431f9-f4c6-40ec-b5bc-b740800f8dce').
narrative_ontology:cs_kernel_codification('6b0431f9-f4c6-40ec-b5bc-b740800f8dce', formalized).
narrative_ontology:cs_authority_grounding('6b0431f9-f4c6-40ec-b5bc-b740800f8dce', expertise).
narrative_ontology:cs_interpretation_layer_present('6b0431f9-f4c6-40ec-b5bc-b740800f8dce').
narrative_ontology:cs_reading_relation('6b0431f9-f4c6-40ec-b5bc-b740800f8dce', acceptable_risk_energy__expected_value_dominant, forecloses).
narrative_ontology:cs_reading_relation('6b0431f9-f4c6-40ec-b5bc-b740800f8dce', acceptable_risk_energy__option_value_preserving, influences).
narrative_ontology:cs_axiom('6b0431f9-f4c6-40ec-b5bc-b740800f8dce', foundational, catastrophic_irreversibility_overrides_expected_aggregate).
narrative_ontology:cs_axiom_status(catastrophic_irreversibility_overrides_expected_aggregate, holdable).
narrative_ontology:cs_axiom_grounding('6b0431f9-f4c6-40ec-b5bc-b740800f8dce', catastrophic_irreversibility_overrides_expected_aggregate, deontological).
narrative_ontology:cs_axiom('6b0431f9-f4c6-40ec-b5bc-b740800f8dce', foundational, distributed_reversible_harm_is_not_tail_equivalent).
narrative_ontology:cs_axiom_status(distributed_reversible_harm_is_not_tail_equivalent, holdable).
narrative_ontology:cs_axiom_grounding('6b0431f9-f4c6-40ec-b5bc-b740800f8dce', distributed_reversible_harm_is_not_tail_equivalent, empirically_contingent).
narrative_ontology:cs_reference_frame('6b0431f9-f4c6-40ec-b5bc-b740800f8dce', catastrophic_irreversibility_priority).
narrative_ontology:cs_drift_state('6b0431f9-f4c6-40ec-b5bc-b740800f8dce', contemporary_quantitative_risk_intensification, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('6b0431f9-f4c6-40ec-b5bc-b740800f8dce', '').
narrative_ontology:cs_kernel_id(acceptable_risk_energy__catastrophic_tail_dominant, acceptable_risk_energy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(acceptable_risk_energy__catastrophic_tail_dominant, fossil_generation_incumbents).
narrative_ontology:constraint_beneficiary(acceptable_risk_energy__catastrophic_tail_dominant, catastrophic_risk_insurers_and_reinsurers).
narrative_ontology:constraint_victim(acceptable_risk_energy__catastrophic_tail_dominant, nuclear_operators).
narrative_ontology:constraint_victim(acceptable_risk_energy__catastrophic_tail_dominant, communities_near_fossil_plants).
narrative_ontology:constraint_victim(acceptable_risk_energy__catastrophic_tail_dominant, nuclear_accident_survivors_and_evacuees).
narrative_ontology:constraint_victim(acceptable_risk_energy__catastrophic_tail_dominant, future_generations_climate_exposed).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the acceptable-risk standard: they set dose limits, emergency planning zones, probabilistic risk targets, and the de minimis cutoffs below which a hazard stops being counted. They decide which failure modes are 'credible' and which are 'beyond design basis', which is the decision that assigns weight. Their authority rests on scientific expertise and on public confidence that catastrophic loss will not be permitted; they cannot exit the standard they administer, and their legitimacy is spent whenever a tail event lands.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__catastrophic_tail_dominant, energy_safety_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Operate combustion generation whose mortality is continuous, dispersed across populations and decades, and therefore booked by the standard as distributed and reversible. They face emission limits and air-quality rules, but no comparable tail-weighted siting veto, no defense-in-depth burden, and no equivalent of the accident-liability apparatus. They collect the stringency that is not applied to them: shares, dispatch priority, and the deferral of an externality borne by people who live downwind.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__catastrophic_tail_dominant, fossil_generation_incumbents, beneficiary,
    institutional, generational, mobile, global).

% Supply the actuarial authority behind the tail frame: they price improbable unbounded-loss events, and their capacity limits are the practical reason governments cap nuclear liability and stand behind the residual. The tail-dominant standard is the epistemic environment in which their product is indispensable. They can withdraw from a market or repudiate a risk class, which is an exit no other seat holds.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__catastrophic_tail_dominant, catastrophic_risk_insurers_and_reinsurers, beneficiary,
    institutional, generational, mobile, global).

% Bear the concentrated stringency: licensing review, redundant safety trains, hardened containment, insurance and indemnity obligations, periodic re-analysis against updated tail estimates, and the political risk that any incident anywhere suspends their pathway. They pay for protection against a tail whose probability the standard itself refuses to treat as small enough to de minimis. Leaving the pathway means writing off decades of capital; staying means absorbing each ratchet.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__catastrophic_tail_dominant, nuclear_operators, payer,
    organized, generational, constrained, national).

% Live with the emissions the standard classifies as distributed and reversible: asthma, cardiopulmonary disease, shortened lives spread thin enough that no single visible event names them. Because their harm arrives as a statistical gradient rather than an identifiable accident, it never enters the victim set with weight, and no emergency planning zone protects them. Moving away costs them their homes, work, and community, so exit exists on paper only.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__catastrophic_tail_dominant, communities_near_fossil_plants, payer,
    powerless, biographical, trapped, local).

% Are the empirical referent of the infinite weight: displaced residents, thyroid and other exposed cohorts, farmers with contaminated land, children of the exclusion zone. The standard defends them with maximum stringency before an event and then, after one, distributes compensation through capped liability and state programs that they have little power to contest. They hold the strongest moral claim on the arrangement and the weakest negotiating position inside it.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__catastrophic_tail_dominant, nuclear_accident_survivors_and_evacuees, payer,
    powerless, generational, trapped, local).

% Will inherit the cumulative emissions that the reversibility discount permits, and cannot appear at any hearing, file any comment, or hold any liability claim. The standard that assigns near-infinite weight to a contained tail assigns near-zero weight to a slower, larger, less photogenic one. They bear the cost of the asymmetry and have no mechanism inside the arrangement to object to it.
narrative_ontology:constraint_stakeholder(acceptable_risk_energy__catastrophic_tail_dominant, future_generations_climate_exposed, payer,
    powerless, generational, trapped, global).
narrative_ontology:stakeholder_secondary_role(acceptable_risk_energy__catastrophic_tail_dominant, future_generations_climate_exposed, excluded).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(acceptable_risk_energy__catastrophic_tail_dominant, fossil_generation_incumbents).
narrative_ontology:fixing_cost_class(acceptable_risk_energy__catastrophic_tail_dominant, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Makes decisions about technologies capable of unbounded loss comparable and reviewable: it pools catastrophic risk behind a public standard, sets siting and emergency-planning requirements that no single community or firm could negotiate on its own, and gives insurers and regulators a shared language for the probability and consequence of rare events.
% TRANSFER_FUNCTION: Moves the burden of proof, and with it capital and market share, from the continuously lethal pathway to the improbably lethal one: compliance cost and indemnity are extracted from nuclear operators and, through tariffs, from ratepayers, deferred liability is absorbed by the state through liability caps, the saved stringency accrues to fossil incumbents, and the residual climate harm is passed to future generations.
% ABSENT_VOICES: Future generations, who bear the discounted harm and have no standing; residents of downwind communities, who have standing but no weight because their harm never arrives as an event; and the evacuated, whose testimony about the tail arrives only after the tail has landed, when the standard has already been rewritten or reaffirmed by people who were not there.
% DISAPPEARANCE_RATIONALE: If the tail-weighted criterion vanished overnight, nuclear liability caps and the state indemnity behind them would lose their rationale, emergency planning zones would shrink to ordinary industrial safety distances, siting would shift toward aggregate expected-harm comparison, insurers would reprice catastrophic risk on both pathways, fossil generation would face a mortality-per-TWh standard it currently escapes, and the capital stock of low-carbon generation would change direction within a decade. The arrangement is not a fact about physics wearing a standard's clothes; it allocates who bears which risk.
% FOUNDING_PROBLEM: How can a regulatory system adjudicate technologies whose worst outcome exceeds any private balance sheet and whose failure is irreversible across generations, when the same system must also compare them to technologies that kill continuously but invisibly?
% FOUNDING_PROBLEM_CORROBORATION: Insurers, regulators, and accident survivors attest the tail problem is live and was never solved, only bounded. Energy economists, public-health researchers working from air-quality mortality estimates, and climate scientists testify from outside the benefiting parties that for one pathway the problem is over-solved by orders of magnitude while for the other it is not addressed at all, and that the standard's own reversibility premise does not survive contact with the epidemiology. Fossil incumbents attest the opposite: that their harm is incremental and their alternative is a tail. No party outside the beneficiary set attests that the current allocation is the correct one.
narrative_ontology:disappearance_verdict(acceptable_risk_energy__catastrophic_tail_dominant, world_rearranges).
narrative_ontology:founding_problem_status(acceptable_risk_energy__catastrophic_tail_dominant, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(acceptable_risk_energy__catastrophic_tail_dominant, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(acceptable_risk_energy__catastrophic_tail_dominant, 'none', 1).
narrative_ontology:epsilon_provenance(acceptable_risk_energy__catastrophic_tail_dominant, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(acceptable_risk_energy__catastrophic_tail_dominant_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(acceptable_risk_energy__catastrophic_tail_dominant, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(acceptable_risk_energy__catastrophic_tail_dominant_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.68 because the arrangement moves real cost and real risk between parties, not because it is fraudulent: the coordination component (catastrophic risk pooling, siting comparability) is genuine, which is why the claim is tangled_rope rather than snare. Suppression is higher, 0.82, because persistence depends on actively holding one pathway to a standard the other never meets, backed by licensing, indemnity, and emergency planning machinery. Theater is 0.42: probabilistic risk assessment, ALARA documentation, and docket procedure do real work, but a substantial share of activity reproduces a conclusion already fixed by the weighting choice, and the de minimis cutoff is where the performance becomes load-bearing. Accessibility collapse 0.62 and resistance 0.58 describe a standard that is contestable but expensive to contest, met with real pushback from both operators and downwind communities. The measurement series share one six-point grid across all three metrics; suppression_requirement is tracked because the interval's story is enforcement hardening (post-accident ratcheting, tighter tail estimates, expanded indemnity), not a static picture.
 *
 * PERSPECTIVAL GAP:
 *   From the regulator's seat the arrangement is a hard-won public protection against an unbounded harm, and every ratchet is a lesson paid for. From the nuclear operator's seat it is an open-ended liability with a moving target, where the standard that claims to price the tail keeps declining to price the alternative. From the downwind community's seat the same standard is nearly silent: their harm never qualifies as an event, so no zone, no cap, and no indemnity exists for them. From the insurer's seat it is the market in which their expertise is indispensable. The engine computes these divergent seat classifications from power and exit; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Fossil incumbents and catastrophic-risk insurers are beneficiaries: the first collects the differential stringency, the second collects the epistemic authority and premium flow the tail frame creates, and both hold mobile exit, which pulls them toward the beneficiary end. Nuclear operators, downwind communities, accident survivors, and future generations are targets: each is declared in the victim set, and their exit options (constrained for operators, trapped for the other three) hold them near the full-target end rather than damping the extraction. Regulators are neither declared beneficiary nor victim; their constrained exit means they cannot leave the standard, and their own legitimacy is bound up with it, which the directionality derivation cannot fully express â noted in the omega below rather than forced into a per-power-atom override that would misfire across every institutional seat in the story.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification discipline matters here because the arrangement invites two opposite mislabels. Read as pure coordination (rope), it hides the transfer: the tail frame is not neutral between technologies, and the reversibility criterion is the mechanism of the transfer, not a technical detail. Read as pure extraction (snare), it hides the function: catastrophic risk really is unbounded, liability really does exceed private capacity, and abolishing the standard would not produce a world without victims but a different distribution of them. Tangled rope names both: a genuine collective-action solution that is simultaneously the instrument of an asymmetric allocation. The piton mislabel is the one to watch over time: if the tail-aversion atrophies into procedural theater while the differential stringency remains, the theater_ratio series is the signal, and the 0.42 end value is authored honestly rather than tuned to either side of that threshold.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    tail_weight_commensurability,
    'Is ''infinite weight on catastrophic tails'' operationally coherent, or does any implemented standard covertly convert the tail into a finite number (a de minimis cutoff, a frequency-consequence curve, a quantitative safety goal) and thereby reintroduce expected-value comparison at the boundary?',
    'Examine how de minimis cutoffs and probabilistic safety targets are actually set in licensing practice: if the cutoff is chosen by cost-benefit reasoning, the reading is expected-value-dominant in disguise below the cutoff; if it is chosen by a fixed irreversibility criterion, it is genuinely lexicographic.',
    'If the tail weight is finite in practice, the measured extractiveness attributed to tail-aversion is partly attributable to ordinary regulatory rent-seeking, and the asymmetry between pathways is a choice rather than a consequence of the criterion.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(tail_weight_commensurability, conceptual, 'Whether infinite tail weight survives implementation or collapses into a finite cutoff.').

omega_variable(
    reversibility_of_distributed_mortality,
    'Is combustion mortality actually distributed and reversible in the sense the discount requires, or is ''reversible'' a bookkeeping label applied to harm that is individually irreversible (death) while being statistically diffuse?',
    'Compare disability-adjusted life-year losses per unit generation across pathways, and test whether the reversibility claim rests on the harm being avoidable in future rather than on any property of the harm already suffered.',
    'If the reversibility premise fails, the standard''s own criterion would require the fossil pathway to enter the victim set with weight, and the differential stringency would lose its internal justification, moving the classification toward snare.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(reversibility_of_distributed_mortality, empirical, 'Whether the reversibility discount tracks a real property of the harm.').

omega_variable(
    regulator_seat_capture_extent,
    'Does the regulator seat administer the standard as a public trustee, or is it captured by the tail frame''s institutional beneficiaries to a degree the beneficiary/victim declaration cannot express?',
    'Track personnel flows, comment-docket participation, and the distribution of stringency across pathways over the interval; a capture gradient would show as tightening on one pathway during the same period that the other pathway''s requirements were relaxed or waived.',
    'Partial capture would move the regulator''s directionality upward from a trustee position toward the target end, and would raise the authored extractiveness without changing the claimed type.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(regulator_seat_capture_extent, empirical, 'Whether the administering seat is trustee or captured.').

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its siblings located structurally?',
    'Compare the three readings'' victim sets and metrics: the tail-dominant reading places nuclear accidents in the victim set with unbounded weight and discounts fossil mortality; the expected-value reading places both pathways in one aggregate victim set on a common metric; the option-value reading treats the victim set as dependent on which pathways are preserved. The structural element the readings differ on is the weighting function over outcome classes, not the set of technologies.',
    'If the disagreement is confined to the weighting function, the readings can coexist in one regulatory practice with different domains (as they currently do); if it extends to the victim set itself, they are incompatible frameworks rather than coexisting positions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel disagreement for the committer frame.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(acceptable_risk_energy__catastrophic_tail_dominant, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(acce_tr_t0, acceptable_risk_energy__catastrophic_tail_dominant, theater_ratio, 0, 0.22).
narrative_ontology:measurement(acce_tr_t6, acceptable_risk_energy__catastrophic_tail_dominant, theater_ratio, 6, 0.26).
narrative_ontology:measurement(acce_tr_t12, acceptable_risk_energy__catastrophic_tail_dominant, theater_ratio, 12, 0.31).
narrative_ontology:measurement(acce_tr_t18, acceptable_risk_energy__catastrophic_tail_dominant, theater_ratio, 18, 0.35).
narrative_ontology:measurement(acce_tr_t24, acceptable_risk_energy__catastrophic_tail_dominant, theater_ratio, 24, 0.39).
narrative_ontology:measurement(acce_tr_t30, acceptable_risk_energy__catastrophic_tail_dominant, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(acce_be_t0, acceptable_risk_energy__catastrophic_tail_dominant, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(acce_be_t6, acceptable_risk_energy__catastrophic_tail_dominant, base_extractiveness, 6, 0.55).
narrative_ontology:measurement(acce_be_t12, acceptable_risk_energy__catastrophic_tail_dominant, base_extractiveness, 12, 0.6).
narrative_ontology:measurement(acce_be_t18, acceptable_risk_energy__catastrophic_tail_dominant, base_extractiveness, 18, 0.64).
narrative_ontology:measurement(acce_be_t24, acceptable_risk_energy__catastrophic_tail_dominant, base_extractiveness, 24, 0.67).
narrative_ontology:measurement(acce_be_t30, acceptable_risk_energy__catastrophic_tail_dominant, base_extractiveness, 30, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(acce_su_t0, acceptable_risk_energy__catastrophic_tail_dominant, suppression_requirement, 0, 0.58).
narrative_ontology:measurement(acce_su_t6, acceptable_risk_energy__catastrophic_tail_dominant, suppression_requirement, 6, 0.66).
narrative_ontology:measurement(acce_su_t12, acceptable_risk_energy__catastrophic_tail_dominant, suppression_requirement, 12, 0.72).
narrative_ontology:measurement(acce_su_t18, acceptable_risk_energy__catastrophic_tail_dominant, suppression_requirement, 18, 0.77).
narrative_ontology:measurement(acce_su_t24, acceptable_risk_energy__catastrophic_tail_dominant, suppression_requirement, 24, 0.8).
narrative_ontology:measurement(acce_su_t30, acceptable_risk_energy__catastrophic_tail_dominant, suppression_requirement, 30, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(acceptable_risk_energy__catastrophic_tail_dominant, enforcement_mechanism).
narrative_ontology:affects_constraint(acceptable_risk_energy__catastrophic_tail_dominant, acceptable_risk_energy__expected_value_dominant).
narrative_ontology:affects_constraint(acceptable_risk_energy__catastrophic_tail_dominant, acceptable_risk_energy__option_value_preserving).

% DUAL FORMULATION NOTE:
% Constraint family for the acceptable_risk_energy kernel: three readings of one commitment, linked here. This reading is the upstream tail-weighted one in legitimacy terms: it is cited by both siblings as the position they must answer, and it structurally suppresses the nuclear pathway whose preservation the option_value_preserving reading is built around. The readings share the referent (the standing arrangement for comparing energy risk) and differ in the weighting structure, so each carries its own extractiveness rather than averaging across the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
