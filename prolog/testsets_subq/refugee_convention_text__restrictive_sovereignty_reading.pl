% ============================================================================
% CONSTRAINT STORY: refugee_convention_text__restrictive_sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_refugee_convention_text__restrictive_sovereignty_reading, []).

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
 *   constraint_id: refugee_convention_text__restrictive_sovereignty_reading
 *   human_readable: Restrictive Sovereignty Reading of the Refugee Convention Text
 *   domain: international_law/migration_governance/human_rights
 *
 * SUMMARY:
 *   This story is the restrictive-sovereignty reading of the 1951 Refugee
 *   Convention text, authored as one clean Îµ-invariant constraint: the
 *   Convention is a minimum floor, and within it states retain maximum
 *   discretion over admission, status determination, detention, and offshore
 *   processing. Under this reading 'well-founded fear' must be proved
 *   individually; 'membership of a particular social group' is confined to
 *   groups defined by immutable characteristics and requires state awareness;
 *   admissibility screening is strict; and generalized violence or
 *   persecution by non-state actors does not qualify without a Convention
 *   ground and individualized targeting. The arrangement coordinates states
 *   on a shared definition of obligations while placing the costs of proof,
 *   delay, detention, and processing on claimants and directing processing
 *   revenue to contractors. It is one reading of the refugee_convention_text
 *   kernel; the interpretive contest lives in the omegas and kernel_context,
 *   not in the metrics.
 *
 * KEY AGENTS:
 *   - state_parties_executive: Primary agenda-setter and beneficiary (institutional/constrained) â administers admission, detention, and offshore processing and retains interpretive discretion.
 *   - offshore_processing_operators: Secondary beneficiary (organized/mobile) â collects processing and detention contracts funded by the migration budget.
 *   - asylum_applicants: Primary target (powerless/trapped) â bears proof, detention, delay, and return risk.
 *   - survivors_of_generalized_violence: Target (powerless/trapped) â excluded because the harm is shared rather than individualized.
 *   - non_state_persecution_victims: Target (powerless/trapped) â must show state awareness and group immutability even where the state is complicit or absent.
 *   - frontline_status_determination_officers: Administrative seat (moderate/constrained) â applies the tests under caseload pressure and review.
 *   - national_asylum_courts: Review seat (institutional/analytical) â can reverse determinations but defers on the Convention's interpretation.
 *   - unhcr: Excluded supervisory seat (organized/analytical) â issues guidance and objection without binding effect.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(refugee_convention_text__restrictive_sovereignty_reading, 0.66).
domain_priors:suppression_score(refugee_convention_text__restrictive_sovereignty_reading, 0.74).
domain_priors:theater_ratio(refugee_convention_text__restrictive_sovereignty_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(refugee_convention_text__restrictive_sovereignty_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(refugee_convention_text__restrictive_sovereignty_reading, suppression_requirement, 0.74).
narrative_ontology:constraint_metric(refugee_convention_text__restrictive_sovereignty_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(refugee_convention_text__restrictive_sovereignty_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(refugee_convention_text__restrictive_sovereignty_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(refugee_convention_text__restrictive_sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(refugee_convention_text__restrictive_sovereignty_reading, "Restrictive Sovereignty Reading of the Refugee Convention Text").
narrative_ontology:topic_domain(refugee_convention_text__restrictive_sovereignty_reading, "international_law/migration_governance/human_rights").

domain_priors:requires_active_enforcement(refugee_convention_text__restrictive_sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(refugee_convention_text__restrictive_sovereignty_reading, '22fe66c2-0bd0-406f-a43d-d595d1266a23').
narrative_ontology:cs_kernel_codification('22fe66c2-0bd0-406f-a43d-d595d1266a23', fixed_text).
narrative_ontology:cs_authority_grounding('22fe66c2-0bd0-406f-a43d-d595d1266a23', lineage).
narrative_ontology:cs_interpretation_layer_present('22fe66c2-0bd0-406f-a43d-d595d1266a23').
narrative_ontology:cs_reading_relation('22fe66c2-0bd0-406f-a43d-d595d1266a23', refugee_convention_text__expansive_humanitarian_reading, coexists_with).
narrative_ontology:cs_reading_relation('22fe66c2-0bd0-406f-a43d-d595d1266a23', refugee_convention_text__procedural_integrity_reading, influences).
narrative_ontology:cs_axiom('22fe66c2-0bd0-406f-a43d-d595d1266a23', foundational, sovereign_admission_control_is_a_prior_right).
narrative_ontology:cs_axiom_status(sovereign_admission_control_is_a_prior_right, holdable).
narrative_ontology:cs_axiom_grounding('22fe66c2-0bd0-406f-a43d-d595d1266a23', sovereign_admission_control_is_a_prior_right, deontological).
narrative_ontology:cs_axiom('22fe66c2-0bd0-406f-a43d-d595d1266a23', foundational, convention_sets_only_a_minimum_floor).
narrative_ontology:cs_axiom_status(convention_sets_only_a_minimum_floor, holdable).
narrative_ontology:cs_axiom_grounding('22fe66c2-0bd0-406f-a43d-d595d1266a23', convention_sets_only_a_minimum_floor, conventional).
narrative_ontology:cs_axiom('22fe66c2-0bd0-406f-a43d-d595d1266a23', secondary, individualized_persecution_proof_required).
narrative_ontology:cs_axiom_status(individualized_persecution_proof_required, holdable).
narrative_ontology:cs_axiom_grounding('22fe66c2-0bd0-406f-a43d-d595d1266a23', individualized_persecution_proof_required, instrumental).
narrative_ontology:cs_axiom('22fe66c2-0bd0-406f-a43d-d595d1266a23', secondary, social_group_requires_immutability_and_state_awareness).
narrative_ontology:cs_axiom_status(social_group_requires_immutability_and_state_awareness, holdable).
narrative_ontology:cs_axiom_grounding('22fe66c2-0bd0-406f-a43d-d595d1266a23', social_group_requires_immutability_and_state_awareness, conventional).
narrative_ontology:cs_reference_frame('22fe66c2-0bd0-406f-a43d-d595d1266a23', sovereign_discretion_minimum_floor_framework).
narrative_ontology:cs_drift_state('22fe66c2-0bd0-406f-a43d-d595d1266a23', contemporary_externalization_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('22fe66c2-0bd0-406f-a43d-d595d1266a23', '').
narrative_ontology:cs_kernel_id(refugee_convention_text__restrictive_sovereignty_reading, refugee_convention_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(refugee_convention_text__restrictive_sovereignty_reading, state_parties_executive).
narrative_ontology:constraint_beneficiary(refugee_convention_text__restrictive_sovereignty_reading, offshore_processing_operators).
narrative_ontology:constraint_victim(refugee_convention_text__restrictive_sovereignty_reading, asylum_applicants).
narrative_ontology:constraint_victim(refugee_convention_text__restrictive_sovereignty_reading, survivors_of_generalized_violence).
narrative_ontology:constraint_victim(refugee_convention_text__restrictive_sovereignty_reading, non_state_persecution_victims).
narrative_ontology:constraint_vindicates(refugee_convention_text__restrictive_sovereignty_reading, sovereign_admission_control_doctrine).
narrative_ontology:constraint_vindicates(refugee_convention_text__restrictive_sovereignty_reading, convention_minimum_floor_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers admission and status determination, sets admissibility rules, funds detention and offshore processing, and defends the restrictive interpretation in courts and treaty bodies. It keeps wide latitude over how many claimants are admitted and which claims are examined at all, while bearing diplomatic and legal costs if it is seen to breach non-refoulement.
narrative_ontology:constraint_stakeholder(refugee_convention_text__restrictive_sovereignty_reading, state_parties_executive, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(refugee_convention_text__restrictive_sovereignty_reading, state_parties_executive, beneficiary).

% Holds service contracts for accommodation, security, and case processing at offshore sites, paid per bed or per case from the migration budget. Revenue rises with the volume and duration of detained caseloads, and the contracts are renewed at the executive's discretion.
narrative_ontology:constraint_stakeholder(refugee_convention_text__restrictive_sovereignty_reading, offshore_processing_operators, beneficiary,
    organized, biographical, mobile, regional).

% Must reach territory, survive admissibility screening, and then prove past or feared persecution on an individualized basis with whatever documents can be carried or retrieved. Detention, offshore processing, and appeal delays consume years; returning home may mean the persecution they fled, and moving onward is blocked by border controls.
narrative_ontology:constraint_stakeholder(refugee_convention_text__restrictive_sovereignty_reading, asylum_applicants, payer,
    powerless, biographical, trapped, national).

% Flee war, famine, or mass violence in which the threat is shared by a whole population rather than aimed at them individually. Their claims are commonly refused because the harm is not individualized and no Convention ground is shown, even though return is as dangerous for them as for their neighbors.
narrative_ontology:constraint_stakeholder(refugee_convention_text__restrictive_sovereignty_reading, survivors_of_generalized_violence, payer,
    powerless, biographical, trapped, national).

% Persecuted by militias, gangs, or family members rather than by the state. They must show that the state is unable or unwilling to protect them and that their group is defined by immutable characteristics with a state that is aware of it; where the state is complicit or absent, the state-awareness element can defeat the claim even when the danger is undisputed.
narrative_ontology:constraint_stakeholder(refugee_convention_text__restrictive_sovereignty_reading, non_state_persecution_victims, payer,
    powerless, biographical, trapped, national).

% Apply the legal tests in first-instance interviews with limited time, legal aid, and country-of-origin information. Their decisions are reviewed by tribunals and courts, their discretion is bounded by guidance and caseload pressure, and they bear the daily cost of a docket they do not set.
narrative_ontology:constraint_stakeholder(refugee_convention_text__restrictive_sovereignty_reading, frontline_status_determination_officers, agenda_setter,
    moderate, immediate, constrained, local).

% Review first-instance determinations on law and fact, can reverse refusals, and are bound by deference doctrines that leave much of the executive's reading of the Convention intact. Judges see the record that screening produces and can order reconsideration, but cannot admit a claimant without executive cooperation.
narrative_ontology:constraint_stakeholder(refugee_convention_text__restrictive_sovereignty_reading, national_asylum_courts, observer,
    institutional, generational, analytical, national).

% Holds a supervisory mandate under the Convention, issues interpretive guidance, and files observations, but has no vote in domestic determination and is often not a party to individual proceedings. Its objections to the restrictive reading are advisory and can be set aside without reasons.
narrative_ontology:constraint_stakeholder(refugee_convention_text__restrictive_sovereignty_reading, unhcr, excluded,
    organized, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(refugee_convention_text__restrictive_sovereignty_reading, state_parties_executive).
narrative_ontology:fixing_cost_class(refugee_convention_text__restrictive_sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a shared definition of refugee status and a common non-refoulement obligation, so that states do not each define protection unilaterally and a claimant rejected in one state is not simply returned to persecution; the same definition allocates the protection burden among states.
% TRANSFER_FUNCTION: Moves authority over admission and status from the claimant to the receiving state, and moves the costs of proof, detention, delay, and offshore processing onto claimants, while directing public migration-budget funds to detention and processing contractors.
% ABSENT_VOICES: Survivors of generalized violence, non-state persecution victims, stateless claimants, and UNHCR's supervisory voice are absent from individual determination: they would argue that individualized proof is unattainable for people fleeing mass violence or persecutors the state cannot control, but they are not parties to the proceeding and their objections do not bind the decision maker.
% DISAPPEARANCE_RATIONALE: If the restrictive reading vanished overnight, admissibility bars and offshore processing would lose their legal basis, a broader class of claimants would enter full determination, detention and processing contractors would lose their revenue, and states would have to reallocate protection burdens. The machinery of status determination would remain, but the set of people it serves, the costs it imposes, and the budget it commands would reorganize substantially.
% FOUNDING_PROBLEM: Post-1945 mass displacement in Europe: millions of people outside their state of nationality, no common definition of who was owed protection, and states unwilling to admit them after the Holocaust had shown what return could mean.
% FOUNDING_PROBLEM_CORROBORATION: The travaux prÃ©paratoires and diplomatic histories attest the European, post-war origin, as does UNHCR's own account of the regime. State parties attest that the founding problem is now global and ongoing and that discretion is needed to manage it; UNHCR, refugee-law scholars, and domestic courts attest that the problem has changed shape toward generalized violence and non-state persecution and that the restrictive reading serves a migration-control agenda rather than the original problem. No source inside the benefiting parties attests that the arrangement has outlived its problem.
narrative_ontology:disappearance_verdict(refugee_convention_text__restrictive_sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(refugee_convention_text__restrictive_sovereignty_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(refugee_convention_text__restrictive_sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(refugee_convention_text__restrictive_sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(refugee_convention_text__restrictive_sovereignty_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(refugee_convention_text__restrictive_sovereignty_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(refugee_convention_text__restrictive_sovereignty_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(refugee_convention_text__restrictive_sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction (0.66) and suppression (0.74) are authored high because the reading's operation, not its self-description, is what the metrics describe: applicants bear an evidentiary burden that mass-violence and non-state persecution survivors cannot meet, while admissibility bars, detention, and offshore processing are enforced by the state's coercive apparatus. Theater (0.32) is moderate because individualized assessment is real but also ritualizes high refusal rates and is weakly reviewed. Accessibility collapse (0.58) reflects that alternatives such as other states, irregular routes, and resettlement exist but are constrained; resistance (0.42) reflects sustained objection from UNHCR, courts, and advocates that has not displaced the reading. The three temporal series share one six-point grid (1951, 1967, 1985, 2001, 2015, 2024) so no metric is sampled on a different clock: extraction rises from the Europe-focused original instrument through the 1967 Protocol and the deterrence era to the externalization era; theater rises more slowly as assessment becomes more procedural; suppression rises with detention, carrier sanctions, and offshore processing. The 2024 values equal the base_properties scores.
 *
 * PERSPECTIVAL GAP:
 *   From the executive's seat the same arrangement is burden management under a lawful floor: a small number of genuine cases are protected, and screening keeps the system credible. From the applicant's seat it is an evidentiary maze in which the facts that would prove the claim (state complicity, gang threats, mass violence) are exactly the facts the reading treats as disqualifying. From the tribunal's seat it is a delegation question: how much interpretive discretion the text leaves to the state. From UNHCR's seat it is a supervisory failure that it can document but not correct. The engine computes these seat differences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The state executive is the structural beneficiary: it sets admissibility rules, controls detention and processing, and captures the discretion the reading preserves, so its d sits near the beneficiary end. Offshore processing operators collect contract revenue from the same apparatus and are likewise near the beneficiary end, though they are commercial agents rather than rule-setters. Asylum applicants, survivors of generalized violence, and non-state persecution victims are the targets: they pay with proof, time, liberty, and return risk, and their exit is trapped by border controls and by the absence of any other state willing to admit them, so their d sits near the full-target end. Frontline officers sit near the middle: they administer the reading under quotas and review, bearing caseload costs without capturing its gains. Courts and UNHCR are analytical seats: courts can reverse but defer, and UNHCR can object but cannot alter a determination.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, post-war displacement with no common definition of protection, is still live in its broad form, which is why this is authored as a tangled hybrid rather than a degraded remnant: the coordination function remains real, and concentrated beneficiaries (the executive and processing contractors) actively maintain the arrangement, so the piton signature is absent. But the reading narrows the mandate so that the problem it addresses is mainly the state's problem of managing arrivals, not the claimant's problem of finding protection. Whether the mandate has outlived its function is contested and recorded in the founding-problem fields; classifying the constraint as a hybrid keeps both the coordination and the extraction in view rather than resolving the contest by fiat.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the refugee_convention_text kernel''s interpretive authority actually sit: in sovereign admission control (this reading), in the Convention''s object and purpose (the expansive reading), or in fair individualized procedure (the procedural-integrity reading)?',
    'Comparative analysis of state practice, travaux prÃ©paratoires, and appellate treatment across jurisdictions, holding the text fixed while comparing each reading''s structural delta.',
    'The readings assign different victim sets and different extraction profiles to the same text: this reading narrows the victim set to individually proving claimants, the expansive reading includes generalized-violence and non-state-persecution survivors, and the procedural reading shifts the burden to procedural defects. If this reading is not the text''s best interpretation, its extractiveness describes a policy choice rather than a treaty obligation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading location: which reading of the Convention text governs the same standing arrangement.').

omega_variable(
    individualized_proof_achievability,
    'Can claimants fleeing generalized violence or non-state persecution realistically produce the individualized evidence this reading requires?',
    'Comparative denial-rate and legal-aid data by claim type, field evidence on document availability, and judicial-review outcomes where evidentiary requirements are relaxed.',
    'If the proof is not realistically achievable, the reading''s filter operates as a bar and its effective extraction is higher than the formal legal standard suggests; if achievable, the exclusion is a genuine screening device rather than a structural exclusion.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(individualized_proof_achievability, empirical, 'Whether individualized persecution proof is attainable for the claimants it excludes.').

omega_variable(
    state_awareness_element,
    'Is ''state awareness'' a proper element of particular social group analysis, or does it collapse the ground into state persecution?',
    'Appellate comparison across jurisdictions and against UNHCR guidance, focusing on cases involving complicit or absent states.',
    'If the element is improper, the reading excludes non-state persecution victims through an interpretive error and its victim set is wider than the reading admits.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(state_awareness_element, conceptual, 'Whether state awareness belongs in the social-group test.').

omega_variable(
    offshore_processing_jurisdiction,
    'Is offshore processing a lawful exercise of sovereign competence or an evasion of non-refoulement jurisdiction?',
    'Court rulings on extraterritorial jurisdiction and non-refoulement, comparative state practice, and outcomes for transferred claimants.',
    'If evasion, the suppression metric is understated by the formal legal record and the reading''s operation includes rights avoidance; if lawful, processing is part of the reading''s legitimate administration.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(offshore_processing_jurisdiction, conceptual, 'Whether offshore processing is administration or jurisdiction avoidance.').

omega_variable(
    assessment_theater_versus_filter,
    'Is individualized assessment a genuine filter or a ritual that ratifies refusal rates?',
    'Grant-rate and appeal-reversal data by decision maker and claim type, plus audit of interview quality and legal-aid availability.',
    'If ritual, the theater_ratio is higher than authored and the reading''s extraction is not disciplined by real adjudication; if genuine, the theater estimate is too high.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(assessment_theater_versus_filter, empirical, 'Whether individualized assessment filters claims or ratifies outcomes.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(refugee_convention_text__restrictive_sovereignty_reading, 1951, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(refu_tr_t1951, refugee_convention_text__restrictive_sovereignty_reading, theater_ratio, 1951, 0.1).
narrative_ontology:measurement(refu_tr_t1967, refugee_convention_text__restrictive_sovereignty_reading, theater_ratio, 1967, 0.14).
narrative_ontology:measurement(refu_tr_t1985, refugee_convention_text__restrictive_sovereignty_reading, theater_ratio, 1985, 0.2).
narrative_ontology:measurement(refu_tr_t2001, refugee_convention_text__restrictive_sovereignty_reading, theater_ratio, 2001, 0.26).
narrative_ontology:measurement(refu_tr_t2015, refugee_convention_text__restrictive_sovereignty_reading, theater_ratio, 2015, 0.3).
narrative_ontology:measurement(refu_tr_t2024, refugee_convention_text__restrictive_sovereignty_reading, theater_ratio, 2024, 0.32).

% Extraction over time
narrative_ontology:measurement(refu_be_t1951, refugee_convention_text__restrictive_sovereignty_reading, base_extractiveness, 1951, 0.3).
narrative_ontology:measurement(refu_be_t1967, refugee_convention_text__restrictive_sovereignty_reading, base_extractiveness, 1967, 0.4).
narrative_ontology:measurement(refu_be_t1985, refugee_convention_text__restrictive_sovereignty_reading, base_extractiveness, 1985, 0.52).
narrative_ontology:measurement(refu_be_t2001, refugee_convention_text__restrictive_sovereignty_reading, base_extractiveness, 2001, 0.6).
narrative_ontology:measurement(refu_be_t2015, refugee_convention_text__restrictive_sovereignty_reading, base_extractiveness, 2015, 0.64).
narrative_ontology:measurement(refu_be_t2024, refugee_convention_text__restrictive_sovereignty_reading, base_extractiveness, 2024, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(refu_su_t1951, refugee_convention_text__restrictive_sovereignty_reading, suppression_requirement, 1951, 0.35).
narrative_ontology:measurement(refu_su_t1967, refugee_convention_text__restrictive_sovereignty_reading, suppression_requirement, 1967, 0.42).
narrative_ontology:measurement(refu_su_t1985, refugee_convention_text__restrictive_sovereignty_reading, suppression_requirement, 1985, 0.55).
narrative_ontology:measurement(refu_su_t2001, refugee_convention_text__restrictive_sovereignty_reading, suppression_requirement, 2001, 0.64).
narrative_ontology:measurement(refu_su_t2015, refugee_convention_text__restrictive_sovereignty_reading, suppression_requirement, 2015, 0.7).
narrative_ontology:measurement(refu_su_t2024, refugee_convention_text__restrictive_sovereignty_reading, suppression_requirement, 2024, 0.74).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(refugee_convention_text__restrictive_sovereignty_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(refugee_convention_text__restrictive_sovereignty_reading, refugee_convention_text__expansive_humanitarian_reading).
narrative_ontology:affects_constraint(refugee_convention_text__restrictive_sovereignty_reading, refugee_convention_text__procedural_integrity_reading).

% DUAL FORMULATION NOTE:
% The refugee_convention_text kernel decomposes into three readings of the same text, each a separate constraint with its own Îµ: expansive_humanitarian_reading (protection mandate broad), procedural_integrity_reading (procedure as the safeguard), and restrictive_sovereignty_reading (sovereign discretion as the perimeter of the floor). They share the kernel but not the extraction profile; this reading links to both as family members.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
