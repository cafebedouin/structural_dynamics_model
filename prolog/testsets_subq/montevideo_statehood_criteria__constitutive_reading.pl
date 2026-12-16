% ============================================================================
% CONSTRAINT STORY: montevideo_statehood_criteria__constitutive_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_montevideo_statehood_criteria__constitutive_reading, []).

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
 *   constraint_id: montevideo_statehood_criteria__constitutive_reading
 *   human_readable: Recognition Gate for New Statehood (Constitutive Reading)
 *   domain: international_law/political_philosophy
 *
 * SUMMARY:
 *   An entity becomes a state, on the constitutive reading, only when the
 *   existing community of states recognizes it. The four Montevideo criteria
 *   (population, territory, government, capacity to enter relations) describe
 *   what a claimant must present before recognition is intelligible, but on
 *   this reading they do not confer legal personality: recognition does. The
 *   constraint therefore operates as a membership gate. Existing states, and
 *   above all the permanent members of the Security Council, control
 *   admission into the collective institutions where statehood becomes
 *   practical (UN membership, treaty deposit, lending, aviation, banking);
 *   effective polities that are not recognized are held outside significant
 *   parts of that system; and the populations of those polities carry the
 *   everyday costs. This story is one reading of the statehood-criteria
 *   kernel (kernel_id montevideo_statehood_criteria); the declaratory and
 *   hybrid readings are separate constraints linked through
 *   network.affects_constraints.
 *
 * KEY AGENTS:
 *   - great_power_security_council_members: primary agenda-setter and structural beneficiary (institutional/arbitrage) - controls admission and trades recognition as a strategic asset
 *   - established_recognized_states: beneficiary by default (organized/mobile) - collects the club good without running the gate
 *   - unrecognized_de_facto_states: primary target (moderate/trapped) - effective governance, denied legal personality
 *   - populations_of_unrecognized_polities: target and excluded seat (powerless/trapped) - bears the practical costs, holds no voice
 *   - governments_in_exile: target (moderate/identity_locked) - recognized standing without effective control, the mirror case
 *   - economic_institutions_and_counterparties: secondary administrator (institutional/constrained) - operationalizes recognition through lending, banking, insurance, aviation
 *   - self_determination_movements: excluded seat (powerless/trapped) - would contest the gate, is not seated
 *   - international_court_of_justice: analytical observer (institutional/analytical) - adjudicates without recognizing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(montevideo_statehood_criteria__constitutive_reading, 0.66).
domain_priors:suppression_score(montevideo_statehood_criteria__constitutive_reading, 0.72).
domain_priors:theater_ratio(montevideo_statehood_criteria__constitutive_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(montevideo_statehood_criteria__constitutive_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(montevideo_statehood_criteria__constitutive_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(montevideo_statehood_criteria__constitutive_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(montevideo_statehood_criteria__constitutive_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(montevideo_statehood_criteria__constitutive_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(montevideo_statehood_criteria__constitutive_reading, tangled_rope).
narrative_ontology:human_readable(montevideo_statehood_criteria__constitutive_reading, "Recognition Gate for New Statehood (Constitutive Reading)").
narrative_ontology:topic_domain(montevideo_statehood_criteria__constitutive_reading, "international_law/political_philosophy").

domain_priors:requires_active_enforcement(montevideo_statehood_criteria__constitutive_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(montevideo_statehood_criteria__constitutive_reading, '7b8695c9-ec2f-4e55-b0ed-6fd1f0b8561a').
narrative_ontology:cs_kernel_codification('7b8695c9-ec2f-4e55-b0ed-6fd1f0b8561a', distributed).
narrative_ontology:cs_authority_grounding('7b8695c9-ec2f-4e55-b0ed-6fd1f0b8561a', practice).
narrative_ontology:cs_interpretation_layer_present('7b8695c9-ec2f-4e55-b0ed-6fd1f0b8561a').
narrative_ontology:cs_reading_relation('7b8695c9-ec2f-4e55-b0ed-6fd1f0b8561a', montevideo_statehood_criteria__declaratory_reading, forecloses).
narrative_ontology:cs_reading_relation('7b8695c9-ec2f-4e55-b0ed-6fd1f0b8561a', montevideo_statehood_criteria__hybrid_reading, influences).
narrative_ontology:cs_axiom('7b8695c9-ec2f-4e55-b0ed-6fd1f0b8561a', foundational, recognition_by_existing_states_constitutes_statehood).
narrative_ontology:cs_axiom_status(recognition_by_existing_states_constitutes_statehood, holdable).
narrative_ontology:cs_axiom_grounding('7b8695c9-ec2f-4e55-b0ed-6fd1f0b8561a', recognition_by_existing_states_constitutes_statehood, conventional).
narrative_ontology:cs_axiom('7b8695c9-ec2f-4e55-b0ed-6fd1f0b8561a', foundational, effective_control_alone_confers_no_legal_personality).
narrative_ontology:cs_axiom_status(effective_control_alone_confers_no_legal_personality, holdable).
narrative_ontology:cs_axiom_grounding('7b8695c9-ec2f-4e55-b0ed-6fd1f0b8561a', effective_control_alone_confers_no_legal_personality, conventional).
narrative_ontology:cs_reference_frame('7b8695c9-ec2f-4e55-b0ed-6fd1f0b8561a', recognition_as_legal_status_conferral).
narrative_ontology:cs_drift_state('7b8695c9-ec2f-4e55-b0ed-6fd1f0b8561a', contemporary_functional_participation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('7b8695c9-ec2f-4e55-b0ed-6fd1f0b8561a', '').
narrative_ontology:cs_kernel_id(montevideo_statehood_criteria__constitutive_reading, montevideo_statehood_criteria).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(montevideo_statehood_criteria__constitutive_reading, established_recognized_states).
narrative_ontology:constraint_beneficiary(montevideo_statehood_criteria__constitutive_reading, great_power_security_council_members).
narrative_ontology:constraint_victim(montevideo_statehood_criteria__constitutive_reading, unrecognized_de_facto_states).
narrative_ontology:constraint_victim(montevideo_statehood_criteria__constitutive_reading, populations_of_unrecognized_polities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(montevideo_statehood_criteria__constitutive_reading, governments_in_exile).
narrative_ontology:constraint_vindicates(montevideo_statehood_criteria__constitutive_reading, constitutive_theory_of_statehood).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold permanent seats and vetoes in the organ whose recommendation admits new members to the United Nations. Recognition is one of their strategic instruments: it can be extended, withheld, or traded for alignment, basing, or economic concessions. They bear little direct cost from the gate and can route around it bilaterally whenever they choose, which makes their relationship to the constraint arbitrage rather than exposure.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__constitutive_reading, great_power_security_council_members, agenda_setter,
    institutional, generational, arbitrage, global).

% Carry the presumption of statehood without having to argue for it: immunity, treaty-making capacity, borrowing, and diplomatic standing are defaults. They can extend or withhold recognition at low cost, and they collect the club good of a stable roster that protects their own territorial integrity and membership. They do not administer the gate, but they benefit from its stability.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__constitutive_reading, established_recognized_states, beneficiary,
    organized, generational, mobile, global).

% Govern territory and populations, issue documents, and maintain domestic law, yet are denied general legal personality: most treaty regimes are closed except by invitation, lending and banking are restricted, aviation rights are limited, and there is no General Assembly seat. Their legal existence is hostage to decisions they cannot influence. Exit is effectively unavailable: the options are absorption into a recognizing state, indefinite limbo, or admission on terms set by incumbents.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__constitutive_reading, unrecognized_de_facto_states, payer,
    moderate, generational, trapped, national).

% Carry the everyday costs of non-recognition: passports with limited acceptance, banking and insurance friction, sanctions exposure, uncertain citizenship, and the constant possibility that their political community is treated as an internal matter of another state. They are rarely consulted in recognition decisions, and their interests are represented, if at all, by governments that are themselves not seated.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__constitutive_reading, populations_of_unrecognized_polities, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(montevideo_statehood_criteria__constitutive_reading, populations_of_unrecognized_polities, excluded).

% Claim to represent a state while another government controls its territory. Recognition sometimes gives them legal standing without effectiveness, the mirror image of the unrecognized de facto state: a seat at some tables and no ground under it. Their identity as the legitimate representative is fused with the claim, which makes renunciation close to unthinkable and exit a matter of self-dissolution.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__constitutive_reading, governments_in_exile, payer,
    moderate, generational, identity_locked, regional).

% Lending institutions, correspondent banks, insurers, airlines, and payment networks operationalize recognition: membership, credit, aircraft registration, and risk ratings follow the collective determination of statehood. They administer the gate without setting it, and they face legal and reputational exposure if they deviate from recognized status. They collect the predictability the system provides.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__constitutive_reading, economic_institutions_and_counterparties, agenda_setter,
    institutional, generational, constrained, global).

% Claim peoplehood and self-government but are treated as an internal matter of an existing state unless they establish de facto administration. They would argue that the gate freezes the territorial status quo and privileges incumbent governments over peoples, but they hold no seat where recognition is decided; their access runs through NGOs, regional bodies, and occasional advisory proceedings.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__constitutive_reading, self_determination_movements, excluded,
    powerless, generational, trapped, regional).

% Adjudicates disputes in which statehood appears indirectly, through admissibility, jurisdiction, or membership-based treaty obligations, and has issued advisory opinions touching the question without ever recognizing a state itself. It sees both the declaratory and the constitutive strands of doctrine and cannot settle the political gate; its authority is analytical rather than operational.
narrative_ontology:constraint_stakeholder(montevideo_statehood_criteria__constitutive_reading, international_court_of_justice, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(montevideo_statehood_criteria__constitutive_reading, great_power_security_council_members).
narrative_ontology:fixing_cost_class(montevideo_statehood_criteria__constitutive_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single, publicly legible answer to which entities are states and who speaks for them, so that diplomacy, treaty-making, immunity, lending, aviation, and legal responsibility can operate without every actor re-adjudicating every claimant. Recognition coordinates mutual expectations and assigns responsibility to determinate governments.
% TRANSFER_FUNCTION: Moves legal personality, treaty capacity, economic access, and diplomatic standing from aspirant polities to the discretion of the recognizing community: incumbents decide, aspirants wait, and the practical incidents of statehood flow only after admission.
% ABSENT_VOICES: Populations of unrecognized polities, self-determination movements, and the unrecognized governments themselves. They would argue that obligations such as humanitarian law and human rights are applied to them without their consent while the benefits of legal personality are withheld, and that the population has no voice in the recognition decision at all. They sit outside the General Assembly, heard only through NGOs, regional bodies, advisory proceedings, or not at all.
% DISAPPEARANCE_RATIONALE: If the recognition requirement vanished overnight, dozens of contested entities would immediately claim statehood and treaty capacity; depositaries, banks, insurers, airlines, and courts would have to decide each case without a collective standard; existing states would lose their veto over new members; and the Security Council admission power would become moot. The international legal order would reorganize around contested factual criteria instead of collective recognition.
% FOUNDING_PROBLEM: How to admit new members into an international society without either admitting every effective claimant or leaving membership to conquest and bilateral dealing: a collective gate that produces a determinate roster of states and responsible governments.
% FOUNDING_PROBLEM_CORROBORATION: Constitutive theorists, UN admission practice, and courts that treat membership determinations as authoritative attest that the problem is live. Unrecognized polities, self-determination movements, human rights bodies, and a substantial international-law literature attest that the problem is now largely solved by other means (functional participation, obligations that bind regardless of statehood) and that the gate mostly serves incumbents. No authority outside the benefiting states attests a settled status.
narrative_ontology:disappearance_verdict(montevideo_statehood_criteria__constitutive_reading, world_rearranges).
narrative_ontology:founding_problem_status(montevideo_statehood_criteria__constitutive_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(montevideo_statehood_criteria__constitutive_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(montevideo_statehood_criteria__constitutive_reading, 'none', 1).
narrative_ontology:epsilon_provenance(montevideo_statehood_criteria__constitutive_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(montevideo_statehood_criteria__constitutive_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(montevideo_statehood_criteria__constitutive_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(montevideo_statehood_criteria__constitutive_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for the standing arrangement this reading describes, assessed by the reading's own lights. Extractiveness is 0.66: the gate denies legal personality and its practical incidents to effective polities, a real transfer of discretion to incumbents. Suppression is 0.72: there is no appeal against non-recognition, the Security Council recommendation is decisive for collective admission, and economic access follows recognition, so exit is closed by institutional design rather than by preference; suppression is a raw structural property and is not scaled by any context dimension. Theater is 0.42: the community routinely speaks the language of objective criteria while deciding politically; the Montevideo recitation is not meaningless, but it does not determine outcomes. Accessibility collapse (0.65) reflects that alternatives (functional participation, unilateral declaration, regional recognition) exist but are systematically second-best. Resistance (0.50) is moderate: unrecognized governments lobby, some states recognize in defiance, scholars and movements contest the doctrine, but no coalition can overturn the gate. The interval 0-30 maps 1945-2025 in arbitrary time units; extraction dips during admission waves (decolonization around T=4, post-Cold-War admissions around T=16) and rises as the remaining roster hardened around frozen conflicts, sanctions, and derecognition campaigns. The suppression series is authored because the enforcement machinery visibly hardened over the interval (collective admission, sanctions compliance, banking de-risking). No directionality overrides are authored: overrides key on power atoms, and the institutional seats here (Security Council members, economic institutions, the ICJ) have opposed relationships to the constraint, so a single per-atom value would corrupt more than it corrects.
 *
 * PERSPECTIVAL GAP:
 *   From the great-power seat the gate is a working legal order they steward, with recognition as one instrument among others. From the unrecognized polity's seat the same rules are a veto over legal existence exercised by parties with no exposure to the consequences. From the population's seat the constraint is invisible as doctrine and visible as paperwork, sanctions, and travel limits. From the economic-institution seat it is a compliance rule that must be followed. The engine computes these divergences from power and exit; this story only records who sits where.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: established states and the Security Council members collect a stable membership order and strategic leverage, and their exit options are mobile or arbitrage, so directionality derives toward the beneficiary end. Targets: unrecognized polities and their populations bear the denial, with trapped exit and victim declaration deriving toward the full-target end. Governments in exile are mixed - recognized standing without effective control - hence identity_locked rather than trapped. Economic institutions are administrators with constrained exit: they enforce without capturing the decision. Self-determination movements are excluded rather than coordinated.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (a determinate roster of states and responsible governments) is not established as dead: the system still delivers a roster, and the alternatives are contested. But the arrangement has grown well beyond its founding problem: recognition now operates as a sanctions instrument, a membership cartel, and a bargaining chip. Calling it a tangled rope rather than a snare records that the coordination function is real - treaty law, diplomacy, and responsibility genuinely require a membership answer, and unrecognized polities themselves seek recognition rather than abolition. Calling it a tangled rope rather than a rope records that the extraction is asymmetric: incumbents set the terms and the costs fall on those who are not seated. Because founding_problem_status is contested while disappearance_verdict is world_rearranges, the R5 mismatch consumer does not assert a capture or zombie flag; the status is genuinely disputed rather than dead-but-maintained.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_framing_constitutive_vs_declaratory,
    'Is recognition a condition of statehood (constitutive), evidence of an already-existing status (declaratory), or conditioned on normative legitimacy (hybrid)?',
    'Compare the three linked kernel stories'' structural data against recognition cases: effective-but-unrecognized entities (Taiwan, Somaliland, Northern Cyprus) and recognized-but-ineffective seats (governments in exile).',
    'If the declaratory reading better matches practice, the extraction measured here is attributable to political non-recognition rather than to the legal doctrine of statehood, and the victim set shrinks for entities that objectively qualify.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_framing_constitutive_vs_declaratory, conceptual, 'Which reading of the statehood kernel the arrangement instantiates; documents the committer frame.').

omega_variable(
    coordination_versus_incumbent_cartel,
    'Does the recognition gate solve a genuine coordination problem (a determinate roster of states and responsible governments), or is it primarily a cartel of incumbents controlling entry?',
    'Analysis of functional participation without recognition, comparison with admission practice in other membership regimes, and evidence on whether unrecognized polities seek admission rather than abolition.',
    'If the coordination function is real, tangled rope is the correct structural type; if not, the gate is a snare and the extraction is pure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_versus_incumbent_cartel, empirical, 'Whether recognition coordinates or merely extracts.').

omega_variable(
    recognizing_community_boundary,
    'What counts as the relevant recognizing community: all states, a majority, the great powers, or the UN organs?',
    'Doctrinal analysis plus case comparison: Kosovo (widely recognized but not admitted), Taiwan (recognized by very few), Palestine (broadly recognized, observer standing only) - each implies a different threshold.',
    'If great-power concurrence is the operative threshold, effective extraction is much higher than if a majority suffices, and the directionality of the moderate-power seats changes accordingly.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(recognizing_community_boundary, conceptual, 'Which set of recognizers is constitutive.').

omega_variable(
    effectiveness_relevance_in_practice,
    'How much does de facto effectiveness actually matter to admission and recognition practice, relative to strategic interest?',
    'Admission and recognition decisions compared against effective-control indicators versus alliance and strategic variables.',
    'If effectiveness is nearly irrelevant, the gate is closer to a great-power instrument than to a criteria-based institution; if effectiveness dominates, the constitutive reading converges operationally with the declaratory one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(effectiveness_relevance_in_practice, empirical, 'Whether effectiveness constrains recognition in practice.').

omega_variable(
    population_consent_in_recognition,
    'Should the population''s consent count in the recognition decision, and does its exclusion make the gate extractive even where recognition is otherwise legitimate?',
    'Normative analysis of self-determination doctrine combined with empirical study of whether populations support their unrecognized governments.',
    'If the population''s exclusion is the decisive wrong, remedies look like observer standing and rights protections rather than admission; if recognition is the key, remedies look like admission.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(population_consent_in_recognition, preference, 'Whether the excluded population seat changes the extraction assessment.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(montevideo_statehood_criteria__constitutive_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mont_tr_t0, montevideo_statehood_criteria__constitutive_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(mont_tr_t4, montevideo_statehood_criteria__constitutive_reading, theater_ratio, 4, 0.33).
narrative_ontology:measurement(mont_tr_t8, montevideo_statehood_criteria__constitutive_reading, theater_ratio, 8, 0.36).
narrative_ontology:measurement(mont_tr_t12, montevideo_statehood_criteria__constitutive_reading, theater_ratio, 12, 0.38).
narrative_ontology:measurement(mont_tr_t16, montevideo_statehood_criteria__constitutive_reading, theater_ratio, 16, 0.35).
narrative_ontology:measurement(mont_tr_t20, montevideo_statehood_criteria__constitutive_reading, theater_ratio, 20, 0.4).
narrative_ontology:measurement(mont_tr_t24, montevideo_statehood_criteria__constitutive_reading, theater_ratio, 24, 0.42).
narrative_ontology:measurement(mont_tr_t30, montevideo_statehood_criteria__constitutive_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(mont_be_t0, montevideo_statehood_criteria__constitutive_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(mont_be_t4, montevideo_statehood_criteria__constitutive_reading, base_extractiveness, 4, 0.5).
narrative_ontology:measurement(mont_be_t8, montevideo_statehood_criteria__constitutive_reading, base_extractiveness, 8, 0.54).
narrative_ontology:measurement(mont_be_t12, montevideo_statehood_criteria__constitutive_reading, base_extractiveness, 12, 0.58).
narrative_ontology:measurement(mont_be_t16, montevideo_statehood_criteria__constitutive_reading, base_extractiveness, 16, 0.53).
narrative_ontology:measurement(mont_be_t20, montevideo_statehood_criteria__constitutive_reading, base_extractiveness, 20, 0.6).
narrative_ontology:measurement(mont_be_t24, montevideo_statehood_criteria__constitutive_reading, base_extractiveness, 24, 0.62).
narrative_ontology:measurement(mont_be_t30, montevideo_statehood_criteria__constitutive_reading, base_extractiveness, 30, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(mont_su_t0, montevideo_statehood_criteria__constitutive_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(mont_su_t4, montevideo_statehood_criteria__constitutive_reading, suppression_requirement, 4, 0.58).
narrative_ontology:measurement(mont_su_t8, montevideo_statehood_criteria__constitutive_reading, suppression_requirement, 8, 0.62).
narrative_ontology:measurement(mont_su_t12, montevideo_statehood_criteria__constitutive_reading, suppression_requirement, 12, 0.66).
narrative_ontology:measurement(mont_su_t16, montevideo_statehood_criteria__constitutive_reading, suppression_requirement, 16, 0.62).
narrative_ontology:measurement(mont_su_t20, montevideo_statehood_criteria__constitutive_reading, suppression_requirement, 20, 0.68).
narrative_ontology:measurement(mont_su_t24, montevideo_statehood_criteria__constitutive_reading, suppression_requirement, 24, 0.7).
narrative_ontology:measurement(mont_su_t30, montevideo_statehood_criteria__constitutive_reading, suppression_requirement, 30, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(montevideo_statehood_criteria__constitutive_reading, identity_coordination).
narrative_ontology:affects_constraint(montevideo_statehood_criteria__constitutive_reading, montevideo_statehood_criteria__declaratory_reading).
narrative_ontology:affects_constraint(montevideo_statehood_criteria__constitutive_reading, montevideo_statehood_criteria__hybrid_reading).

% DUAL FORMULATION NOTE:
% The Montevideo statehood criteria are decomposed into three readings of one kernel, per the epsilon-invariance principle: the constitutive reading locates legal personality in recognition by the existing community of states; the declaratory reading locates it in the objective criteria; the hybrid reading adds normative legitimacy conditions. Each reading describes a different constraint with a different epsilon on the same contested kernel, so they are separate stories linked by network.affects_constraints rather than one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
