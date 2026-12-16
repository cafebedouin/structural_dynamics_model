% ============================================================================
% CONSTRAINT STORY: gendered_category_membership__social_role_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gendered_category_membership__social_role_reading, []).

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
 *   constraint_id: gendered_category_membership__social_role_reading
 *   human_readable: Gendered Category Membership as Sustained Social Role and Recognition
 *   domain: social/political/bioethical
 *
 * SUMMARY:
 *   This constraint is the social-role reading of the
 *   gendered_category_membership kernel: a person belongs to a gendered
 *   category to the extent that others sustainably recognize them as
 *   belonging, and recognition is earned through social performance rather
 *   than fixed by birth markers or granted on self-declaration. The
 *   constraint is not a single rule but an economy: every encounter is an
 *   assessment, and the aggregate of assessments is the criterion. It
 *   coordinates real interaction (address, dress, intimacy, care, labor,
 *   safety) cheaply, and it distributes a gatekeeping authority that no one
 *   holds and no one can appeal. Trans women are the clearest test case under
 *   this reading: they are included conditionally, when their performance is
 *   legible enough to be taken up, and excluded when it is not. The reading
 *   also polices cis women who fail the expected performance, and it leaves
 *   no legible slot for people who do not present a stable binary read. The
 *   claimed type is tangled_rope: the coordination function is genuine and
 *   the extraction is asymmetric, both running through the same structure,
 *   which is actively enforced by ordinary social sanction.
 *
 * KEY AGENTS:
 *   - trans_women: primary target (powerless / identity_locked) â membership granted conditionally on being read correctly; carries the performance requirement
 *   - gender_nonconforming_people: target (powerless / constrained) â read as failing the role; bears misrecognition and explanation demands
 *   - cis_women_policed_for_femininity: target inside the category (moderate / constrained) â recognized but held to a conditional standard
 *   - everyday_recognizers: distributed agenda setters (moderate / constrained) â administer the gate in each encounter without a rulebook
 *   - medical_and_legal_gatekeepers: institutional agenda setters (institutional / constrained) â convert the interactional read into documented status
 *   - unmarked_gender_conformers: primary beneficiaries (moderate / mobile) â receive correct attribution at no cost
 *   - nonbinary_people: excluded seat (powerless / trapped) â no slot in the binary grid; absent from the public contest
 *   - gender_studies_scholars: analytical observer (analytical / analytical) â documents the accomplishment of category attribution
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gendered_category_membership__social_role_reading, 0.42).
domain_priors:suppression_score(gendered_category_membership__social_role_reading, 0.55).
domain_priors:theater_ratio(gendered_category_membership__social_role_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gendered_category_membership__social_role_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(gendered_category_membership__social_role_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(gendered_category_membership__social_role_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gendered_category_membership__social_role_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(gendered_category_membership__social_role_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gendered_category_membership__social_role_reading, tangled_rope).
narrative_ontology:human_readable(gendered_category_membership__social_role_reading, "Gendered Category Membership as Sustained Social Role and Recognition").
narrative_ontology:topic_domain(gendered_category_membership__social_role_reading, "social/political/bioethical").

domain_priors:requires_active_enforcement(gendered_category_membership__social_role_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gendered_category_membership__social_role_reading, '0c80ff5d-6db7-4fdb-8d04-9b9fd6ba8f10').
narrative_ontology:cs_kernel_codification('0c80ff5d-6db7-4fdb-8d04-9b9fd6ba8f10', implicit).
narrative_ontology:cs_authority_grounding('0c80ff5d-6db7-4fdb-8d04-9b9fd6ba8f10', practice).
narrative_ontology:cs_interpretation_layer_present('0c80ff5d-6db7-4fdb-8d04-9b9fd6ba8f10').
narrative_ontology:cs_reading_relation('0c80ff5d-6db7-4fdb-8d04-9b9fd6ba8f10', gendered_category_membership__biological_sex_reading, coexists_with).
narrative_ontology:cs_reading_relation('0c80ff5d-6db7-4fdb-8d04-9b9fd6ba8f10', gendered_category_membership__gender_identity_reading, influences).
narrative_ontology:cs_axiom('0c80ff5d-6db7-4fdb-8d04-9b9fd6ba8f10', foundational, recognition_constitutes_membership).
narrative_ontology:cs_axiom_status(recognition_constitutes_membership, holdable).
narrative_ontology:cs_axiom_grounding('0c80ff5d-6db7-4fdb-8d04-9b9fd6ba8f10', recognition_constitutes_membership, conventional).
narrative_ontology:cs_axiom('0c80ff5d-6db7-4fdb-8d04-9b9fd6ba8f10', secondary, conditional_inclusion_through_passing).
narrative_ontology:cs_axiom_status(conditional_inclusion_through_passing, holdable).
narrative_ontology:cs_axiom_grounding('0c80ff5d-6db7-4fdb-8d04-9b9fd6ba8f10', conditional_inclusion_through_passing, empirically_contingent).
narrative_ontology:cs_reference_frame('0c80ff5d-6db7-4fdb-8d04-9b9fd6ba8f10', sustained_social_role_recognition).
narrative_ontology:cs_drift_state('0c80ff5d-6db7-4fdb-8d04-9b9fd6ba8f10', contemporary_self_id_contestation, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('0c80ff5d-6db7-4fdb-8d04-9b9fd6ba8f10', '').
narrative_ontology:cs_kernel_id(gendered_category_membership__social_role_reading, gendered_category_membership).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gendered_category_membership__social_role_reading, unmarked_gender_conformers).
narrative_ontology:constraint_victim(gendered_category_membership__social_role_reading, trans_women).
narrative_ontology:constraint_victim(gendered_category_membership__social_role_reading, gender_nonconforming_people).
narrative_ontology:constraint_victim(gendered_category_membership__social_role_reading, cis_women_policed_for_femininity).
narrative_ontology:constraint_vindicates(gendered_category_membership__social_role_reading, gender_as_interactional_accomplishment).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Their membership is granted when enough people read their presentation as a woman and withheld when they do not. They carry the ongoing work of being legible: voice, dress, documents, history, disclosure strategy. Misrecognition is charged to them rather than to the person who misread them, and the need to be read as oneself is not something they can set aside, so there is no exit in which the demand for recognition stops applying.
narrative_ontology:constraint_stakeholder(gendered_category_membership__social_role_reading, trans_women, payer,
    powerless, biographical, identity_locked, national).

% Their presentation does not match the category they were assigned, so they are read as failing the role rather than filling it. They bear misrecognition, intrusive questions, and the demand to explain themselves in settings where conforming people are simply addressed. Some can reduce the cost by conforming in selected contexts, which is a partial and situational exit rather than a way out of the category system.
narrative_ontology:constraint_stakeholder(gendered_category_membership__social_role_reading, gender_nonconforming_people, payer,
    powerless, biographical, constrained, national).

% They are recognized as women, but recognition is conditional for them too: appearance, demeanor, motherhood, and professional affect are all assessed against a standard they did not write. They pay through sanctions that are less total than those borne by trans women but continuous, and they can usually meet the standard by effort, which is why their exit is constrained rather than locked.
narrative_ontology:constraint_stakeholder(gendered_category_membership__social_role_reading, cis_women_policed_for_femininity, payer,
    moderate, biographical, constrained, national).

% Their presentation is read as the default, so they receive correct category attribution without effort and without having to account for it. They move between contexts without being questioned, and the standard against which everyone else is read is modeled on them. They generally do not experience themselves as administering anything.
narrative_ontology:constraint_stakeholder(gendered_category_membership__social_role_reading, unmarked_gender_conformers, beneficiary,
    moderate, biographical, mobile, national).

% In each encounter they assess a stranger's category from appearance, voice, name, and context, and their aggregate judgments are the criterion nobody wrote. They hold the gate without a rulebook, bear the small cost of the assessment and the social cost of getting it wrong, and cannot choose to stop reading gender any more than they can stop reading language.
narrative_ontology:constraint_stakeholder(gendered_category_membership__social_role_reading, everyday_recognizers, agenda_setter,
    moderate, biographical, constrained, local).

% Clinicians, registries, and tribunals convert the interactional read into documented status. They decide when someone has supplied enough evidence of a sustained role, and they collect authority and fees from doing so. Their position narrows as self-declaration regimes expand, but they remain the point where the requirement to be read correctly becomes an official record.
narrative_ontology:constraint_stakeholder(gendered_category_membership__social_role_reading, medical_and_legal_gatekeepers, agenda_setter,
    institutional, generational, constrained, national).

% The recognition grid has two slots, so they are read as one of them or as a problem to be resolved. They have something to say about the criterion itself, but the public contest runs between self-declaration and birth markers, and both frames assume a binary answer. Their absence from the conversation is maintained by the shape of the question rather than by an explicit rule.
narrative_ontology:constraint_stakeholder(gendered_category_membership__social_role_reading, nonbinary_people, excluded,
    powerless, biographical, trapped, national).

% They study how category attribution is accomplished in interaction and document the requirement to be read correctly from the outside. They neither bear the costs nor collect the recognition dividend, and their analyses enter the public argument as evidence used by the other seats.
narrative_ontology:constraint_stakeholder(gendered_category_membership__social_role_reading, gender_studies_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gendered_category_membership__social_role_reading, diffuse).
narrative_ontology:fixing_cost_class(gendered_category_membership__social_role_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides shared, fast, low-negotiation category terms so that people can coordinate address, dress, intimacy, care, labor, and safety across encounters without settling each one from scratch; the recognition economy is the mechanism by which those terms are applied to new people.
% TRANSFER_FUNCTION: Moves legibility, safety, and unearned credibility toward those whose presentation is read without effort, and moves performance labor, documentation burden, and lost opportunity away from them onto those whose recognition must be earned; gatekeeping institutions convert the interactional read into formal status and collect authority from doing so.
% ABSENT_VOICES: Nonbinary people, whose existence the two-slot grid cannot register, and trans people whose recognition never arrives and who are therefore absent from inclusion debates structured around those who are read correctly. They would argue that the criterion itself (third-person recognition) is the problem rather than the threshold. They are not in the room: the public contest is between self-declaration and birth markers, and both frames keep the binary grid.
% DISAPPEARANCE_RATIONALE: If the recognition economy vanished overnight, address forms, dress expectations, intimate and medical care, sport and prison and shelter categories, marriage and kinship terms, and much of the division of labor would have to be re-solved from scratch; people would still read one another, but they would have to negotiate what the readings mean in each encounter. The payers would gain most; unmarked conformers and the gatekeeping institutions would lose the frictionless classification they currently receive.
% FOUNDING_PROBLEM: Human groups need a cheap, shared way to assign people to categories that predict bodies, histories, and expected behavior, so that care, intimacy, dress, address, and the division of labor can be coordinated without negotiation in every encounter.
% FOUNDING_PROBLEM_CORROBORATION: Sociological and ethnographic work from outside the benefiting parties (Garfinkel's study of Agnes, Kessler and McKenna, West and Zimmerman on doing gender) attests that the coordination problem is real and that its solution is enacted interactionally. Trans communities and gender-nonconforming people attest from the receiving end that the solution's cost has shifted onto those who must be read correctly. Feminist scholarship documents the parallel policing of cis women. Unmarked conformers, the beneficiary set, generally attest only that the arrangement is just how things are; whether the original problem remains live is disputed between those who say the binary form is now dispensable and those who say recognition is still needed.
narrative_ontology:disappearance_verdict(gendered_category_membership__social_role_reading, world_rearranges).
narrative_ontology:founding_problem_status(gendered_category_membership__social_role_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gendered_category_membership__social_role_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gendered_category_membership__social_role_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gendered_category_membership__social_role_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gendered_category_membership__social_role_reading_tests).
:- end_tests(gendered_category_membership__social_role_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low-to-moderate (0.42) because the constraint's cost is mostly borne as continuous performance labor, documentation, and lost credibility rather than as a transfer of resources; suppression is higher (0.55) because persistence depends on sanctioning failed recognition (mockery, misgendering, refusal of documents, violence) rather than on the satisfaction of participants. Theater is moderate and rising (0.30 at the end of the interval): the formal apparatus increasingly performs assessment whose outcome the interactional read has already determined, while the interaction does the actual work. Accessibility collapse (0.45) and resistance (0.55) are mid-range because partial alternatives exist (subcultural recognition, neutral presentation, relocation) and because the arrangement is actively contested from both the trans-inclusive and sex-based sides. The measurement series runs on one shared grid (0, 6, 12, 18, 24, 30) so every tracked metric is authored at every point: extraction and suppression requirement decline modestly as legal recognition expands, while theater rises as formal gatekeeping becomes procedural. The final values match the base properties.
 *
 * PERSPECTIVAL GAP:
 *   From the everyday recognizer's seat the constraint is ordinary courtesy: fast, mostly accurate classification that keeps interaction smooth, and the effort of getting it right is felt as politeness. From the trans woman's seat the same structure is a continuous examination she cannot decline, whose result is delivered by strangers and cannot be appealed. From the cis woman's seat recognition is granted but conditional, so the constraint appears as a demand she resents meeting. From the gatekeeper's seat it appears as care and professional judgment: deciding who has waited long enough to be certified. The engine computes these seats from power, exit, and role; the divergence is structural, not a matter of differing opinions about one experience.
 *
 * DIRECTIONALITY LOGIC:
 *   Unmarked gender conformers sit nearest the beneficiary end: the recognition economy delivers their category to them at no cost, and their presentation is the standard against which others are read. Trans women, gender-nonconforming people, and cis women policed for femininity sit near the target end: they pay performance labor, documentation costs, and lost credibility, and the failure mode (misrecognition) is charged to them rather than to the recognizer. Everyday recognizers are roughly symmetric: they administer the gate and also bear its cognitive and social costs, and they cannot opt out of reading. Medical and legal gatekeepers sit nearer the beneficiary side of the middle: they collect authority and fees from formalizing a judgment the interactional level has already made, though their authority shrinks as self-declaration regimes expand. Nonbinary people are excluded rather than coordinated: the grid has no slot for them, so their relationship to the constraint is target-side and trapped.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification guards against two errors. The first is reading the recognition economy as pure extraction: because it genuinely solves a coordination problem (shared category terms that let people coordinate care, intimacy, dress, and address without renegotiating every encounter), the pure-extraction reading would overstate the case and would mispredict that its disappearance would leave the world unchanged in every respect. The second is reading it as pure coordination: because inclusion is conditional and costs fall asymmetrically on those whose recognition is withheld, the pure-coordination reading would hide the extraction inside the performance requirement. Tangled rope holds both. The mandatrophy risk is drift toward a worn-out institutional shell: if the coordination function were served by other means while the gatekeeping remained, the constraint would be mostly theater. The rising theater ratio is the early signal of that drift, not yet its proof. The receipt surface records the corresponding facts: the recognition dividend is diffuse (no seat captures the performance labor) and the cost of fixing the interactional layer is prohibitive for any actor who could attempt it, which is why the arrangement persists even as its formal machinery becomes procedural.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the gendered_category_membership kernel. Where exactly do the sibling readings diverge from this one?',
    'Compare the three readings as separate constraints: each names a different criterion of membership (birth markers, self-declaration, third-person recognition), which relocates the gatekeeping authority and redistributes extraction across seats.',
    'The criterion changes who bears the cost: under the biological reading cost concentrates at the boundary and falls on those who cannot meet it; under the identity reading cost shifts to the gap between declaration and belief; under this reading cost is continuous performance. The readings are not interchangeable descriptions of one constraint.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-structure note: this story instantiates the social_role reading of the gendered_category_membership kernel.').

omega_variable(
    passing_conditionality,
    'How much of the extraction borne by trans women is the labor of being read correctly, and how much is the exclusion that follows failed recognition?',
    'Compare outcomes and time-use across people whose recognition succeeds and fails in matched settings, and across jurisdictions with different documentation requirements.',
    'If most of the cost is performance labor, the extraction is continuous and invisible; if most is exclusion after failed recognition, the extraction is thresholded and the relevant lever is the recognizer''s judgment rather than the payer''s performance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(passing_conditionality, empirical, 'Whether the cost is continuous performance or thresholded exclusion.').

omega_variable(
    victim_structure_ambiguity,
    'Does the recognition economy extract primarily from trans people, or does it also extract from cis women policed for femininity and from gender-nonconforming people generally?',
    'Compare sanction patterns across groups: the same conditional-recognition mechanism should produce correlated costs if it is one structure, and distinct profiles if the mechanism differs by group.',
    'If the mechanism is shared, the victim set is broad and the constraint is a general policing of performance; if it is specific to trans people, the extraction is a targeted exclusion and the broad victim list overstates the coalition.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_structure_ambiguity, conceptual, 'Whether the victim structure is one shared mechanism or a targeted exclusion.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression in this constraint structural (documents, institutions, sanctions) or internalized (the payer carries the requirement to be read correctly with them)?',
    'Post-exit suppression trajectory: if the self-assessment persists after the formal barrier is removed (self-declaration achieved), the suppression is partly internalized.',
    'If internalized, the measured suppression understates the constraint''s force, because the payer enforces the requirement on themselves after the external machinery is gone.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    gain_capture_ambiguity,
    'Does the recognition dividend accrue to unmarked gender conformers, to the gatekeeping institutions, or is it diffuse?',
    'Trace who would lose what if the recognition criterion were replaced: measure changes in credibility, administrative capacity, and access across the seats.',
    'If a seat captures the gains, the constraint is a capture story and the beneficiary is the extracting party; if the gains are diffuse, persistence is explained by distributed maintenance rather than by a concentrated interest.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_capture_ambiguity, empirical, 'Where the recognition dividend lands.').

omega_variable(
    cs_framing_interactional_vs_legal,
    'Is the kernel the interactional recognition economy or the legal-medical registration apparatus?',
    'Author the constraint under both framings and compare: the interactional framing yields practice-grounded, distributed authority; the legal framing yields a fixed-text kernel with institutional authority and extraction.',
    'The framings differ in authority grounding, in the presence of an interpretation layer, and in which seats bear the cost. This story adopts the interactional framing because the reading''s criterion is third-person recognition; the legal framing is the sibling identity reading''s terrain.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cs_framing_interactional_vs_legal, conceptual, 'Under-determination between interactional and legal framings of the kernel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gendered_category_membership__social_role_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gend_tr_t0, gendered_category_membership__social_role_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(gend_tr_t6, gendered_category_membership__social_role_reading, theater_ratio, 6, 0.2).
narrative_ontology:measurement(gend_tr_t12, gendered_category_membership__social_role_reading, theater_ratio, 12, 0.23).
narrative_ontology:measurement(gend_tr_t18, gendered_category_membership__social_role_reading, theater_ratio, 18, 0.26).
narrative_ontology:measurement(gend_tr_t24, gendered_category_membership__social_role_reading, theater_ratio, 24, 0.28).
narrative_ontology:measurement(gend_tr_t30, gendered_category_membership__social_role_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(gend_be_t0, gendered_category_membership__social_role_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(gend_be_t6, gendered_category_membership__social_role_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(gend_be_t12, gendered_category_membership__social_role_reading, base_extractiveness, 12, 0.47).
narrative_ontology:measurement(gend_be_t18, gendered_category_membership__social_role_reading, base_extractiveness, 18, 0.45).
narrative_ontology:measurement(gend_be_t24, gendered_category_membership__social_role_reading, base_extractiveness, 24, 0.43).
narrative_ontology:measurement(gend_be_t30, gendered_category_membership__social_role_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(gend_su_t0, gendered_category_membership__social_role_reading, suppression_requirement, 0, 0.7).
narrative_ontology:measurement(gend_su_t6, gendered_category_membership__social_role_reading, suppression_requirement, 6, 0.66).
narrative_ontology:measurement(gend_su_t12, gendered_category_membership__social_role_reading, suppression_requirement, 12, 0.62).
narrative_ontology:measurement(gend_su_t18, gendered_category_membership__social_role_reading, suppression_requirement, 18, 0.59).
narrative_ontology:measurement(gend_su_t24, gendered_category_membership__social_role_reading, suppression_requirement, 24, 0.57).
narrative_ontology:measurement(gend_su_t30, gendered_category_membership__social_role_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gendered_category_membership__social_role_reading, identity_coordination).
narrative_ontology:affects_constraint(gendered_category_membership__social_role_reading, gendered_category_membership__biological_sex_reading).
narrative_ontology:affects_constraint(gendered_category_membership__social_role_reading, gendered_category_membership__gender_identity_reading).

% DUAL FORMULATION NOTE:
% The gendered_category_membership kernel decomposes into three readings that share a referent (the category system) but differ in the criterion of membership: birth markers (biological_sex_reading), self-declaration (gender_identity_reading), and third-person recognition (this reading). The epsilon values differ because the cost structure differs: the biological reading concentrates cost at the boundary (who is admitted), the identity reading shifts cost to the recognition gap (being believed), and this reading spreads cost as continuous performance. Linked as a family so contamination analysis can trace how shifts in one reading's legitimacy propagate to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
