% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_kernel__survival_competence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_kernel__survival_competence_reading, []).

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
 *   constraint_id: catastrophe_memory_kernel__survival_competence_reading
 *   human_readable: Mourning Practice as Transmission of Survival Competence
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   Communities that have survived catastrophe keep a mourning complex: a
 *   calendar of memorial days, burial and lament practices, songs, fasts, and
 *   obligations to the dead. This story is one reading of that kernel: the
 *   reading that the complex is a transmission apparatus for adaptive
 *   capacity, rehearsing and storing the response patterns that let a
 *   community survive the next persecution. The coordination is real: the
 *   ritual stores a repertoire (whom to turn to, when to hide, how to share
 *   under threat, how to keep a common calendar across a dispersed
 *   population) in a form that survives the loss of archives, buildings, and
 *   language, and that can be performed anywhere by anyone without a text.
 *   The extraction is equally real and rides on the same acts: the boundary
 *   maintenance that keeps the repertoire intact is borne by those with the
 *   least exit, the women who carry the labor, the children who are rehearsed
 *   before they can consent, and the members who would assimilate and find
 *   their grief unauthorized or their choice named as a second death. The
 *   claim is a tangled rope: a genuine coordination function and an
 *   asymmetric extraction through one structure. This is ONE reading of the
 *   kernel; the sibling readings are other constraints with their own
 *   epsilons and are not folded into this one.
 *
 * KEY AGENTS:
 *   - communal_elders_and_liturgists: agenda-setter and custodian (institutional/constrained) - administer the calendar, the liturgy, and the archive of what is remembered
 *   - survivor_descendants: primary beneficiary (organized/identity_locked) - receive the transmitted repertoire and the mutual-aid obligations bundled with it
 *   - assimilating_members: payer (moderate/constrained) - bear the boundary costs; their grief is unauthorized and their exit is mourned as a death
 *   - women_ritual_laborers: payer (powerless/trapped) - carry the daily labor of washing the dead, cooking for mourners, wailing, and teaching children the songs
 *   - child_initiates: payer (powerless/constrained) - are rehearsed into catastrophe-response patterns before they can evaluate them
 *   - host_state_authorities: secondary agenda-setter (institutional/mobile) - set the toleration regime, from bans on public lament to recognition of memorial days
 *   - memory_dissidents: excluded (moderate/constrained) - object to grief being conscripted into a survival curriculum
 *   - comparative_memory_scholars: analytical observer (analytical/analytical) - compare the complex across traditions without standing in its grief
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_kernel__survival_competence_reading, 0.44).
domain_priors:suppression_score(catastrophe_memory_kernel__survival_competence_reading, 0.4).
domain_priors:theater_ratio(catastrophe_memory_kernel__survival_competence_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_kernel__survival_competence_reading, extractiveness, 0.44).
narrative_ontology:constraint_metric(catastrophe_memory_kernel__survival_competence_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(catastrophe_memory_kernel__survival_competence_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_kernel__survival_competence_reading, accessibility_collapse, 0.34).
narrative_ontology:constraint_metric(catastrophe_memory_kernel__survival_competence_reading, resistance, 0.36).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_kernel__survival_competence_reading, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_kernel__survival_competence_reading, "Mourning Practice as Transmission of Survival Competence").
narrative_ontology:topic_domain(catastrophe_memory_kernel__survival_competence_reading, "religious_studies/collective_memory/ritual_practice").

domain_priors:requires_active_enforcement(catastrophe_memory_kernel__survival_competence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_kernel__survival_competence_reading, '333a1df7-4881-49e3-8857-3cc108cc7dc7').
narrative_ontology:cs_kernel_codification('333a1df7-4881-49e3-8857-3cc108cc7dc7', fixed_text).
narrative_ontology:cs_authority_grounding('333a1df7-4881-49e3-8857-3cc108cc7dc7', lineage).
narrative_ontology:cs_interpretation_layer_present('333a1df7-4881-49e3-8857-3cc108cc7dc7').
narrative_ontology:cs_reading_relation('333a1df7-4881-49e3-8857-3cc108cc7dc7', catastrophe_memory_kernel__boundary_maintenance_reading, influences).
narrative_ontology:cs_reading_relation('333a1df7-4881-49e3-8857-3cc108cc7dc7', catastrophe_memory_kernel__symbol_continuity_reading, coexists_with).
narrative_ontology:cs_reading_relation('333a1df7-4881-49e3-8857-3cc108cc7dc7', catastrophe_memory_kernel__trauma_encoding_reading, coexists_with).
narrative_ontology:cs_axiom('333a1df7-4881-49e3-8857-3cc108cc7dc7', foundational, mourning_rehearses_response_repertoire).
narrative_ontology:cs_axiom_status(mourning_rehearses_response_repertoire, holdable).
narrative_ontology:cs_axiom_grounding('333a1df7-4881-49e3-8857-3cc108cc7dc7', mourning_rehearses_response_repertoire, empirically_contingent).
narrative_ontology:cs_axiom('333a1df7-4881-49e3-8857-3cc108cc7dc7', secondary, boundary_costs_are_instrumental_to_survival).
narrative_ontology:cs_axiom_status(boundary_costs_are_instrumental_to_survival, holdable).
narrative_ontology:cs_axiom_grounding('333a1df7-4881-49e3-8857-3cc108cc7dc7', boundary_costs_are_instrumental_to_survival, instrumental).
narrative_ontology:cs_reference_frame('333a1df7-4881-49e3-8857-3cc108cc7dc7', mourning_as_transmission_apparatus).
narrative_ontology:cs_drift_state('333a1df7-4881-49e3-8857-3cc108cc7dc7', post_emancipation_commemorative_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('333a1df7-4881-49e3-8857-3cc108cc7dc7', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_kernel__survival_competence_reading, catastrophe_memory_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_kernel__survival_competence_reading, survivor_descendants).
narrative_ontology:constraint_beneficiary(catastrophe_memory_kernel__survival_competence_reading, communal_elders_and_liturgists).
narrative_ontology:constraint_victim(catastrophe_memory_kernel__survival_competence_reading, assimilating_members).
narrative_ontology:constraint_victim(catastrophe_memory_kernel__survival_competence_reading, women_ritual_laborers).
narrative_ontology:constraint_victim(catastrophe_memory_kernel__survival_competence_reading, child_initiates).
narrative_ontology:constraint_vindicates(catastrophe_memory_kernel__survival_competence_reading, memory_is_survival_infrastructure).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the commemorative calendar: which catastrophes are recited on which days, who leads the mourning, who may be buried in the community's ground, which children are enrolled in the transmission. The office is inherited and its authority rests on continuity with the founding mourners. They are themselves exposed when the community is attacked, and they cannot easily resign without a successor. They set the terms under which grief is performed in public.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__survival_competence_reading, communal_elders_and_liturgists, agenda_setter,
    institutional, generational, constrained, national).

% Receive the transmitted repertoire: which households to turn to in a crisis, who owes whom mutual aid, which dates require presence, how to hide, flee, ransom, or petition. The competence is exercised in actual emergencies, but it comes bundled with obligations and with the expectation that they remain inside the network. Leaving would mean losing the frame in which their dead are mourned and their family history is intelligible.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__survival_competence_reading, survivor_descendants, beneficiary,
    organized, generational, identity_locked, continental).

% Wish to live outside the mourning community or in a looser relation to it. They bear the boundary costs: mourning refused for their dead if they marry out or convert, shunning, inheritance pressure, the naming of their choice as a second death. Some leave entirely and lose access both to the repertoire and to the mutual aid that goes with it. Their grief is not authorized in the terms the community uses.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__survival_competence_reading, assimilating_members, payer,
    moderate, biographical, constrained, regional).

% Carry the daily labor that keeps the repertoire alive: preparing the dead, washing and watching, cooking for the mourning household, leading the wailing, teaching children the songs and stories. The transmission runs through their hands more than through the official liturgy, yet the offices of authority are largely closed to them. Their time is the substrate of the practice, and the practices they carry are the first dropped under economic pressure.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__survival_competence_reading, women_ritual_laborers, payer,
    powerless, biographical, trapped, local).

% Are taught the stories, songs, and responses before they can evaluate them: when to hide, whom to trust, what to do at the door, how to fast, how to mourn. The rehearsal is pitched to their fear and is often deliberately frightening, because the adults believe the danger is real and the lesson must stick. They inherit the repertoire as a bodily disposition before they inherit it as a belief.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__survival_competence_reading, child_initiates, payer,
    powerless, biographical, constrained, local).

% Set the terms under which public mourning is legal: whether processions are permitted, whether the community may bury its own dead, whether the commemorative day is a holiday or sedition. They have done both within the same century - banning public lament and restricting funeral expenditure, conscripting the community for collective punishment, and later recognizing the memorial day as civic heritage. They take no part in the liturgy.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__survival_competence_reading, host_state_authorities, agenda_setter,
    institutional, generational, mobile, national).

% Speak from inside or at the edge of the community and object to the terms of the mourning: that grief is conscripted into a survival curriculum, that the dead are used as instructors, that women's labor is invisible, that boundary costs are called sanctity. Some want mourning without the pedagogy, some want the pedagogy without the boundary. They are usually given no place in the liturgy and are sometimes shunned. They are not outside the grief; they are excluded from its authorized voice.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__survival_competence_reading, memory_dissidents, excluded,
    moderate, biographical, constrained, regional).

% Study the mourning complex from outside as one case among many, comparing it with Armenian, Huguenot, Romani, Sikh, and Buddhist commemoration. They can describe the transmission mechanisms and the boundary costs, but they have no standing in the community's grief and no authority over its liturgy. Their work is used both by the community's defenders and by its critics.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__survival_competence_reading, comparative_memory_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_kernel__survival_competence_reading, diffuse).
narrative_ontology:fixing_cost_class(catastrophe_memory_kernel__survival_competence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves and transmits a response repertoire across generations when the carriers may be killed and the archive may be destroyed: it stores evacuation routes, kin obligations, mutual-aid triggers, calendrical coordination for dispersed households, and psychological stamina for catastrophe in embodied, repeatable practice that needs no text, no building, and no central authority to be performed.
% TRANSFER_FUNCTION: Moves grief, labor, attention, and status into competence and continuity: the labor of mourning becomes mutual-aid obligations; the memory of the dead becomes the authority of the custodians; the time and fear of children become transmitted dispositions; the household's observance becomes the community's calendar.
% ABSENT_VOICES: Assimilating members and internal dissidents are structurally muted inside the ritual frame - they may be shunned, or their grief may be refused mourning altogether - and those who have left entirely cannot be heard at all. Their testimony would be that the same ritual which transmits survival competence also transmits the fear that makes survival seem to require perpetual enmity. The persecuting power is not a party to the practice but sets its conditions.
% DISAPPEARANCE_RATIONALE: If the mourning cycle and its pedagogical apparatus vanished overnight, the community would lose the storage medium for its response repertoire (mutual-aid triggers, kin obligations, calendrical coordination) and the custodians would lose the office the calendar sustains. Grief would be individualized and privatized, assimilating members would face far fewer boundary costs, and the women who carry the labor would be released from it. Some competence would survive in families and in general civic institutions, but the cross-generational transmission mechanism would be broken within a generation.
% FOUNDING_PROBLEM: To preserve and transmit the operational repertoire for surviving persecution across generations that may lose their archives, their language, and their homes.
% FOUNDING_PROBLEM_CORROBORATION: The custodians attest that the problem is still live, but they are beneficiaries of the answer. Outside the beneficiary set: historians of diaspora and minority memory (Jewish, Armenian, Huguenot, Romani, Sikh cases), anthropologists of disaster ritual, and the state archives that record both the bans and the recognitions support the transmission account; assimilating members and dissidents attest that the boundary costs are real and that the survival framing may now be identity maintenance rather than competence. No single source settles whether the founding problem is live or dead, which is why the status is contested.
narrative_ontology:disappearance_verdict(catastrophe_memory_kernel__survival_competence_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_kernel__survival_competence_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_kernel__survival_competence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_kernel__survival_competence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_kernel__survival_competence_reading, 0.44, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_kernel__survival_competence_reading_tests).
:- end_tests(catastrophe_memory_kernel__survival_competence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.44: the mourning complex imposes real costs (labor, restricted marriage and social options, conscripted grief) while delivering a real good (a transmitted repertoire, mutual-aid obligations, calendrical coordination of dispersed households). Suppression is 0.40 because the boundary is enforced by shunning, by refusing mourning to the dead of those who leave, and by inheritance pressure, not because the practice is simply loved. Theater is 0.28: the liturgy is functional, but a growing share of activity is commemorative performance rather than rehearsal. Accessibility collapse is 0.34: assimilation, civic commemoration, and secular mourning are real and available alternatives, which is why the constraint must be maintained by boundary work rather than by the impossibility of exit. Resistance is 0.36: reformers, dissidents, and assimilating members push against the terms of the mourning. The Boltzmann coordination type is information_standard because this reading treats the complex as an encoding and retrieval protocol for a repertoire that must survive the destruction of archives, buildings, and language; the identity and attachment functions are carried along by the protocol rather than being its point. The measurement series run on one shared grid (0, 20, 40, 60, 80, 100, 120) and trace a full cycle rather than a monotone drift: persecution (high suppression, low theater), emancipation and assimilation (suppression falls, boundary costs become salient, extraction and theater rise), catastrophe (suppression and extraction spike as the boundary re-tightens), and commemorative revival (extraction eases, theater rises as memory becomes heritage). The oscillation is not noise: the intermittent re-tightening is itself part of how the repertoire is refreshed. The suppression_requirement series is authored because enforcement capacity is exactly what this story tracks - the ban, the shunning, the herem, and the state recognition are the same machinery in different phases.
 *
 * PERSPECTIVAL GAP:
 *   From the custodian's seat the mourning complex is a trust: the repertoire is fragile, the boundary is protective, and the costs are the price of survival. From the assimilating member's seat the same structure is a court: grief is licensed or refused, and the price is paid by those who never set the terms. From the women's seat the practice is simultaneously the vehicle of transmission and the structure that keeps the offices of authority out of their hands. From the child's seat it is a rehearsal conducted on them before they can consent. From the state's seat it is a governance object, at times sedition and at times heritage. The engine computes these per-seat divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   survivor_descendants are declared beneficiaries because the transmitted repertoire is a resource they actually deploy in emergencies; they are identity_locked, which pushes effective directionality toward the target end despite the beneficiary role, since exit would mean losing the frame in which their dead are mourned. communal_elders_and_liturgists are beneficiaries in the register of authority: the calendar reproduces their office. assimilating_members, women_ritual_laborers, and child_initiates are declared victims because the boundary costs land on them - unauthorized grief, invisible labor, early rehearsal. Their exit options differentiate them: women are trapped by gender and economic dependence, children are constrained by minority, assimilating members are constrained by shunning and inheritance. host_state_authorities are neither beneficiary nor victim: they set the toleration regime and can change it, so they sit near the mobile end. The derivation chain handles all of this from the declarations, so no directionality override is authored.
 *
 * MANDATROPHY ANALYSIS:
 *   Reading only the boundary costs (shunning, unauthorized grief, gendered labor) would produce a snare: identifiable victims, active enforcement, suppressed exit. Reading only the mutual aid and the repertoire actually deployed in emergencies would produce a rope. The tangled-rope claim is that the same acts do both - the calendar that constrains members is the calendar that coordinates dispersed households, and the boundary that excludes the assimilating member is the boundary that preserves the repertoire through a purge. The omega on competence-versus-trauma content is the test: if the transmitted content is trauma rather than competence, the coordination story is cover and the type moves toward snare; if it is competence, the extraction is the price of a real good. The omega on receipt capture tests the second mandatrophy risk, reading elite capture into what may be a household public good.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this survival-competence reading and its sibling readings of the catastrophe-memory kernel located?',
    'Read the sibling stories (symbol continuity, trauma encoding, boundary maintenance) against the same evidence and check whether each reading''s account of the transmitted content predicts different observable outcomes in communities that reformed their mourning.',
    'If the readings differ only in emphasis they are perspectives on one constraint; if they predict different outcomes each is a distinct constraint with its own epsilon. This story takes the latter position and authors its own beneficiary/victim structure accordingly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This is one reading of catastrophe_memory_kernel: the ritual''s operative content is adaptive competence, where the siblings hold it is symbolic continuity, encoded trauma, or group boundary.').

omega_variable(
    competence_vs_trauma_content,
    'Does the mourning rehearsal transmit operational competence (regulation, response repertoire) or trauma (dysregulated warning)?',
    'Follow cohorts across a real emergency: measure whether those most deeply inscribed in the ritual respond with organized mutual aid, evacuation, and petitioning, or with freeze, panic, and hypervigilance; a post-exit suppression trajectory distinguishes carried trauma from carried competence.',
    'If trauma dominates, this reading collapses into the trauma_encoding sibling and the extractiveness should move toward snare; if competence dominates, trauma is the failure mode of the transmission rather than its content.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(competence_vs_trauma_content, empirical, 'Competence versus trauma as the transmitted content.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression borne by members structural or internalized?',
    'Post-exit suppression trajectory: if the shunning ends but the guilt, the fear at the door, and the sense of being watched for disloyalty persist, the suppression is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure and the constraint is more extractive than the authored epsilon suggests, especially for identity-locked descendants.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural (shunning, inheritance, bans) versus internalized (guilt, fear) suppression.').

omega_variable(
    survival_function_liveness,
    'Is the survival-competence function still live, or has the practice become commemorative theater that transmits identity without a repertoire?',
    'Compare the repertoire actually exercised in recent emergencies (mutual aid activation, evacuation, ransom, petition) with the repertoire recited in the liturgy.',
    'If the repertoire is recited but never exercised, the constraint drifts toward piton and theater should be raised; if it is exercised, the tangled-rope reading holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(survival_function_liveness, empirical, 'Whether the transmitted repertoire is still operational or has become commemorative.').

omega_variable(
    receipt_capture_ambiguity,
    'Does the custodial institution capture the gains of the mourning complex, or do the gains accrue diffusely to households?',
    'Trace who gains in a crisis: if institutional authority increases with each catastrophe while household survival is unchanged, the receipt is captured; if mutual aid obligations are what actually activate, the receipt is diffuse.',
    'If captured, the claimed tangled rope moves toward snare; if diffuse, it stays a hybrid with a genuine coordination core. This story authors diffuse but the question is not settled by the evidence.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(receipt_capture_ambiguity, conceptual, 'Whether the receipt of the constraint''s gains is captured by the custodial seat or diffuse across households.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_kernel__survival_competence_reading, 0, 120).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_kernel__survival_competence_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_kernel__survival_competence_reading, theater_ratio, 20, 0.2).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_kernel__survival_competence_reading, theater_ratio, 40, 0.31).
narrative_ontology:measurement(cata_tr_t60, catastrophe_memory_kernel__survival_competence_reading, theater_ratio, 60, 0.24).
narrative_ontology:measurement(cata_tr_t80, catastrophe_memory_kernel__survival_competence_reading, theater_ratio, 80, 0.33).
narrative_ontology:measurement(cata_tr_t100, catastrophe_memory_kernel__survival_competence_reading, theater_ratio, 100, 0.3).
narrative_ontology:measurement(cata_tr_t120, catastrophe_memory_kernel__survival_competence_reading, theater_ratio, 120, 0.28).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_kernel__survival_competence_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_kernel__survival_competence_reading, base_extractiveness, 20, 0.38).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_kernel__survival_competence_reading, base_extractiveness, 40, 0.47).
narrative_ontology:measurement(cata_be_t60, catastrophe_memory_kernel__survival_competence_reading, base_extractiveness, 60, 0.52).
narrative_ontology:measurement(cata_be_t80, catastrophe_memory_kernel__survival_competence_reading, base_extractiveness, 80, 0.41).
narrative_ontology:measurement(cata_be_t100, catastrophe_memory_kernel__survival_competence_reading, base_extractiveness, 100, 0.43).
narrative_ontology:measurement(cata_be_t120, catastrophe_memory_kernel__survival_competence_reading, base_extractiveness, 120, 0.44).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_memory_kernel__survival_competence_reading, suppression_requirement, 0, 0.46).
narrative_ontology:measurement(cata_su_t20, catastrophe_memory_kernel__survival_competence_reading, suppression_requirement, 20, 0.42).
narrative_ontology:measurement(cata_su_t40, catastrophe_memory_kernel__survival_competence_reading, suppression_requirement, 40, 0.28).
narrative_ontology:measurement(cata_su_t60, catastrophe_memory_kernel__survival_competence_reading, suppression_requirement, 60, 0.52).
narrative_ontology:measurement(cata_su_t80, catastrophe_memory_kernel__survival_competence_reading, suppression_requirement, 80, 0.34).
narrative_ontology:measurement(cata_su_t100, catastrophe_memory_kernel__survival_competence_reading, suppression_requirement, 100, 0.37).
narrative_ontology:measurement(cata_su_t120, catastrophe_memory_kernel__survival_competence_reading, suppression_requirement, 120, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_kernel__survival_competence_reading, information_standard).
narrative_ontology:affects_constraint(catastrophe_memory_kernel__survival_competence_reading, catastrophe_memory_kernel__boundary_maintenance_reading).
narrative_ontology:affects_constraint(catastrophe_memory_kernel__survival_competence_reading, catastrophe_memory_kernel__symbol_continuity_reading).
narrative_ontology:affects_constraint(catastrophe_memory_kernel__survival_competence_reading, catastrophe_memory_kernel__trauma_encoding_reading).

% DUAL FORMULATION NOTE:
% The catastrophe_memory family decomposes the colloquial label 'ritual mourning' into four structurally distinct claims about what commemoration does. Each has its own epsilon, beneficiary/victim structure, and classification: survival competence (moderate extraction with a real coordination core), boundary maintenance (higher suppression, boundary costs central), symbol continuity (low extraction, identity as the good), trauma encoding (high extraction if the transmitted content is dysregulation). Linking them as a family preserves the shared kernel without averaging their epsilons.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
