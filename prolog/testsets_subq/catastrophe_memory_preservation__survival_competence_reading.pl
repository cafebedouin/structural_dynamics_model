% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_preservation__survival_competence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_preservation__survival_competence_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: catastrophe_memory_preservation__survival_competence_reading
 *   human_readable: Catastrophe Commemoration as Intergenerational Threat-Recognition Transmission
 *   domain: religious studies / collective memory / ritual practice
 *
 * SUMMARY:
 *   Catastrophe commemoration is a recurring collective practice in which
 *   communities rehearse what happened, what preceded it, and what response
 *   kept people alive. It fuses mourning (naming the dead, sitting with
 *   grief) with drill (evacuation routes, hazard cues, preparedness mandates,
 *   retold survival decisions). This story instantiates the
 *   survival-competence reading of the catastrophe_memory kernel: the
 *   transmitted content is operational, not merely symbolic, so the practice
 *   is a genuine multi-generational threat-recognition system. It is not a
 *   pure coordination mechanism. Participation is socially compelled, the
 *   grief labor falls unevenly, and the institutional seats that administer
 *   the calendar, curricula, and drills accumulate legitimacy and budget.
 *   Hence tangled_rope: real coordination (hazard recognition carried where
 *   no other institution carries it) entangled with real extraction
 *   (autonomy, attention, and affect taken from present participants, partly
 *   for a future that cannot be consulted).
 *
 * KEY AGENTS:
 *   - commemoration_councils: agenda setter (institutional/constrained) â administers calendar, liturgy, curriculum, and drill schedule
 *   - civil_defense_authorities: beneficiary + secondary agenda setter (institutional/mobile) â converts commemoration into preparedness legitimacy and budget
 *   - elder_survivors_witnesses: payer + beneficiary (organized/constrained) â bear the retelling that carries the recognition
 *   - obligated_young_participants: payer (moderate/constrained) â bear time, attention, and affective labor for a future benefit
 *   - future_generation_survivors: beneficiary (powerless/trapped) â inherit the competence and the hazard; cannot consent or revise
 *   - mourners_resisting_drillification: excluded (powerless/constrained) â object to grief being scheduled as exercise; no seat on the council
 *   - memory_and_ritual_scholars: analytical observer (analytical/analytical) â test whether operational content survives transmission
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_preservation__survival_competence_reading, 0.64).
domain_priors:suppression_score(catastrophe_memory_preservation__survival_competence_reading, 0.52).
domain_priors:theater_ratio(catastrophe_memory_preservation__survival_competence_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_preservation__survival_competence_reading, extractiveness, 0.64).
narrative_ontology:constraint_metric(catastrophe_memory_preservation__survival_competence_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(catastrophe_memory_preservation__survival_competence_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_preservation__survival_competence_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(catastrophe_memory_preservation__survival_competence_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_preservation__survival_competence_reading, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_preservation__survival_competence_reading, "Catastrophe Commemoration as Intergenerational Threat-Recognition Transmission").
narrative_ontology:topic_domain(catastrophe_memory_preservation__survival_competence_reading, "religious studies / collective memory / ritual practice").

domain_priors:requires_active_enforcement(catastrophe_memory_preservation__survival_competence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_preservation__survival_competence_reading, '12061310-acf1-44ae-93d9-71e101da8a9f').
narrative_ontology:cs_kernel_codification('12061310-acf1-44ae-93d9-71e101da8a9f', fixed_text).
narrative_ontology:cs_authority_grounding('12061310-acf1-44ae-93d9-71e101da8a9f', lineage).
narrative_ontology:cs_interpretation_layer_present('12061310-acf1-44ae-93d9-71e101da8a9f').
narrative_ontology:cs_reading_relation('12061310-acf1-44ae-93d9-71e101da8a9f', catastrophe_memory_preservation__mourning_practice_reading, forecloses).
narrative_ontology:cs_reading_relation('12061310-acf1-44ae-93d9-71e101da8a9f', catastrophe_memory_preservation__hybrid_atrophy_reading, influences).
narrative_ontology:cs_axiom('12061310-acf1-44ae-93d9-71e101da8a9f', foundational, operational_threat_recognition_survives_transmission).
narrative_ontology:cs_axiom_status(operational_threat_recognition_survives_transmission, holdable).
narrative_ontology:cs_axiom_grounding('12061310-acf1-44ae-93d9-71e101da8a9f', operational_threat_recognition_survives_transmission, empirically_contingent).
narrative_ontology:cs_axiom('12061310-acf1-44ae-93d9-71e101da8a9f', foundational, present_burden_is_justified_by_inherited_survival_capacity).
narrative_ontology:cs_axiom_status(present_burden_is_justified_by_inherited_survival_capacity, holdable).
narrative_ontology:cs_axiom_grounding('12061310-acf1-44ae-93d9-71e101da8a9f', present_burden_is_justified_by_inherited_survival_capacity, instrumental).
narrative_ontology:cs_reference_frame('12061310-acf1-44ae-93d9-71e101da8a9f', embodied_intergenerational_rehearsal).
narrative_ontology:cs_drift_state('12061310-acf1-44ae-93d9-71e101da8a9f', contemporary_professionalized_commemoration, gap(practice_drift, minor, false)).
narrative_ontology:cs_created_at('12061310-acf1-44ae-93d9-71e101da8a9f', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_preservation__survival_competence_reading, catastrophe_memory_preservation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_preservation__survival_competence_reading, future_generation_survivors).
narrative_ontology:constraint_beneficiary(catastrophe_memory_preservation__survival_competence_reading, civil_defense_authorities).
narrative_ontology:constraint_victim(catastrophe_memory_preservation__survival_competence_reading, obligated_young_participants).
narrative_ontology:constraint_victim(catastrophe_memory_preservation__survival_competence_reading, elder_survivors_witnesses).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(catastrophe_memory_preservation__survival_competence_reading, elder_survivors_witnesses).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the commemorative calendar, the liturgy, the museum and curriculum partnerships, and the drill schedule that runs alongside the mourning. Sets what counts as proper remembrance and which operational elements stay in the program. Exit is constrained: the council inherits a text and a set of obligations it can interpret but cannot abandon without losing its mandate.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__survival_competence_reading, commemoration_councils, agenda_setter,
    institutional, generational, constrained, national).

% Receives a prepared, affectively charged audience every year and converts it into preparedness legitimacy: evacuation drills ride on the commemoration, and budget and authority follow. It contributes hazard expertise and logistics but does not carry the grief. It could decouple and run exercises independently, which is why its stake in the ritual is instrumental rather than constitutive.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__survival_competence_reading, civil_defense_authorities, beneficiary,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_preservation__survival_competence_reading, civil_defense_authorities, agenda_setter).

% Bear the retelling. They are asked, year after year, to describe what they saw so that the next generation can recognize it. They benefit from the transmission, since their experience becomes usable, and they pay for it, since the retelling rehearses loss and their authority is tied to a role that requires it. Exit would mean relinquishing the role and the continuity it promises.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__survival_competence_reading, elder_survivors_witnesses, payer,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_preservation__survival_competence_reading, elder_survivors_witnesses, beneficiary).

% Attend because families, schools, and employers expect it, and because the drill is scheduled inside the commemoration. They give time, attention, and affective labor to a transmission whose benefit lands on people who do not exist yet. They can opt out only at social cost, and the content is not theirs to revise.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__survival_competence_reading, obligated_young_participants, payer,
    moderate, biographical, constrained, local).

% Not present. They inherit whatever threat recognition survives the retellings, and they inherit the hazard itself. They cannot consent to the burdens accepted on their behalf, cannot revise the content, and have no exit from the risk. Powerless by construction: everything done for them is done without them.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__survival_competence_reading, future_generation_survivors, beneficiary,
    powerless, generational, trapped, regional).

% Lost family in the catastrophe and object to their grief being scheduled as a preparedness exercise. They want the mourning left un-instrumentalized. They hold no seat on the council and are heard mainly as dissent in the audience; their objection is not that memory should stop but that it should not be conscripted.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__survival_competence_reading, mourners_resisting_drillification, excluded,
    powerless, biographical, constrained, local).

% Study whether commemorative practice carries operational content or only identity. They have no stake in either outcome and no exit constraints: they can compare communities, read archives, and test retention across generations. Their seat is where the readings of the kernel are adjudicated in the literature.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__survival_competence_reading, memory_and_ritual_scholars, observer,
    analytical, biographical, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_preservation__survival_competence_reading, civil_defense_authorities).
narrative_ontology:fixing_cost_class(catastrophe_memory_preservation__survival_competence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Carries hazard recognition across generations that would otherwise face a rare lethal threat with no first-hand memory: what the catastrophe looked like, which precursors preceded it, which responses kept people alive, which warnings were ignored. Survivors die; the practice is the transmission channel.
% TRANSFER_FUNCTION: Moves time, attention, affect, and money from present participants into a transmission chain encoded in liturgy, testimony, curricula, and drill; institutional legitimacy and budget flow to the bodies that administer the calendar and the exercise.
% ABSENT_VOICES: The unborn, who bear the burdens and cannot consent or revise; the dead, who cannot be asked what they wanted remembered; mourners who reject the conversion of grief into exercise and are heard only as dissent in the audience. The excluded seat in the room is the resisting mourner; the unborn have no seat at all.
% DISAPPEARANCE_RATIONALE: If the commemorative practice and its embedded drill vanished overnight, the transmission channel would be gone: hazard recognition would revert to archives, formal emergency management, and personal study, losing the embodied, affectively charged, intergenerational rehearsal that makes recognition fast under stress. Under this reading the loss is substantial and would surface as degraded recognition in the first generation that no longer rehearses.
% FOUNDING_PROBLEM: Catastrophic experience is not directly inheritable. Survivors die, and generations that never saw the event systematically discount a rare hazard. A practice was needed that could carry recognition of the threat across the generational boundary that erases first-hand memory.
% FOUNDING_PROBLEM_CORROBORATION: Survivor testimony and community witnesses attest the problem from inside. Corroboration from outside the benefiting parties comes from hazard and memory research documenting the decay of preparedness past the second generation after an event, and from the observed pattern that commemoration without rehearsal becomes ceremonial. The commemoration councils and civil defense authorities also attest it, but both benefit from the arrangement's legitimacy, so their attestation is discounted.
narrative_ontology:disappearance_verdict(catastrophe_memory_preservation__survival_competence_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_preservation__survival_competence_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_preservation__survival_competence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_preservation__survival_competence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_preservation__survival_competence_reading, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_preservation__survival_competence_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(catastrophe_memory_preservation__survival_competence_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(catastrophe_memory_preservation__survival_competence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored high (0.64 at the end of the interval) because participation is genuinely costly: time, affective labor, money, and the subordination of personal grief to a scheduled program. Suppression (0.52) is moderate rather than high because compliance is social and familial rather than coercive; absence brings disapproval and loss of standing, not penalty. Theater ratio (0.38) is authored honestly: a substantial share of the practice is ceremonial display (speeches, institutional representation, curated narrative), but testimony and rehearsal remain functional, which is why the claim is tangled_rope rather than piton. Accessibility collapse (0.40) is moderate: secular preparedness education and archives exist as alternatives, but they are less affectively sticky and carry no intergenerational obligation. Resistance (0.30) is real but poorly organized, mostly from mourners who object to drillification. The measurement series share one time grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the councils' and civil defense seats, the arrangement is a coordination success: an annual mechanism that produces prepared citizens. From the young participants' seat, the same structure is an obligation to spend attention and grief on a benefit they will not live to collect. From the survivor's seat it is both duty and wound. From the future seat nothing is visible at all: the benefit is real only if the transmission works, and no one at the table can check it.
 *
 * DIRECTIONALITY LOGIC:
 *   Future generations are the structural beneficiary of the transmission (low d), and civil defense authorities collect the present legitimacy (low d). Young participants and survivor-witnesses are the targets (high d): they pay, and their exit is constrained. Survivors are declared victims because the retelling costs them, but they also benefit from it, so an override on the organized atom sets d to 0.45 rather than the near-target value the victim declaration alone would yield. Mourners who resist drillification are excluded rather than coordinated: they are inside the audience and outside the agenda. Scholars sit at analytical, with no stake either way.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (intransmissible catastrophe experience) is still live, so the constraint is not mandatrophic: the mandate has not outlived its function. The misclassification risk runs the other way. If the operational half were absent, the same practice would be a snare or piton dressed as preparedness, extracting grief labor while delivering identity only. The tangled_rope classification holds the coordination and extraction halves together and forces the evidence question (the omega on operational versus symbolic content) rather than settling it by label. The rising theater ratio, 0.25 to 0.38 across the interval, is the drift signal: if it crosses 0.5 while operational content falls, the constraint decays toward piton. Fixing cost is authored prohibitive under this reading, since there is no cheap substitute for a channel that takes generations to build.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    operational_versus_symbolic_content,
    'Does the transmitted content change behavior under hazard, or does it preserve identity and continuity without operational effect?',
    'Compare hazard-response performance (precursor identification, recognition latency, evacuation compliance) between communities with strong ritual continuity and matched communities without it, controlling for exposure, wealth, and formal drill exposure; test second- and third-generation participants against first-generation survivor benchmarks.',
    'If operational content is nil, this reading collapses into the mourning_practice_reading: the coordination half of the tangled_rope disappears and the constraint becomes identity coordination extracting grief labor from participants.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(operational_versus_symbolic_content, empirical, 'Kernel contest: operational transfer versus symbolic continuity.').

omega_variable(
    atrophy_under_modernity,
    'Has the operational component decayed under modernity so that mourning is the only surviving function?',
    'Decompose the practice''s activity over time into mourning, identity, and operational rehearsal components (theater_ratio decomposition) and test whether communities that dropped the operational component show degraded hazard response.',
    'If atrophy is established, the hybrid_atrophy_reading supersedes this one and the constraint''s type shifts toward piton, the theatrical maintenance of an atrophied function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(atrophy_under_modernity, empirical, 'Whether the operational core persists or has decayed to ceremony.').

omega_variable(
    grief_drill_separability,
    'Are the grief and drill components separable, so that present-generation autonomy costs could fall without losing transmission?',
    'Natural experiments in communities that split commemorative mourning from preparedness rehearsal into distinct occasions and institutions.',
    'If separable, the measured extraction is largely institutional bundling rather than a necessary cost of transmission, and the entanglement is contingent rather than structural.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(grief_drill_separability, conceptual, 'Whether the entanglement of grief and drill is functional or institutional.').

omega_variable(
    transmitted_to_consent,
    'Future generations cannot consent to the content transmitted or to the burdens accepted on their behalf; does that shift the beneficiary seat toward target?',
    'Normative analysis of intergenerational authority, plus observation of whether recipients can revise the transmitted content once they inherit it.',
    'If the content is not revisable by its recipients, the future-generation seat''s directionality moves toward symmetric or target, and the beneficiary structure of the story changes.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(transmitted_to_consent, preference, 'Intergenerational authority and the consent problem in transmission.').

omega_variable(
    transmission_fidelity,
    'How much operational content survives retelling across generations, given that each retelling reshapes the memory?',
    'Track specific hazard-recognition items (precursor cues, response sequences) through successive retellings and test retention in each generation.',
    'Low fidelity means the extraction is paid while the coordination benefit is partly illusory, moving effective extraction upward.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transmission_fidelity, empirical, 'Fidelity of operational content across retellings.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_preservation__survival_competence_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_preservation__survival_competence_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(cata_tr_t12, catastrophe_memory_preservation__survival_competence_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement(cata_tr_t24, catastrophe_memory_preservation__survival_competence_reading, theater_ratio, 24, 0.31).
narrative_ontology:measurement(cata_tr_t36, catastrophe_memory_preservation__survival_competence_reading, theater_ratio, 36, 0.34).
narrative_ontology:measurement(cata_tr_t48, catastrophe_memory_preservation__survival_competence_reading, theater_ratio, 48, 0.36).
narrative_ontology:measurement(cata_tr_t60, catastrophe_memory_preservation__survival_competence_reading, theater_ratio, 60, 0.38).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_preservation__survival_competence_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(cata_be_t12, catastrophe_memory_preservation__survival_competence_reading, base_extractiveness, 12, 0.56).
narrative_ontology:measurement(cata_be_t24, catastrophe_memory_preservation__survival_competence_reading, base_extractiveness, 24, 0.59).
narrative_ontology:measurement(cata_be_t36, catastrophe_memory_preservation__survival_competence_reading, base_extractiveness, 36, 0.61).
narrative_ontology:measurement(cata_be_t48, catastrophe_memory_preservation__survival_competence_reading, base_extractiveness, 48, 0.63).
narrative_ontology:measurement(cata_be_t60, catastrophe_memory_preservation__survival_competence_reading, base_extractiveness, 60, 0.64).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_memory_preservation__survival_competence_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(cata_su_t12, catastrophe_memory_preservation__survival_competence_reading, suppression_requirement, 12, 0.44).
narrative_ontology:measurement(cata_su_t24, catastrophe_memory_preservation__survival_competence_reading, suppression_requirement, 24, 0.47).
narrative_ontology:measurement(cata_su_t36, catastrophe_memory_preservation__survival_competence_reading, suppression_requirement, 36, 0.5).
narrative_ontology:measurement(cata_su_t48, catastrophe_memory_preservation__survival_competence_reading, suppression_requirement, 48, 0.51).
narrative_ontology:measurement(cata_su_t60, catastrophe_memory_preservation__survival_competence_reading, suppression_requirement, 60, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_preservation__survival_competence_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_preservation__survival_competence_reading, catastrophe_memory_preservation__mourning_practice_reading).
narrative_ontology:affects_constraint(catastrophe_memory_preservation__survival_competence_reading, catastrophe_memory_preservation__hybrid_atrophy_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the catastrophe_memory_preservation kernel decomposes into three readings (survival competence, mourning practice, hybrid atrophy). The readings share the same practices but differ in what is transmitted, so their extractiveness and beneficiary structures differ; this story is the operational-transfer member of the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(catastrophe_memory_preservation__survival_competence_reading, organized, 0.45).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
