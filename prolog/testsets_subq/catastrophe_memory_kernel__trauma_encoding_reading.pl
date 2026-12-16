% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_kernel__trauma_encoding_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_kernel__trauma_encoding_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: catastrophe_memory_kernel__trauma_encoding_reading
 *   human_readable: Catastrophe Mourning as Intergenerational Trauma Encoding
 *   domain: religious_studies/collective_memory
 *
 * SUMMARY:
 *   A diaspora community commemorates a catastrophe - expulsion and massacre
 *   - with an annual cycle of fasts, recited laments, and prohibitions. This
 *   story is ONE reading of catastrophe_memory_kernel: the
 *   trauma_encoding_reading, which holds that the mourning practice is the
 *   transmission mechanism by which the affective charge of the event reaches
 *   people who never experienced it, and that the charge functions as a
 *   standing early-warning system. Sibling readings of the same practice -
 *   symbol_continuity_reading, survival_competence_reading,
 *   boundary_maintenance_reading - are separate constraints linked through
 *   network.affects_constraints, not alternatives to be averaged here. The
 *   epsilon referent is the standing mourning arrangement under contest, not
 *   the therapeutic alternative this reading might endorse: a reading that
 *   judged the practice against its own preferred replacement of
 *   memory-without-wound would score epsilon near zero for every reading of
 *   every kernel. The trauma reading assigns a substantially higher epsilon
 *   than the symbol-continuity reading would, because the same liturgy that
 *   carries the symbols also carries the dread; the survival-competence
 *   reading would assign a lower epsilon for descendants if what travels is
 *   capacity rather than burden. That divergence is the point of the kernel
 *   family, and it is recorded in the omegas rather than folded into this
 *   constraint's classification.
 *
 * KEY AGENTS:
 *   - mourning_ritual_authorities: agenda setter with a beneficiary secondary role (institutional/constrained) - administer the memory regime and hold standing from its persistence
 *   - communal_vigilance_institutions: primary beneficiary (organized/constrained) - hold the early-warning capacity the practice produces
 *   - descendant_generations: primary target (powerless/identity_locked) - inherit the affective burden without consent
 *   - catastrophe_survivors: target with incidental benefit (moderate/constrained) - the original witnesses, relieved and transmitting
 *   - secularized_diaspora_members: excluded (moderate/mobile) - exit already taken, voice not admitted
 *   - trauma_transmission_researchers: analytical observer (analytical/analytical) - measure the transmission from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_kernel__trauma_encoding_reading, 0.62).
domain_priors:suppression_score(catastrophe_memory_kernel__trauma_encoding_reading, 0.55).
domain_priors:theater_ratio(catastrophe_memory_kernel__trauma_encoding_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_kernel__trauma_encoding_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(catastrophe_memory_kernel__trauma_encoding_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(catastrophe_memory_kernel__trauma_encoding_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_kernel__trauma_encoding_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(catastrophe_memory_kernel__trauma_encoding_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_kernel__trauma_encoding_reading, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_kernel__trauma_encoding_reading, "Catastrophe Mourning as Intergenerational Trauma Encoding").
narrative_ontology:topic_domain(catastrophe_memory_kernel__trauma_encoding_reading, "religious_studies/collective_memory").

domain_priors:requires_active_enforcement(catastrophe_memory_kernel__trauma_encoding_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_kernel__trauma_encoding_reading, '25580860-b5c8-4414-8f58-2882aa44b27b').
narrative_ontology:cs_kernel_codification('25580860-b5c8-4414-8f58-2882aa44b27b', fixed_text).
narrative_ontology:cs_authority_grounding('25580860-b5c8-4414-8f58-2882aa44b27b', lineage).
narrative_ontology:cs_interpretation_layer_present('25580860-b5c8-4414-8f58-2882aa44b27b').
narrative_ontology:cs_reading_relation('25580860-b5c8-4414-8f58-2882aa44b27b', catastrophe_memory_kernel__boundary_maintenance_reading, influences).
narrative_ontology:cs_reading_relation('25580860-b5c8-4414-8f58-2882aa44b27b', catastrophe_memory_kernel__survival_competence_reading, coexists_with).
narrative_ontology:cs_reading_relation('25580860-b5c8-4414-8f58-2882aa44b27b', catastrophe_memory_kernel__symbol_continuity_reading, coexists_with).
narrative_ontology:cs_axiom('25580860-b5c8-4414-8f58-2882aa44b27b', foundational, mourning_practice_transmits_affective_burden).
narrative_ontology:cs_axiom_status(mourning_practice_transmits_affective_burden, holdable).
narrative_ontology:cs_axiom_grounding('25580860-b5c8-4414-8f58-2882aa44b27b', mourning_practice_transmits_affective_burden, empirically_contingent).
narrative_ontology:cs_axiom('25580860-b5c8-4414-8f58-2882aa44b27b', foundational, inherited_vigilance_without_consent_requires_justification).
narrative_ontology:cs_axiom_status(inherited_vigilance_without_consent_requires_justification, holdable).
narrative_ontology:cs_axiom_grounding('25580860-b5c8-4414-8f58-2882aa44b27b', inherited_vigilance_without_consent_requires_justification, deontological).
narrative_ontology:cs_axiom('25580860-b5c8-4414-8f58-2882aa44b27b', secondary, collective_threat_detection_is_a_public_good).
narrative_ontology:cs_axiom_status(collective_threat_detection_is_a_public_good, holdable).
narrative_ontology:cs_axiom_grounding('25580860-b5c8-4414-8f58-2882aa44b27b', collective_threat_detection_is_a_public_good, instrumental).
narrative_ontology:cs_reference_frame('25580860-b5c8-4414-8f58-2882aa44b27b', mourning_as_trauma_transmission).
narrative_ontology:cs_drift_state('25580860-b5c8-4414-8f58-2882aa44b27b', post_intergenerational_trauma_research, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('25580860-b5c8-4414-8f58-2882aa44b27b', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_kernel__trauma_encoding_reading, catastrophe_memory_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_kernel__trauma_encoding_reading, communal_vigilance_institutions).
narrative_ontology:constraint_beneficiary(catastrophe_memory_kernel__trauma_encoding_reading, mourning_ritual_authorities).
narrative_ontology:constraint_victim(catastrophe_memory_kernel__trauma_encoding_reading, descendant_generations).
narrative_ontology:constraint_victim(catastrophe_memory_kernel__trauma_encoding_reading, catastrophe_survivors).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(catastrophe_memory_kernel__trauma_encoding_reading, catastrophe_survivors).
narrative_ontology:constraint_vindicates(catastrophe_memory_kernel__trauma_encoding_reading, recurrence_warning_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the commemoration: they fix the calendar of fasts and laments, interpret what the catastrophe means for each generation, and decide how much of the horror is recited aloud. Their standing rests on the memory regime continuing, and they are bound by it themselves. Exit would mean abandoning a role that is also an identity.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__trauma_encoding_reading, mourning_ritual_authorities, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_kernel__trauma_encoding_reading, mourning_ritual_authorities, beneficiary).

% Standing bodies that watch for recurrence of the persecution the mourning commemorates. They rely on a population already primed to read signs of danger quickly, and the ritual is the cheapest producer of that readiness. They do not set the liturgy, but the early-warning capacity it generates lands structurally with them.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__trauma_encoding_reading, communal_vigilance_institutions, beneficiary,
    organized, generational, constrained, regional).

% Inherit the commemoration before they can consent to it: the calendar, the fasts, the stories, the fear. They carry the affective burden the practice transmits and mostly cannot test whether the warning it encodes is still accurate. Leaving would mean losing the family and communal world that carries their identity, so the exit is identity-locked rather than merely costly.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__trauma_encoding_reading, descendant_generations, payer,
    powerless, generational, identity_locked, global).

% Lived the event the mourning is about. The ritual gives their grief a form and a community, which relieves them, and the same form lodges that grief in their children. Their horizon is their own life; the cost they pass on is measured in other people's lives.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__trauma_encoding_reading, catastrophe_survivors, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_kernel__trauma_encoding_reading, catastrophe_survivors, beneficiary).

% Left, or never fully entered, the practice and are for that reason not consulted about what should be transmitted. From their seat the warning benefit looks speculative and the burden looks documented. They are socially outside and physically mobile, which is exactly why their objection does not enter the liturgical conversation.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__trauma_encoding_reading, secularized_diaspora_members, excluded,
    moderate, biographical, mobile, global).

% Study the transmission empirically: intrusive symptoms, hypervigilance, and stress markers in descendants, compared against descendants of families that do not commemorate. They neither collect from nor pay into the arrangement; their classifications can be cited by every other seat.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__trauma_encoding_reading, trauma_transmission_researchers, observer,
    analytical, generational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_kernel__trauma_encoding_reading, communal_vigilance_institutions).
narrative_ontology:fixing_cost_class(catastrophe_memory_kernel__trauma_encoding_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps a community's threat-detection capacity alive across generations: the mourning practice preserves the warning signs of a catastrophe that the witnesses will not be present to describe, coordinating shared vigilance and a common memory of danger.
% TRANSFER_FUNCTION: Moves affective burden - grief, dread, hypervigilance, obligation - from catastrophe survivors to descendants, and converts that burden into standing early-warning capacity held by communal institutions.
% ABSENT_VOICES: Secularized and lapsed diaspora members, and descendants who resist the practice, are structurally absent from liturgical deliberation; they would argue the warning benefit is speculative while the psychological cost is documented. They appear only as excluded seats.
% DISAPPEARANCE_RATIONALE: If the commemoration vanished overnight, the transmission vehicle would change and the community's organized vigilance would have to find another source; but the trauma itself lives in families and would persist without the liturgy. The parties dispute whether the ritual is load-bearing for the memory or merely its ornament, which is why the verdict is contested rather than world_rearranges.
% FOUNDING_PROBLEM: How does a community that has suffered catastrophe keep its descendants able to recognize and respond to the same threat, when the witnesses will not be alive to warn them?
% FOUNDING_PROBLEM_CORROBORATION: The mourning authorities attest the problem is live by citing recurring persecution; historians of the catastrophe attest it from outside the benefiting set; trauma researchers corroborate the affective burden but dispute that the vigilance benefit follows from it; descendant testimony corroborates the cost and rarely the protection.
narrative_ontology:disappearance_verdict(catastrophe_memory_kernel__trauma_encoding_reading, contested).
narrative_ontology:founding_problem_status(catastrophe_memory_kernel__trauma_encoding_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_kernel__trauma_encoding_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_kernel__trauma_encoding_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_kernel__trauma_encoding_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_kernel__trauma_encoding_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(catastrophe_memory_kernel__trauma_encoding_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(catastrophe_memory_kernel__trauma_encoding_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.62) is moderate-to-high because the burden is real, is imposed on people who did not consent, and does not lapse: the series rises from 0.30 in the survivor generation to a plateau around 0.62 by the fourth generation, as the affective material is handed on with the liturgy rather than with the event. Suppression (0.55) is not violent: it is calendrical obligation, communal expectation, and the absence of an alternative mourning vocabulary inside the community, and it is measurably raised over the interval as memory must be disciplined rather than simply felt - the suppression_requirement series tracks that enforcement build-up (0.18 to 0.55) rather than a static picture, which is why it is authored at all. Theater ratio (0.34) is moderate: the recitation is functional for the community that recites it, but a rising share of ritual activity is maintenance of the form after the original affect has thinned. Accessibility collapse (0.55) is partial - secular commemoration and therapeutic processing exist, but they are not inside the practice; resistance (0.42) comes from descendants who want the memory without the dread. All three series share one time grid (0, 40, 80, 120, 160, 200) so no metric is sampled on a grid the others do not occupy.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently from the same structure. The mourning authorities experience the constraint as stewardship - they are preserving a warning and a world - and their exit is constrained by identity. The vigilance institutions experience it as free early-warning capacity. Descendants experience the same practice as inherited dread with no signed consent and an exit that costs them their world; their identity_locked exit puts them nearer the full-target end than nominal powerlessness alone would. Survivors are the odd seat: targets of the original event and beneficiaries of the ritual's relief at once, which is why their role is payer with a beneficiary secondary role rather than a clean assignment.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are communal_vigilance_institutions (holds the early-warning capacity the practice produces) and mourning_ritual_authorities (administer the regime, hold standing from its persistence). Victims are descendant_generations (carry the affective burden) and catastrophe_survivors (carry the event itself). Exit options do most of the differentiating work: secularized_diaspora_members are mobile and pay little because leaving is what they already did; descendants are identity_locked and pay most because leaving would cost them the family and community that constitutes them. No directionality overrides are declared: the beneficiary/victim declarations plus exit modulation already separate the seats, and an override keyed on a power atom would blur the two institutional seats (ritual authorities and vigilance institutions) that the structural data distinguishes by role.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - how to make descendants able to recognize a recurring threat when the witnesses are gone - is contested, not dead: persecution recurrence keeps it live for the authorities, while assimilation and changed threat conditions make it look dead to others. The classification keeps the two halves apart rather than letting one absorb the other. If the warning function has atrophied and only the burden remains, the honest type is piton or snare, and the mismatch flag would fire (dead founding problem with a world that would rearrange). If the transmission still produces detection capacity, the coordination half is real and the burden is the price of it - tangled_rope. This reading does not settle that; the metrics (moderate theater, substantial extraction) describe an arrangement that is neither pure coordination nor pure ritual theater.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of catastrophe_memory_kernel. What does the mourning practice actually transmit - trauma, survival competence, symbolic continuity, or group boundary - and where is the disagreement located?',
    'Longitudinal descendant studies that measure affective burden, practical competence, symbolic identification, and boundary strength separately rather than as one composite.',
    'If competence dominates, the arrangement is closer to rope with descendants as beneficiaries; if trauma dominates, tangled_rope with descendants as payers; if boundary dominates, the beneficiary set shifts to the boundary-maintaining institutions and the victim set shrinks.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Which sibling reading of the catastrophe-memory kernel is structurally correct.').

omega_variable(
    burden_vs_warning_benefit,
    'Does the transmitted hypervigilance actually improve threat detection, or does it produce false alarms and anxiety symptoms without a detection gain?',
    'Signal-detection studies comparing descendants of commemorating and non-commemorating families on true and false threat identification.',
    'If the warning benefit is not measurable, the vigilance beneficiary is a cover story and the constraint is closer to snare; if it is measurable, the coordination half is real and tangled_rope is supported.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(burden_vs_warning_benefit, empirical, 'Whether trauma transmission buys real early-warning capacity.').

omega_variable(
    consent_and_transmission,
    'Is inheriting a commemorative burden without consent an extraction, or merely the unavoidable shape of any cultural transmission?',
    'Normative argument, not data: what a community owes descendants when it transmits a practice that is both identity-constituting and costly.',
    'If inheritance without consent is not a wrong, the victim set is empty of moral claim and the constraint reads as rope; if it is a wrong, the payer role carries a claim no measurement can settle.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_and_transmission, preference, 'Whether non-consensual transmission of commemorative burden counts as extraction.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression this practice exerts structural (calendrical obligation, communal sanction, no secular alternative) or internalized (the descendant who cannot stop mourning even after leaving)?',
    'Post-exit trajectory: if mourning obligations and their affective burden persist after the descendant has left the community, the suppression is partly internalized.',
    'If internalized, the effective burden is higher than the structural measure suggests and the identity_locked exit is doing more explanatory work than the sanctions are.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression in a mourning regime.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_kernel__trauma_encoding_reading, 0, 200).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_kernel__trauma_encoding_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement_basis(cata_tr_t0, observed).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_kernel__trauma_encoding_reading, theater_ratio, 40, 0.14).
narrative_ontology:measurement_basis(cata_tr_t40, observed).
narrative_ontology:measurement(cata_tr_t80, catastrophe_memory_kernel__trauma_encoding_reading, theater_ratio, 80, 0.2).
narrative_ontology:measurement_basis(cata_tr_t80, observed).
narrative_ontology:measurement(cata_tr_t120, catastrophe_memory_kernel__trauma_encoding_reading, theater_ratio, 120, 0.26).
narrative_ontology:measurement_basis(cata_tr_t120, observed).
narrative_ontology:measurement(cata_tr_t160, catastrophe_memory_kernel__trauma_encoding_reading, theater_ratio, 160, 0.31).
narrative_ontology:measurement_basis(cata_tr_t160, observed).
narrative_ontology:measurement(cata_tr_t200, catastrophe_memory_kernel__trauma_encoding_reading, theater_ratio, 200, 0.34).
narrative_ontology:measurement_basis(cata_tr_t200, observed).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_kernel__trauma_encoding_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement_basis(cata_be_t0, observed).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_kernel__trauma_encoding_reading, base_extractiveness, 40, 0.44).
narrative_ontology:measurement_basis(cata_be_t40, observed).
narrative_ontology:measurement(cata_be_t80, catastrophe_memory_kernel__trauma_encoding_reading, base_extractiveness, 80, 0.56).
narrative_ontology:measurement_basis(cata_be_t80, observed).
narrative_ontology:measurement(cata_be_t120, catastrophe_memory_kernel__trauma_encoding_reading, base_extractiveness, 120, 0.62).
narrative_ontology:measurement_basis(cata_be_t120, observed).
narrative_ontology:measurement(cata_be_t160, catastrophe_memory_kernel__trauma_encoding_reading, base_extractiveness, 160, 0.63).
narrative_ontology:measurement_basis(cata_be_t160, observed).
narrative_ontology:measurement(cata_be_t200, catastrophe_memory_kernel__trauma_encoding_reading, base_extractiveness, 200, 0.62).
narrative_ontology:measurement_basis(cata_be_t200, observed).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_memory_kernel__trauma_encoding_reading, suppression_requirement, 0, 0.18).
narrative_ontology:measurement_basis(cata_su_t0, observed).
narrative_ontology:measurement(cata_su_t40, catastrophe_memory_kernel__trauma_encoding_reading, suppression_requirement, 40, 0.28).
narrative_ontology:measurement_basis(cata_su_t40, observed).
narrative_ontology:measurement(cata_su_t80, catastrophe_memory_kernel__trauma_encoding_reading, suppression_requirement, 80, 0.38).
narrative_ontology:measurement_basis(cata_su_t80, observed).
narrative_ontology:measurement(cata_su_t120, catastrophe_memory_kernel__trauma_encoding_reading, suppression_requirement, 120, 0.47).
narrative_ontology:measurement_basis(cata_su_t120, observed).
narrative_ontology:measurement(cata_su_t160, catastrophe_memory_kernel__trauma_encoding_reading, suppression_requirement, 160, 0.53).
narrative_ontology:measurement_basis(cata_su_t160, observed).
narrative_ontology:measurement(cata_su_t200, catastrophe_memory_kernel__trauma_encoding_reading, suppression_requirement, 200, 0.55).
narrative_ontology:measurement_basis(cata_su_t200, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_kernel__trauma_encoding_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_kernel__trauma_encoding_reading, catastrophe_memory_kernel__symbol_continuity_reading).
narrative_ontology:affects_constraint(catastrophe_memory_kernel__trauma_encoding_reading, catastrophe_memory_kernel__survival_competence_reading).
narrative_ontology:affects_constraint(catastrophe_memory_kernel__trauma_encoding_reading, catastrophe_memory_kernel__boundary_maintenance_reading).

% DUAL FORMULATION NOTE:
% The catastrophe-memory kernel decomposes into four readings of one persisting commitment because the same mourning practice supports structurally distinct claims with distinct epsilon values. This story is the trauma-encoding reading: the practice transmits affective burden and early-warning capacity. It influences the boundary-maintenance reading (trauma vigilance supplies the affective engine for boundary hardening) and coexists with the symbol-continuity and survival-competence readings (a practice can carry symbols, competence and trauma at once). Each reading is a clean, epsilon-invariant constraint; none averages over the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
