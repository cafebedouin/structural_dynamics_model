% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_transmission__symbol_continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_transmission__symbol_continuity_reading, []).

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
 *   constraint_id: catastrophe_memory_transmission__symbol_continuity_reading
 *   human_readable: Mourning Liturgy as Identity Survival
 *   domain: religious/cultural/social
 *
 * SUMMARY:
 *   A composite diaspora community survived the destruction of its homeland
 *   sanctuary and now carries its mourning liturgy abroad. The liturgy is a
 *   fixed symbolic form - language, sequence, gesture, and prohibitions on
 *   substitution - transmitted by custodians whose standing rests on
 *   fidelity. Households host and fund the rites; younger members learn them
 *   under obligation; reformers are disciplined as unfaithful. The rite gives
 *   the community a shared answer to 'who are we now?' and a structured way
 *   to mourn dead whose graves cannot be visited. The same fidelity
 *   subordinates adaptation: new losses, absorption into the host society,
 *   and practical reconstruction needs have no liturgical slots. This
 *   constraint is the symbol_continuity_reading of the
 *   catastrophe_memory_transmission kernel: it holds that transmission of
 *   symbolic form is itself the survival mechanism and that the ritual is an
 *   intrinsic communal good. The metrics describe the standing arrangement as
 *   this reading sees it - extraction real but bounded, suppression higher
 *   than extraction, theater modest - and the interval runs from the
 *   catastrophe (t=0) to the generational turn thirty years on (t=30).
 *
 * KEY AGENTS:
 *   - liturgy_custodians: agenda setter and secondary beneficiary (institutional/identity_locked) - owns the canonical form and the authority that fidelity confers, and is itself bound by it.
 *   - mourning_community_members: primary beneficiary with a payer secondary role (organized/constrained) - receives identity continuity and a shared mourning structure, and funds and hosts it.
 *   - younger_generation_members: primary target (moderate/identity_locked) - bears ritual labor, language maintenance, and restricted adaptation.
 *   - ritual_reformers: target and internal dissenter (moderate/constrained) - sanctioned as unfaithful for seeking adaptation.
 *   - disaster_recovery_officials: excluded institutional actor (institutional/constrained) - needs operational knowledge the liturgy does not transmit and is not admitted to ritual decisions.
 *   - comparative_religion_scholars: analytical observer (analytical/analytical) - can measure the transmission structure without belonging to it.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_transmission__symbol_continuity_reading, 0.52).
domain_priors:suppression_score(catastrophe_memory_transmission__symbol_continuity_reading, 0.6).
domain_priors:theater_ratio(catastrophe_memory_transmission__symbol_continuity_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_transmission__symbol_continuity_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(catastrophe_memory_transmission__symbol_continuity_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(catastrophe_memory_transmission__symbol_continuity_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_transmission__symbol_continuity_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(catastrophe_memory_transmission__symbol_continuity_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_transmission__symbol_continuity_reading, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_transmission__symbol_continuity_reading, "Mourning Liturgy as Identity Survival").
narrative_ontology:topic_domain(catastrophe_memory_transmission__symbol_continuity_reading, "religious/cultural/social").

domain_priors:requires_active_enforcement(catastrophe_memory_transmission__symbol_continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_transmission__symbol_continuity_reading, '0bd9bc5f-df62-4b8b-ad63-1435ea791096').
narrative_ontology:cs_kernel_codification('0bd9bc5f-df62-4b8b-ad63-1435ea791096', fixed_text).
narrative_ontology:cs_authority_grounding('0bd9bc5f-df62-4b8b-ad63-1435ea791096', lineage).
narrative_ontology:cs_interpretation_layer_present('0bd9bc5f-df62-4b8b-ad63-1435ea791096').
narrative_ontology:cs_reading_relation('0bd9bc5f-df62-4b8b-ad63-1435ea791096', catastrophe_memory_transmission__operational_competence_reading, influences).
narrative_ontology:cs_reading_relation('0bd9bc5f-df62-4b8b-ad63-1435ea791096', catastrophe_memory_transmission__hybrid_embedded_reading, coexists_with).
narrative_ontology:cs_axiom('0bd9bc5f-df62-4b8b-ad63-1435ea791096', foundational, symbolic_form_is_intrinsic_communal_good).
narrative_ontology:cs_axiom_status(symbolic_form_is_intrinsic_communal_good, holdable).
narrative_ontology:cs_axiom_grounding('0bd9bc5f-df62-4b8b-ad63-1435ea791096', symbolic_form_is_intrinsic_communal_good, deontological).
narrative_ontology:cs_axiom('0bd9bc5f-df62-4b8b-ad63-1435ea791096', foundational, transmission_fidelity_preserves_communal_identity).
narrative_ontology:cs_axiom_status(transmission_fidelity_preserves_communal_identity, holdable).
narrative_ontology:cs_axiom_grounding('0bd9bc5f-df62-4b8b-ad63-1435ea791096', transmission_fidelity_preserves_communal_identity, empirically_contingent).
narrative_ontology:cs_reference_frame('0bd9bc5f-df62-4b8b-ad63-1435ea791096', living_mourning_canon).
narrative_ontology:cs_drift_state('0bd9bc5f-df62-4b8b-ad63-1435ea791096', post_catastrophe_generational_turn, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('0bd9bc5f-df62-4b8b-ad63-1435ea791096', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_transmission__symbol_continuity_reading, catastrophe_memory_transmission).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_transmission__symbol_continuity_reading, liturgy_custodians).
narrative_ontology:constraint_beneficiary(catastrophe_memory_transmission__symbol_continuity_reading, mourning_community_members).
narrative_ontology:constraint_victim(catastrophe_memory_transmission__symbol_continuity_reading, younger_generation_members).
narrative_ontology:constraint_victim(catastrophe_memory_transmission__symbol_continuity_reading, ritual_reformers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(catastrophe_memory_transmission__symbol_continuity_reading, mourning_community_members).
narrative_ontology:constraint_vindicates(catastrophe_memory_transmission__symbol_continuity_reading, mourning_obligation_to_the_dead).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold and transmit the canonical form: they decide what counts as faithful performance, who may lead mourning, and which innovations are impermissible. Their authority rests on the claim that the form is the community's survival, and they receive deference, donations, and control of access to the rites. They are bound by the same form - a custodian who alters it ceases to be a custodian - so their exit would cost them their standing and their identity.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__symbol_continuity_reading, liturgy_custodians, agenda_setter,
    institutional, generational, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_transmission__symbol_continuity_reading, liturgy_custodians, beneficiary).

% Bereaved households and congregants who receive a shared structure for grief and a continuing identity narrative. They host and fund the rites, supply labor, and submit private mourning to liturgical requirements (timing, language, who may speak). Their benefit is real and so is their cost: they cannot mourn in forms the liturgy does not recognize without leaving the community that makes mourning meaningful.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__symbol_continuity_reading, mourning_community_members, beneficiary,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_transmission__symbol_continuity_reading, mourning_community_members, payer).

% Inherit the obligation to learn and perform the liturgy in a language they do not speak at home, to keep the calendar, and to defer adaptation until custodians permit it. They bear fidelity's cost - time, language labor, restricted room to respond to new losses or to the demands of life in the host society. Leaving is possible and means losing the identity the rite carries; staying means carrying a form tuned to a catastrophe they know only by transmission.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__symbol_continuity_reading, younger_generation_members, payer,
    moderate, biographical, identity_locked, regional).

% Members who want the mourning practice to address new losses, translate the liturgy, or admit forms the canon does not recognize. They are in the conversation but outvoted and sanctioned as unfaithful; their proposals are treated as evidence of assimilation rather than as responses to it. They can leave, and some do, which reinforces the claim that only the faithful remain.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__symbol_continuity_reading, ritual_reformers, payer,
    moderate, biographical, constrained, national).

% Work with the community after the catastrophe and in later emergencies. They need operational knowledge - who can decide, where people are, how aid gets delivered - and find only a custodial interface that speaks in liturgical terms. They are not admitted to decisions about the rites, and the community's practical needs are not translated into the form the officials receive.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__symbol_continuity_reading, disaster_recovery_officials, excluded,
    institutional, immediate, constrained, local).

% Study the transmission from an outside analytical seat: they can measure fidelity, compare this community's practice with other post-catastrophe liturgies, and document both continuity and adaptation. They neither collect from the rite nor pay its costs, though their account can influence how the community and the officials understand the arrangement.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__symbol_continuity_reading, comparative_religion_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_transmission__symbol_continuity_reading, liturgy_custodians).
narrative_ontology:fixing_cost_class(catastrophe_memory_transmission__symbol_continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, transmissible form for mourning and collective self-understanding after catastrophic loss: it coordinates when the community gathers, who may speak for the dead, and how identity is carried across generations when the places and institutions that supported it were destroyed.
% TRANSFER_FUNCTION: Moves labor, money, and interpretive authority from the wider community to the custodial institution that owns the liturgy, and moves a stable identity narrative and mourning structure back. Adaptive capacity is the price: time, language maintenance, and room for innovation are transferred to form-preservation.
% ABSENT_VOICES: The adaptive capacity of the young, who bear fidelity's cost but are heard mainly when they leave; the dead, in whose name the form is preserved but who cannot consent; and outsiders such as recovery officials and scholars, who need the community's operational knowledge but are not party to liturgical decisions. Reformers are sometimes in the room and sometimes excluded from it.
% DISAPPEARANCE_RATIONALE: If the liturgy and its custodial transmission vanished overnight, mourning would not vanish, but its shared form and the identity it carries would be reorganized: households would improvise, custodial authority would lose its basis, and continuity would have to be rebuilt from other materials - secular memorials, archive-based history, therapeutic grief practice. The community's answer to 'who are we now?' would change, which is why this reading treats the form as the survival mechanism.
% FOUNDING_PROBLEM: A community survived a catastrophe that destroyed the places, institutions, and persons through which it knew itself. It needed a way to mourn without the supports of mourning, and to carry its identity forward when the ordinary carriers were gone. Preserving and transmitting the symbolic form was the answer.
% FOUNDING_PROBLEM_CORROBORATION: Custodians attest the problem is still live: identity remains fragile and the dead still require mourning. Comparative religion scholars and diaspora historians, outside the beneficiary set, document that the founding problem was real and that fidelity practices did preserve continuity. Reformist members and memory-studies scholars attest that the problem has changed shape, since the community now faces absorption and new losses that fidelity does not address. No single outside source settles which description is current.
narrative_ontology:disappearance_verdict(catastrophe_memory_transmission__symbol_continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_transmission__symbol_continuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_transmission__symbol_continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_transmission__symbol_continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_transmission__symbol_continuity_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_transmission__symbol_continuity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(catastrophe_memory_transmission__symbol_continuity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(catastrophe_memory_transmission__symbol_continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction (0.52) is moderate: the rite's costs are real and recurring - ritual labor, language maintenance, funding, restricted adaptation - but it also delivers the mourning structure and identity continuity the community relies on, and a score near pure extraction would ignore the coordination it performs. Suppression (0.60) exceeds extraction because persistence depends on enforcing fidelity: sanctions against innovators, control over who may lead mourning, and the framing of deviation as betrayal of the dead. Theater (0.28) is modest: most ritual activity is functional, but fidelity policing has a performative component that grows as the catastrophe recedes and the form is defended for its own sake. Accessibility collapse (0.45) is moderate: exit is available but costs identity, so alternatives exist without being cheap. Resistance (0.42) comes mainly from reformers and younger members who want adaptation. The temporal series runs on one shared grid: extraction rises as the rite institutionalizes, plateaus as custodial authority consolidates, and eases slightly under reform pressure; suppression rises monotonically as enforcement hardens; theater rises as the original loss becomes remote. The receipt surface records gain_flow at the custodial seat and fixing_cost as prohibitive: the seat that could alter the form would lose the authority the form grounds, while adaptation benefits would accrue mostly to others.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the custodial seat the constraint is a vocation: custodians are bound by the form they administer and cannot change it without ceasing to be custodians, so their beneficiary status and their identity lock pull in opposite directions. From the household seat the rite is both shelter and obligation: it holds grief and demands it. From the younger member's seat the form is inherited debt - paying for a catastrophe they did not experience and a continuity they did not choose. From the reformer's seat the same fidelity is illegitimate discipline. From the recovery official's seat the community appears only through its custodial interface, which transmits identity but not operational knowledge. From the scholar's seat it is a transmission system whose fidelity and adaptation can be measured. The engine computes these divergences from the seats' structural data; the claimed type does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: custodians collect authority, deference, and material support from the fidelity regime; households collect mourning structure and identity continuity. Victims: younger members bear ritual labor, language upkeep, and restricted adaptation; reformers bear sanctions for seeking change. The custodians are declared beneficiaries but are identity-locked to the form, which pulls their effective directionality away from the pure beneficiary end - what they administer also constrains them. Households are beneficiaries with a payer secondary role, so they sit nearer the symmetric middle. Younger members (identity-locked) and reformers (constrained) sit near the target end, since leaving would cost the identity the rite carries. Recovery officials sit outside the benefit and cost structure but are excluded from its decisions. Scholars are analytical and neither collect nor pay.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is a tangled rope - genuine coordination plus asymmetric extraction - or a snare wearing a mourning mask, with custodial extraction hidden under a coordination cover story. The framework's answer is structural: it records the coordination function (identity and mourning transmission), the extraction (labor, funding, adaptation), the enforcement, and the beneficiary and victim sets, then lets the engine classify. The R5 interview is the mandatrophy check: the founding problem - mourning without its supports - may be dead in its original form while the arrangement persists as identity maintenance, which the mismatch consumer flags as a capture or zombie signal when a dead status is paired with a world-rearranging verdict. This reading attests the founding problem as contested rather than dead: identity continuity remains a live problem, but its shape has changed from survival-after-destruction to survival-after-absorption.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement between the symbol-continuity reading and its sibling readings actually sit?',
    'Compare the three readings'' structural data: the operational reading locates ritual value in transmitted survival competence, the hybrid reading in the inseparability of competence and symbolic form, this reading in the continuity of form as an intrinsic communal good. Test each against cases where form survives but competence fails, and where competence survives but form is broken.',
    'If the readings are merely emphases on one mechanism, the kernel is over-decomposed and their epsilon values should converge; if they diverge on what counts as survival, they are genuinely distinct constraints with different beneficiary and victim sets.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this constraint is one reading (symbol_continuity_reading) of the catastrophe_memory_transmission kernel; the omega records where it diverges from its siblings.').

omega_variable(
    adaptive_capacity_cost,
    'How much adaptive capacity is actually sacrificed to ritual fidelity, and is any of it recoverable without breaking identity transmission?',
    'Longitudinal comparison of communities that relaxed fidelity requirements against those that maintained them, measuring identity-continuity outcomes and environmental-adaptation outcomes separately.',
    'If fidelity has little effect on identity but a large effect on adaptation, the arrangement is nearer a snare; if fidelity is doing real identity work, the measured extraction is closer to the cost of coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(adaptive_capacity_cost, empirical, 'Whether the adaptive-capacity cost buys identity continuity or only custodial authority.').

omega_variable(
    intrinsic_good_versus_capture,
    'Is ''intrinsic communal good'' the community''s genuine account of the liturgy, or a cover story for custodial authority and resource capture?',
    'Trace where donations, ritual roles, and status actually flow; compare the custodians'' own account with independent ethnographic and financial accounting of the community.',
    'Determines whether gain_flow to the custodians is incidental stewardship or capture, and therefore whether the coordination component of the tangled rope is real or narrated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intrinsic_good_versus_capture, empirical, 'Whether the intrinsic-good account is genuine or a cover for custodial capture.').

omega_variable(
    mourning_service_versus_identity_service,
    'Does the mourning practice primarily serve the bereaved, or does it conscript the bereaved into identity maintenance?',
    'Compare grief outcomes for members whose mourning is liturgically constrained with members who mourn outside the rite, controlling for prior observance.',
    'If the rite serves identity more than mourning, the ''intrinsic communal good'' is partly extraction from the bereaved, and the victim set should include mourning households rather than only younger members and reformers.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(mourning_service_versus_identity_service, conceptual, 'Whether mourning practice or identity maintenance is the rite''s primary function.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_transmission__symbol_continuity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_transmission__symbol_continuity_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(cata_tr_t6, catastrophe_memory_transmission__symbol_continuity_reading, theater_ratio, 6, 0.14).
narrative_ontology:measurement(cata_tr_t12, catastrophe_memory_transmission__symbol_continuity_reading, theater_ratio, 12, 0.18).
narrative_ontology:measurement(cata_tr_t18, catastrophe_memory_transmission__symbol_continuity_reading, theater_ratio, 18, 0.22).
narrative_ontology:measurement(cata_tr_t24, catastrophe_memory_transmission__symbol_continuity_reading, theater_ratio, 24, 0.25).
narrative_ontology:measurement(cata_tr_t30, catastrophe_memory_transmission__symbol_continuity_reading, theater_ratio, 30, 0.28).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_transmission__symbol_continuity_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(cata_be_t6, catastrophe_memory_transmission__symbol_continuity_reading, base_extractiveness, 6, 0.38).
narrative_ontology:measurement(cata_be_t12, catastrophe_memory_transmission__symbol_continuity_reading, base_extractiveness, 12, 0.45).
narrative_ontology:measurement(cata_be_t18, catastrophe_memory_transmission__symbol_continuity_reading, base_extractiveness, 18, 0.51).
narrative_ontology:measurement(cata_be_t24, catastrophe_memory_transmission__symbol_continuity_reading, base_extractiveness, 24, 0.54).
narrative_ontology:measurement(cata_be_t30, catastrophe_memory_transmission__symbol_continuity_reading, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_memory_transmission__symbol_continuity_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(cata_su_t6, catastrophe_memory_transmission__symbol_continuity_reading, suppression_requirement, 6, 0.42).
narrative_ontology:measurement(cata_su_t12, catastrophe_memory_transmission__symbol_continuity_reading, suppression_requirement, 12, 0.49).
narrative_ontology:measurement(cata_su_t18, catastrophe_memory_transmission__symbol_continuity_reading, suppression_requirement, 18, 0.55).
narrative_ontology:measurement(cata_su_t24, catastrophe_memory_transmission__symbol_continuity_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(cata_su_t30, catastrophe_memory_transmission__symbol_continuity_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_transmission__symbol_continuity_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_transmission__symbol_continuity_reading, catastrophe_memory_transmission__operational_competence_reading).
narrative_ontology:affects_constraint(catastrophe_memory_transmission__symbol_continuity_reading, catastrophe_memory_transmission__hybrid_embedded_reading).

% DUAL FORMULATION NOTE:
% The catastrophe_memory_transmission kernel decomposes into three readings with different epsilon values: operational_competence_reading (ritual as competence transmission), hybrid_embedded_reading (competence inseparable from form), and symbol_continuity_reading (form-continuity as intrinsic good). They share the kernel but differ in beneficiary structure and in what counts as the constraint's cost; each is a separate constraint, linked here as a family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
