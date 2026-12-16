% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_transmission__operational_competence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_transmission__operational_competence_reading, []).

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
 *   constraint_id: catastrophe_memory_transmission__operational_competence_reading
 *   human_readable: Catastrophe Memory Transmission as Operational Competence Rehearsal
 *   domain: religious_studies/collective_memory/ritual_studies
 *
 * SUMMARY:
 *   The catastrophe-memory kernel is a community's commitment to carry a
 *   rupture across generations. This story instantiates only the
 *   operational-competence reading of that kernel: commemoration is treated
 *   as a training system, and its elements are evaluated by what they
 *   transmit operationally rather than by what they signify. On this reading
 *   the rapid-departure disciplines rehearsed at a spring festival, the
 *   scarcity and endurance routines rehearsed on a fast of destruction, the
 *   recitation that fixes threat signatures, and the mutual-aid expectations
 *   the calendar coordinates are one mechanism: a distributed curriculum for
 *   responding to catastrophe that runs without the catastrophe. The standing
 *   arrangement is genuinely coordinating and not merely coercive: a whole
 *   community is synchronized on a rehearsed response inventory, and
 *   participants are net receivers of a competence they could not acquire
 *   alone. It is also costly in an asymmetric way: the same calendar that
 *   trains households routes their time, money and interpretive deference to
 *   the specialists who administer it, and it enrolls children in the
 *   curriculum before they can consent. The structural delta anticipated a
 *   pure coordination mechanism; because the coordination and the asymmetric
 *   cost flow are carried by the same structure and require active communal
 *   enforcement to hold together, the claim is the hybrid type (tangled_rope)
 *   rather than the pure one. Metrics are authored independently of that
 *   claim and describe the arrangement's actual operation.
 *
 * KEY AGENTS:
 *   - - ritual_specialists: agenda setter and beneficiary (institutional/constrained) - administer the calendar and receive support
 *   - - observant_households: payer and secondary beneficiary (moderate/constrained) - keep the calendar and receive the rehearsal
 *   - - children_of_practicing_households: beneficiary (powerless/identity_locked) - inherit the curriculum without consent
 *   - - liturgical_formalists: payer (moderate/constrained) - bear the costs while mistaking form for competence
 *   - - assimilating_members: excluded (moderate/mobile) - left the chain and would contest its relevance
 *   - - disaster_preparedness_researchers: observer (analytical/analytical) - test whether transfer is real
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_transmission__operational_competence_reading, 0.42).
domain_priors:suppression_score(catastrophe_memory_transmission__operational_competence_reading, 0.4).
domain_priors:theater_ratio(catastrophe_memory_transmission__operational_competence_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_transmission__operational_competence_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(catastrophe_memory_transmission__operational_competence_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(catastrophe_memory_transmission__operational_competence_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_transmission__operational_competence_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(catastrophe_memory_transmission__operational_competence_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_transmission__operational_competence_reading, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_transmission__operational_competence_reading, "Catastrophe Memory Transmission as Operational Competence Rehearsal").
narrative_ontology:topic_domain(catastrophe_memory_transmission__operational_competence_reading, "religious_studies/collective_memory/ritual_studies").

domain_priors:requires_active_enforcement(catastrophe_memory_transmission__operational_competence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_transmission__operational_competence_reading, '27d84f8f-fcb6-40e9-8535-549bb7a20eab').
narrative_ontology:cs_kernel_codification('27d84f8f-fcb6-40e9-8535-549bb7a20eab', fixed_text).
narrative_ontology:cs_authority_grounding('27d84f8f-fcb6-40e9-8535-549bb7a20eab', lineage).
narrative_ontology:cs_interpretation_layer_present('27d84f8f-fcb6-40e9-8535-549bb7a20eab').
narrative_ontology:cs_reading_relation('27d84f8f-fcb6-40e9-8535-549bb7a20eab', catastrophe_memory_transmission__symbol_continuity_reading, influences).
narrative_ontology:cs_reading_relation('27d84f8f-fcb6-40e9-8535-549bb7a20eab', catastrophe_memory_transmission__hybrid_embedded_reading, coexists_with).
narrative_ontology:cs_axiom('27d84f8f-fcb6-40e9-8535-549bb7a20eab', foundational, operational_yield_is_the_measure).
narrative_ontology:cs_axiom_status(operational_yield_is_the_measure, holdable).
narrative_ontology:cs_axiom_grounding('27d84f8f-fcb6-40e9-8535-549bb7a20eab', operational_yield_is_the_measure, instrumental).
narrative_ontology:cs_axiom('27d84f8f-fcb6-40e9-8535-549bb7a20eab', foundational, rehearsal_transmits_capacity_without_catastrophe).
narrative_ontology:cs_axiom_status(rehearsal_transmits_capacity_without_catastrophe, holdable).
narrative_ontology:cs_axiom_grounding('27d84f8f-fcb6-40e9-8535-549bb7a20eab', rehearsal_transmits_capacity_without_catastrophe, empirically_contingent).
narrative_ontology:cs_reference_frame('27d84f8f-fcb6-40e9-8535-549bb7a20eab', operational_rehearsal_framework).
narrative_ontology:cs_drift_state('27d84f8f-fcb6-40e9-8535-549bb7a20eab', professionalized_commemoration_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('27d84f8f-fcb6-40e9-8535-549bb7a20eab', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_transmission__operational_competence_reading, catastrophe_memory_transmission).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_transmission__operational_competence_reading, children_of_practicing_households).
narrative_ontology:constraint_beneficiary(catastrophe_memory_transmission__operational_competence_reading, ritual_specialists).
narrative_ontology:constraint_victim(catastrophe_memory_transmission__operational_competence_reading, liturgical_formalists).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(catastrophe_memory_transmission__operational_competence_reading, observant_households).
narrative_ontology:constraint_victim(catastrophe_memory_transmission__operational_competence_reading, observant_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintain the calendar, the liturgy and the rules of observance, and decide which commemorative elements are emphasized and who is admitted to the training. Communal budgets, honoraria and deference flow to them, and they carry the burden of arguing that the memory still matters. Leaving the institution means losing standing and livelihood inside the community, so their exit is real but constrained.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__operational_competence_reading, ritual_specialists, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_transmission__operational_competence_reading, ritual_specialists, beneficiary).

% Keep the calendar in the home: hosting commemorative meals, fasting, training children, paying dues and buying what observance requires. They receive the rehearsal and the mutual-aid network it coordinates, and they pay for it in time, money and restriction. Exit is possible in principle but gives up the network that would respond if the catastrophe recurred.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__operational_competence_reading, observant_households, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_transmission__operational_competence_reading, observant_households, beneficiary).

% Are enrolled in the curriculum before they can consent: they learn the threat stories, the fasts, the rapid-departure drill and the mutual-aid expectations of the community. What they receive is a survival inventory fused with an identity. Exit is formally available but would mean rupture with family and community, so from where they stand the option is practically locked.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__operational_competence_reading, children_of_practicing_households, beneficiary,
    powerless, generational, identity_locked, local).

% Invest heavily in exact performance of the commemorative form (precise recitation, fastidious mourning restrictions, ritual punctilio) on the assumption that the performance is the competence. They bear the costs of observance without the operational benefit the costs are justified by, and may rely on ritual compliance in place of actual preparedness. Exit would invalidate the investment they have made in the form.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__operational_competence_reading, liturgical_formalists, payer,
    moderate, biographical, constrained, local).

% Have left or are drifting out of the transmission chain into the surrounding society. They would ask whether the rehearsed patterns still match present threats and whether the costs are borne willingly, but they are no longer in the conversation that decides what is transmitted. Their exit is comparatively mobile because the surrounding society offers an alternative identity and network.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__operational_competence_reading, assimilating_members, excluded,
    moderate, biographical, mobile, regional).

% Study whether rehearsal transfers to real response, comparing communities, drills and disaster outcomes. They neither collect from the arrangement nor pay its costs, and they can examine every other seat; their findings can change how the transmission is valued.
narrative_ontology:constraint_stakeholder(catastrophe_memory_transmission__operational_competence_reading, disaster_preparedness_researchers, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_transmission__operational_competence_reading, ritual_specialists).
narrative_ontology:fixing_cost_class(catastrophe_memory_transmission__operational_competence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Synchronizes a community on a shared calendar of rehearsals that encode threat-recognition patterns, rationing and mutual-aid norms, and rapid-mobilization routines, so each generation can exercise survival responses without undergoing the catastrophe itself.
% TRANSFER_FUNCTION: Moves competence (attention patterns, resource discipline, threat appraisal, endurance and evacuation routines) from the commemorative tradition to households and children, and moves time, money and interpretive deference from households to ritual specialists and communal institutions.
% ABSENT_VOICES: Assimilating and lapsed members, and the communities cast as the object of the memory rather than its carriers, sit outside the conversation; they would ask whether the rehearsed patterns still match present threats and whether the costs are borne willingly. They appear in the record mostly as objects of the tradition's self-description, not as participants.
% DISAPPEARANCE_RATIONALE: The competence is not otherwise acquired: without the calendar and the community that carries it, households would lose the rehearsal schedule, the shared reference points and the mutual-aid expectations that make response collective. The functions would have to be rebuilt through other institutions (civil defense, family memory, diaspora networks), and the identity package built around them would dissolve. That is a rearrangement of who holds the competence, not a no-op.
% FOUNDING_PROBLEM: A catastrophe ruptured a community; survivors needed to convey threat recognition, resource discipline and readiness to descendants who would not otherwise experience the rupture, while holding the community together across the loss.
% FOUNDING_PROBLEM_CORROBORATION: Ritual specialists attest the problem as live, citing ongoing threat and the necessity of memory. Outside the benefiting parties, historians of disaster and preparedness researchers attest that rehearsal has measurable but modest transfer, and ethnographers of the community attest that much transmission is symbolic rather than operational. No external body attests that the specific rehearsed patterns match contemporary threats.
narrative_ontology:disappearance_verdict(catastrophe_memory_transmission__operational_competence_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_transmission__operational_competence_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_transmission__operational_competence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_transmission__operational_competence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_transmission__operational_competence_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_transmission__operational_competence_reading_tests).
:- end_tests(catastrophe_memory_transmission__operational_competence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness 0.42 is the end-of-interval judgment: participation costs are real (calendar time, fasting, dietary and mourning restrictions, dues, children's conscription) and part of them supports custodial institutions rather than the training itself, but the competence transferred is also real, so the arrangement is neither negligible nor dominated by cost. Suppression 0.40: it holds through communal discipline, the shame of lapse and the family cost of exit rather than physical coercion, and the suppression requirement declines over the interval as the surrounding society makes observance voluntary. Theater ratio 0.35: rehearsal with no catastrophe is inherently unverifiable and a growing share of commemorative activity is professionalized performance, but the rehearsal core does work, so theatricality is a symptom, not the function. Accessibility collapse 0.40: secular civil defense, family memory and other communities remain available alternatives; the grip is cultural, not total. Resistance 0.40: assimilating members, internal reformers and those who pay without receiving push back, but dispersed. The three series share one time grid (0 through 60) so no metric is sampled on a different clock: theater rises with professionalization, extractiveness rises as institutional overhead accumulates, and suppression declines as enforcement shifts from communal sanction to voluntary identification. Coordination type is declared as identity_coordination because the calendar's primary work is membership and boundary maintenance, and this reading's claim is that the identity package carries operational content rather than being mere cover.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently and do. From the specialist seat the arrangement is a service under an institutional mandate: a curriculum is maintained and delivered, support is its price, and hardship is incidental to the work. From the household seat it is a schedule set by others, paid for in time and money, with the benefit real but delayed and uncertain. From the child seat the same structure is a curriculum received before consent, fused with identity, where exit would cost family membership. From the formalist seat it is a form executed exactly, whose cost is invisible because the form is mistaken for the competence. The engine derives these differences from power, exit and role, not from the authored claim; the claimed type does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries sit at the receiving end: children receive a survival inventory, specialists collect support and agenda power. Declared victims sit at the paying end: formalists bear the cost the arrangement justifies as training without receiving the training. Exit modulation splits the two beneficiary seats: specialists are constrained but mobile inside an institution, while children are identity_locked, which moves their effective position toward the paying end even though they receive the competence. Households fall near symmetric, paying and receiving through the same calendar. Researchers are analytical and outside the flow. No override is used because the derivation from these declarations is the relationship I would assert anyway.
 *
 * MANDATROPHY ANALYSIS:
 *   Read only the coordination story and the ritual is pure coordination: a community training together, funded for the training. Read only the costs and it is pure extraction: children conscripted, specialists supported, formalists harmed. The hybrid classification holds both facts in one structure and lets the engine measure which dominates seat by seat instead of resolving the ambiguity by declaration. The mandatrophy question is whether the operational mandate is dead while the arrangement persists on identity inertia: theater rising to 0.35 is consistent with partial atrophy but stays below dominance, and the genealogy mismatch check (founding_problem_status contested with disappearance_verdict world_rearranges) does not flag a zombie, because the community attests a live problem and outside researchers attest only modest transfer. The receipt surface records that the gains of the costly side accrue to the specialist seat and that fixing (dismantling or reforming the calendar) is prohibitive relative to benefit: no other institution currently supplies the transmission, and those who would bear the cost are not those who would gain.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the operational-competence reading structurally diverge from its sibling readings of the same catastrophe-memory kernel?',
    'Compile all readings and compare authored epsilon, beneficiary and victim sets, and claimed types: a difference confined to emphasis is not structural; a difference in epsilon or in who pays is.',
    'If the readings differ only in emphasis they would collapse back into one constraint; if epsilon and the seat structure differ they are distinct constraints and must remain decomposed and linked.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis location of the disagreement among readings of the kernel.').

omega_variable(
    competence_transfer_efficacy,
    'Does ritual rehearsal measurably improve survival response, or does it transmit only confidence?',
    'Natural experiments comparing communities with and without rehearsal, plus the preparedness literature on drills and their transfer to actual emergencies.',
    'If transfer is strong, epsilon drops toward the coordination end and the costs are the price of training; if transfer is weak, the arrangement is closer to a snare in which symbolic compliance is sold as competence.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(competence_transfer_efficacy, empirical, 'Whether rehearsal transmits capacity or only confidence.').

omega_variable(
    symbol_substance_separability,
    'Can the operational competence be transmitted without the symbolic form, or is the form load-bearing for the transmission?',
    'Comparison of communities that stripped or retained symbolic elements while keeping rehearsal content, and assessment of whether competence survives the change.',
    'If the form is load-bearing, this reading converges with the embedded-hybrid reading and part of its extractiveness should be attributed to the coordination the form provides; if not, purely symbolic activity is separable cost.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(symbol_substance_separability, conceptual, 'Whether competence and symbolic form are separable.').

omega_variable(
    specialist_capture_ambiguity,
    'Are ritual specialists fairly compensated custodians of the curriculum, or rent collectors on the memory?',
    'Account of communal support flows (dues, honoraria, institutional budgets) against the service rendered (teaching, liturgy, adjudication, calendar maintenance) and comparison with secular training institutions.',
    'If capture dominates, gain_flow stays on the specialists and the arrangement is capture-flavored; if service dominates, the specialists'' directionality moves back toward the receiving end and the cost attributed to them falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(specialist_capture_ambiguity, empirical, 'Whether specialists capture or are paid for the transmission.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_transmission__operational_competence_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_transmission__operational_competence_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(cata_tr_t10, catastrophe_memory_transmission__operational_competence_reading, theater_ratio, 10, 0.23).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_transmission__operational_competence_reading, theater_ratio, 20, 0.26).
narrative_ontology:measurement(cata_tr_t30, catastrophe_memory_transmission__operational_competence_reading, theater_ratio, 30, 0.29).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_transmission__operational_competence_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement(cata_tr_t50, catastrophe_memory_transmission__operational_competence_reading, theater_ratio, 50, 0.34).
narrative_ontology:measurement(cata_tr_t60, catastrophe_memory_transmission__operational_competence_reading, theater_ratio, 60, 0.35).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_transmission__operational_competence_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(cata_be_t10, catastrophe_memory_transmission__operational_competence_reading, base_extractiveness, 10, 0.33).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_transmission__operational_competence_reading, base_extractiveness, 20, 0.35).
narrative_ontology:measurement(cata_be_t30, catastrophe_memory_transmission__operational_competence_reading, base_extractiveness, 30, 0.37).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_transmission__operational_competence_reading, base_extractiveness, 40, 0.39).
narrative_ontology:measurement(cata_be_t50, catastrophe_memory_transmission__operational_competence_reading, base_extractiveness, 50, 0.41).
narrative_ontology:measurement(cata_be_t60, catastrophe_memory_transmission__operational_competence_reading, base_extractiveness, 60, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_memory_transmission__operational_competence_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(cata_su_t10, catastrophe_memory_transmission__operational_competence_reading, suppression_requirement, 10, 0.51).
narrative_ontology:measurement(cata_su_t20, catastrophe_memory_transmission__operational_competence_reading, suppression_requirement, 20, 0.48).
narrative_ontology:measurement(cata_su_t30, catastrophe_memory_transmission__operational_competence_reading, suppression_requirement, 30, 0.45).
narrative_ontology:measurement(cata_su_t40, catastrophe_memory_transmission__operational_competence_reading, suppression_requirement, 40, 0.43).
narrative_ontology:measurement(cata_su_t50, catastrophe_memory_transmission__operational_competence_reading, suppression_requirement, 50, 0.41).
narrative_ontology:measurement(cata_su_t60, catastrophe_memory_transmission__operational_competence_reading, suppression_requirement, 60, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_transmission__operational_competence_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_transmission__operational_competence_reading, catastrophe_memory_transmission__symbol_continuity_reading).
narrative_ontology:affects_constraint(catastrophe_memory_transmission__operational_competence_reading, catastrophe_memory_transmission__hybrid_embedded_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the catastrophe_memory_transmission kernel: the operational-competence reading (this story) assesses ritual by transmitted capacity; the symbol-continuity reading assesses it by fidelity of form and mourning value; the hybrid-embedded reading denies that the two can be separated. Epsilon differs across readings because what counts as cost differs: under the operational reading, effort that transmits no capacity is cost; under the symbol-continuity reading, that same effort is the good itself.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
