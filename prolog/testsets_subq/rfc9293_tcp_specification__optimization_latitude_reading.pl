% ============================================================================
% CONSTRAINT STORY: rfc9293_tcp_specification__optimization_latitude_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_rfc9293_tcp_specification__optimization_latitude_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: rfc9293_tcp_specification__optimization_latitude_reading
 *   human_readable: RFC 9293 Outcome Contract with Implementation Latitude for Performance Optimization
 *   domain: technological/standards
 *
 * SUMMARY:
 *   RFC 9293 consolidates the TCP specification into a behavioral contract:
 *   endpoints exchange a reliable, ordered byte stream, connection lifecycle
 *   states are defined, and failure modes are described, while congestion
 *   control, pacing, buffering and retransmission strategy are left to the
 *   implementer. This story is one reading of that kernel, and it takes the
 *   latitude as the point: the document coordinates on outcomes and
 *   deliberately does not coordinate on means. That is what makes
 *   heterogeneous stacks interoperable and simultaneously what makes
 *   performance competition -- CUBIC, BBR, DCTCP and whatever ships next --
 *   possible without renegotiating the standard. The reading is not free of
 *   cost. Because the specification mandates no congestion control algorithm,
 *   the shared bottleneck is managed by self-interested senders and by
 *   operators who deploy queue management on their own initiative. The story
 *   therefore declares beneficiaries (the parties who can exercise the
 *   latitude) and victims (the parties who absorb its externalities) while
 *   claiming rope: the arrangement's primary function is coordination and the
 *   extractive margin is secondary and separable in principle.
 *
 * KEY AGENTS:
 *   - tcp_stack_implementers: agenda setter and beneficiary (organized/mobile) -- turns the semantic contract into shipped algorithm choices
 *   - congestion_control_designers: beneficiary (moderate/constrained) -- proposes and measures alternatives deployable without changing the contract
 *   - content_and_cdn_operators: beneficiary (institutional/mobile) -- deploys optimized stacks at scale and realizes the performance margin
 *   - network_operators: payer (institutional/constrained) -- carries the resulting queues and must deploy buffer management to defend the shared network
 *   - small_stack_maintainers: payer (powerless/constrained) -- must interoperate with optimizations they cannot match
 *   - latency_sensitive_applications: payer (moderate/constrained) -- absorbs queueing delay produced by others' optimization
 *   - ietf_transport_area_directorate: observer (organized/analytical) -- reads implementation reports and decides whether the bounds need restating
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(rfc9293_tcp_specification__optimization_latitude_reading, 0.28).
domain_priors:suppression_score(rfc9293_tcp_specification__optimization_latitude_reading, 0.12).
domain_priors:theater_ratio(rfc9293_tcp_specification__optimization_latitude_reading, 0.08).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(rfc9293_tcp_specification__optimization_latitude_reading, extractiveness, 0.28).
narrative_ontology:constraint_metric(rfc9293_tcp_specification__optimization_latitude_reading, suppression_requirement, 0.12).
narrative_ontology:constraint_metric(rfc9293_tcp_specification__optimization_latitude_reading, theater_ratio, 0.08).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(rfc9293_tcp_specification__optimization_latitude_reading, accessibility_collapse, 0.32).
narrative_ontology:constraint_metric(rfc9293_tcp_specification__optimization_latitude_reading, resistance, 0.22).

% --- Constraint claim ---
narrative_ontology:constraint_claim(rfc9293_tcp_specification__optimization_latitude_reading, rope).
narrative_ontology:human_readable(rfc9293_tcp_specification__optimization_latitude_reading, "RFC 9293 Outcome Contract with Implementation Latitude for Performance Optimization").
narrative_ontology:topic_domain(rfc9293_tcp_specification__optimization_latitude_reading, "technological/standards").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(rfc9293_tcp_specification__optimization_latitude_reading, 'dd01c913-33c4-428b-a2ac-15c3d4269e30').
narrative_ontology:cs_kernel_codification('dd01c913-33c4-428b-a2ac-15c3d4269e30', fixed_text).
narrative_ontology:cs_authority_grounding('dd01c913-33c4-428b-a2ac-15c3d4269e30', expertise).
narrative_ontology:cs_interpretation_layer_present('dd01c913-33c4-428b-a2ac-15c3d4269e30').
narrative_ontology:cs_reading_relation('dd01c913-33c4-428b-a2ac-15c3d4269e30', rfc9293_tcp_specification__strict_invariance_reading, coexists_with).
narrative_ontology:cs_reading_relation('dd01c913-33c4-428b-a2ac-15c3d4269e30', rfc9293_tcp_specification__middlebox_realism_reading, influences).
narrative_ontology:cs_axiom('dd01c913-33c4-428b-a2ac-15c3d4269e30', foundational, specification_binds_observable_behavior).
narrative_ontology:cs_axiom_status(specification_binds_observable_behavior, holdable).
narrative_ontology:cs_axiom_grounding('dd01c913-33c4-428b-a2ac-15c3d4269e30', specification_binds_observable_behavior, conventional).
narrative_ontology:cs_axiom('dd01c913-33c4-428b-a2ac-15c3d4269e30', foundational, algorithm_choice_within_semantic_bounds_is_legitimate).
narrative_ontology:cs_axiom_status(algorithm_choice_within_semantic_bounds_is_legitimate, holdable).
narrative_ontology:cs_axiom_grounding('dd01c913-33c4-428b-a2ac-15c3d4269e30', algorithm_choice_within_semantic_bounds_is_legitimate, instrumental).
narrative_ontology:cs_axiom('dd01c913-33c4-428b-a2ac-15c3d4269e30', secondary, congestion_control_outside_transport_specification).
narrative_ontology:cs_axiom_status(congestion_control_outside_transport_specification, overridden).
narrative_ontology:cs_axiom_grounding('dd01c913-33c4-428b-a2ac-15c3d4269e30', congestion_control_outside_transport_specification, conventional).
narrative_ontology:cs_reference_frame('dd01c913-33c4-428b-a2ac-15c3d4269e30', semantic_contract_authority).
narrative_ontology:cs_drift_state('dd01c913-33c4-428b-a2ac-15c3d4269e30', contemporary_high_speed_deployment, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('dd01c913-33c4-428b-a2ac-15c3d4269e30', '').
narrative_ontology:cs_kernel_id(rfc9293_tcp_specification__optimization_latitude_reading, rfc9293_tcp_specification).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(rfc9293_tcp_specification__optimization_latitude_reading, congestion_control_designers).
narrative_ontology:constraint_beneficiary(rfc9293_tcp_specification__optimization_latitude_reading, content_and_cdn_operators).
narrative_ontology:constraint_beneficiary(rfc9293_tcp_specification__optimization_latitude_reading, tcp_stack_implementers).
narrative_ontology:constraint_victim(rfc9293_tcp_specification__optimization_latitude_reading, network_operators).
narrative_ontology:constraint_victim(rfc9293_tcp_specification__optimization_latitude_reading, small_stack_maintainers).
narrative_ontology:constraint_victim(rfc9293_tcp_specification__optimization_latitude_reading, latency_sensitive_applications).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Read the specification and decide what actually ships: which congestion control, pacing, buffering and retransmission strategies to use inside the stated behavioral contract. The latitude is what lets them differentiate on performance without renegotiating interoperability, and where the contract is not the only option they can move to another transport.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__optimization_latitude_reading, tcp_stack_implementers, agenda_setter,
    organized, generational, mobile, global).

% Propose, simulate and measure alternative algorithms (CUBIC, BBR, DCTCP and successors) that fit inside the same byte-stream contract. Their work reaches the network only through implementers who adopt it, so they depend on the latitude without controlling it; their standing rides on outcomes measured at shared bottlenecks.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__optimization_latitude_reading, congestion_control_designers, beneficiary,
    moderate, biographical, constrained, global).

% Control large fleets of servers and can deploy tuned stacks across them. Their scale lets them realize the performance gains the latitude allows, while the loss their flows induce is spread across everyone sharing the bottleneck; the gains land on their balance sheet more visibly than the costs land on anyone's.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__optimization_latitude_reading, content_and_cdn_operators, beneficiary,
    institutional, biographical, mobile, global).

% Carry whatever endpoints send. They see queue growth when senders optimize without coordination and must deploy active queue management and capacity to keep latency tolerable. They cannot remove the transport from their networks and have no authority over endpoint algorithm choice, so they absorb a cost set by others.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__optimization_latitude_reading, network_operators, payer,
    institutional, generational, constrained, global).

% Maintain implementations for embedded devices, hobby systems or small vendors. They must interoperate with every optimization in the field but have no engineering budget to compete on congestion control, so they carry the compatibility burden without the performance upside.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__optimization_latitude_reading, small_stack_maintainers, payer,
    powerless, biographical, constrained, global).

% Interactive applications that share bottleneck queues with bulk senders. Their delay is set by a queue that others' optimization fills; they cannot opt out of the shared path and their interest is not represented when algorithm choices are made.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__optimization_latitude_reading, latency_sensitive_applications, payer,
    moderate, immediate, constrained, global).

% Reads implementation reports, interoperability results and deployment measurements, and decides whether the specification's bounds need restating or new guidance. It neither collects the performance gains nor carries the queues; its power is the authority to publish.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__optimization_latitude_reading, ietf_transport_area_directorate, observer,
    organized, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(rfc9293_tcp_specification__optimization_latitude_reading, content_and_cdn_operators).
narrative_ontology:fixing_cost_class(rfc9293_tcp_specification__optimization_latitude_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one behavioral contract -- a reliable, ordered byte stream with defined connection lifecycle and failure semantics -- so that independently developed implementations interoperate without pairwise negotiation, while leaving algorithm choice (congestion control, pacing, buffering, retransmission) to the implementer inside those bounds.
% TRANSFER_FUNCTION: Moves permission and performance: implementers and large deployers gain the ability to improve throughput unilaterally, and the resulting congestion loss and queueing delay are transferred onto competing flows, small maintainers and the operators who must manage the queues. The specification itself transfers nothing directly -- it allocates discretion.
% ABSENT_VOICES: Flows that share a bottleneck with an aggressive sender, and latency-sensitive applications, are not in the room when algorithms are chosen; the deployed base votes with code. Operators who must manage queues argue for queue management and fairness but hold no authority over endpoint behavior. Their objections appear in measurement research rather than in the specification text.
% DISAPPEARANCE_RATIONALE: Every socket-based application, every transport stack and every forwarder is organized around this contract. If it vanished overnight, applications would need another transport contract immediately; QUIC's existence shows the rearrangement is possible in principle but demonstrates how much infrastructure would have to move.
% FOUNDING_PROBLEM: Independent hosts needed a common transport contract so that any two systems could exchange a reliable byte stream without each pair negotiating a private protocol, while each system kept room to optimize for its own hardware and network conditions.
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the benefiting set: application developers who rely on the socket contract, network operators who depend on universal interoperability, and the measurement community that documents implementation diversity. Nobody disputes the interoperability problem is real; the contest is over how much latitude is safe, which is a different question from whether the founding problem still exists.
narrative_ontology:disappearance_verdict(rfc9293_tcp_specification__optimization_latitude_reading, world_rearranges).
narrative_ontology:founding_problem_status(rfc9293_tcp_specification__optimization_latitude_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(rfc9293_tcp_specification__optimization_latitude_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(rfc9293_tcp_specification__optimization_latitude_reading, 'none', 1).
narrative_ontology:epsilon_provenance(rfc9293_tcp_specification__optimization_latitude_reading, 0.28, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(rfc9293_tcp_specification__optimization_latitude_reading_tests).
:- end_tests(rfc9293_tcp_specification__optimization_latitude_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim is rope because the arrangement solves a real collective-action problem at low coercive overhead: no host is compelled to use this transport, yet nearly all do, because the alternative is pairwise negotiation. Extractiveness is authored at 0.28 rather than near zero because the latitude is not purely permissive -- it delegates an unmanaged shared resource to self-interested algorithm choice, and the specification mandates no congestion control at all. That is a real extractive margin, but it is a margin, not the function. Suppression is low (0.12): nothing coerces participation and the specification suppresses no alternatives; competing transports coexist. Theater is low (0.08) because conformance activity is mostly functional -- interoperability tests catch real breakage -- rather than performative. Accessibility collapse is 0.32: once an implementer understands the contract, the space of viable alternatives is bounded but not closed, since the socket API and the deployed base bind more tightly than the specification's logic. Resistance is 0.22: implementers resist tighter constraints on algorithm choice, operators push for queue management, and no party resists the interoperability core. The Boltzmann coordination type is information_standard rather than global_infrastructure: the constraint's coordination function is agreeing on a wire contract, which is the information-standard shape with minimal inherent overhead; planetary scale is a property of the network it runs on, not of the coordination problem the document solves. The cost of that choice is a low floor, which makes any excess extraction visible -- the honest trade for a specification that delegates congestion control elsewhere. The temporal series run on one shared grid (0, 8, 16, 24, 32, 40) so every metric is authored at every examined point: extractiveness rises from 0.10 to 0.28 as bandwidth, buffer sizes and the number of competing implementations grew, while theater stays low throughout.
 *
 * PERSPECTIVAL GAP:
 *   From the implementer's seat the specification is a permission slip: a contract that guarantees interoperability while leaving the meaningful decisions open. From the operator's seat the same document is a delegation of the shared network: it guarantees that everyone will speak the same protocol, not that anyone will manage the queue. From the small maintainer's seat it is a compatibility tax. The seats do not disagree about the facts; they occupy different positions relative to the same latitude, and the engine should compute that divergence from the structural data rather than from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   The declarations map structural relationships rather than conventional labels. Implementers, algorithm designers and large deployers are declared beneficiaries because the latitude lowers their cost of improving performance without requiring anyone else's agreement -- they exercise a permission unilaterally. Network operators, small maintainers and latency-sensitive applications are declared victims because the same permission shifts costs onto them: queueing delay, compatibility burden and competitive pressure respectively. Exit modulates the derivation: large deployers are mobile (they can switch stacks and transports), while operators and latency-sensitive applications are constrained by the deployed base. Nothing here is a matter of intent -- nobody chose to impose cost -- which is why the institutional and moderate power atoms contain both beneficiaries and payers, and the derived directionality for those atoms should land near symmetric rather than at either extreme. No override is authored: the mixed derivation is the accurate description for those atoms.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question this reading has to answer is whether the latitude is coordination or extraction wearing coordination's clothes. Two checks separate them. First, the founding problem: interoperability between independent implementations is still live -- the disappearance verdict is world_rearranges, not world_unchanged -- so the arrangement is not a piton kept alive by inertia. Second, the beneficiary structure: the parties who collect from the latitude are also the parties doing the maintenance work, and the parties who pay are not organized around a competing structure that the latitude suppresses. A pure extraction case would show the reverse: a coordination story as cover, exits suppressed, and a narrow seat capturing while everyone else pays. What this reading does show is a genuine extractive margin inside a genuine coordination function, and the honest classification depends on how large that margin is -- which is exactly what the separability omega is for.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    rfc9293_reading_indeterminacy,
    'Which reading of the RFC 9293 kernel actually characterizes its binding force: the outcome contract with optimization latitude, exact state-machine invariance, or deployed-path realism?',
    'Compare classification results across the three sibling stories and test each against implementation survey data: how much implementation divergence exists in the field while interoperability continues to hold.',
    'If strict invariance is correct, this story''s low suppression understates the coercion needed to hold implementations to one path; if middlebox realism is correct, the specification''s authority is subordinate to deployed behavior and the beneficiary set authored here is wrong.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rfc9293_reading_indeterminacy, conceptual, 'Which reading of the kernel the specification''s authority instantiates.').

omega_variable(
    latitude_extraction_separability,
    'Is the congestion externality separable from the optimization latitude that enables performance innovation?',
    'Measure whether throughput and latency gains survive when congestion control is constrained to a fair-sharing family; if the gains persist, the externality is separable from the latitude.',
    'If separable, the extractive margin is contingent policy rather than the price of coordination and the constraint''s effective extraction is lower than the raw externality suggests; if inseparable, the margin belongs to the coordination cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(latitude_extraction_separability, empirical, 'Whether the externality-shifting margin can be removed without losing the performance benefit.').

omega_variable(
    semantic_bound_enforceability,
    'Can ''within semantic bounds'' be enforced at all, given that the specification mandates no congestion control algorithm and conformance testing observes interoperability rather than fairness?',
    'Survey deployed conformance suites and queue-management deployment rates; correlate congestion events with the presence or absence of buffer management on the path.',
    'If unenforceable, the latitude is unbounded in the dimension that matters most for the shared network, which raises effective extraction toward the hybrid range regardless of the coordination function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(semantic_bound_enforceability, empirical, 'Whether the semantic bounds have any enforcement mechanism beyond voluntary compliance.').

omega_variable(
    performance_versus_fairness_weighting,
    'Should the latitude be judged by aggregate performance or by distributional fairness across flows?',
    'No empirical resolution -- depends on policy values and would be settled by community decision rather than measurement.',
    'Determines whether the authored extraction counts as a cost to be corrected or as an acceptable price of innovation, and therefore whether the claim of coordination-dominant classification stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(performance_versus_fairness_weighting, preference, 'The value choice between aggregate performance and flow fairness.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(rfc9293_tcp_specification__optimization_latitude_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(rfc9_tr_t0, rfc9293_tcp_specification__optimization_latitude_reading, theater_ratio, 0, 0.03).
narrative_ontology:measurement(rfc9_tr_t8, rfc9293_tcp_specification__optimization_latitude_reading, theater_ratio, 8, 0.04).
narrative_ontology:measurement(rfc9_tr_t16, rfc9293_tcp_specification__optimization_latitude_reading, theater_ratio, 16, 0.05).
narrative_ontology:measurement(rfc9_tr_t24, rfc9293_tcp_specification__optimization_latitude_reading, theater_ratio, 24, 0.06).
narrative_ontology:measurement(rfc9_tr_t32, rfc9293_tcp_specification__optimization_latitude_reading, theater_ratio, 32, 0.07).
narrative_ontology:measurement(rfc9_tr_t40, rfc9293_tcp_specification__optimization_latitude_reading, theater_ratio, 40, 0.08).

% Extraction over time
narrative_ontology:measurement(rfc9_be_t0, rfc9293_tcp_specification__optimization_latitude_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(rfc9_be_t8, rfc9293_tcp_specification__optimization_latitude_reading, base_extractiveness, 8, 0.14).
narrative_ontology:measurement(rfc9_be_t16, rfc9293_tcp_specification__optimization_latitude_reading, base_extractiveness, 16, 0.19).
narrative_ontology:measurement(rfc9_be_t24, rfc9293_tcp_specification__optimization_latitude_reading, base_extractiveness, 24, 0.23).
narrative_ontology:measurement(rfc9_be_t32, rfc9293_tcp_specification__optimization_latitude_reading, base_extractiveness, 32, 0.26).
narrative_ontology:measurement(rfc9_be_t40, rfc9293_tcp_specification__optimization_latitude_reading, base_extractiveness, 40, 0.28).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(rfc9293_tcp_specification__optimization_latitude_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(rfc9293_tcp_specification__optimization_latitude_reading, information_standard).
narrative_ontology:affects_constraint(rfc9293_tcp_specification__optimization_latitude_reading, rfc9293_tcp_specification__strict_invariance_reading).
narrative_ontology:affects_constraint(rfc9293_tcp_specification__optimization_latitude_reading, rfc9293_tcp_specification__middlebox_realism_reading).

% DUAL FORMULATION NOTE:
% RFC 9293 is one document but three structurally distinct constraints depending on what is taken to bind. The optimization-latitude reading (this file) treats the outcome contract as authoritative and the implementation path as free; the strict-invariance reading treats the state machine as authoritative and the path as fixed; the middlebox-realism reading treats the deployed path as authoritative and the text as aspirational. Their extraction values diverge sharply -- low here, moderate under strict invariance (conformance coercion), high under middlebox realism (third-party imposition) -- so per the invariance principle they are separate stories linked in one family rather than one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
