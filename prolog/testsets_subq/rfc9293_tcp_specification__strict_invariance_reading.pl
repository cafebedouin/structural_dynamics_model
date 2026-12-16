% ============================================================================
% CONSTRAINT STORY: rfc9293_tcp_specification__strict_invariance_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_rfc9293_tcp_specification__strict_invariance_reading, []).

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
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: rfc9293_tcp_specification__strict_invariance_reading
 *   human_readable: RFC 9293 TCP State-Machine Invariance (Strict Invariance Reading)
 *   domain: technical/standards/network_protocol_engineering
 *
 * SUMMARY:
 *   RFC 9293 consolidates the TCP specification into a state machine with
 *   transition tables, and the strict invariance reading holds that
 *   implementations must replicate it exactly: any deviation, including
 *   middlebox rewriting, is nonconformance. The constraint is a coordination
 *   standard of extraordinary reach. Every host on the internet speaks it, no
 *   one is licensed to implement it, and no rent is collected from it. The
 *   extractive edge is not a rent but an incidence question: the deployed
 *   base of dominant stacks defines what 'the state machine' is taken to
 *   mean, so exact conformance is cheapest for those whose behavior is
 *   already the reference and most expensive for small implementers matching
 *   the incumbents' reading of an underdetermined text. Protocol innovators
 *   who found TCP unextendable occupy the excluded seat; QUIC on UDP is their
 *   exit. Claim and metrics are authored independently: the constraint is
 *   claimed as rope because its dominant function is coordination with no
 *   capturing seat, while the metrics record a modest, rising extractive
 *   component from ossification and conformance-cost incidence.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(rfc9293_tcp_specification__strict_invariance_reading, 0.3).
domain_priors:suppression_score(rfc9293_tcp_specification__strict_invariance_reading, 0.32).
domain_priors:theater_ratio(rfc9293_tcp_specification__strict_invariance_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(rfc9293_tcp_specification__strict_invariance_reading, extractiveness, 0.3).
narrative_ontology:constraint_metric(rfc9293_tcp_specification__strict_invariance_reading, suppression_requirement, 0.32).
narrative_ontology:constraint_metric(rfc9293_tcp_specification__strict_invariance_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(rfc9293_tcp_specification__strict_invariance_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(rfc9293_tcp_specification__strict_invariance_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(rfc9293_tcp_specification__strict_invariance_reading, rope).
narrative_ontology:human_readable(rfc9293_tcp_specification__strict_invariance_reading, "RFC 9293 TCP State-Machine Invariance (Strict Invariance Reading)").
narrative_ontology:topic_domain(rfc9293_tcp_specification__strict_invariance_reading, "technical/standards/network_protocol_engineering").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(rfc9293_tcp_specification__strict_invariance_reading, 'fa1dd3f4-90ee-4f7d-b148-ee4c09bc1773').
narrative_ontology:cs_kernel_codification('fa1dd3f4-90ee-4f7d-b148-ee4c09bc1773', fixed_text).
narrative_ontology:cs_authority_grounding('fa1dd3f4-90ee-4f7d-b148-ee4c09bc1773', practice).
narrative_ontology:cs_interpretation_layer_present('fa1dd3f4-90ee-4f7d-b148-ee4c09bc1773').
narrative_ontology:cs_reading_relation('fa1dd3f4-90ee-4f7d-b148-ee4c09bc1773', rfc9293_tcp_specification__optimization_latitude_reading, forecloses).
narrative_ontology:cs_reading_relation('fa1dd3f4-90ee-4f7d-b148-ee4c09bc1773', rfc9293_tcp_specification__middlebox_realism_reading, influences).
narrative_ontology:cs_axiom('fa1dd3f4-90ee-4f7d-b148-ee4c09bc1773', foundational, exact_state_machine_replication_required).
narrative_ontology:cs_axiom_status(exact_state_machine_replication_required, holdable).
narrative_ontology:cs_axiom_grounding('fa1dd3f4-90ee-4f7d-b148-ee4c09bc1773', exact_state_machine_replication_required, conventional).
narrative_ontology:cs_axiom('fa1dd3f4-90ee-4f7d-b148-ee4c09bc1773', foundational, middlebox_modification_is_nonconformant).
narrative_ontology:cs_axiom_status(middlebox_modification_is_nonconformant, holdable).
narrative_ontology:cs_axiom_grounding('fa1dd3f4-90ee-4f7d-b148-ee4c09bc1773', middlebox_modification_is_nonconformant, instrumental).
narrative_ontology:cs_reference_frame('fa1dd3f4-90ee-4f7d-b148-ee4c09bc1773', invariant_state_machine_specification).
narrative_ontology:cs_drift_state('fa1dd3f4-90ee-4f7d-b148-ee4c09bc1773', post_middlebox_internet, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('fa1dd3f4-90ee-4f7d-b148-ee4c09bc1773', '').
narrative_ontology:cs_kernel_id(rfc9293_tcp_specification__strict_invariance_reading, rfc9293_tcp_specification).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(rfc9293_tcp_specification__strict_invariance_reading, dominant_stack_maintainers).
narrative_ontology:constraint_beneficiary(rfc9293_tcp_specification__strict_invariance_reading, application_developers).
narrative_ontology:constraint_beneficiary(rfc9293_tcp_specification__strict_invariance_reading, end_users).
narrative_ontology:constraint_victim(rfc9293_tcp_specification__strict_invariance_reading, embedded_stack_implementers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(rfc9293_tcp_specification__strict_invariance_reading, middlebox_operators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Authors and maintains the TCP specification, adjudicates errata, and publishes implementation guidance. Under the strict reading its text is binding on every implementation; in practice it holds no enforcement power beyond consensus and its output is only authoritative once the deployed base accepts it. It bears the cost of any specification text that ossifies into the internet.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__strict_invariance_reading, ietf_tcpm_working_group, agenda_setter,
    institutional, generational, constrained, global).

% The OS vendors whose in-kernel TCP stacks carry most of the internet's traffic. Their behavior is the reference against which conformance is judged, so 'the invariant state machine' tends to be read as what they already ship. They can extend the protocol unilaterally and have it ratified later; the strict reading costs them little because they supply its content.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__strict_invariance_reading, dominant_stack_maintainers, beneficiary,
    institutional, generational, arbitrage, global).

% Small and embedded TCP stacks in device firmware, RTOS network layers, and test harnesses that must interoperate with the dominant stacks. They have no seat in the specification process, must match the state machine as the incumbents interpret it, and absorb the full cost of every ambiguity. Deviation is punished immediately by interoperability failure rather than by a negotiated process.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__strict_invariance_reading, embedded_stack_implementers, payer,
    moderate, biographical, constrained, global).

% NAT and carrier-grade NAT devices, firewalls, load balancers, and deep-inspection appliances that rewrite, drop, or normalize TCP traffic. Under the strict reading their behavior is nonconformance; in practice the network cannot run without them and their assumptions constrain what implementations may safely send. They bear the cost of tracking specification change and exercise de facto authority over what survives on the wire.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__strict_invariance_reading, middlebox_operators, payer,
    organized, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(rfc9293_tcp_specification__strict_invariance_reading, middlebox_operators, agenda_setter).

% Write against the socket API and rely on TCP's promised semantics without implementing them. They collect the interoperability dividend and pay for it with a frozen feature set: anything TCP cannot express must be rebuilt above UDP. Their exit is to a different transport, not to a different TCP.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__strict_invariance_reading, application_developers, beneficiary,
    moderate, biographical, constrained, global).

% Rely on TCP for web, mail, and file traffic without any voice in its specification. They receive reliable ordered delivery and bear a transport whose performance ceiling is set by the deployed base's tolerance for change. Their only exit runs through applications that switch transports underneath them.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__strict_invariance_reading, end_users, beneficiary,
    powerless, biographical, constrained, global).

% Engineers who wanted to extend or improve TCP in place and found the path blocked by middlebox intolerance and strict-conformance assumptions. They hold that the invariant state machine has made TCP unextendable. Many left: QUIC re-implements the reliable byte stream on UDP precisely to escape this constraint. Their absence from the specification's authority structure is a cost the strict reading does not price.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__strict_invariance_reading, transport_protocol_innovators, excluded,
    organized, generational, mobile, global).

% Measure path behavior, middlebox deployment, and implementation conformance. They can document the gap between the invariant state machine and observed traffic but cannot alter either side. Their findings are the evidence base on which all three readings of the kernel draw.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__strict_invariance_reading, internet_measurement_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(rfc9293_tcp_specification__strict_invariance_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Any host must open a reliable, ordered byte stream to any other host across independently administered networks, without bilateral negotiation, shared hardware, or a common vendor. The state machine is the shared convention that makes one implementation interoperable with every other.
% TRANSFER_FUNCTION: Moves behavioral latitude from individual implementations to the shared specification. Each implementer surrenders the freedom to deviate in exchange for global reachability, while the specification absorbs the accumulated constraints of the deployed base. No money moves; what is transferred is the right to decide what TCP does.
% ABSENT_VOICES: Transport innovators who found TCP unextendable are absent from the specification's authority structure and have largely left for QUIC on UDP. End users have no seat at all. Middlebox operators appear only as an obstacle to be accommodated, never as a party whose behavior is itself being specified.
% DISAPPEARANCE_RATIONALE: If the TCP specification and its conformance expectation vanished overnight, every socket-based application would lose reliable delivery within one round trip; implementations would diverge into vendor dialects and cross-network communication would degrade to whatever pairs happened to interoperate. The internet as a single addressable network would fragment, which is why QUIC reproduced TCP's semantics rather than discarding them.
% FOUNDING_PROBLEM: Independent hosts on heterogeneous, lossy networks needed a reliable, ordered byte stream without bilateral agreement or a common implementation; early transport designs had incompatible semantics and no shared notion of connection state.
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the IETF by the deployment record: every major OS ships a conforming stack, and QUIC re-implements reliable byte-stream semantics on UDP rather than abandoning them, which is independent evidence the problem is live. Middlebox measurement studies document both the problem's persistence and the pressure on the strict reading's answer. The incumbents' own interest in calling the problem live is discounted here.
narrative_ontology:disappearance_verdict(rfc9293_tcp_specification__strict_invariance_reading, world_rearranges).
narrative_ontology:founding_problem_status(rfc9293_tcp_specification__strict_invariance_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(rfc9293_tcp_specification__strict_invariance_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(rfc9293_tcp_specification__strict_invariance_reading, 'none', 1).
narrative_ontology:epsilon_provenance(rfc9293_tcp_specification__strict_invariance_reading, 0.3, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(rfc9293_tcp_specification__strict_invariance_reading_tests).
:- end_tests(rfc9293_tcp_specification__strict_invariance_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low but not zero (0.30 at interval end): no party collects a rent, yet the strict reading converts an underdetermined text into a conformance obligation whose cost falls unevenly. Suppression is moderate (0.32) because deviation is punished by interoperability failure rather than by an authority, and alternatives to TCP exist (QUIC, SCTP), so exit is not closed. Theater is low (0.22) and rising slowly: the specification is genuinely functional, but the claim of an 'invariant state machine' is partly performed by maintenance activity that ratifies what implementations already do. Accessibility collapse is moderate-low (0.38) because once the constraint is understood the alternative is another transport, not another TCP. Resistance is moderate (0.42): middlebox deployment, unilateral stack extensions, and the QUIC migration are all active departures. All measurements share one time grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge by power and exit, not by opinion. From the working group's seat the constraint is a consensus artifact it maintains; from the dominant maintainers' seat it ratifies their behavior at little cost; from an embedded implementer's seat it is an exacting external standard with no appeal process, where a single ambiguity is paid for in field failures; from a middlebox operator's seat the same text is an obstacle the network's actual requirements override daily. The engine computes these divergences from power and exit data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats that collect interoperability without bearing conformance cost: application developers and end users sit on the subsidy side. Dominant stack maintainers sit near the beneficiary end with arbitrage exit, since the norm ratifies their behavior. Embedded implementers are the clearest target seat: moderate power, constrained exit, full conformance cost. Middlebox operators are dual-positioned: they bear the cost of being classified as violators while holding de facto agenda power over what survives on the wire, which pulls their derived directionality toward the symmetric middle. Innovators are excluded rather than targeted, and their real exit (QUIC) damps directionality. Researchers are analytical and carry none.
 *
 * MANDATROPHY ANALYSIS:
 *   The strict reading's mandate has not atrophied in function: interoperability is still delivered. What has drifted is the claim of determinacy, since the state machine is maintained as invariant while interpretation migrates to the deployed base. That is not yet a piton, because the function is real and concentrated beneficiaries do benefit from it, but it is the mechanism by which a rope can become a tangled rope. The classification question is whether 'exact replication' is coordination (everyone must agree) or capture (the incumbents' agreement is what everyone must match). The specification_determinacy and conformance_cost_incidence omegas are the resolvers.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of RFC 9293 is authoritative: the invariant state machine, behavioral latitude within semantic bounds, or the path-dependent protocol the deployed network actually runs?',
    'Differential testing across independent stacks combined with measurement of middlebox behavior, and a formal comparison of the specification text against the state machines implementations actually expose.',
    'Under optimization_latitude_reading the constraint''s extractiveness falls toward the coordination floor and its suppression falls with it; under middlebox_realism_reading the specification is one input among many and the effective constraint is the deployed path, which would relocate the classifying seat from the IETF to network operators.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'This story is one reading of the rfc9293_tcp_specification kernel; siblings are optimization_latitude_reading and middlebox_realism_reading.').

omega_variable(
    specification_determinacy,
    'Is the RFC 9293 state machine determinate enough that exact replication is even a well-defined requirement?',
    'Formal extraction of the state machine from the text and exhaustive comparison with implementation state machines, enumerating underspecified transitions (simultaneous open and close races, RST handling, window edge cases) where the text admits multiple conformant behaviors.',
    'If the text is materially underdetermined, ''exact replication'' collapses into ''replicate what the dominant implementations do'', converting a coordination standard into an incumbent-defining one and raising the extractive reading of the constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(specification_determinacy, empirical, 'Whether strict invariance is a well-defined requirement or an appeal to the reference implementation.').

omega_variable(
    conformance_cost_incidence,
    'Who actually bears the cost of exact conformance, and is it distributed in proportion to the benefit received?',
    'Comparative study of conformance-testing effort and interoperability-failure incidence across stack sizes, from in-kernel OS stacks to embedded and independent implementations.',
    'If small implementers bear most of the cost while incumbents define the standard, the constraint is asymmetric at the seat level even though its coordination function is genuine; if costs track benefits, the rope claim holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(conformance_cost_incidence, empirical, 'Incidence of conformance cost across implementation sizes.').

omega_variable(
    middlebox_deviation_status,
    'Is middlebox modification of TCP a violation of the specification, an evolution of the protocol, or the specification''s real content?',
    'Longitudinal measurement of what fraction of paths rewrite or drop TCP options and header fields, combined with the interoperability record: behavior that is universal and required for connectivity is de facto specification regardless of the text.',
    'If middlebox behavior is effectively mandatory, the strict reading describes an idealized endpoint protocol no deployed path implements, which raises theater_ratio and shifts authority_grounding from practice toward distributed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(middlebox_deviation_status, conceptual, 'Whether deployed middlebox behavior is violation or de facto specification.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(rfc9293_tcp_specification__strict_invariance_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(rfc9_tr_t0, rfc9293_tcp_specification__strict_invariance_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(rfc9_tr_t8, rfc9293_tcp_specification__strict_invariance_reading, theater_ratio, 8, 0.11).
narrative_ontology:measurement(rfc9_tr_t16, rfc9293_tcp_specification__strict_invariance_reading, theater_ratio, 16, 0.14).
narrative_ontology:measurement(rfc9_tr_t24, rfc9293_tcp_specification__strict_invariance_reading, theater_ratio, 24, 0.17).
narrative_ontology:measurement(rfc9_tr_t32, rfc9293_tcp_specification__strict_invariance_reading, theater_ratio, 32, 0.2).
narrative_ontology:measurement(rfc9_tr_t40, rfc9293_tcp_specification__strict_invariance_reading, theater_ratio, 40, 0.22).

% Extraction over time
narrative_ontology:measurement(rfc9_be_t0, rfc9293_tcp_specification__strict_invariance_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(rfc9_be_t8, rfc9293_tcp_specification__strict_invariance_reading, base_extractiveness, 8, 0.14).
narrative_ontology:measurement(rfc9_be_t16, rfc9293_tcp_specification__strict_invariance_reading, base_extractiveness, 16, 0.18).
narrative_ontology:measurement(rfc9_be_t24, rfc9293_tcp_specification__strict_invariance_reading, base_extractiveness, 24, 0.22).
narrative_ontology:measurement(rfc9_be_t32, rfc9293_tcp_specification__strict_invariance_reading, base_extractiveness, 32, 0.26).
narrative_ontology:measurement(rfc9_be_t40, rfc9293_tcp_specification__strict_invariance_reading, base_extractiveness, 40, 0.3).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(rfc9293_tcp_specification__strict_invariance_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(rfc9293_tcp_specification__strict_invariance_reading, global_infrastructure).
narrative_ontology:affects_constraint(rfc9293_tcp_specification__strict_invariance_reading, rfc9293_tcp_specification__optimization_latitude_reading).
narrative_ontology:affects_constraint(rfc9293_tcp_specification__strict_invariance_reading, rfc9293_tcp_specification__middlebox_realism_reading).

% DUAL FORMULATION NOTE:
% rfc9293_tcp_specification decomposes into three readings that share one kernel text but instantiate structurally distinct constraints: strict invariance (exact state-machine replication), optimization latitude (behavioral contract with implementation freedom), and middlebox realism (deployment authority over specification). They are linked rather than merged because their extractiveness values and beneficiary structures differ: strictness concentrates conformance cost on small implementers, latitude spreads it thin, and middlebox realism relocates the constraint from the IETF to network operators.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
