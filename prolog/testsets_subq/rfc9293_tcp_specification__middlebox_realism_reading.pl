% ============================================================================
% CONSTRAINT STORY: rfc9293_tcp_specification__middlebox_realism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_rfc9293_tcp_specification__middlebox_realism_reading, []).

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
 *   constraint_id: rfc9293_tcp_specification__middlebox_realism_reading
 *   human_readable: Deployed-Path Authority Over TCP Semantics (Middlebox Ossification of RFC 9293)
 *   domain: network_protocol_engineering/internet_standards/distributed_systems
 *
 * SUMMARY:
 *   TCP is specified as endpoint behavior: RFC 9293, consolidating RFC 793
 *   and its many updates, defines the state machine, the reliable byte
 *   stream, and the congestion response a conforming implementation must
 *   provide. What runs on the internet is a different object. Between any two
 *   endpoints sits a population of NATs, firewalls, transparent proxies, load
 *   balancers, and traffic shapers that rewrite sequence numbers, strip or
 *   rewrite options, clamp windows, inject resets, and drop anything
 *   unfamiliar. The deployed path, not the document, decides which TCP
 *   features can be used. This story is one reading of the RFC 9293 kernel:
 *   it holds that the specification's authority is subordinate to deployed
 *   practice, and assesses the arrangement as one that still coordinates (the
 *   network does carry reliable streams, and NAT did conserve addresses)
 *   while transferring control from endpoints to the parties that operate the
 *   path. The Îµ referent is the standing arrangement under contest
 *   (path-mediated governance of TCP semantics), not a hypothetical
 *   middlebox-free internet.
 *
 * KEY AGENTS:
 *   - ietf_tcpm_working_group: specification author and administrator (institutional/constrained) â sets the document, cannot set the deployment
 *   - carrier_and_enterprise_middlebox_operators: primary beneficiary (institutional/constrained) â deploy and configure the boxes that rewrite transport headers
 *   - state_surveillance_agencies: beneficiary (institutional/mobile) â gain a vantage on traffic without administering the boxes
 *   - network_appliance_vendors: beneficiary (organized/mobile) â sell the equipment whose value depends on header visibility
 *   - endpoint_stack_implementers: primary target (organized/constrained) â absorb the compatibility burden in OS and library code
 *   - application_developers: target (moderate/constrained) â inherit field pathology with less influence over stacks
 *   - end_users: target and incidental beneficiary (powerless/constrained) â get connectivity, bear latency, failures, and visibility
 *   - transport_privacy_researchers: excluded (moderate/constrained) â would object to the surveillance surface but are not at the deployment table
 *   - network_measurement_community: analytical observer (analytical/analytical) â produces the evidence that makes the divergence visible
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(rfc9293_tcp_specification__middlebox_realism_reading, 0.62).
domain_priors:suppression_score(rfc9293_tcp_specification__middlebox_realism_reading, 0.7).
domain_priors:theater_ratio(rfc9293_tcp_specification__middlebox_realism_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(rfc9293_tcp_specification__middlebox_realism_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(rfc9293_tcp_specification__middlebox_realism_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(rfc9293_tcp_specification__middlebox_realism_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(rfc9293_tcp_specification__middlebox_realism_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(rfc9293_tcp_specification__middlebox_realism_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(rfc9293_tcp_specification__middlebox_realism_reading, tangled_rope).
narrative_ontology:human_readable(rfc9293_tcp_specification__middlebox_realism_reading, "Deployed-Path Authority Over TCP Semantics (Middlebox Ossification of RFC 9293)").
narrative_ontology:topic_domain(rfc9293_tcp_specification__middlebox_realism_reading, "network_protocol_engineering/internet_standards/distributed_systems").

domain_priors:requires_active_enforcement(rfc9293_tcp_specification__middlebox_realism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(rfc9293_tcp_specification__middlebox_realism_reading, '3b0f608a-438a-444b-810c-b95411db1267').
narrative_ontology:cs_kernel_codification('3b0f608a-438a-444b-810c-b95411db1267', fixed_text).
narrative_ontology:cs_authority_grounding('3b0f608a-438a-444b-810c-b95411db1267', practice).
narrative_ontology:cs_interpretation_layer_present('3b0f608a-438a-444b-810c-b95411db1267').
narrative_ontology:cs_reading_relation('3b0f608a-438a-444b-810c-b95411db1267', rfc9293_tcp_specification__strict_invariance_reading, coexists_with).
narrative_ontology:cs_reading_relation('3b0f608a-438a-444b-810c-b95411db1267', rfc9293_tcp_specification__optimization_latitude_reading, influences).
narrative_ontology:cs_axiom('3b0f608a-438a-444b-810c-b95411db1267', foundational, path_deployment_defines_transport_semantics).
narrative_ontology:cs_axiom_status(path_deployment_defines_transport_semantics, holdable).
narrative_ontology:cs_axiom_grounding('3b0f608a-438a-444b-810c-b95411db1267', path_deployment_defines_transport_semantics, empirically_contingent).
narrative_ontology:cs_axiom('3b0f608a-438a-444b-810c-b95411db1267', foundational, endpoint_autonomy_is_the_protected_good).
narrative_ontology:cs_axiom_status(endpoint_autonomy_is_the_protected_good, holdable).
narrative_ontology:cs_axiom_grounding('3b0f608a-438a-444b-810c-b95411db1267', endpoint_autonomy_is_the_protected_good, deontological).
narrative_ontology:cs_axiom('3b0f608a-438a-444b-810c-b95411db1267', secondary, specification_text_is_aspirational_after_deployment).
narrative_ontology:cs_axiom_status(specification_text_is_aspirational_after_deployment, holdable).
narrative_ontology:cs_axiom_grounding('3b0f608a-438a-444b-810c-b95411db1267', specification_text_is_aspirational_after_deployment, conventional).
narrative_ontology:cs_reference_frame('3b0f608a-438a-444b-810c-b95411db1267', end_to_end_specification_authority).
narrative_ontology:cs_drift_state('3b0f608a-438a-444b-810c-b95411db1267', post_rfc9293_codification, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('3b0f608a-438a-444b-810c-b95411db1267', '').
narrative_ontology:cs_kernel_id(rfc9293_tcp_specification__middlebox_realism_reading, rfc9293_tcp_specification).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(rfc9293_tcp_specification__middlebox_realism_reading, carrier_and_enterprise_middlebox_operators).
narrative_ontology:constraint_beneficiary(rfc9293_tcp_specification__middlebox_realism_reading, state_surveillance_agencies).
narrative_ontology:constraint_beneficiary(rfc9293_tcp_specification__middlebox_realism_reading, network_appliance_vendors).
narrative_ontology:constraint_victim(rfc9293_tcp_specification__middlebox_realism_reading, endpoint_stack_implementers).
narrative_ontology:constraint_victim(rfc9293_tcp_specification__middlebox_realism_reading, application_developers).
narrative_ontology:constraint_victim(rfc9293_tcp_specification__middlebox_realism_reading, end_users).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(rfc9293_tcp_specification__middlebox_realism_reading, end_users).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writes and maintains the TCP specification. Its documents state required endpoint behavior, but it cannot compel deployment: every normative change must survive the installed base of operating systems, appliances, and carriers. It has responded by narrowing what it specifies (few new TCP options) and by chartering work elsewhere (QUIC) where transport headers are encrypted and invisible to the path.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__middlebox_realism_reading, ietf_tcpm_working_group, agenda_setter,
    institutional, generational, constrained, global).

% Deploy NATs, firewalls, transparent proxies, and traffic shapers that inspect and rewrite TCP headers. They gain policy control, address conservation, and visibility from the deployment; the compatibility burden falls on the endpoints, not on them. Leaving the arrangement would mean giving up address sharing (until IPv6 is universal), perimeter policy, and operational procedures built around the boxes.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__middlebox_realism_reading, carrier_and_enterprise_middlebox_operators, beneficiary,
    institutional, generational, constrained, global).

% Gain points of vantage from path-mediated traffic: cleartext TCP options, sequence-number traffic analysis, and the ability to reset or shape connections. They do not administer the boxes but benefit from the modification surface existing. They have many alternative routes (legal process, endpoint compromise, other metadata sources), so they depend on TCP middleboxes less than carriers do.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__middlebox_realism_reading, state_surveillance_agencies, beneficiary,
    institutional, generational, mobile, national).

% Sell firewall, load-balancer, WAF, and deep-inspection equipment whose value depends on the path being able to see and rewrite transport headers. Their market is exposed to the migration of traffic to encrypted transports: when TCP is replaced by QUIC over UDP, header-based inspection loses its purchase.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__middlebox_realism_reading, network_appliance_vendors, beneficiary,
    organized, biographical, mobile, global).

% Maintain the TCP implementations in operating systems and libraries. They carry the compatibility burden imposed by the path: heuristics for broken NAT timeouts, keepalive probes, conservative retransmission, avoided options, blackhole detection, per-destination tuning. They cannot ignore the path because their users' connections would fail. Their exit is partial: shipping QUIC alongside TCP.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__middlebox_realism_reading, endpoint_stack_implementers, payer,
    organized, biographical, constrained, global).

% Build on TCP and inherit its field behavior: connections that stall, resets injected by the path, latency from middlebox buffers. They influence stacks less than OS vendors do, and their users blame the application. Their one real exit is a UDP-based transport, which many networks block.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__middlebox_realism_reading, application_developers, payer,
    moderate, biographical, constrained, global).

% Get a working internet (the benefit) and also carry the costs: latency, connection failures, degraded performance, and the visibility of their traffic to path operators and states. They cannot inspect or change the path; the practical levers are choosing a different network provider or application.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__middlebox_realism_reading, end_users, payer,
    powerless, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(rfc9293_tcp_specification__middlebox_realism_reading, end_users, beneficiary).

% Study and object to the surveillance surface created by header modification. They argue for encrypted transport headers and for retiring cleartext options, but they have no seat where boxes are configured: carriers and enterprises do not need their agreement. Their work is heard at the IETF and ignored in deployment.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__middlebox_realism_reading, transport_privacy_researchers, excluded,
    moderate, biographical, constrained, global).

% Maps middlebox behavior empirically (resets, option stripping, window clamping) and supplies the evidence base for this story. It takes no position in the arrangement, but its measurements are what make the divergence between specification and path visible.
narrative_ontology:constraint_stakeholder(rfc9293_tcp_specification__middlebox_realism_reading, network_measurement_community, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(rfc9293_tcp_specification__middlebox_realism_reading, carrier_and_enterprise_middlebox_operators).
narrative_ontology:fixing_cost_class(rfc9293_tcp_specification__middlebox_realism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides reliable, ordered byte-stream transport with congestion response across heterogeneous networks, and (through the middlebox population) shares scarce IPv4 addresses, enforces administrative perimeters, and absorbs some attacks and load.
% TRANSFER_FUNCTION: Moves control over connection behavior from endpoints to path operators: which options are usable, how long a connection may idle, when a connection is reset, where a flow is routed, who can observe the header. Appliance procurement revenue moves to vendors; visibility moves to operators and states; compatibility labor moves to endpoint implementers and application developers.
% ABSENT_VOICES: Transport privacy researchers and users in restrictive networks would object to the surveillance surface but are not at the deployment table; would-be TCP extension designers whose work is pre-empted by middlebox intolerance are not in the conversation either. Some of the latter have left for QUIC over UDP, which is itself blocked in many networks.
% DISAPPEARANCE_RATIONALE: If the path stopped modifying TCP, endpoint stacks would shed years of compatibility heuristics, the TCP option space would become usable again, and new transport features would deploy on a timescale of months rather than never; NAT traversal machinery and a large appliance market would become vestigial. The asymmetry is the point: if the specification vanished instead, deployed TCP would look almost identical.
% FOUNDING_PROBLEM: Under IPv4 address scarcity and without end-to-end security policy, path devices solved real problems: sharing a scarce address among many hosts, enforcing an administrative perimeter, absorbing attacks, and accelerating content. Each solution required seeing and rewriting transport headers.
% FOUNDING_PROBLEM_CORROBORATION: The operators and appliance vendors attest the problem is still live, citing DDoS, address scarcity, and enterprise policy. Outside that beneficiary set, endpoint implementers and the network measurement community corroborate that the functions have become substantially separable from TCP header modification: IPv6 removes the address rationale, TLS and QUIC remove the cleartext rationale for the fields actually touched, and the migration of most web traffic to QUIC over UDP demonstrates that the services survive without the path reading TCP state.
narrative_ontology:disappearance_verdict(rfc9293_tcp_specification__middlebox_realism_reading, world_rearranges).
narrative_ontology:founding_problem_status(rfc9293_tcp_specification__middlebox_realism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(rfc9293_tcp_specification__middlebox_realism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(rfc9293_tcp_specification__middlebox_realism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(rfc9293_tcp_specification__middlebox_realism_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(rfc9293_tcp_specification__middlebox_realism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(rfc9293_tcp_specification__middlebox_realism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(rfc9293_tcp_specification__middlebox_realism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.62 at the end of the interval: control over option use, idle timeouts, segmentation, and connection survival is transferred to path operators, and the transfer is decoupled from any service rendered to the endpoints. Suppression is higher at 0.70 because persistence depends on active interference rather than on participant preference: unfamiliar segments are dropped or reset, so nonconforming behavior fails rather than merely being penalized. Theater is 0.40: the address-sharing and perimeter functions are real, but a growing share of the apparatus defends header visibility itself rather than the services it was justified by, and the specification's normative activity is partly documentation of what already works through the path. Accessibility collapse is 0.60: within TCP the alternative space is nearly closed (no new options, no new semantics), but a partial exit exists via UDP-based transports. Resistance is 0.55: encrypted transports, measurement work, and implementer advocacy are real counter-pressure that has so far moved the field to a new protocol rather than reformed the old one. All measurement series share a single time grid (0, 8, 16, 24, 32, 41) so that every metric is authored at every examined point; the interval spans roughly RFC 793 through RFC 9293.
 *
 * PERSPECTIVAL GAP:
 *   From the operator's seat this is ordinary network administration: address sharing, policy enforcement, attack absorption. From the endpoint implementer's seat the same structure is a tax paid in compatibility code and a ceiling on what can be built. From the end user's seat it is invisible until a connection stalls or a page loads slowly. From the state agency's seat it is a free vantage that requires no administration. The engine computes each seat's classification from power, exit options, and scope; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary seats sit toward the low-d end: middlebox operators (institutional, constrained), state agencies (institutional, mobile), and appliance vendors (organized, mobile) collect control or visibility without bearing the compatibility cost. Payer seats sit toward the high-d end: endpoint stacks (organized, constrained), application developers (moderate, constrained), and end users (powerless, constrained). End users sit nearest the full-target end because they have the least ability to alter the path at all, while endpoint stacks at least hold the technical capacity to ship a second transport. No directionality override is declared: the beneficiary/victim declarations plus exit options already distinguish these seats, and an override keyed on a shared power atom would blur the institutional seats together rather than separate them.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether path authority over TCP is coordination or extraction. NAT under IPv4 scarcity was a genuine collective-action solution and the address-sharing function was real; firewalls enforced real administrative policy. But the modification surface persisted after its founding justification weakened: IPv6 removes the address rationale, TLS removes the cleartext rationale for most header fields, and attack absorption and content acceleration are separable commercial services. Calling it a snare would erase the genuine coordination history; calling it a rope would erase the asymmetry that the parties paying for the arrangement are precisely those with the least ability to change it. Tangled rope keeps both: the coordinated endpoints and the extracted endpoints are the same endpoints, and the structure requires active enforcement to hold. The seat-level computation is expected to diverge from the story-level claim: from the endpoint seat this should compute closer to pure extraction, from the operator seat closer to coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_middlebox_realism,
    'This constraint is one reading of the rfc9293_tcp_specification kernel. Which reading is it, and what would the sibling readings change structurally?',
    'Compare this constraint against its siblings in the family (rfc9293_tcp_specification__strict_invariance_reading, rfc9293_tcp_specification__optimization_latitude_reading): each assigns the same text a different structural role, so the delta is visible only across the family, never inside one member.',
    'Under strict invariance the path''s behavior would be an implementation defect attributable to nonconforming boxes, with low extraction assigned to the specification itself. Under optimization latitude the divergence would be benign engineering discretion with near-zero extraction. This reading locates the disagreement at whether the specification''s semantic content is the endpoint state machine or the deployed path''s expectations, and authors epsilon for the standing arrangement under contest.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_middlebox_realism, conceptual, 'Kernel reading identity and the structural delta to sibling readings.').

omega_variable(
    middlebox_function_separability,
    'Are the functions middleboxes serve (address sharing, perimeter policy, attack absorption, acceleration) separable from the modification of TCP headers?',
    'IPv6 deployment removes the address rationale; TLS and QUIC remove the cleartext rationale for the fields actually touched; measurement across networks where encrypted transports are permitted shows whether the policy goals survive without transport visibility.',
    'If the functions are separable, the modification surface is extraction riding on a real coordination history and the constraint trends toward snare. If inseparable, a substantial share of the measured extractiveness is the price of coordination itself and the tangled reading is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(middlebox_function_separability, empirical, 'Whether middlebox coordination functions are separable from transport-header modification.').

omega_variable(
    specification_authority_effectiveness,
    'Does IETF normative authority actually constrain deployed TCP behavior, or does it ratify what the path already permits?',
    'Track deployment of normative TCP changes (ECN, TCP Fast Open, multipath) against middlebox measurement in the years after publication, and compare the deployment curves of features that touch header fields with features that do not.',
    'If the specification has no independent causal force, the agenda-setter seat is nominal and the arrangement is closer to pure extraction. If it retains some force, the tangled structure is confirmed and the specification''s resistance value should be revised upward.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(specification_authority_effectiveness, empirical, 'Whether specification authority has independent force over deployment.').

omega_variable(
    policy_and_surveillance_separability,
    'Is the packet-modification surface used for administrative policy distinguishable from the same surface used for state surveillance?',
    'Compare middlebox behavior across jurisdictions and between enterprise and carrier deployments, and examine whether policy-motivated rewrites and intelligence-motivated rewrites use the same mechanisms (resets, option stripping, sequence rewriting).',
    'If the mechanisms are the same, the beneficiary set is a coalition whose policy justification carries the surveillance function, and the state agency seat should be treated as sharing the operator''s gains. If distinguishable, policy coordination and surveillance extraction should be assessed separately.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(policy_and_surveillance_separability, empirical, 'Whether policy enforcement and surveillance use separable mechanisms.').

omega_variable(
    quic_exit_meaning,
    'Is migration to QUIC over UDP a genuine exit from the constraint or a relocation of it?',
    'Measure networks that block or throttle UDP, or that deploy QUIC-aware middleboxes, and compare endpoint behavior under UDP blocking against the TCP baseline.',
    'If the exit is genuine, accessibility collapse should be lower and long-run extractiveness falls as TCP''s share of traffic declines. If the arrangement relocates, the same governance persists under a different header and the interval-end values are a floor rather than a peak.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(quic_exit_meaning, empirical, 'Whether the UDP-based transport shift is an exit or a relocation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(rfc9293_tcp_specification__middlebox_realism_reading, 0, 41).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(rfc9_tr_t0, rfc9293_tcp_specification__middlebox_realism_reading, theater_ratio, 0, 0.05).
narrative_ontology:measurement(rfc9_tr_t8, rfc9293_tcp_specification__middlebox_realism_reading, theater_ratio, 8, 0.1).
narrative_ontology:measurement(rfc9_tr_t16, rfc9293_tcp_specification__middlebox_realism_reading, theater_ratio, 16, 0.17).
narrative_ontology:measurement(rfc9_tr_t24, rfc9293_tcp_specification__middlebox_realism_reading, theater_ratio, 24, 0.25).
narrative_ontology:measurement(rfc9_tr_t32, rfc9293_tcp_specification__middlebox_realism_reading, theater_ratio, 32, 0.33).
narrative_ontology:measurement(rfc9_tr_t41, rfc9293_tcp_specification__middlebox_realism_reading, theater_ratio, 41, 0.4).

% Extraction over time
narrative_ontology:measurement(rfc9_be_t0, rfc9293_tcp_specification__middlebox_realism_reading, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(rfc9_be_t8, rfc9293_tcp_specification__middlebox_realism_reading, base_extractiveness, 8, 0.28).
narrative_ontology:measurement(rfc9_be_t16, rfc9293_tcp_specification__middlebox_realism_reading, base_extractiveness, 16, 0.4).
narrative_ontology:measurement(rfc9_be_t24, rfc9293_tcp_specification__middlebox_realism_reading, base_extractiveness, 24, 0.5).
narrative_ontology:measurement(rfc9_be_t32, rfc9293_tcp_specification__middlebox_realism_reading, base_extractiveness, 32, 0.57).
narrative_ontology:measurement(rfc9_be_t41, rfc9293_tcp_specification__middlebox_realism_reading, base_extractiveness, 41, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(rfc9_su_t0, rfc9293_tcp_specification__middlebox_realism_reading, suppression_requirement, 0, 0.08).
narrative_ontology:measurement(rfc9_su_t8, rfc9293_tcp_specification__middlebox_realism_reading, suppression_requirement, 8, 0.2).
narrative_ontology:measurement(rfc9_su_t16, rfc9293_tcp_specification__middlebox_realism_reading, suppression_requirement, 16, 0.35).
narrative_ontology:measurement(rfc9_su_t24, rfc9293_tcp_specification__middlebox_realism_reading, suppression_requirement, 24, 0.5).
narrative_ontology:measurement(rfc9_su_t32, rfc9293_tcp_specification__middlebox_realism_reading, suppression_requirement, 32, 0.62).
narrative_ontology:measurement(rfc9_su_t41, rfc9293_tcp_specification__middlebox_realism_reading, suppression_requirement, 41, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(rfc9293_tcp_specification__middlebox_realism_reading, information_standard).
narrative_ontology:affects_constraint(rfc9293_tcp_specification__middlebox_realism_reading, rfc9293_tcp_specification__strict_invariance_reading).
narrative_ontology:affects_constraint(rfc9293_tcp_specification__middlebox_realism_reading, rfc9293_tcp_specification__optimization_latitude_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the RFC 9293 kernel under the epsilon-invariance principle: one text supports structurally distinct constraints with different extractiveness, different beneficiary and victim sets, and different stakeholders. This member assesses the specification-versus-deployment relation; the siblings assess the invariant state machine (strict invariance) and implementation latitude (optimization latitude). They are linked rather than merged because their epsilon values differ widely and their stakeholder surfaces do not coincide.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
