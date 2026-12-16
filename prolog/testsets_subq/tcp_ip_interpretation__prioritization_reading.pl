% ============================================================================
% CONSTRAINT STORY: tcp_ip_interpretation__prioritization_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_tcp_ip_interpretation__prioritization_reading, []).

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
 *   constraint_id: tcp_ip_interpretation__prioritization_reading
 *   human_readable: TCP/IP Differentiated Service as Network Management (Prioritization Reading)
 *   domain: technology/internet_policy/telecommunications_law
 *
 * SUMMARY:
 *   The TCP/IP suite specifies best-effort datagram delivery and carries a
 *   Type of Service octet (later DSCP) by which senders mark packets for
 *   different treatment; the differentiated services architecture explicitly
 *   defines per-hop behaviors and service classes. This constraint is the
 *   prioritization reading of the tcp_ip_interpretation kernel: it reads that
 *   design as permitting differentiated service quality as ordinary network
 *   management, so an access ISP may operate priority classes, charge for
 *   them, and defend the practice as engineering rather than discrimination.
 *   It is one reading with one epsilon over the standing arrangement under
 *   contest (differentiated service as network management, with access ISPs
 *   as the differentiating party), assessed by this reading's own lights.
 *   Sibling readings are separate constraints in the same family, linked
 *   through network.affects_constraints; they are not folded into this
 *   reading's metrics or hedged into its epsilon.
 *
 * KEY AGENTS:
 *   - - incumbent_access_isps: Primary beneficiary and agenda setter (institutional/arbitrage) â owns the access facilities, operates queueing policy, collects priority revenue
 *   - - latency_sensitive_application_providers: Secondary beneficiary (moderate/constrained) â receives usable latency, sometimes pays for it
 *   - - edge_content_providers: Primary target (powerful/constrained) â pays priority fees or accepts deprioritization at termination
 *   - - unfunded_edge_startups: Primary target (powerless/trapped) â residual queue class with no alternative path to users
 *   - - residential_subscribers: Dual-positioned (powerless/constrained) â benefits from real-time quality, pays indirectly, cannot switch providers at an address
 *   - - telecom_regulators: Rule-setting authority (institutional/constrained) â prohibits, permits, or conditions differentiation, oscillating by electoral cycle
 *   - - ietf_protocol_stewards: Analytical seat (organized/analytical) â defines protocol semantics that every reading cites
 *   - - competitive_access_entrants: Excluded competitor (moderate/trapped) â municipal, cooperative, and overbuilder providers barred from contesting the chokepoint
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(tcp_ip_interpretation__prioritization_reading, 0.48).
domain_priors:suppression_score(tcp_ip_interpretation__prioritization_reading, 0.62).
domain_priors:theater_ratio(tcp_ip_interpretation__prioritization_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(tcp_ip_interpretation__prioritization_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(tcp_ip_interpretation__prioritization_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(tcp_ip_interpretation__prioritization_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(tcp_ip_interpretation__prioritization_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(tcp_ip_interpretation__prioritization_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(tcp_ip_interpretation__prioritization_reading, tangled_rope).
narrative_ontology:human_readable(tcp_ip_interpretation__prioritization_reading, "TCP/IP Differentiated Service as Network Management (Prioritization Reading)").
narrative_ontology:topic_domain(tcp_ip_interpretation__prioritization_reading, "technology/internet_policy/telecommunications_law").

domain_priors:requires_active_enforcement(tcp_ip_interpretation__prioritization_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(tcp_ip_interpretation__prioritization_reading, '402ffebd-0ea8-4692-ac68-25eee41ffc38').
narrative_ontology:cs_kernel_codification('402ffebd-0ea8-4692-ac68-25eee41ffc38', fixed_text).
narrative_ontology:cs_authority_grounding('402ffebd-0ea8-4692-ac68-25eee41ffc38', distributed).
narrative_ontology:cs_reading_relation('402ffebd-0ea8-4692-ac68-25eee41ffc38', tcp_ip_interpretation__neutrality_reading, coexists_with).
narrative_ontology:cs_reading_relation('402ffebd-0ea8-4692-ac68-25eee41ffc38', tcp_ip_interpretation__zero_rating_reading, influences).
narrative_ontology:cs_axiom('402ffebd-0ea8-4692-ac68-25eee41ffc38', foundational, qos_differentiation_is_ordinary_network_management).
narrative_ontology:cs_axiom_status(qos_differentiation_is_ordinary_network_management, holdable).
narrative_ontology:cs_axiom_grounding('402ffebd-0ea8-4692-ac68-25eee41ffc38', qos_differentiation_is_ordinary_network_management, conventional).
narrative_ontology:cs_axiom('402ffebd-0ea8-4692-ac68-25eee41ffc38', foundational, access_competition_disciplines_priority_pricing).
narrative_ontology:cs_axiom_status(access_competition_disciplines_priority_pricing, holdable).
narrative_ontology:cs_axiom_grounding('402ffebd-0ea8-4692-ac68-25eee41ffc38', access_competition_disciplines_priority_pricing, empirically_contingent).
narrative_ontology:cs_reference_frame('402ffebd-0ea8-4692-ac68-25eee41ffc38', datagram_best_effort_with_qos_flexibility).
narrative_ontology:cs_drift_state('402ffebd-0ea8-4692-ac68-25eee41ffc38', post_diffserv_commercialization, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('402ffebd-0ea8-4692-ac68-25eee41ffc38', '').
narrative_ontology:cs_kernel_id(tcp_ip_interpretation__prioritization_reading, tcp_ip_interpretation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(tcp_ip_interpretation__prioritization_reading, incumbent_access_isps).
narrative_ontology:constraint_beneficiary(tcp_ip_interpretation__prioritization_reading, latency_sensitive_application_providers).
narrative_ontology:constraint_victim(tcp_ip_interpretation__prioritization_reading, edge_content_providers).
narrative_ontology:constraint_victim(tcp_ip_interpretation__prioritization_reading, unfunded_edge_startups).
narrative_ontology:constraint_victim(tcp_ip_interpretation__prioritization_reading, residential_subscribers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(tcp_ip_interpretation__prioritization_reading, residential_subscribers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own the last-mile access facilities every subscriber and edge provider must traverse. They operate the queueing policy, set interconnection and priority terms, and collect priority fees alongside broadband subscription revenue. From their seat the arrangement is authorization to manage their own network; there is nothing to exit, since the arrangement runs through their facilities.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__prioritization_reading, incumbent_access_isps, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(tcp_ip_interpretation__prioritization_reading, incumbent_access_isps, beneficiary).

% Operate voice, video conferencing, gaming, remote-control, and telemedicine services. They receive usable latency from priority queueing where congestion would otherwise degrade them, and some of them pay for the priority they receive. Their alternative is to engineer around best-effort delivery with edge proximity and codec adaptation, which raises their costs.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__prioritization_reading, latency_sensitive_application_providers, beneficiary,
    moderate, biographical, constrained, global).

% Large platforms and content services that terminate traffic into access networks. They choose between paying for priority and having their traffic treated as residual during congestion; interconnection disputes have shown their traffic can be held at the boundary. They argue they already pay at ingress for the traffic and that the priority charge is a terminating-access toll. They can litigate or route through intermediaries, but they cannot reach subscribers without the access facilities.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__prioritization_reading, edge_content_providers, payer,
    powerful, biographical, constrained, global).

% Small services that cannot afford priority fees and have no leverage in interconnection negotiation. Their packets occupy the residual class in every queue while funded rivals buy latency. They have no exit: the only path to users runs through the same access networks, and deprioritization is invisible to them from the outside.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__prioritization_reading, unfunded_edge_startups, payer,
    powerless, biographical, trapped, global).

% Buy broadband from one or two providers at their address. They get better real-time quality when priority works, and they pay indirectly when content providers pass priority fees into subscription prices; where an ISP favors its own affiliate services they experience the result without visibility. Switching means moving house or accepting a slower line.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__prioritization_reading, residential_subscribers, payer,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(tcp_ip_interpretation__prioritization_reading, residential_subscribers, beneficiary).

% Write and enforce the rules that prohibit, permit, or condition differentiation: Title II orders, the 2017 Restoring Internet Freedom order, the EU Open Internet Regulation, state statutes. They receive comments from every other seat and oscillate between regimes with electoral cycles; their authority is real but bounded by litigation and by incumbents' political weight.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__prioritization_reading, telecom_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Maintain the RFC corpus (IP, TCP, congestion control, differentiated services) that the kernel consists of. They set no commercial terms but define what a compliant network may do with priority bits, and every reading cites their documents selectively. Their seat is analytical: they shape the semantics, not the revenue.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__prioritization_reading, ietf_protocol_stewards, observer,
    organized, generational, analytical, global).

% Municipal broadband providers, cooperatives, and overbuilders who would compete for last-mile subscribers. They are kept out by franchise, pole-access, and capital arrangements, and many are barred outright by state preemption. If admitted, the access chokepoint that gives priority pricing its value would erode, which is why they are not in the room.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__prioritization_reading, competitive_access_entrants, excluded,
    moderate, biographical, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(tcp_ip_interpretation__prioritization_reading, incumbent_access_isps).
narrative_ontology:fixing_cost_class(tcp_ip_interpretation__prioritization_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Packet scheduling across heterogeneous flows: a shared best-effort datagram network needs queueing policy so that latency-sensitive traffic (voice, conferencing, real-time control) is not starved by bulk transfer during congestion. The Type of Service octet, DSCP markings, and per-hop behaviors are the coordination surface, alongside capacity planning and congestion control.
% TRANSFER_FUNCTION: Latency and bandwidth priority move from edge content providers (as priority fees or as accepted deprioritization) and from residential subscribers (as broadband prices that absorb content costs) toward access ISPs, which collect the priority revenue; a secondary flow of better service quality moves to latency-sensitive applications and to the subscribers who use them.
% ABSENT_VOICES: Competitive and municipal access providers would object that the priority market exists only because the last mile is a chokepoint they are barred from contesting; they are excluded by franchise, pole-access, and preemption rules rather than by argument. Unfunded edge startups have no standing in standards or rate-setting bodies. Subscribers appear through comment processes but not in the interconnection negotiations where priority terms are set.
% DISAPPEARANCE_RATIONALE: If the authority to differentiate vanished overnight, paid priority products and their revenue would disappear; ISP capital plans and retail pricing would be repriced; latency-sensitive services would fall back on best-effort plus edge proximity and codec adaptation; the market for schedulers and policy engines would contract. The underlying congestion problem would remain and be handled with simpler queueing, so the world rearranges without collapsing.
% FOUNDING_PROBLEM: Early packet networks delivered a single best-effort class, so heterogeneous applications (bulk transfer, interactive terminal, voice) shared one queue; congestion and delay made real-time traffic unusable, and there was no standard way for a sender to signal urgency.
% FOUNDING_PROBLEM_CORROBORATION: Network operators and the IETF's integrated and differentiated services documents attest the engineering problem is real. Independent measurement researchers, edge providers, and the non-discrimination reading's advocates attest that capacity growth, edge proximity, and modern congestion control have made paid priority unnecessary for the applications ISPs cite, and that the revenue motive is distinct from the engineering one. No source outside the benefiting parties corroborates the stronger claim that paid priority is required to solve the cited problem; the ISP coalition is its sole attestant.
narrative_ontology:disappearance_verdict(tcp_ip_interpretation__prioritization_reading, world_rearranges).
narrative_ontology:founding_problem_status(tcp_ip_interpretation__prioritization_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(tcp_ip_interpretation__prioritization_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(tcp_ip_interpretation__prioritization_reading, 'none', 1).
narrative_ontology:epsilon_provenance(tcp_ip_interpretation__prioritization_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(tcp_ip_interpretation__prioritization_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(tcp_ip_interpretation__prioritization_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(tcp_ip_interpretation__prioritization_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.48: this reading treats differentiation as service provision, but even on its own account the priority fee is collected at a chokepoint and is decoupled from the marginal cost of configuring queues. Suppression is 0.62 because the arrangement persists through facilities control, technical opacity (discrimination is hard to observe from outside), interconnection leverage, and a regulatory oscillation in which rules are made and unmade with electoral cycles. Theater is 0.42: queueing is real work, but a growing share of the differentiated-service apparatus is commercial packaging of classes whose engineering justification is thin. Accessibility collapse is 0.45 because alternative access paths exist but are constrained by franchise and preemption rules. Resistance is 0.65, given repeated advocacy-coalition, edge-provider, judicial, and state-legislative reversals. The measurement series share one time grid (2005, 2010, 2015, 2017, 2020, 2024, 2025) chosen so every tracked metric can be honestly asserted at every point; the suppression series records the regulatory oscillation rather than a monotone ratchet, and extractiveness rises slowly with consolidation and the diffusion of priority and sponsored-data products.
 *
 * PERSPECTIVAL GAP:
 *   From the access ISP's seat the arrangement is coordination it maintains: it owns the facilities, engineers the queues, and prices the service, and this reading gives that work legitimacy. From the edge provider's seat the same structure is a terminating-access toll: traffic already paid for at ingress is held at egress. From the subscriber's seat it is an invisible tax and an invisible benefit at once: better calls, higher content prices, no visibility into which queue carried what. From the unfunded startup's seat it is foreclosure: the residual class in every queue, competing against rivals who can buy latency. The engine computes these per-seat classifications from power and exit data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   incumbent_access_isps is the structural beneficiary and administrator (institutional power, arbitrage exit): directionality sits at the beneficiary end because the arrangement routes both priority revenue and broadband pricing through its facilities. latency_sensitive_application_providers sits toward the beneficiary end but less far: they receive usable latency yet pay for it and cannot route around access networks (moderate power, constrained exit). edge_content_providers is a target (powerful, constrained): it pays priority fees or accepts deprioritization and cannot reach subscribers otherwise. unfunded_edge_startups is the fullest target (powerless, trapped): neither money for priority nor any alternative path. residential_subscribers is dual-positioned (powerless, constrained): benefits from real-time quality, pays indirectly, cannot switch at an address. telecom_regulators and ietf_protocol_stewards sit near analytical: they set rules and semantics but collect nothing. competitive_access_entrants is excluded rather than coordinated; its exclusion is what maintains the chokepoint.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (heterogeneous flows sharing a best-effort queue) is real, but its mandate is contested: capacity growth, edge proximity, and modern congestion control solve much of it without paid priority, while the priority market persists on the access position rather than on the engineering need. The R5 status is contested with a world_rearranges disappearance verdict, so the zombie flag (dead x world_rearranges) does not fire; the open question is carried by the qos_engineering_versus_rent_extraction omega instead. The hybrid classification prevents mislabeling in both directions: the coordination function is genuine, so this is not a pure extraction account, and the extraction is real and asymmetric, so it is not a clean coordination account. If priority fees were shown to track capacity cost, the balance would move toward coordination; if priority were degraded to manufacture scarcity, it would move toward extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_ambiguity,
    'This story is one reading of the tcp_ip_interpretation kernel. Would the structural facts change under a sibling reading''s framing, and where exactly is the disagreement located?',
    'Compare the compiled constraint sets of the kernel''s readings. If the same agents occupy opposed roles across readings, the disagreement is normative about one arrangement; if the agent set itself differs, the readings track different constraints. The disagreement here is located at the normative status of the end-to-end argument and of the Type of Service/DSCP octet.',
    'Under the neutrality reading the access ISP would be the sole beneficiary and edge providers plus subscribers the primary victims, with higher suppression and a more extractive classification. Under the zero-rating reading the payer set would extend to subscribers of sponsored content and the beneficiary set to sponsors. This reading''s hybrid structure is therefore reading-dependent, not a fact about the arrangement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_ambiguity, conceptual, 'Committer-axis uncertainty: which reading of the TCP/IP kernel is adopted changes the beneficiary and victim structure.').

omega_variable(
    qos_engineering_versus_rent_extraction,
    'How much of the differentiated-service regime is genuine congestion management and how much is terminating-access rent?',
    'Compare priority-fee revenue against the marginal capacity cost of the classes sold, and measure latency improvement in priority classes under congestion on networks with and without paid priority.',
    'If priority fees track capacity cost, the extraction is coordination cost and the classification moves toward a coordination-only reading. If fees are decoupled from cost and priority is degraded to manufacture scarcity, the regime is predominantly extractive.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(qos_engineering_versus_rent_extraction, empirical, 'Separates the coordination function from the extraction it carries.').

omega_variable(
    prioritization_investment_effect,
    'Does priority revenue increase network capacity investment, or does it accrue to shareholders while capacity grows on its own demand-driven trajectory?',
    'Panel analysis of ISP capital expenditure against priority revenue across jurisdictions with different regimes, controlling for demand growth.',
    'This reading''s central welfare claim is that differentiation funds investment. If refuted, the beneficiary justification weakens and the extraction account dominates.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(prioritization_investment_effect, empirical, 'Whether the paid-priority regime funds capacity or only transfers rent.').

omega_variable(
    end_to_end_normative_status,
    'Is the end-to-end argument a constitutive commitment that the architecture imposes on network operators, or an engineering heuristic that predicted good design?',
    'Historical reading of the host-requirements documents and their drafters'' intent, together with the standards community''s subsequent codification of integrated and differentiated services. If the same community codified both the argument and its exceptions, the argument functions as a heuristic.',
    'If constitutive, differentiation violates the architecture and the neutrality reading is correct. If heuristic, differentiation is ordinary management and this reading is correct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(end_to_end_normative_status, conceptual, 'The kernel''s core interpretive question: mandate or heuristic.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(tcp_ip_interpretation__prioritization_reading, 2005, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tcp__tr_t2005, tcp_ip_interpretation__prioritization_reading, theater_ratio, 2005, 0.22).
narrative_ontology:measurement(tcp__tr_t2010, tcp_ip_interpretation__prioritization_reading, theater_ratio, 2010, 0.26).
narrative_ontology:measurement(tcp__tr_t2015, tcp_ip_interpretation__prioritization_reading, theater_ratio, 2015, 0.3).
narrative_ontology:measurement(tcp__tr_t2017, tcp_ip_interpretation__prioritization_reading, theater_ratio, 2017, 0.35).
narrative_ontology:measurement(tcp__tr_t2020, tcp_ip_interpretation__prioritization_reading, theater_ratio, 2020, 0.39).
narrative_ontology:measurement(tcp__tr_t2024, tcp_ip_interpretation__prioritization_reading, theater_ratio, 2024, 0.39).
narrative_ontology:measurement(tcp__tr_t2025, tcp_ip_interpretation__prioritization_reading, theater_ratio, 2025, 0.42).

% Extraction over time
narrative_ontology:measurement(tcp__be_t2005, tcp_ip_interpretation__prioritization_reading, base_extractiveness, 2005, 0.38).
narrative_ontology:measurement(tcp__be_t2010, tcp_ip_interpretation__prioritization_reading, base_extractiveness, 2010, 0.41).
narrative_ontology:measurement(tcp__be_t2015, tcp_ip_interpretation__prioritization_reading, base_extractiveness, 2015, 0.43).
narrative_ontology:measurement(tcp__be_t2017, tcp_ip_interpretation__prioritization_reading, base_extractiveness, 2017, 0.45).
narrative_ontology:measurement(tcp__be_t2020, tcp_ip_interpretation__prioritization_reading, base_extractiveness, 2020, 0.47).
narrative_ontology:measurement(tcp__be_t2024, tcp_ip_interpretation__prioritization_reading, base_extractiveness, 2024, 0.47).
narrative_ontology:measurement(tcp__be_t2025, tcp_ip_interpretation__prioritization_reading, base_extractiveness, 2025, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(tcp__su_t2005, tcp_ip_interpretation__prioritization_reading, suppression_requirement, 2005, 0.45).
narrative_ontology:measurement(tcp__su_t2010, tcp_ip_interpretation__prioritization_reading, suppression_requirement, 2010, 0.5).
narrative_ontology:measurement(tcp__su_t2015, tcp_ip_interpretation__prioritization_reading, suppression_requirement, 2015, 0.54).
narrative_ontology:measurement(tcp__su_t2017, tcp_ip_interpretation__prioritization_reading, suppression_requirement, 2017, 0.58).
narrative_ontology:measurement(tcp__su_t2020, tcp_ip_interpretation__prioritization_reading, suppression_requirement, 2020, 0.61).
narrative_ontology:measurement(tcp__su_t2024, tcp_ip_interpretation__prioritization_reading, suppression_requirement, 2024, 0.61).
narrative_ontology:measurement(tcp__su_t2025, tcp_ip_interpretation__prioritization_reading, suppression_requirement, 2025, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(tcp_ip_interpretation__prioritization_reading, resource_allocation).
narrative_ontology:affects_constraint(tcp_ip_interpretation__prioritization_reading, tcp_ip_interpretation__neutrality_reading).
narrative_ontology:affects_constraint(tcp_ip_interpretation__prioritization_reading, tcp_ip_interpretation__zero_rating_reading).

% DUAL FORMULATION NOTE:
% Constraint family derived by the epsilon-invariance principle: the label 'TCP/IP interpretation' covers structurally distinct claims about what the architecture permits. This reading (prioritization) authors the arrangement as a hybrid of genuine queueing coordination and terminating-access extraction; the neutrality reading authors the same arrangement as a violated architectural commitment with higher suppression and a narrower beneficiary set; the zero-rating reading extends the differentiation logic to price exemptions. They are linked, not merged: each has its own epsilon, beneficiary/victim structure, and classification.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
