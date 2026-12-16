% ============================================================================
% CONSTRAINT STORY: tcp_ip_interpretation__neutrality_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_tcp_ip_interpretation__neutrality_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: tcp_ip_interpretation__neutrality_reading
 *   human_readable: End-to-End Non-Discrimination Mandate (Neutrality Reading of TCP/IP Interpretation)
 *   domain: technology/internet governance/telecommunications law
 *
 * SUMMARY:
 *   The neutrality reading holds that TCP/IP's end-to-end design commits
 *   network operators to non-discrimination: because intelligence and
 *   complexity live at the endpoints, the network's job is to carry bits
 *   identically regardless of who sent them. The reading is instantiated in
 *   open-internet rules across jurisdictions (Title II orders in the United
 *   States, the EU Open Internet Regulation, India's prohibition on
 *   discriminatory tariffs): operators may not block, throttle, or charge for
 *   priority on content-based grounds, and sponsored exemptions are
 *   scrutinized. This story assesses the mandate as it actually operates,
 *   enforced by regulators, litigated by operators, and partly bypassed
 *   through interconnection and delivery networks. Base extractiveness is
 *   assessed for that operating arrangement, not for an idealized
 *   non-discrimination regime, so the reading is not flattered by its own
 *   advocacy. The claimed type is tangled rope: a genuine interoperability
 *   coordination that also imposes asymmetric costs on access providers and
 *   requires continuous enforcement to hold.
 *
 * KEY AGENTS:
 *   - broadband_access_providers: last-mile network operators (institutional power; constrained exit) - carry the compliance cost and foregone priority revenue
 *   - small_rural_broadband_operators: cooperatives and rural carriers (powerless; constrained exit) - bear fixed compliance costs with no offsetting revenue
 *   - edge_platforms: large content and cloud providers (powerful; mobile exit) - collect the guaranteed access and can buy performance off-net
 *   - independent_edge_developers: small publishers and startups (powerless; constrained exit) - depend on neutral delivery and cannot defend the rule
 *   - internet_end_users: broadband subscribers (powerless; constrained exit) - get open access and fund the system through prices
 *   - national_regulatory_authority: the enforcing agency (institutional power; constrained exit) - interprets and defends the mandate
 *   - content_delivery_networks: CDNs and transit providers (organized; mobile exit) - sell the proximity the mandate forbids ISPs from selling
 *   - sponsored_data_providers: zero-rating sponsors (powerful; constrained exit) - excluded claimants
 *   - network_engineering_community: IETF participants and architects (analytical; analytical exit) - supply the contested texts
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(tcp_ip_interpretation__neutrality_reading, 0.55).
domain_priors:suppression_score(tcp_ip_interpretation__neutrality_reading, 0.62).
domain_priors:theater_ratio(tcp_ip_interpretation__neutrality_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(tcp_ip_interpretation__neutrality_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(tcp_ip_interpretation__neutrality_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(tcp_ip_interpretation__neutrality_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(tcp_ip_interpretation__neutrality_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(tcp_ip_interpretation__neutrality_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(tcp_ip_interpretation__neutrality_reading, tangled_rope).
narrative_ontology:human_readable(tcp_ip_interpretation__neutrality_reading, "End-to-End Non-Discrimination Mandate (Neutrality Reading of TCP/IP Interpretation)").
narrative_ontology:topic_domain(tcp_ip_interpretation__neutrality_reading, "technology/internet governance/telecommunications law").

domain_priors:requires_active_enforcement(tcp_ip_interpretation__neutrality_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(tcp_ip_interpretation__neutrality_reading, '60d1e73b-1e5d-4a76-b303-4fd68c9e70ff').
narrative_ontology:cs_kernel_codification('60d1e73b-1e5d-4a76-b303-4fd68c9e70ff', fixed_text).
narrative_ontology:cs_authority_grounding('60d1e73b-1e5d-4a76-b303-4fd68c9e70ff', expertise).
narrative_ontology:cs_interpretation_layer_present('60d1e73b-1e5d-4a76-b303-4fd68c9e70ff').
narrative_ontology:cs_reading_relation('60d1e73b-1e5d-4a76-b303-4fd68c9e70ff', tcp_ip_interpretation__prioritization_reading, coexists_with).
narrative_ontology:cs_reading_relation('60d1e73b-1e5d-4a76-b303-4fd68c9e70ff', tcp_ip_interpretation__zero_rating_reading, influences).
narrative_ontology:cs_axiom('60d1e73b-1e5d-4a76-b303-4fd68c9e70ff', foundational, end_to_end_commitment_entails_nondiscrimination).
narrative_ontology:cs_axiom_status(end_to_end_commitment_entails_nondiscrimination, holdable).
narrative_ontology:cs_axiom_grounding('60d1e73b-1e5d-4a76-b303-4fd68c9e70ff', end_to_end_commitment_entails_nondiscrimination, empirically_contingent).
narrative_ontology:cs_axiom('60d1e73b-1e5d-4a76-b303-4fd68c9e70ff', secondary, last_mile_bottleneck_requires_common_carriage).
narrative_ontology:cs_axiom_status(last_mile_bottleneck_requires_common_carriage, holdable).
narrative_ontology:cs_axiom_grounding('60d1e73b-1e5d-4a76-b303-4fd68c9e70ff', last_mile_bottleneck_requires_common_carriage, instrumental).
narrative_ontology:cs_created_at('60d1e73b-1e5d-4a76-b303-4fd68c9e70ff', '').
narrative_ontology:cs_kernel_id(tcp_ip_interpretation__neutrality_reading, tcp_ip_interpretation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(tcp_ip_interpretation__neutrality_reading, edge_platforms).
narrative_ontology:constraint_beneficiary(tcp_ip_interpretation__neutrality_reading, independent_edge_developers).
narrative_ontology:constraint_beneficiary(tcp_ip_interpretation__neutrality_reading, internet_end_users).
narrative_ontology:constraint_beneficiary(tcp_ip_interpretation__neutrality_reading, content_delivery_networks).
narrative_ontology:constraint_victim(tcp_ip_interpretation__neutrality_reading, broadband_access_providers).
narrative_ontology:constraint_victim(tcp_ip_interpretation__neutrality_reading, small_rural_broadband_operators).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(tcp_ip_interpretation__neutrality_reading, internet_end_users).
narrative_ontology:constraint_vindicates(tcp_ip_interpretation__neutrality_reading, end_to_end_principle).
narrative_ontology:constraint_vindicates(tcp_ip_interpretation__neutrality_reading, permissionless_innovation_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Operate the last-mile networks that every household and content source must traverse. Under the non-discrimination mandate they must carry all traffic identically, may not sell priority or charge content sources for termination, and must file transparency disclosures. They bear the capacity cost of peak traffic sent by large edge platforms without compensation from those senders. Their routes out are constrained: they can still negotiate interconnection and peering, place CDN caches on-net, offer zero-rated promotions where regulators permit, litigate the rules, or lobby for repeal.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__neutrality_reading, broadband_access_providers, payer,
    institutional, generational, constrained, national).

% Cooperatives and small rural carriers. They carry the same compliance and reporting obligations as the largest operators with a fraction of the legal budget, and they have little plausible paid-prioritization revenue to lose, so the mandate is mostly a fixed cost for them. Their subscribers have the fewest alternatives, which makes the operator the only path in town and also the least able to absorb a dispute with a large content source.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__neutrality_reading, small_rural_broadband_operators, payer,
    powerless, biographical, constrained, local).

% Large content, cloud, and streaming providers. Their traffic reaches every network without paying for the last mile or for priority, and the mandate protects them from being held up at the point of termination. They can also pay for delivery through CDNs, peering, and interconnection agreements where the mandate does not reach, which gives them options smaller senders do not have. They publicly support the rule and privately negotiate around it.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__neutrality_reading, edge_platforms, beneficiary,
    powerful, biographical, mobile, global).

% Small application developers, startups, and individual publishers. They cannot afford priority, have no leverage to negotiate peering, and depend on ordinary best-effort delivery reaching their users intact. The mandate protects them most in principle and least in practice: they have no seat at the table when the rules are written or defended, and they would be the first to be stranded if it were repealed.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__neutrality_reading, independent_edge_developers, beneficiary,
    powerless, biographical, constrained, global).

% Households and businesses buying broadband. They get access to the whole internet without content being withheld or slowed for commercial reasons. They also fund the system through subscription prices, and where the mandate constrains operator revenue they may bear the offset in prices, in investment pace, or in both. Most have at most one or two wireline providers to choose from, so their exit is mostly substitution within a small set.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__neutrality_reading, internet_end_users, beneficiary,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(tcp_ip_interpretation__neutrality_reading, internet_end_users, payer).

% The commission or agency that adopts the rules, hears complaints, and decides what counts as reasonable network management. Its authority is bounded by its statute and by reviewing courts, its agenda changes with its composition, and its enforcement depends on complaints reaching it. It gains institutional standing from the mandate and bears the cost of defending it in court.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__neutrality_reading, national_regulatory_authority, agenda_setter,
    institutional, generational, constrained, national).

% CDNs and transit providers. They sell proximity and performance that access providers are not allowed to sell directly, so every restriction on on-net prioritization raises demand for off-net delivery. They are neither the stated beneficiary nor the stated target of the rule, and they are the channel through which performance payments continue.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__neutrality_reading, content_delivery_networks, beneficiary,
    organized, biographical, mobile, global).

% Advertisers and service operators that would sponsor zero-rated content. Depending on jurisdiction they are banned, conditionally allowed, or under review. They would argue that free data for price-sensitive users improves uptake, and they are not treated as a legitimate claimant inside the neutrality framework.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__neutrality_reading, sponsored_data_providers, excluded,
    powerful, biographical, constrained, national).

% The IETF participants and network architects who maintain the RFCs and the end-to-end argument. They do not decide the legal question, but every party cites their texts as evidence, and their consensus is itself what the parties dispute. Their output is a written record that can be read in more than one way.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__neutrality_reading, network_engineering_community, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(tcp_ip_interpretation__neutrality_reading, edge_platforms).
narrative_ontology:fixing_cost_class(tcp_ip_interpretation__neutrality_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single interoperable best-effort fabric in which any endpoint reaches any other without negotiating permission with the intervening network, so application innovation happens at the edges instead of inside each carrier.
% TRANSFER_FUNCTION: Moves value from access providers, who carry traffic without compensation for priority or termination, to edge platforms, developers, and end users; it also moves compliance cost onto network operators and, through prices, onto subscribers. Where the mandate does not reach, the same value moves to CDNs and transit providers instead.
% ABSENT_VOICES: Sponsored-data sponsors, advertisers, and content providers that want to buy priority are outside the conversation, as are subscribers in underserved areas who might bear the investment cost. These seats would argue that differentiated pricing funds capacity and subsidizes price-sensitive users. They are represented only indirectly, through ISP lobbying and notice-and-comment filings.
% DISAPPEARANCE_RATIONALE: If the mandate and its enforcement vanished overnight, access providers would move quickly to paid prioritization, exclusive content arrangements, and sponsored exemptions, since the pricing power it forecloses is the main revenue lever on the termination path. Edge platforms would renegotiate delivery terms, CDNs would absorb more of the performance market, and the price of reaching a subscriber would reorganize around termination fees. The protocol layer would not change; the economic layer above it would.
% FOUNDING_PROBLEM: In the 1990s and 2000s broadband access consolidated into a last-mile bottleneck while the value of the internet moved to content and applications at the edge: how to keep the operator of the only path to subscribers from charging content for access to its customers and from stranding innovators who cannot pay.
% FOUNDING_PROBLEM_CORROBORATION: Access providers attest the problem is dead: cable, fiber, fixed wireless, and mobile give most households alternatives, and platforms can negotiate. Independent measurement from outside the benefiting parties attests it is live: regulator deployment data and academic market studies show most US households have at most two wireline options, and in most European markets one operator remains the only path for most traffic. The network engineering community attests the architectural half of the problem, that endpoint allocation is what makes the bottleneck dangerous, without settling the market half.
narrative_ontology:disappearance_verdict(tcp_ip_interpretation__neutrality_reading, world_rearranges).
narrative_ontology:founding_problem_status(tcp_ip_interpretation__neutrality_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(tcp_ip_interpretation__neutrality_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(tcp_ip_interpretation__neutrality_reading, 'none', 1).
narrative_ontology:epsilon_provenance(tcp_ip_interpretation__neutrality_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(tcp_ip_interpretation__neutrality_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(tcp_ip_interpretation__neutrality_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(tcp_ip_interpretation__neutrality_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate-high (0.55) because the mandate forecloses the termination-path pricing access providers would otherwise exercise and adds reporting and compliance cost on top of universal carriage; it is not higher because operators keep the subscription revenue and the interconnection route. Suppression is 0.62: compliance is legally mandatory with no opt-out, but operators retain litigation, lobbying, and peering as channels, so it is enforced coercion rather than a closed exit. Theater is 0.42: transparency filings and case-by-case adjudication consume real enforcement capacity, and the largest performance disputes (interconnection, CDN placement) sit outside the rule, yet blocking cases are real and remedies bite. Accessibility collapse is 0.5 because arbitrage routes survive; resistance is 0.72 because the regulated parties litigate and campaign against the rule continuously. The temporal series runs on one shared grid from 2005 to 2025: extractiveness and suppression rise with codification (2010 and 2015 orders), fall after the 2017 US repeal, and rise again with state laws, EU guidance, and enforcement, which is a regulatory cycle rather than monotone drift. Theater rises steadily and does not fall when the rules are repealed, the signature of procedural maintenance outlasting substantive enforcement. Coordination type is enforcement_mechanism: the protocol itself would be global infrastructure, but this constraint is the legal regime that protects it, and dedicated enforcement infrastructure is what it requires.
 *
 * PERSPECTIVAL GAP:
 *   Access providers experience the mandate as a legal constraint imposed on their own property: they carry traffic they did not solicit, cannot price the termination path, and face penalties for conduct that looks like ordinary commercial management. Edge platforms experience the same structure as a floor beneath their business: it protects their access to subscribers at no charge and removes the toll they would otherwise pay. End users experience it as background openness, invisible when it works. The regulator experiences it as authority that must be defended. The engine computes these seats separately because role, exit options, and power differ; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are edge platforms, independent edge developers, end users, and CDNs: they collect the access the mandate guarantees, and with mobile or arbitrage-grade options they should derive toward the beneficiary end of d. Declared payers are broadband access providers and small rural operators: they bear carriage, compliance, and foregone priority revenue, and with constrained exit they should derive toward the target end. End users are the mixed seat, beneficiary by role but constrained in provider choice and exposed to price pass-through, hence the secondary payer role. No directionality override is authored: the override key is the power atom, and the two institutional seats here (the access providers and the national regulatory authority) are structurally opposed, so any institutional override would corrupt one to correct the other. The regulatory authority's own d is left to the engine's derivation from its agenda_setter role rather than asserted.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate's founding problem is a last-mile bottleneck, and the enforcement apparatus clearly outlives the clearest version of that problem in some markets while remaining live in others. A pure-extraction reading would model the rule as a snare operated by edge platforms against access providers, which misses the real coordination it performs (universal reachability, innovation without permission). A pure-coordination reading would model it as a rope, which misses both the asymmetric incidence on small operators and the rents that migrated to interconnection and CDN markets. The tangled-rope claim keeps both: coordination is genuine and extraction is real, and which dominates is an open measurement question rather than an authored conclusion. Whether the rule is drifting toward a piton, procedurally maintained while its economic function relocates, is recorded as an omega rather than resolved here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the tcp_ip_interpretation kernel: where does the disagreement with the prioritization and zero-rating readings actually sit?',
    'Trace the disagreement to a specific structural element: whether the end-to-end argument''s allocation of complexity to endpoints is a normative commitment or a performance heuristic, and whether discrimination covers price (zero-rating) as well as transmission (prioritization).',
    'If the disagreement is located in the architecture''s normative content, the neutrality reading is a reading of a fixed commitment; if it is located in welfare economics, the reading is a policy choice and its extraction from access providers is not architecture-derived.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the readings of what TCP/IP commits to actually diverge.').

omega_variable(
    end_to_end_normative_force,
    'Does the end-to-end argument entail a normative non-discrimination requirement, or is it a design heuristic compatible with differentiated service?',
    'Archival reading of the RFCs and the original argument, compared against deployed QoS mechanisms (DiffServ, DSCP classes) that are part of the IP architecture.',
    'If the argument is a heuristic, the mandate is a regulatory overlay rather than an architectural entailment, which raises its extractiveness as a policy imposition and weakens its coordination claim.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(end_to_end_normative_force, conceptual, 'Whether non-discrimination is entailed by the architecture or layered onto it.').

omega_variable(
    interconnection_rent_migration,
    'Do interconnection charges, CDN peering, and conditional zero-rating capture the same rents the non-discrimination mandate prohibits on the transmission path?',
    'Peering and transit settlement data, compared against the paid-prioritization revenue the mandate forecloses across the same interval.',
    'If rents migrate rather than disappear, the mandate''s extraction from access providers is lower than the scalar suggests, CDNs become the real capturers, and the constraint drifts toward a piton: theatrical maintenance of a rule whose economic function moved.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(interconnection_rent_migration, empirical, 'Whether the mandate removes the rent or only relocates it.').

omega_variable(
    investment_incidence,
    'Does the mandate reduce network investment enough that end users become net payers rather than net beneficiaries?',
    'Econometric comparison of capital expenditure under strict versus light-touch regimes, controlling for market structure, together with subscriber price and speed outcomes.',
    'If investment falls materially, internet_end_users move from beneficiary to victim, the coordination story weakens, and the constraint''s type shifts toward snare.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(investment_incidence, empirical, 'Whether the cost of non-discrimination is passed to subscribers.').

omega_variable(
    procedural_supersession,
    'Is the mandate a superseded policy whose function has migrated, or a live constraint whose enforcement is real?',
    'Compare enforcement actions on blocking and zero-rating against the volume of complaints dismissed, and measure whether interconnection disputes still produce the outcomes the mandate was meant to prevent.',
    'If the mandate is mostly procedural, theater_ratio should be read at the high end and the type could drift to piton.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(procedural_supersession, empirical, 'Whether the mandate''s function has atrophied while its procedures persist.').

omega_variable(
    cs_authority_framing,
    'Is the authority behind this reading best modeled as expertise (engineering consensus interpreted by regulators) or distributed (no single adjudicator, competing readings produced by IETF, regulators, courts, and ISPs)?',
    'Determine whether any institution''s interpretation is treated as authoritative by the other parties, or whether each party produces its own reading with no shared adjudicator.',
    'Under expertise the reading has an interpretation layer absorbing drift; under distributed the reading is structurally brittle and the kernel''s contest is permanent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cs_authority_framing, conceptual, 'CS-framing under-determination for the authority grounding.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(tcp_ip_interpretation__neutrality_reading, 2005, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tcp__tr_t2005, tcp_ip_interpretation__neutrality_reading, theater_ratio, 2005, 0.15).
narrative_ontology:measurement(tcp__tr_t2008, tcp_ip_interpretation__neutrality_reading, theater_ratio, 2008, 0.2).
narrative_ontology:measurement(tcp__tr_t2011, tcp_ip_interpretation__neutrality_reading, theater_ratio, 2011, 0.28).
narrative_ontology:measurement(tcp__tr_t2014, tcp_ip_interpretation__neutrality_reading, theater_ratio, 2014, 0.32).
narrative_ontology:measurement(tcp__tr_t2017, tcp_ip_interpretation__neutrality_reading, theater_ratio, 2017, 0.36).
narrative_ontology:measurement(tcp__tr_t2020, tcp_ip_interpretation__neutrality_reading, theater_ratio, 2020, 0.38).
narrative_ontology:measurement(tcp__tr_t2023, tcp_ip_interpretation__neutrality_reading, theater_ratio, 2023, 0.4).
narrative_ontology:measurement(tcp__tr_t2025, tcp_ip_interpretation__neutrality_reading, theater_ratio, 2025, 0.42).

% Extraction over time
narrative_ontology:measurement(tcp__be_t2005, tcp_ip_interpretation__neutrality_reading, base_extractiveness, 2005, 0.34).
narrative_ontology:measurement(tcp__be_t2008, tcp_ip_interpretation__neutrality_reading, base_extractiveness, 2008, 0.4).
narrative_ontology:measurement(tcp__be_t2011, tcp_ip_interpretation__neutrality_reading, base_extractiveness, 2011, 0.48).
narrative_ontology:measurement(tcp__be_t2014, tcp_ip_interpretation__neutrality_reading, base_extractiveness, 2014, 0.44).
narrative_ontology:measurement(tcp__be_t2017, tcp_ip_interpretation__neutrality_reading, base_extractiveness, 2017, 0.6).
narrative_ontology:measurement(tcp__be_t2020, tcp_ip_interpretation__neutrality_reading, base_extractiveness, 2020, 0.46).
narrative_ontology:measurement(tcp__be_t2023, tcp_ip_interpretation__neutrality_reading, base_extractiveness, 2023, 0.52).
narrative_ontology:measurement(tcp__be_t2025, tcp_ip_interpretation__neutrality_reading, base_extractiveness, 2025, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(tcp__su_t2005, tcp_ip_interpretation__neutrality_reading, suppression_requirement, 2005, 0.25).
narrative_ontology:measurement(tcp__su_t2008, tcp_ip_interpretation__neutrality_reading, suppression_requirement, 2008, 0.32).
narrative_ontology:measurement(tcp__su_t2011, tcp_ip_interpretation__neutrality_reading, suppression_requirement, 2011, 0.45).
narrative_ontology:measurement(tcp__su_t2014, tcp_ip_interpretation__neutrality_reading, suppression_requirement, 2014, 0.42).
narrative_ontology:measurement(tcp__su_t2017, tcp_ip_interpretation__neutrality_reading, suppression_requirement, 2017, 0.65).
narrative_ontology:measurement(tcp__su_t2020, tcp_ip_interpretation__neutrality_reading, suppression_requirement, 2020, 0.45).
narrative_ontology:measurement(tcp__su_t2023, tcp_ip_interpretation__neutrality_reading, suppression_requirement, 2023, 0.58).
narrative_ontology:measurement(tcp__su_t2025, tcp_ip_interpretation__neutrality_reading, suppression_requirement, 2025, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(tcp_ip_interpretation__neutrality_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(tcp_ip_interpretation__neutrality_reading, tcp_ip_interpretation__prioritization_reading).
narrative_ontology:affects_constraint(tcp_ip_interpretation__neutrality_reading, tcp_ip_interpretation__zero_rating_reading).

% DUAL FORMULATION NOTE:
% One kernel, three readings: the same TCP/IP architecture supports a neutrality reading (non-discrimination required), a prioritization reading (differentiated service is legitimate management), and a zero-rating reading (sponsored exemptions are permitted). The readings share the architectural texts but locate the disagreement at different layers: transmission (prioritization), price (zero-rating), and the normative status of the end-to-end allocation (neutrality). They are modeled as separate constraints because their extractive incidence, beneficiary sets, and structural claims differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
