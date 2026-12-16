% ============================================================================
% CONSTRAINT STORY: tcp_ip_interpretation__zero_rating_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_tcp_ip_interpretation__zero_rating_reading, []).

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
 *   constraint_id: tcp_ip_interpretation__zero_rating_reading
 *   human_readable: Sponsored-Data Exemption Regime under TCP/IP
 *   domain: technology/internet policy/telecommunications law
 *
 * SUMMARY:
 *   This story models one reading of what TCP/IP permits commercially:
 *   because the protocol is a best-effort transport with no billing,
 *   identity, or admission-control layer, an operator that prices data in
 *   tiers may let a content provider pay for the delivery of its own traffic.
 *   The arrangement is bilateral between network operators and sponsored
 *   platforms; subscribers receive the exemption as a discount, and
 *   unsponsored providers compete against traffic that is cheaper for the
 *   user without being cheaper to serve. The constraint is that whole
 *   arrangement: the cap, the exemption, and the billing and contractual
 *   machinery that enforce both. The claimed type and the metrics are
 *   authored independently: the claim is tangled coordination-and-extraction,
 *   and the metrics describe how the arrangement actually operates.
 *
 * KEY AGENTS:
 *   - isp_network_operators: agenda setter and primary beneficiary (institutional/arbitrage) â sets the cap, sells the exemption, runs the metering
 *   - incumbent_sponsored_platforms: beneficiary (powerful/mobile) â buys exemptions and gains relative reach
 *   - data_cap_subscribers: mixed seat (moderate/constrained) â receives the discount, bears reduced competition and lock-in
 *   - independent_content_providers: target (moderate/constrained) â loses reach, receives nothing
 *   - noncommercial_services: target (powerless/trapped) â cannot pay, cannot leave
 *   - telecom_regulators: legal agenda setter (institutional/constrained) â authorizes or bans the arrangement
 *   - digital_rights_advocates: excluded voice (organized/constrained) â objects without a seat at the deals
 *   - ietf_engineering_community: analytical observer (organized/analytical) â authors of the protocol, cited by all sides, with no pricing authority
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(tcp_ip_interpretation__zero_rating_reading, 0.63).
domain_priors:suppression_score(tcp_ip_interpretation__zero_rating_reading, 0.55).
domain_priors:theater_ratio(tcp_ip_interpretation__zero_rating_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(tcp_ip_interpretation__zero_rating_reading, extractiveness, 0.63).
narrative_ontology:constraint_metric(tcp_ip_interpretation__zero_rating_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(tcp_ip_interpretation__zero_rating_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(tcp_ip_interpretation__zero_rating_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(tcp_ip_interpretation__zero_rating_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(tcp_ip_interpretation__zero_rating_reading, tangled_rope).
narrative_ontology:human_readable(tcp_ip_interpretation__zero_rating_reading, "Sponsored-Data Exemption Regime under TCP/IP").
narrative_ontology:topic_domain(tcp_ip_interpretation__zero_rating_reading, "technology/internet policy/telecommunications law").

domain_priors:requires_active_enforcement(tcp_ip_interpretation__zero_rating_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(tcp_ip_interpretation__zero_rating_reading, '8ce0a0cd-62b0-4195-9ea5-bad43b2d0581').
narrative_ontology:cs_kernel_codification('8ce0a0cd-62b0-4195-9ea5-bad43b2d0581', distributed).
narrative_ontology:cs_authority_grounding('8ce0a0cd-62b0-4195-9ea5-bad43b2d0581', practice).
narrative_ontology:cs_interpretation_layer_present('8ce0a0cd-62b0-4195-9ea5-bad43b2d0581').
narrative_ontology:cs_reading_relation('8ce0a0cd-62b0-4195-9ea5-bad43b2d0581', tcp_ip_interpretation__neutrality_reading, influences).
narrative_ontology:cs_reading_relation('8ce0a0cd-62b0-4195-9ea5-bad43b2d0581', tcp_ip_interpretation__prioritization_reading, coexists_with).
narrative_ontology:cs_axiom('8ce0a0cd-62b0-4195-9ea5-bad43b2d0581', foundational, billing_differentiation_is_not_packet_discrimination).
narrative_ontology:cs_axiom_status(billing_differentiation_is_not_packet_discrimination, holdable).
narrative_ontology:cs_axiom_grounding('8ce0a0cd-62b0-4195-9ea5-bad43b2d0581', billing_differentiation_is_not_packet_discrimination, conventional).
narrative_ontology:cs_axiom('8ce0a0cd-62b0-4195-9ea5-bad43b2d0581', secondary, sponsored_exemptions_expand_consumer_access).
narrative_ontology:cs_axiom_status(sponsored_exemptions_expand_consumer_access, holdable).
narrative_ontology:cs_axiom_grounding('8ce0a0cd-62b0-4195-9ea5-bad43b2d0581', sponsored_exemptions_expand_consumer_access, empirically_contingent).
narrative_ontology:cs_reference_frame('8ce0a0cd-62b0-4195-9ea5-bad43b2d0581', protocol_silence_on_billing).
narrative_ontology:cs_drift_state('8ce0a0cd-62b0-4195-9ea5-bad43b2d0581', contemporary_platform_consolidation, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('8ce0a0cd-62b0-4195-9ea5-bad43b2d0581', '').
narrative_ontology:cs_kernel_id(tcp_ip_interpretation__zero_rating_reading, tcp_ip_interpretation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(tcp_ip_interpretation__zero_rating_reading, isp_network_operators).
narrative_ontology:constraint_beneficiary(tcp_ip_interpretation__zero_rating_reading, incumbent_sponsored_platforms).
narrative_ontology:constraint_beneficiary(tcp_ip_interpretation__zero_rating_reading, data_cap_subscribers).
narrative_ontology:constraint_victim(tcp_ip_interpretation__zero_rating_reading, independent_content_providers).
narrative_ontology:constraint_victim(tcp_ip_interpretation__zero_rating_reading, noncommercial_services).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(tcp_ip_interpretation__zero_rating_reading, data_cap_subscribers).
narrative_ontology:constraint_vindicates(tcp_ip_interpretation__zero_rating_reading, protocol_billing_agnosticism).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own the last-mile access network and set both the monthly data cap and the price of exempting traffic from it. They negotiate sponsorship directly with large content providers, bill subscribers for the cap, and operate the metering that decides which bytes count against it. Exit looks like diversifying into content or into adjacent markets, and they hold the physical asset either way.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__zero_rating_reading, isp_network_operators, agenda_setter,
    institutional, generational, arbitrage, national).

% Own services popular enough to be worth sponsoring. They pay operators for cap exemptions, which makes their content cheaper for subscribers to consume and raises the share of attention they capture against unsponsored rivals. They can negotiate in several markets at once, absorb the fees, or decline and lose relative reach; the fee is a distribution cost, not a survival threat.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__zero_rating_reading, incumbent_sponsored_platforms, beneficiary,
    powerful, biographical, mobile, global).

% Buy data in bundles, often prepaid, and see sponsored content consume none of the bundle. The exemption is a real discount on content they would consume anyway, but the menu they choose from is set by which providers paid, and the cap that makes the exemption valuable is set by the same operator that sells it. Leaving means changing carrier, not changing the arrangement.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__zero_rating_reading, data_cap_subscribers, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(tcp_ip_interpretation__zero_rating_reading, data_cap_subscribers, payer).

% Publish services without the scale to buy exemptions. Their traffic counts against the subscriber's cap while a sponsored competitor's does not, so they face a price handicap on the user's side that they cannot match from their own side. They can absorb the disadvantage, raise money to fund sponsorship, or exit the market; they cannot leave the network.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__zero_rating_reading, independent_content_providers, payer,
    moderate, biographical, constrained, global).

% Libraries, public broadcasters, civic and educational services. They reach users over the same networks but have no revenue to buy exemptions and no subscribers to pass costs to. Their traffic is metered at full weight, which in capped markets means they are consumed last. They cannot exit the internet and have no sponsorship budget.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__zero_rating_reading, noncommercial_services, payer,
    powerless, generational, trapped, global).

% Decide whether sponsored exemptions are lawful in a jurisdiction, run consultations, and can impose remedies. They take filings from operators and platforms, hear from advocates, and decide under both statutory standards and political pressure. Their authority over the question is what every other seat is arguing about.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__zero_rating_reading, telecom_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Argue in consultations and courts that exemption markets convert the operator's bottleneck into a gatekeeping toll. They have standing to speak but no seat at the bilateral deals, and the commercial terms are typically disclosed late or not at all.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__zero_rating_reading, digital_rights_advocates, excluded,
    organized, biographical, constrained, national).

% Wrote the protocol specifications that every side cites. The record specifies packet handling, addressing, and congestion behavior, not billing or pricing, and the community has generally avoided declaring the protocol normative for commercial discrimination. They can clarify the technical record but have no authority over tariffs.
narrative_ontology:constraint_stakeholder(tcp_ip_interpretation__zero_rating_reading, ietf_engineering_community, observer,
    organized, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(tcp_ip_interpretation__zero_rating_reading, isp_network_operators).
narrative_ontology:fixing_cost_class(tcp_ip_interpretation__zero_rating_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: TCP/IP delivers packets best-effort with no built-in billing, admission control, or identity layer, so network operators must recover last-mile capacity costs and manage congestion some other way. Data tiers plus sponsored exemptions are a pricing mechanism: a content provider pays part of the subscriber's data cost, the operator recovers revenue, and price-sensitive users get more content inside the same bundle.
% TRANSFER_FUNCTION: Moves money and attention: sponsored platforms pay network operators for cap exemptions; subscribers' effective data prices fall on sponsored traffic and rise relatively on unsponsored traffic; unsponsored providers lose reach without any money changing hands with them.
% ABSENT_VOICES: Small and noncommercial publishers, privacy advocates, and would-be competing access networks would object that the exemption market turns the operator's bottleneck into a gatekeeping toll and that the cap being exempted is itself the operator's choice. They sit outside the bilateral operator-platform deals, which are negotiated commercially and disclosed, if at all, after the fact.
% DISAPPEARANCE_RATIONALE: The TCP/IP stack itself would keep running unchanged, since the protocol is not what would change. The commercial layer would rearrange: operators would lose sponsorship revenue and might reprice tiers; large platforms would lose a reach advantage; subscribers would face different effective prices; unsponsored providers would face a less tilted field. Arrangements depend on the constraint, so the world rearranges even though the technical layer does not.
% FOUNDING_PROBLEM: Last-mile capacity is costly and unevenly used. Flat-rate pricing overcharges light users and undercharges heavy ones, and in markets where subscribers buy prepaid data in small increments a sponsored exemption lets a content provider lower the effective price of reaching its users without the operator raising the base price.
% FOUNDING_PROBLEM_CORROBORATION: Operators and sponsored platforms attest that the capacity-cost problem is live and that exemptions expand access. Telecom regulators' market analyses and independent network economists dispute how much of the cap is exogenous congestion cost versus a chosen scarcity that makes the exemption valuable, and consumer groups note the benefit is contingent on the cap. The IETF record attests only that TCP/IP has no billing layer, not how its traffic should be priced.
narrative_ontology:disappearance_verdict(tcp_ip_interpretation__zero_rating_reading, world_rearranges).
narrative_ontology:founding_problem_status(tcp_ip_interpretation__zero_rating_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(tcp_ip_interpretation__zero_rating_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(tcp_ip_interpretation__zero_rating_reading, 'none', 1).
narrative_ontology:epsilon_provenance(tcp_ip_interpretation__zero_rating_reading, 0.63, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(tcp_ip_interpretation__zero_rating_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(tcp_ip_interpretation__zero_rating_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(tcp_ip_interpretation__zero_rating_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.63) is substantial but not total: the exemption genuinely lowers effective prices for some subscribers, and operators genuinely price costly capacity, yet the sponsorship market concentrates reach advantage on those who can pay and leaves others with a relative handicap they cannot offset. Suppression (0.55) is moderate because the coercion is economic rather than legal: nothing bans unsponsored content, but the cap, the metering, and the lack of substitutable access make the disadvantage hard to escape. Theater (0.40) is moderate: the access-expansion justification is real for some users but carries an increasing share of activity devoted to defending the exemption market itself. Accessibility collapse (0.45) reflects that a payer's alternatives are few but nonzero (absorb, raise capital, exit). Resistance (0.62) reflects active opposition from advocates, small publishers, and several regulators. The measurement series share one time grid (0/6/12/18/24/30) so every metric is authored at every examined point; the rising suppression series records an enforcement ratchet as sponsorship programs, metering infrastructure, and regulatory authorization matured.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute differently. From the operator's seat the arrangement is ordinary price discrimination over an asset it owns, with no coercion at all. From the sponsored platform's seat it is a purchased distribution advantage. From the subscriber's seat it is a discount now and a narrower menu later. From the two payer seats the same structure looks like a toll: they are target-directional, have constrained or absent exit, and receive nothing, so their per-seat classification should read far more extractive than the story-level metrics. The engine computes this from the structural data; the story-level claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Operators sit nearest the beneficiary end: they set the cap, sell the exemption, and collect both subscription and sponsorship revenue. Sponsored platforms are net beneficiaries (they pay, but buy reach they could not otherwise get). Subscribers are structurally mixed: declared beneficiaries because the discount is real, with a secondary payer role because they bear the consequences of a narrower market and a cap set by the seller. Independent content providers and noncommercial services are pure targets, with noncommercial services nearest the full-target end because they have neither revenue nor exit. Regulators and the IETF are not parties to the transfer; their directionality is analytical rather than positional.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (recovering capacity cost without punishing light users) is contested, not resolved. The mechanism that was built for it now also allocates market position among content providers, and the same operators that sell the exemption set the cap whose scarcity makes the exemption valuable. Classifying the arrangement as tangled coordination rather than pure extraction matters here: the access-expansion function is real and would survive the removal of the sponsorship market, while the reach-advantage function would not. The R5 mismatch check is the diagnostic: founding_problem_status is contested rather than dead, so no zombie flag is warranted, but if evidence showed the capacity problem was fully manufactured, the same structure would read as capture.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Which reading of TCP/IP governs commercial differentiation? This story instantiates the zero_rating_reading of kernel tcp_ip_interpretation: protocol silence on billing permits selective sponsored-content exemptions. The sibling readings neutrality_reading and prioritization_reading read the same record as requiring non-discrimination or as permitting QoS differentiation.',
    'No internal technical resolution exists: the RFC record specifies packet handling, not pricing. Resolution is institutional (regulators, courts, standards bodies) and political. Comparing the structural data and epsilon of the three readings against a common deployment record would show which reading best describes the observed arrangement.',
    'If neutrality_reading were adopted instead, the same deployment would be classified as an extractive discrimination regime with a different beneficiary/victim set and higher suppression; if prioritization_reading were adopted, the exemption would read as ordinary network management with a lower extraction story.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'TCP/IP text under-determines whether sponsored exemptions are discrimination, management, or ordinary pricing.').

omega_variable(
    cap_artifact_ambiguity,
    'Are data caps an exogenous capacity constraint, or a chosen scarcity set by the same operator that sells the exemption?',
    'Cost data on marginal congestion and network build versus cap levels, plus the record of caps being raised or waived when competitive pressure existed.',
    'If caps are largely chosen scarcity, the exemption is a rent mechanism layered on a manufactured shortage and extraction should be read higher; if caps track real capacity cost, the exemption is closer to price discrimination that expands access.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cap_artifact_ambiguity, empirical, 'Whether the exemption relieves a real constraint or a manufactured one.').

omega_variable(
    consumer_gain_vs_entry_barrier,
    'How much do subscribers actually gain from zero-rated content relative to what unsponsored providers lose?',
    'Panel data on consumption shifts and subscription decisions in markets with and without zero-rating; entry and exit rates for small providers; prices of unsponsored data.',
    'If consumer gains dominate, the coordination component is large and the constraint sits nearer the coordination side of the tangle; if entry barriers dominate with little welfare gain, the extraction component is larger and the subscriber seat moves toward payer.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(consumer_gain_vs_entry_barrier, empirical, 'Whether the welfare transfer to subscribers outweighs the entry-barrier cost.').

omega_variable(
    authority_framing_practice_vs_extraction,
    'Is the authority grounding for this reading best framed as practice (operators'' deployed pricing behavior ratified by regulators) or as extraction (operators defending the kernel''s ambiguity because they profit from it)?',
    'Evidence on whether regulatory bodies independently adjudicate the pricing question or merely ratify operator practice; whether consultations change outcomes or formalize them.',
    'Under the practice framing the reading is a legitimate interpretive tradition and the suppression story is weaker; under the extraction framing the same reading is rent-defending construction and suppression/accessibility_collapse should be read higher.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_framing_practice_vs_extraction, conceptual, 'Whether ISP authority over TCP/IP''s commercial meaning is practice or extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(tcp_ip_interpretation__zero_rating_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tcp__tr_t0, tcp_ip_interpretation__zero_rating_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(tcp__tr_t6, tcp_ip_interpretation__zero_rating_reading, theater_ratio, 6, 0.22).
narrative_ontology:measurement(tcp__tr_t12, tcp_ip_interpretation__zero_rating_reading, theater_ratio, 12, 0.27).
narrative_ontology:measurement(tcp__tr_t18, tcp_ip_interpretation__zero_rating_reading, theater_ratio, 18, 0.32).
narrative_ontology:measurement(tcp__tr_t24, tcp_ip_interpretation__zero_rating_reading, theater_ratio, 24, 0.36).
narrative_ontology:measurement(tcp__tr_t30, tcp_ip_interpretation__zero_rating_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(tcp__be_t0, tcp_ip_interpretation__zero_rating_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(tcp__be_t6, tcp_ip_interpretation__zero_rating_reading, base_extractiveness, 6, 0.44).
narrative_ontology:measurement(tcp__be_t12, tcp_ip_interpretation__zero_rating_reading, base_extractiveness, 12, 0.51).
narrative_ontology:measurement(tcp__be_t18, tcp_ip_interpretation__zero_rating_reading, base_extractiveness, 18, 0.56).
narrative_ontology:measurement(tcp__be_t24, tcp_ip_interpretation__zero_rating_reading, base_extractiveness, 24, 0.6).
narrative_ontology:measurement(tcp__be_t30, tcp_ip_interpretation__zero_rating_reading, base_extractiveness, 30, 0.63).

% Suppression requirement over time
narrative_ontology:measurement(tcp__su_t0, tcp_ip_interpretation__zero_rating_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(tcp__su_t6, tcp_ip_interpretation__zero_rating_reading, suppression_requirement, 6, 0.38).
narrative_ontology:measurement(tcp__su_t12, tcp_ip_interpretation__zero_rating_reading, suppression_requirement, 12, 0.44).
narrative_ontology:measurement(tcp__su_t18, tcp_ip_interpretation__zero_rating_reading, suppression_requirement, 18, 0.49).
narrative_ontology:measurement(tcp__su_t24, tcp_ip_interpretation__zero_rating_reading, suppression_requirement, 24, 0.52).
narrative_ontology:measurement(tcp__su_t30, tcp_ip_interpretation__zero_rating_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(tcp_ip_interpretation__zero_rating_reading, resource_allocation).
narrative_ontology:affects_constraint(tcp_ip_interpretation__zero_rating_reading, tcp_ip_interpretation__neutrality_reading).
narrative_ontology:affects_constraint(tcp_ip_interpretation__zero_rating_reading, tcp_ip_interpretation__prioritization_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the tcp_ip_interpretation kernel. The three readings share one protocol record but instantiate structurally different arrangements with different epsilon: neutrality_reading treats non-discrimination as required and reads the same deployment as an extractive discrimination regime; prioritization_reading treats differentiated service quality as ordinary management; this zero_rating_reading treats billing differentiation as outside the protocol's scope. They are linked rather than merged because epsilon is not invariant across them (DP-001): a single story with one epsilon would have to average over the readings and would classify none of them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
