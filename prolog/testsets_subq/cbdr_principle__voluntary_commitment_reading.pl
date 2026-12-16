% ============================================================================
% CONSTRAINT STORY: cbdr_principle__voluntary_commitment_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-28
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_cbdr_principle__voluntary_commitment_reading, []).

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
 *   constraint_id: cbdr_principle__voluntary_commitment_reading
 *   human_readable: CBDR as Voluntary Nationally Determined Contributions with Technology Transfer as the Primary Developed-Country Obligation
 *   domain: international_climate_governance/treaty_law/development_economics
 *
 * SUMMARY:
 *   CBDR is a single sentence of treaty text (UNFCCC Article 3.1) that has
 *   carried every subsequent climate bargain, and competing coalitions read
 *   it differently. This story instantiates the voluntary_commitment_reading:
 *   CBDR is satisfied when all parties submit nationally determined
 *   contributions, and developed countries discharge their differentiation
 *   primarily through technology transfer (with finance) rather than through
 *   binding emissions obligations calibrated to historical responsibility.
 *   The arrangement under contest is the Paris-era NDC architecture:
 *   universal pledge-making, a common transparency framework, a periodic
 *   stocktake and a technology mechanism. The physical climate is a separate
 *   constraint and is not what is measured here; what is measured is the
 *   negotiated allocation rule layered on top of it. Metrics describe the
 *   standing arrangement as this reading's own framework sees it, not the
 *   binding-allocation alternative the sibling reading would install.
 *
 * KEY AGENTS:
 *   - developed_nation_parties: Agenda setter and structural beneficiary (institutional/constrained) - sets the differentiation language, holds a soft technology-transfer duty, avoids binding mitigation targets under this reading
 *   - technology_holder_firms: Beneficiary (powerful/arbitrage) - hold the intellectual property and equipment whose transfer is the reading's stated developed obligation
 *   - developing_nation_parties: Payer (organized/constrained) - carry NDC expectations and adaptation costs without guaranteed compensation
 *   - climate_vulnerable_states: Payer (moderate/trapped) - most exposed, least responsible, dependent on voluntary funds
 *   - unfccc_secretariat: Administrative observer (institutional/constrained) - runs the registry, synthesis reports and transparency machinery
 *   - civil_society_climate_advocates: Excluded (moderate/constrained) - observer status, no vote, press for stronger differentiation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(cbdr_principle__voluntary_commitment_reading, 0.68).
domain_priors:suppression_score(cbdr_principle__voluntary_commitment_reading, 0.38).
domain_priors:theater_ratio(cbdr_principle__voluntary_commitment_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(cbdr_principle__voluntary_commitment_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(cbdr_principle__voluntary_commitment_reading, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(cbdr_principle__voluntary_commitment_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(cbdr_principle__voluntary_commitment_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(cbdr_principle__voluntary_commitment_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(cbdr_principle__voluntary_commitment_reading, tangled_rope).
narrative_ontology:human_readable(cbdr_principle__voluntary_commitment_reading, "CBDR as Voluntary Nationally Determined Contributions with Technology Transfer as the Primary Developed-Country Obligation").
narrative_ontology:topic_domain(cbdr_principle__voluntary_commitment_reading, "international_climate_governance/treaty_law/development_economics").

domain_priors:requires_active_enforcement(cbdr_principle__voluntary_commitment_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(cbdr_principle__voluntary_commitment_reading, '9931b88a-efc7-48b3-93a8-87edfca4487d').
narrative_ontology:cs_kernel_codification('9931b88a-efc7-48b3-93a8-87edfca4487d', fixed_text).
narrative_ontology:cs_authority_grounding('9931b88a-efc7-48b3-93a8-87edfca4487d', distributed).
narrative_ontology:cs_reading_relation('9931b88a-efc7-48b3-93a8-87edfca4487d', cbdr_principle__historical_responsibility_reading, coexists_with).
narrative_ontology:cs_axiom('9931b88a-efc7-48b3-93a8-87edfca4487d', foundational, universal_nationally_determined_participation).
narrative_ontology:cs_axiom_status(universal_nationally_determined_participation, holdable).
narrative_ontology:cs_axiom_grounding('9931b88a-efc7-48b3-93a8-87edfca4487d', universal_nationally_determined_participation, instrumental).
narrative_ontology:cs_axiom('9931b88a-efc7-48b3-93a8-87edfca4487d', foundational, technology_transfer_as_primary_developed_obligation).
narrative_ontology:cs_axiom_status(technology_transfer_as_primary_developed_obligation, holdable).
narrative_ontology:cs_axiom_grounding('9931b88a-efc7-48b3-93a8-87edfca4487d', technology_transfer_as_primary_developed_obligation, conventional).
narrative_ontology:cs_axiom('9931b88a-efc7-48b3-93a8-87edfca4487d', secondary, annex_based_obligation_firewall).
narrative_ontology:cs_axiom_status(annex_based_obligation_firewall, overridden).
narrative_ontology:cs_axiom_grounding('9931b88a-efc7-48b3-93a8-87edfca4487d', annex_based_obligation_firewall, conventional).
narrative_ontology:cs_reference_frame('9931b88a-efc7-48b3-93a8-87edfca4487d', nationally_determined_pledges_with_technology_transfer_duty).
narrative_ontology:cs_drift_state('9931b88a-efc7-48b3-93a8-87edfca4487d', post_first_global_stocktake, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('9931b88a-efc7-48b3-93a8-87edfca4487d', '').
narrative_ontology:cs_kernel_id(cbdr_principle__voluntary_commitment_reading, cbdr_principle).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(cbdr_principle__voluntary_commitment_reading, developed_nation_parties).
narrative_ontology:constraint_beneficiary(cbdr_principle__voluntary_commitment_reading, technology_holder_firms).
narrative_ontology:constraint_victim(cbdr_principle__voluntary_commitment_reading, developing_nation_parties).
narrative_ontology:constraint_victim(cbdr_principle__voluntary_commitment_reading, climate_vulnerable_states).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Set the differentiation language of the Paris Agreement and its implementing decisions, control the modalities of the transparency framework and the technology mechanism, and shape the pace of the stocktake. Under this reading their CBDR obligation is discharged chiefly by promoting and financing technology transfer, a duty the treaty states but does not quantify, price or make justiciable. They are inside the regime by choice: withdrawal is legal and has been exercised (effective for one major emitter in 2020, reversed in 2021, announced again in 2025), so exit is available at a diplomatic cost rather than closed.
narrative_ontology:constraint_stakeholder(cbdr_principle__voluntary_commitment_reading, developed_nation_parties, agenda_setter,
    institutional, generational, constrained, global).

% Own the patents, designs and manufacturing capacity for renewable generation, grid equipment and adaptation technology. Technology transfer reaches them as licensing revenue and market expansion: because the obligation is framed as promoting, facilitating and financing access rather than as compulsory licensing or dedicated funding, they retain pricing power over the technology that is supposed to discharge the developed-country duty. They can locate manufacturing and register intellectual property wherever treatment is most favorable, which is the arbitrage they hold.
narrative_ontology:constraint_stakeholder(cbdr_principle__voluntary_commitment_reading, technology_holder_firms, beneficiary,
    powerful, biographical, arbitrage, global).

% Submit nationally determined contributions under the same universal expectation as everyone else while receiving finance below stated needs, frequently as loans rather than grants, and technology mostly on commercial terms. They absorb adaptation costs for climate damage they contributed little to, with no compensation guarantee: loss-and-damage instruments are voluntarily funded and not capitalized at the assessed scale. Leaving the regime forfeits finance access and the only negotiating forum, so exit is constrained rather than open.
narrative_ontology:constraint_stakeholder(cbdr_principle__voluntary_commitment_reading, developing_nation_parties, payer,
    organized, generational, constrained, global).

% Small island states, least developed countries and other highly exposed parties. They emit little, face existential physical risk, and depend on the same voluntary finance architecture for adaptation and loss and damage. They have moral voice and bloc coherence but no vote beyond consensus, and no alternative venue that could deliver comparable transfers. Their territory cannot exit the climate system and their costs are the most concentrated in the arrangement.
narrative_ontology:constraint_stakeholder(cbdr_principle__voluntary_commitment_reading, climate_vulnerable_states, payer,
    moderate, generational, trapped, global).

% Administers the NDC registry, prepares synthesis reports and stocktake inputs, and organizes the sessions. It neither sets the rules nor collects the gains, but its aggregation work is what makes the pledges globally legible. It serves at the pleasure of the parties, so it sits inside the constraint with little independent exit.
narrative_ontology:constraint_stakeholder(cbdr_principle__voluntary_commitment_reading, unfccc_secretariat, observer,
    institutional, generational, constrained, global).

% Admitted as observers, they may speak but not vote, and have no standing to compel obligations or finance. They argue that voluntary contributions with unenforceable technology transfer invert CBDR by assigning residual cost to the least responsible. They are structurally excluded from decision, not from the room.
narrative_ontology:constraint_stakeholder(cbdr_principle__voluntary_commitment_reading, civil_society_climate_advocates, excluded,
    moderate, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(cbdr_principle__voluntary_commitment_reading, developed_nation_parties).
narrative_ontology:fixing_cost_class(cbdr_principle__voluntary_commitment_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sustains a universal forum in which roughly two hundred sovereign parties set their own mitigation targets, report them through one comparable transparency framework, and review aggregate progress in a periodic stocktake, so that transboundary mitigation effort can be coordinated and compared without a supranational enforcer.
% TRANSFER_FUNCTION: Moves (a) the expectation of mitigation effort from developed parties to all parties, since obligations are universal and self-determined; (b) finance from developed to developing parties, mostly as loans and pledges rather than grants; (c) technology from holder firms to recipients on commercial or voluntary terms; and (d) residual climate damage from emitters to the most exposed states, which absorb adaptation costs without compensation guarantees.
% ABSENT_VOICES: Future affected populations and the climate-displaced have no seat and cannot consent to the allocation of costs they will bear. Within the room, climate-vulnerable states and civil-society observers can speak but cannot vote, and the consensus rule lets a single party stall differentiation measures. The technology-holder firms that hold the actual transfer capacity are not parties at all and never sit at the negotiating table.
% DISAPPEARANCE_RATIONALE: The NDC architecture is the standing venue for emissions pledges, finance pledges, reporting standards and loss-and-damage negotiation. If it vanished overnight, parties would fall back to regional, plurilateral or unilateral arrangements, carbon border measures would likely expand, finance would reroute to bilateral channels, and vulnerable states that depend on the process for transfers and voice would lose their only forum. The physical climate constraint would be unchanged; the allocation of costs would reorganize around whoever holds power.
% FOUNDING_PROBLEM: A shared atmosphere requires collective restraint while contribution to the problem and capacity to act are unequal across sovereigns. CBDR was the formula negotiated to reconcile universal participation with that inequality: common responsibility for all, differentiated obligations for those able to bear more.
% FOUNDING_PROBLEM_CORROBORATION: The IPCC, independent of the parties, attests that historical contributions and vulnerability are unequal and that current pledges are insufficient. UNFCCC secretariat synthesis reports and UNEP emissions gap reports attest the aggregate shortfall from an administrative seat outside the beneficiary set. G77+China, AOSIS and civil-society submissions attest that differentiation has been diluted; developed-party submissions attest that the original firewall is obsolete and that technology transfer is being delivered through markets. No party outside the developed set attests that technology transfer has been delivered at the scale this reading names as the primary developed obligation.
narrative_ontology:disappearance_verdict(cbdr_principle__voluntary_commitment_reading, world_rearranges).
narrative_ontology:founding_problem_status(cbdr_principle__voluntary_commitment_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(cbdr_principle__voluntary_commitment_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(cbdr_principle__voluntary_commitment_reading, 'none', 1).
narrative_ontology:epsilon_provenance(cbdr_principle__voluntary_commitment_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(cbdr_principle__voluntary_commitment_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(cbdr_principle__voluntary_commitment_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(cbdr_principle__voluntary_commitment_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.68: the arrangement leaves residual adaptation cost with the parties least responsible for the accumulated emissions stock and least able to refuse the terms, and it defers mitigation the pledges do not deliver; the transfer is structural rather than a direct levy, which keeps it below the range of a predatory debt trap. Suppression 0.38: withdrawal is legal and has been exercised, but for finance-dependent parties no comparable alternative venue exists, so exit is constrained rather than free. Theater ratio 0.58: the registry, transparency framework and stocktake are functional coordination, while technology transfer and adaptation finance are largely declaratory relative to assessed need. Accessibility collapse 0.55: binding allocation, plurilateral clubs, border adjustment and litigation remain conceivable but are blocked by the same consensus rule and the same incumbents. Resistance 0.60: developing parties, vulnerable states and observers contest the allocation continuously, winning procedural concessions (loss and damage) without changing the underlying distribution. The claimed type is tangled_rope: a genuine coordination core (universal reporting and stocktaking) carrying an asymmetric allocation (costs to the least responsible). The temporal series run on one shared six-point grid across the Paris era: extraction rises as adaptation costs outrun finance, the theater ratio rises as pledge machinery expands faster than delivery, and the suppression requirement rises modestly as reporting and stocktake obligations universalize.
 *
 * PERSPECTIVAL GAP:
 *   From the developed-party seat the arrangement is a hard-won universal regime: every major emitter sits inside a common transparency system, and technology transfer plus finance is a real cost they bear. From the developing-party seat the same structure is an obligation to adapt without compensation, with the transfer duty unquantified and non-justiciable. From the vulnerable-state seat it is closer to a promise regime: voice without vote, and dependence on voluntary funds. The engine computes these divergences from power and exit data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Developed nation parties sit near the beneficiary end (low d): they set the rule, their mitigation obligation is self-determined and non-binding, and their technology-transfer duty is soft. Technology-holder firms also sit near the beneficiary end, not because they set the rule but because the soft form of the duty protects their licensing position. Developing nation parties sit near the target end (high d): they receive less than assessed need while carrying adaptation costs. Climate-vulnerable states sit nearest the full-target end: minimal contribution, maximal exposure, no alternative venue. The secretariat and observers sit near the middle, collecting little and paying little.
 *
 * MANDATROPHY ANALYSIS:
 *   The 1992 mandate was differentiation by responsibility and capacity, operationalized in Kyoto as an Annex I / non-Annex I firewall. The Paris Agreement replaced the firewall with universal self-differentiation, which this reading presents as the mandate's fulfillment and the sibling reading presents as its abandonment. Classification matters because the arrangement contains both a genuine coordination function and a real transfer: read as pure rope, the uncompensated adaptation costs vanish from the account; read as pure snare, the functional reporting and stocktake machinery is dismissed. Tangled rope holds both at once - someone is genuinely coordinated and someone pays through the same structure, which is actively maintained by the parties who benefit from it. Whether the mandate is dead while the institution lives is exactly what the R5 fields record as contested.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_voluntary_vs_historical,
    'Is CBDR''s differentiation obligation located in historical responsibility for cumulative emissions, or in nationally determined circumstances with a technology-transfer duty?',
    'This story instantiates the voluntary_commitment_reading. The sibling historical_responsibility_reading would relocate differentiation into binding obligations proportional to cumulative emissions plus loss-and-damage financing. Resolution would come from negotiated practice (COP decisions allocating mitigation versus finance obligations) or from a legal interpretation of UNFCCC Article 3.1.',
    'Under the sibling reading, developed nation parties move from agenda setter/beneficiary to payer under binding constraints, and developing nation parties move from payer to beneficiary of allocated reductions and finance. The extraction measure would be re-referenced accordingly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_voluntary_vs_historical, conceptual, 'Committer-axis ambiguity: which reading of the CBDR kernel governs the allocation of obligations.').

omega_variable(
    technology_transfer_delivery_basis,
    'Is technology transfer delivered when technology reaches recipients through commercial licensing and market sales, or only when it is concessional or financed?',
    'Technology Needs Assessment outcomes compared against licensing data and installed-capacity data in developing countries, plus the Technology Mechanism''s own reports.',
    'If commercial diffusion counts as delivery, the developed obligation is substantially discharged and extraction is lower than authored. If only concessional transfer counts, the obligation is nearly undelivered and the arrangement sits closer to a snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(technology_transfer_delivery_basis, empirical, 'What counts as delivered technology transfer under the reading.').

omega_variable(
    binding_allocation_counterfactual,
    'Would binding, historically calibrated obligations have delivered more mitigation than voluntary NDCs, or would participation have collapsed?',
    'Comparative analysis of the Kyoto Protocol''s binding first commitment period against the Paris NDC period, and models of participation under alternative allocation rules.',
    'If binding allocation outperformed, the reading''s foundational instrumental axiom is empirically weakened and the constraint moves toward the sibling reading. If participation collapsed under binding rules, the reading''s coordination function is vindicated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(binding_allocation_counterfactual, empirical, 'The instrumental premise of voluntary universal participation under empirical test.').

omega_variable(
    adaptation_cost_incidence,
    'How much of the assessed adaptation cost is actually borne by developing and vulnerable parties rather than financed by emitters?',
    'UNEP Adaptation Gap Report figures reconciled against delivered grant-equivalent finance and loss-and-damage capitalization.',
    'A wide gap supports the authored 0.68 extractiveness and the victim declarations; a narrow gap would indicate less transfer than the metrics assert and the extractiveness should fall.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(adaptation_cost_incidence, empirical, 'Whether adaptation costs land on the declared victims.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(cbdr_principle__voluntary_commitment_reading, 0, 10).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cbdr_tr_t0, cbdr_principle__voluntary_commitment_reading, theater_ratio, 0, 0.4).
narrative_ontology:measurement(cbdr_tr_t2, cbdr_principle__voluntary_commitment_reading, theater_ratio, 2, 0.44).
narrative_ontology:measurement(cbdr_tr_t4, cbdr_principle__voluntary_commitment_reading, theater_ratio, 4, 0.48).
narrative_ontology:measurement(cbdr_tr_t6, cbdr_principle__voluntary_commitment_reading, theater_ratio, 6, 0.52).
narrative_ontology:measurement(cbdr_tr_t8, cbdr_principle__voluntary_commitment_reading, theater_ratio, 8, 0.55).
narrative_ontology:measurement(cbdr_tr_t10, cbdr_principle__voluntary_commitment_reading, theater_ratio, 10, 0.58).

% Extraction over time
narrative_ontology:measurement(cbdr_be_t0, cbdr_principle__voluntary_commitment_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(cbdr_be_t2, cbdr_principle__voluntary_commitment_reading, base_extractiveness, 2, 0.57).
narrative_ontology:measurement(cbdr_be_t4, cbdr_principle__voluntary_commitment_reading, base_extractiveness, 4, 0.6).
narrative_ontology:measurement(cbdr_be_t6, cbdr_principle__voluntary_commitment_reading, base_extractiveness, 6, 0.63).
narrative_ontology:measurement(cbdr_be_t8, cbdr_principle__voluntary_commitment_reading, base_extractiveness, 8, 0.66).
narrative_ontology:measurement(cbdr_be_t10, cbdr_principle__voluntary_commitment_reading, base_extractiveness, 10, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(cbdr_su_t0, cbdr_principle__voluntary_commitment_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(cbdr_su_t2, cbdr_principle__voluntary_commitment_reading, suppression_requirement, 2, 0.24).
narrative_ontology:measurement(cbdr_su_t4, cbdr_principle__voluntary_commitment_reading, suppression_requirement, 4, 0.27).
narrative_ontology:measurement(cbdr_su_t6, cbdr_principle__voluntary_commitment_reading, suppression_requirement, 6, 0.31).
narrative_ontology:measurement(cbdr_su_t8, cbdr_principle__voluntary_commitment_reading, suppression_requirement, 8, 0.35).
narrative_ontology:measurement(cbdr_su_t10, cbdr_principle__voluntary_commitment_reading, suppression_requirement, 10, 0.38).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(cbdr_principle__voluntary_commitment_reading, resource_allocation).
narrative_ontology:affects_constraint(cbdr_principle__voluntary_commitment_reading, cbdr_principle__historical_responsibility_reading).

% DUAL FORMULATION NOTE:
% CBDR is one negotiated formula that emits two structurally distinct constraints. This reading (voluntary_commitment_reading) models contribution obligations as universal and self-determined with a technology-transfer duty; the sibling (historical_responsibility_reading) models them as binding and calibrated to cumulative emissions plus loss-and-damage financing. Their epsilon values differ because the burden each structure places on each seat differs: here developed parties exit the payer set for mitigation constraints and developing parties enter the payer set for adaptation costs; under the sibling the mitigation side reverses. They share a kernel, not a measurement basis, so they are linked rather than averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
