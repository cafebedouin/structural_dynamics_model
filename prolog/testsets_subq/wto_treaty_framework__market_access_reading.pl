% ============================================================================
% CONSTRAINT STORY: wto_treaty_framework__market_access_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_wto_treaty_framework__market_access_reading, []).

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
 *   constraint_id: wto_treaty_framework__market_access_reading
 *   human_readable: WTO Market Access Obligations as Primary Treaty Purpose
 *   domain: international trade law / development economics / political economy
 *
 * SUMMARY:
 *   The WTO treaty framework read through its market-access purpose: members
 *   bind tariff ceilings, extend most-favoured-nation and national treatment,
 *   and submit to a common adjudicatory system, with special and differential
 *   treatment framed as a time-limited exception to uniform application. In
 *   this reading the treaty's primary object is expanding market access on
 *   reciprocal terms, and non-discrimination is the operative expression of
 *   that object rather than an independent development commitment. The
 *   arrangement is not a bare rule: it carries a real coordination core (a
 *   common customs vocabulary, transparency obligations, a commitment device
 *   against bilateral retaliation, and adjudication) together with an
 *   asymmetric distribution of the burdens it imposes. Multinational
 *   corporations collect the enforceable access; developed-member governments
 *   both set the rules and retain support and tariff peaks; developing-member
 *   governments, least-developed governments, and infant industries bear
 *   bound policy space and adjustment exposure; WTO administrative bodies and
 *   panels interpret the text; development civil society sits outside the
 *   room.
 *
 * KEY AGENTS:
 *   - multinational_corporations: Primary beneficiary (powerful/arbitrage) â collects enforceable market access and investment-adjacent rights
 *   - developed_country_governments: Beneficiary and agenda co-setter (institutional/arbitrage) â presses others' market access while retaining domestic support
 *   - agricultural_producers_in_developed_countries: Beneficiary (organized/constrained) â shielded by support entitlements and tariff peaks
 *   - developing_country_governments: Primary target (moderate/constrained) â bound tariffs and compressed policy space
 *   - least_developed_country_governments: Mixed seat (powerless/constrained) â S&D recipient whose effective market access gains remain small
 *   - infant_industries: Primary target (powerless/trapped) â exposed to import competition without protective instruments
 *   - wto_secretariat: Agenda setter (institutional/constrained) â administers the agreements without enforcement power
 *   - dispute_settlement_panels: Enforcement seat (institutional/constrained) â interprets the text with eroding appellate authority
 *   - development_civil_society: Excluded voice (moderate/constrained) â argues for policy space and binding S&D without vote or litigation capacity
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(wto_treaty_framework__market_access_reading, 0.7).
domain_priors:suppression_score(wto_treaty_framework__market_access_reading, 0.6).
domain_priors:theater_ratio(wto_treaty_framework__market_access_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(wto_treaty_framework__market_access_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(wto_treaty_framework__market_access_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(wto_treaty_framework__market_access_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(wto_treaty_framework__market_access_reading, accessibility_collapse, 0.56).
narrative_ontology:constraint_metric(wto_treaty_framework__market_access_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(wto_treaty_framework__market_access_reading, tangled_rope).
narrative_ontology:human_readable(wto_treaty_framework__market_access_reading, "WTO Market Access Obligations as Primary Treaty Purpose").
narrative_ontology:topic_domain(wto_treaty_framework__market_access_reading, "international trade law / development economics / political economy").

domain_priors:requires_active_enforcement(wto_treaty_framework__market_access_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(wto_treaty_framework__market_access_reading, '6ebc3530-aa4a-453f-9f2c-5fb29b921f58').
narrative_ontology:cs_kernel_codification('6ebc3530-aa4a-453f-9f2c-5fb29b921f58', formalized).
narrative_ontology:cs_authority_grounding('6ebc3530-aa4a-453f-9f2c-5fb29b921f58', lineage).
narrative_ontology:cs_interpretation_layer_present('6ebc3530-aa4a-453f-9f2c-5fb29b921f58').
narrative_ontology:cs_reading_relation('6ebc3530-aa4a-453f-9f2c-5fb29b921f58', wto_treaty_framework__developmental_reading, influences).
narrative_ontology:cs_axiom('6ebc3530-aa4a-453f-9f2c-5fb29b921f58', foundational, market_access_reciprocity_is_primary_obligation).
narrative_ontology:cs_axiom_status(market_access_reciprocity_is_primary_obligation, holdable).
narrative_ontology:cs_axiom_grounding('6ebc3530-aa4a-453f-9f2c-5fb29b921f58', market_access_reciprocity_is_primary_obligation, conventional).
narrative_ontology:cs_axiom('6ebc3530-aa4a-453f-9f2c-5fb29b921f58', foundational, special_differential_treatment_is_transitional_exception).
narrative_ontology:cs_axiom_status(special_differential_treatment_is_transitional_exception, holdable).
narrative_ontology:cs_axiom_grounding('6ebc3530-aa4a-453f-9f2c-5fb29b921f58', special_differential_treatment_is_transitional_exception, conventional).
narrative_ontology:cs_axiom('6ebc3530-aa4a-453f-9f2c-5fb29b921f58', secondary, reciprocal_tariff_binding_achieves_welfare_gains).
narrative_ontology:cs_axiom_status(reciprocal_tariff_binding_achieves_welfare_gains, holdable).
narrative_ontology:cs_axiom_grounding('6ebc3530-aa4a-453f-9f2c-5fb29b921f58', reciprocal_tariff_binding_achieves_welfare_gains, instrumental).
narrative_ontology:cs_reference_frame('6ebc3530-aa4a-453f-9f2c-5fb29b921f58', reciprocal_market_access_bargain).
narrative_ontology:cs_drift_state('6ebc3530-aa4a-453f-9f2c-5fb29b921f58', contemporary_trade_fragmentation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('6ebc3530-aa4a-453f-9f2c-5fb29b921f58', '').
narrative_ontology:cs_kernel_id(wto_treaty_framework__market_access_reading, wto_treaty_framework).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(wto_treaty_framework__market_access_reading, multinational_corporations).
narrative_ontology:constraint_beneficiary(wto_treaty_framework__market_access_reading, developed_country_governments).
narrative_ontology:constraint_beneficiary(wto_treaty_framework__market_access_reading, agricultural_producers_in_developed_countries).
narrative_ontology:constraint_victim(wto_treaty_framework__market_access_reading, developing_country_governments).
narrative_ontology:constraint_victim(wto_treaty_framework__market_access_reading, least_developed_country_governments).
narrative_ontology:constraint_victim(wto_treaty_framework__market_access_reading, infant_industries).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(wto_treaty_framework__market_access_reading, least_developed_country_governments).
narrative_ontology:constraint_vindicates(wto_treaty_framework__market_access_reading, mfn_national_treatment_norm).
narrative_ontology:constraint_vindicates(wto_treaty_framework__market_access_reading, tariff_binding_transparency_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the covered agreements: services the committees, records notifications, prepares trade policy reviews, supports negotiations, and drafts the technical documents that define how members' measures are assessed. It has no enforcement power of its own and depends on member consensus for budget and mandate, so its position inside the arrangement is administrative rather than extractive.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__market_access_reading, wto_secretariat, agenda_setter,
    institutional, generational, constrained, global).

% Hear and decide complaints under the covered agreements, interpret the text in adopted reports, and authorize suspension of concessions when a member fails to comply. Panelists are appointed ad hoc, the Appellate Body has been unable to hear new appeals since 2019, and the authority of reports depends on members' acceptance rather than on any independent enforcement capacity.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__market_access_reading, dispute_settlement_panels, agenda_setter,
    institutional, generational, constrained, global).

% Are the most direct users of the enforceable access: they hold subsidiaries and supply chains across members, benefit from national treatment, tariff bindings, and the investment and intellectual property disciplines, and can move production among jurisdictions to exploit differences in cost and regulation. They are frequent complainants and beneficiaries in dispute settlement and the loudest constituency for deeper liberalization.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__market_access_reading, multinational_corporations, beneficiary,
    powerful, biographical, arbitrage, global).

% Set the negotiating agenda and shaped the rulebook, press for market access in others' markets, and retain domestic support entitlements and tariff peaks in their own. They are simultaneously rule-makers, users of the adjudicatory system, and beneficiaries of the asymmetry between disciplines that bind industrial policy and those that permit agricultural support.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__market_access_reading, developed_country_governments, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(wto_treaty_framework__market_access_reading, developed_country_governments, agenda_setter).

% Bound their tariffs, accepted limits on subsidies, local-content and performance requirements, and investment measures, and gave up most of the instruments with which later industrializers had protected their industries. They negotiate through coalitions, hold formal equal voting rights but little agenda-setting power, and face an adjudicatory system whose legal costs are high relative to their budgets. Leaving would forfeit most-favoured-nation access, and regional agreements generally go deeper.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__market_access_reading, developing_country_governments, payer,
    moderate, generational, constrained, global).

% Receive special and differential treatment extensions, longer transition periods, and preference schemes. They also accept bound tariffs, intellectual property obligations, and customs commitments while their export diversification remains limited by tariff peaks, rules of origin, and supply constraints. Formal equal status in the room has not translated into market access for the goods they actually produce.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__market_access_reading, least_developed_country_governments, payer,
    powerless, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(wto_treaty_framework__market_access_reading, least_developed_country_governments, beneficiary).

% Are the firms and sectors that would rely on tariff protection, subsidies, or local-content requirements to build capability. Under the bound schedules and the subsidies and trade-related investment measures disciplines, those instruments are limited or illegal, so they meet import competition at an earlier stage of development than the protected industries of earlier industrializers did. They cannot relocate: their labor force, suppliers, and market are domestic.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__market_access_reading, infant_industries, payer,
    powerless, biographical, trapped, national).

% Are organized and politically central in the largest markets, and their sectors retain domestic support entitlements, market access restrictions, and tariff peaks that other members' exporters are expected to lower. They collect from the arrangement's asymmetry and would be sharply exposed if market access were applied symmetrically.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__market_access_reading, agricultural_producers_in_developed_countries, beneficiary,
    organized, generational, constrained, national).

% Are development economists, non-governmental organizations, farmer organizations, and trade unions in developing members who argue for policy space, technology transfer, and binding special and differential treatment. They have access through public forums and ministerial consultations but no vote and no litigation capacity; their objections are recorded and not answered.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__market_access_reading, development_civil_society, excluded,
    moderate, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(wto_treaty_framework__market_access_reading, multinational_corporations).
narrative_ontology:fixing_cost_class(wto_treaty_framework__market_access_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes one non-discriminatory, transparent, bound tariff schedule and a common rulebook for customs valuation, standards, and adjudication, so that an exporter in any member can predict the terms on which goods enter any other member's market instead of negotiating per shipment and per border, and so that members have a commitment device against bilateral retaliation.
% TRANSFER_FUNCTION: Moves market access and policy discretion: tariff revenue and protective instruments are surrendered by members (most tightly by those with the least bargaining power), while the resulting predictable access and enforceable rights flow to exporting firms, disproportionately multinational, with residual adjustment costs falling on import-competing producers and workers in developing members.
% ABSENT_VOICES: Infant-industry firms, workers in import-competing sectors of developing members, and the officials who would run industrial policy are structurally present but without the litigation capacity, counter-leverage, or agenda power to press their claims; they would contest the characterization of special and differential treatment as temporary. Their absence feeds the consensus-provenance check: the reading that market access is the primary purpose reflects the rooms in which it was negotiated.
% DISAPPEARANCE_RATIONALE: If the market-access obligations and their adjudication vanished overnight, bound tariffs could rise within days, the accumulated jurisprudence would lapse, and trade would re-fragment into bilateral and regional deals. Exporters, import-competing producers, and multinational supply chains would all rearrange around new terms, and the coordination core would be rebuilt in some other form, which is what current practice drift already demonstrates.
% FOUNDING_PROBLEM: Post-war and 1990s trade policy was fragmented and beggar-thy-neighbor: escalating tariff retaliation, opaque national standards, and no neutral forum to adjudicate claims of discrimination. The WTO was built to bind tariffs, codify non-discrimination, and provide adjudication after the GATT's provisional, grandfathering-heavy order.
% FOUNDING_PROBLEM_CORROBORATION: Economic historians and the WTO's own founding narrative attest the fragmentation problem from outside the benefiting parties, citing interwar tariff escalation. Whether market access is the primary purpose rather than one purpose among several is contested by developing members, UNCTAD, and development economists who point to the preamble's employment and development objectives; no consensus corroboration exists for the priority ordering.
narrative_ontology:disappearance_verdict(wto_treaty_framework__market_access_reading, world_rearranges).
narrative_ontology:founding_problem_status(wto_treaty_framework__market_access_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(wto_treaty_framework__market_access_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(wto_treaty_framework__market_access_reading, 'none', 1).
narrative_ontology:epsilon_provenance(wto_treaty_framework__market_access_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(wto_treaty_framework__market_access_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(wto_treaty_framework__market_access_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(wto_treaty_framework__market_access_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Scores are authored for the standing arrangement under contest as this reading describes it, not for the alternative the reading endorses. Extractiveness is high (0.70) because the operative disciplines bind tariffs, subsidies, local-content requirements, and investment measures across the membership while adjustment costs and foregone industrial policy fall unevenly: members with the least bargaining power and litigation capacity are bound most tightly relative to their development stage, and domestic support and tariff peaks in the largest markets persist. Suppression is 0.60: membership is formally voluntary but exit forfeits most-favoured-nation access and adjudication, and enforcement runs through authorized retaliation, committee review, and reputational cost rather than police power; the post-2019 appellate crisis shifted suppression from adjudication toward unilateral measures without lowering the total force applied. Accessibility collapse is 0.56 because alternatives persist (regional and bilateral agreements, preference schemes, plurilateral initiatives) but each reproduces the same disciplines, often more deeply. Resistance is 0.50, visible in the collapse of the Doha round, the S&D negotiating coalitions, and the current industrial-policy revival. Theater is 0.42: the non-discrimination and transparency machinery is functional, but the claim of symmetric universal obligation is performed while asymmetric entitlements remain. The claim is tangled_rope and the metrics are authored independently: the reading presents itself as pure coordination, while the structure computes as a hybrid. Interval: t=0 is the 1995 entry into force and t=30 is 2025; all three tracked metrics share one six-point grid.
 *
 * PERSPECTIVAL GAP:
 *   Seats should diverge. From the multinational corporation's position the same rules are a predictable, enforceable access guarantee with arbitrage across jurisdictions. From the infant industry's position they are an externally imposed ceiling on the only instrument that could build it. From the developed-country government's position the rules are reciprocal while its own domestic support remains lawful. From the developing-country government's position they are obligations uniform in form and asymmetric in effect. From the WTO secretariat's position they are a fragile consensus it must hold together. The engine computes each seat from declared power, exit, and beneficiary/victim position; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries (multinational corporations, developed-country governments, agricultural producers in developed members) sit toward the beneficiary end: the structure subsidizes them with enforceable access, retained support, or both. Declared victims (developing-country governments, least-developed-country governments, infant industries) sit toward the target end: they bear bound tariffs, restricted subsidies and performance requirements, and adjustment exposure, with constrained or trapped exits. Least-developed governments carry a secondary beneficiary role because S&D extensions and preference schemes do flow to them, but the flow is small relative to the policy space given up, so the payer position dominates. WTO bodies and panels are agenda setters rather than beneficiaries or targets; their directionality should fall to the power-atom fallback. Development civil society is outside the negotiation, neither collecting nor paying directly.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate at risk is the development mandate carried by special and differential treatment. It was built to hold asymmetric starting conditions open inside a uniform rulebook; it now lives mostly in best-endeavors language, transition periods, and nonbinding ministerial decisions while the operative disciplines hardened. That is a mandate outliving its function, which is exactly what the sibling developmental reading presses. The classification also guards the other direction: reading the whole arrangement as pure extraction would discard genuine coordination services (customs standards, non-discrimination as a commitment device against bilateral retaliation, adjudication), while reading it as pure coordination would accept the symmetry claim at face value. Tangled rope keeps both facts in view.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    snd_transitional_or_structural,
    'Is special and differential treatment a temporary transitional exception (this reading) or a permanent structural accommodation (the developmental_reading of the same kernel wto_treaty_framework)?',
    'Assess the S&D provisions'' operational record: binding versus best-endeavors language, utilization rates, whether transition periods have ever expired into full obligations, and the negotiating history of the Enabling Clause.',
    'If S&D is structurally permanent, the market access reading''s symmetry claim is aspirational rather than operative and the constraint''s effective extraction for developing members is higher than the reading represents; if transitional, the developmental reading''s equal-status claim is a normative revision rather than a description.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(snd_transitional_or_structural, conceptual, 'Where the two readings of the kernel disagree: permanence of S&D.').

omega_variable(
    symmetric_form_asymmetric_incidence,
    'Are the obligations formally symmetric with asymmetric incidence (tariff peaks, agricultural support, peace clause), or are the rules themselves asymmetric?',
    'Line-by-line comparison of bound rates, tariff peaks, domestic support entitlements, and the use of safeguards and anti-dumping against members with different market power, using WTO tariff and support databases.',
    'If the rules themselves are asymmetric, the constraint is closer to pure extraction at the victim seats despite formal symmetry; if only incidence is asymmetric, the tangled-rope classification holds with a genuine coordination core.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(symmetric_form_asymmetric_incidence, empirical, 'Whether the asymmetry lives in the rules or only in their incidence.').

omega_variable(
    policy_space_counterfactual,
    'Would infant-industry protection have produced industrial development in the absence of WTO disciplines?',
    'Comparative evidence from East Asian industrializers under GATT-era flexibility versus Latin American and African import substitution under similar flexibility, plus evidence from countries that used available policy space after 1995.',
    'If infant-industry protection usually fails, part of the measured extraction is the cost of a benefit that would not have materialized; if it succeeds under some conditions, the compressed policy space is a developmental loss and not only a distributional transfer.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(policy_space_counterfactual, empirical, 'Whether compressed policy space actually forecloses development paths.').

omega_variable(
    beneficiary_incidence_within_members,
    'Do the gains from market access accrue primarily to multinational corporations, or diffuse to consumers and workers in developing members?',
    'Firm-level trade data on markup capture, global value chain participation, and wage pass-through in export sectors, plus distributional analysis of tariff revenue losses.',
    'If gains diffuse, the multinational beneficiary declaration overstates capture and the constraint sits closer to coordination; if concentrated, the capture supports a more extractive reading at the class level.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_incidence_within_members, empirical, 'Whether the primary beneficiary is multinational firms or consumers and workers.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(wto_treaty_framework__market_access_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(wto__tr_t0, wto_treaty_framework__market_access_reading, theater_ratio, 0, 0.26).
narrative_ontology:measurement(wto__tr_t6, wto_treaty_framework__market_access_reading, theater_ratio, 6, 0.3).
narrative_ontology:measurement(wto__tr_t12, wto_treaty_framework__market_access_reading, theater_ratio, 12, 0.34).
narrative_ontology:measurement(wto__tr_t18, wto_treaty_framework__market_access_reading, theater_ratio, 18, 0.37).
narrative_ontology:measurement(wto__tr_t24, wto_treaty_framework__market_access_reading, theater_ratio, 24, 0.4).
narrative_ontology:measurement(wto__tr_t30, wto_treaty_framework__market_access_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(wto__be_t0, wto_treaty_framework__market_access_reading, base_extractiveness, 0, 0.54).
narrative_ontology:measurement(wto__be_t6, wto_treaty_framework__market_access_reading, base_extractiveness, 6, 0.58).
narrative_ontology:measurement(wto__be_t12, wto_treaty_framework__market_access_reading, base_extractiveness, 12, 0.62).
narrative_ontology:measurement(wto__be_t18, wto_treaty_framework__market_access_reading, base_extractiveness, 18, 0.65).
narrative_ontology:measurement(wto__be_t24, wto_treaty_framework__market_access_reading, base_extractiveness, 24, 0.68).
narrative_ontology:measurement(wto__be_t30, wto_treaty_framework__market_access_reading, base_extractiveness, 30, 0.7).

% Suppression requirement over time
narrative_ontology:measurement(wto__su_t0, wto_treaty_framework__market_access_reading, suppression_requirement, 0, 0.44).
narrative_ontology:measurement(wto__su_t6, wto_treaty_framework__market_access_reading, suppression_requirement, 6, 0.5).
narrative_ontology:measurement(wto__su_t12, wto_treaty_framework__market_access_reading, suppression_requirement, 12, 0.55).
narrative_ontology:measurement(wto__su_t18, wto_treaty_framework__market_access_reading, suppression_requirement, 18, 0.58).
narrative_ontology:measurement(wto__su_t24, wto_treaty_framework__market_access_reading, suppression_requirement, 24, 0.59).
narrative_ontology:measurement(wto__su_t30, wto_treaty_framework__market_access_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(wto_treaty_framework__market_access_reading, resource_allocation).
narrative_ontology:affects_constraint(wto_treaty_framework__market_access_reading, wto_treaty_framework__developmental_reading).

% DUAL FORMULATION NOTE:
% The kernel wto_treaty_framework decomposes into at least two readings. This story is the market_access_reading (family id wto_treaty_framework__market_access_reading); the sibling is the developmental_reading (family id wto_treaty_framework__developmental_reading). They share the treaty text but differ in Îµ: the market access reading treats S&D as a transitional exception and therefore measures the arrangement against uniform obligations, while the developmental reading treats policy space as an equal-status commitment and measures the same arrangement against the development objective. The market access reading is the operative structure and influences the developmental reading by recasting its claims as exceptions requiring justification.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
