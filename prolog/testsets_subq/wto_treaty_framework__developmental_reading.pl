% ============================================================================
% CONSTRAINT STORY: wto_treaty_framework__developmental_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_wto_treaty_framework__developmental_reading, []).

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
 *   constraint_id: wto_treaty_framework__developmental_reading
 *   human_readable: WTO Treaty Framework (Developmental Reading): S&D as Permanent Accommodation, Policy Space and Technology Transfer as Core Commitments
 *   domain: international_trade_law/development_economics/political_economy
 *
 * SUMMARY:
 *   The WTO treaty framework is one legal kernel read in incompatible ways,
 *   and this file is the developmental reading of it. It treats the
 *   preamble's development objectives, Part IV (1965), the Enabling Clause
 *   (1979), GATT Article XVIII, TRIPS Articles 7, 8 and 66.2, and the 2001
 *   public-health declaration as permanent structural accommodations of equal
 *   status with the market-access disciplines, on the ground that members
 *   enter with asymmetric endowments, infrastructure and industrial capacity.
 *   The same structure does real coordination work - a bound-tariff schedule,
 *   most-favoured-nation treatment, product-safety disciplines, a standing
 *   dispute forum - and it also allocates enforceable obligations and
 *   unenforceable promises in opposite directions: tariffs, services
 *   commitments and intellectual property bind, while technology transfer,
 *   technical assistance and differential treatment operate largely as best
 *   endeavour. The claimed type is tangled_rope and the metrics describe the
 *   standing arrangement as this reading assesses it, not the arrangement the
 *   reading would prefer; claim and metrics are authored independently.
 *
 * KEY AGENTS:
 *   - wto_secretariat: administrator (institutional/constrained) - runs the machinery, holds no vote
 *   - developed_country_members: agenda setter and beneficiary (powerful/mobile) - writes and enforces the rules, keeps subsidy space and IP protection
 *   - multinational_ip_holders: beneficiary (powerful/mobile) - collects IP rents, resists technology-transfer obligations
 *   - developing_country_members: payer, secondarily a beneficiary (organized/constrained) - symmetric obligations with asymmetric power, uses preferences and coalitions
 *   - least_developed_country_members: payer (powerless/trapped) - longest transition periods, least capacity
 *   - smallholder_farmers: payer (powerless/trapped) - downstream bearer of the agricultural and plant-variety asymmetry
 *   - generic_pharmaceutical_producers: payer, secondarily a beneficiary (organized/constrained) - realizes the compulsory-licensing space, constrained by enforcement
 *   - civil_society_organizations: excluded (organized/constrained) - no standing in dispute settlement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(wto_treaty_framework__developmental_reading, 0.58).
domain_priors:suppression_score(wto_treaty_framework__developmental_reading, 0.62).
domain_priors:theater_ratio(wto_treaty_framework__developmental_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(wto_treaty_framework__developmental_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(wto_treaty_framework__developmental_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(wto_treaty_framework__developmental_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(wto_treaty_framework__developmental_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(wto_treaty_framework__developmental_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(wto_treaty_framework__developmental_reading, tangled_rope).
narrative_ontology:human_readable(wto_treaty_framework__developmental_reading, "WTO Treaty Framework (Developmental Reading): S&D as Permanent Accommodation, Policy Space and Technology Transfer as Core Commitments").
narrative_ontology:topic_domain(wto_treaty_framework__developmental_reading, "international_trade_law/development_economics/political_economy").

domain_priors:requires_active_enforcement(wto_treaty_framework__developmental_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(wto_treaty_framework__developmental_reading, '2a3bb33d-374c-41f4-b8a0-da2d975783fb').
narrative_ontology:cs_kernel_codification('2a3bb33d-374c-41f4-b8a0-da2d975783fb', formalized).
narrative_ontology:cs_authority_grounding('2a3bb33d-374c-41f4-b8a0-da2d975783fb', lineage).
narrative_ontology:cs_interpretation_layer_present('2a3bb33d-374c-41f4-b8a0-da2d975783fb').
narrative_ontology:cs_reading_relation('2a3bb33d-374c-41f4-b8a0-da2d975783fb', wto_treaty_framework__market_access_reading, coexists_with).
narrative_ontology:cs_axiom('2a3bb33d-374c-41f4-b8a0-da2d975783fb', foundational, differential_obligations_follow_asymmetric_starting_conditions).
narrative_ontology:cs_axiom_status(differential_obligations_follow_asymmetric_starting_conditions, holdable).
narrative_ontology:cs_axiom_grounding('2a3bb33d-374c-41f4-b8a0-da2d975783fb', differential_obligations_follow_asymmetric_starting_conditions, deontological).
narrative_ontology:cs_axiom('2a3bb33d-374c-41f4-b8a0-da2d975783fb', foundational, technology_transfer_binds_ip_protection).
narrative_ontology:cs_axiom_status(technology_transfer_binds_ip_protection, holdable).
narrative_ontology:cs_axiom_grounding('2a3bb33d-374c-41f4-b8a0-da2d975783fb', technology_transfer_binds_ip_protection, conventional).
narrative_ontology:cs_reference_frame('2a3bb33d-374c-41f4-b8a0-da2d975783fb', permanent_development_accommodation).
narrative_ontology:cs_drift_state('2a3bb33d-374c-41f4-b8a0-da2d975783fb', post_doha_appellate_body_crisis, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('2a3bb33d-374c-41f4-b8a0-da2d975783fb', '').
narrative_ontology:cs_kernel_id(wto_treaty_framework__developmental_reading, wto_treaty_framework).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(wto_treaty_framework__developmental_reading, developed_country_members).
narrative_ontology:constraint_beneficiary(wto_treaty_framework__developmental_reading, multinational_ip_holders).
narrative_ontology:constraint_victim(wto_treaty_framework__developmental_reading, developing_country_members).
narrative_ontology:constraint_victim(wto_treaty_framework__developmental_reading, least_developed_country_members).
narrative_ontology:constraint_victim(wto_treaty_framework__developmental_reading, smallholder_farmers).
narrative_ontology:constraint_victim(wto_treaty_framework__developmental_reading, generic_pharmaceutical_producers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(wto_treaty_framework__developmental_reading, developing_country_members).
narrative_ontology:constraint_beneficiary(wto_treaty_framework__developmental_reading, generic_pharmaceutical_producers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Runs the committees, the notification system and the dispute-settlement registry, and delivers technical assistance and trade-related capacity building to developing members. It has no vote and no independent revenue: its budget, mandate and staff careers depend on the membership's agreement, so it administers the arrangement rather than sitting as a party to its allocation of costs.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__developmental_reading, wto_secretariat, agenda_setter,
    institutional, generational, constrained, global).

% Write and chair the rules, hold the market size that makes retaliation credible, and can pursue plurilateral or regional agreements when the multilateral forum stalls. They keep agricultural subsidies and tariff peaks outside the disciplines they press on others, secure intellectual property protection for their firms, and treat development provisions as exceptions to be granted, graduated or withdrawn.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__developmental_reading, developed_country_members, agenda_setter,
    powerful, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(wto_treaty_framework__developmental_reading, developed_country_members, beneficiary).

% Pharmaceutical, seed and technology firms whose patents, copyrights and trade secrets are protected across all members. They collect licensing rents from technology users in developing countries and resist operationalizing technology-transfer obligations or broadening compulsory licensing. Their investments move easily across jurisdictions, and their home governments carry their interests into negotiations and dispute settlement.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__developmental_reading, multinational_ip_holders, beneficiary,
    powerful, biographical, mobile, global).

% Carry the same formal obligations as the largest economies with far less market power: bound tariffs limit industrial policy, intellectual property obligations apply, and weak retaliation capacity discounts the value of their legal rights. They do receive most-favoured-nation access, preference schemes, transition periods and post-2001 compulsory-licensing authority, and they work through coalitions to defend those spaces.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__developmental_reading, developing_country_members, payer,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(wto_treaty_framework__developmental_reading, developing_country_members, beneficiary).

% Receive duty-free quota-free access and the longest transition periods but have almost no capacity to use them: thin negotiating staff in Geneva, no credible retaliation, undiversified exports and dependence on aid and preferences that can be withdrawn. They are the intended beneficiaries of technical assistance and of the technology-transfer obligations, and the members whose conditions changed least over the interval.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__developmental_reading, least_developed_country_members, payer,
    powerless, generational, trapped, global).

% Compete with subsidized imports on domestic markets while their governments' tariffs are bound, and face tariff peaks in export markets. Their plant varieties are exposed to intellectual property claims, they hold no seat in any negotiating room, and they bear the downstream costs of the agricultural asymmetry between members.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__developmental_reading, smallholder_farmers, payer,
    powerless, biographical, trapped, local).

% Manufacture off-patent and compulsory-licensed medicines for developing-country markets. They gained real space from the public-health declaration but remain constrained by patent enforcement, by the procedural complexity of export licensing, and by stronger intellectual property terms in bilateral agreements. Their capacity is the practical substance of what technology transfer has meant so far.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__developmental_reading, generic_pharmaceutical_producers, payer,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(wto_treaty_framework__developmental_reading, generic_pharmaceutical_producers, beneficiary).

% Public-health, farmer and development groups that document distributional effects and campaign around licensing flexibilities. They have no standing in dispute settlement, no seat in the small-room negotiations and limited access to ministers; their arguments enter the record through a few sympathetic delegations and through the press.
narrative_ontology:constraint_stakeholder(wto_treaty_framework__developmental_reading, civil_society_organizations, excluded,
    organized, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(wto_treaty_framework__developmental_reading, developed_country_members).
narrative_ontology:fixing_cost_class(wto_treaty_framework__developmental_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a common schedule of bound tariffs and a most-favoured-nation baseline, transparency through notifications, product-safety disciplines, a standing forum where trade conflicts are adjudicated instead of escalated, and a committee structure in which development concerns and technical assistance are handled.
% TRANSFER_FUNCTION: Moves market access among members; moves intellectual-property rents from technology users, patients and farmers in developing countries to rights holders; moves regulatory authority from national legislatures to bound commitments; and moves preferences and technical assistance from developed to developing members. As this reading assesses it, the enforceable transfers run against the Global South while the reverse flows are best endeavour.
% ABSENT_VOICES: Smallholder farmers, patients dependent on generic medicines and workers in import-competing sectors have no standing in dispute settlement and no seat in the small-room negotiations; civil-society organizations would contest the development bargain but are excluded from the process. The least-developed members are present in name with minimal negotiating capacity. Their objections enter the record mainly through a handful of sympathetic delegations and non-governmental organizations.
% DISAPPEARANCE_RATIONALE: If the framework vanished overnight, the bound-tariff and most-favoured-nation baseline would lapse and the major economies would fall back on bilateral and regional deals within months - a route they already pursue in parallel. Developing members would lose the enforceable floor and the few preferences they hold, and dispute settlement would revert to unilateral retaliation in which market power decides. The rearrangement would not favour the Global South, which is the reading's structural point: the constraint is load-bearing even for those it costs.
% FOUNDING_PROBLEM: The post-war trade order was built by and for a small club of industrial economies. Decolonization produced dozens of new members entering with different endowments, infrastructure and industrial capacity, and the trading system had no development chapter. Part IV in 1965, the Enabling Clause in 1979, and the Uruguay Round's transition periods and differential treatment were built to keep those states inside a rules-based system and to recognize unequal starting conditions.
% FOUNDING_PROBLEM_CORROBORATION: The existence of the problem is attested outside the beneficiary set by economic historians and by UNCTAD: the post-colonial income and industrial-capacity gap was measured and persisted. Its status is contested outside that set as well: World Bank and WTO secretariat data show convergence for a handful of export-oriented economies, which developed-country governments cite, while development economists cite LDC stagnation and preference erosion. The least-developed and African groups attest the problem is live, but their attestation comes from parties to the arrangement, not from independent observers.
narrative_ontology:disappearance_verdict(wto_treaty_framework__developmental_reading, world_rearranges).
narrative_ontology:founding_problem_status(wto_treaty_framework__developmental_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(wto_treaty_framework__developmental_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(wto_treaty_framework__developmental_reading, 'none', 1).
narrative_ontology:epsilon_provenance(wto_treaty_framework__developmental_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(wto_treaty_framework__developmental_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(wto_treaty_framework__developmental_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(wto_treaty_framework__developmental_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58): the developmental reading's own complaint is that enforceable obligations bind while development provisions do not, and that the asymmetry widened over the interval - Uruguay Round implementation, stronger intellectual property terms in regional agreements, the collapse of the development round, and the Appellate Body crisis. Suppression (0.62): exit is formally available but prohibitively costly, since departing loses the most-favoured-nation baseline and the few enforceable preferences, and bilateral and regional pressure operates alongside the forum. Theater (0.55): the differential-treatment apparatus expanded over the interval while measurable delivery - technology transfer to least-developed members, export diversification, operationalized development provisions - did not. Accessibility collapse (0.45): alternatives (South-South arrangements, regional agreements, UNCTAD, unilateral liberalization or protection) remain genuine, though shaped by the same asymmetries. Resistance (0.55): developing-country coalitions, compulsory-licensing practice and civil-society pressure contest the arrangement, but they contest it from inside. The temporal series run on one shared grid {0, 6, 12, 18, 24, 30} so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the developed-country seat this is a coordination success with flexible exceptions: rules are reciprocated, the development language is hortatory by design, and the dispute system resolves conflicts. From the developing-country seat the same structure is a schedule of second-class accommodation: obligations bind, accommodation is best endeavour, and the value of a legal right tracks the capacity to retaliate. From the least-developed and smallholder seats the structure is closer to fully target-side - preferences and paper protection on one side, costs that cannot be litigated on the other. The engine computes these per-seat divergences from the structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   Developed-country members and multinational IP holders are declared beneficiaries: they collect market access, subsidy space and intellectual-property rents without bearing the adjustment costs, and their exits are mobile (plurilateral and regional routes, jurisdictional flexibility), placing them near the beneficiary end. Developing-country members are declared victims: they carry bound tariffs, services commitments and intellectual property obligations with constrained exits, placing them high on the target side but not at the extreme, since they also receive most-favoured-nation access and preferences (recorded as their secondary role). Least-developed members and smallholder farmers are victims with trapped exits and powerless positions - nearest full-target. Generic pharmaceutical producers are victims with organized power and constrained exits who have nonetheless realized the compulsory-licensing space, so their position is mixed. The secretariat carries no beneficiary or victim declaration: it administers the arrangement and depends on it, so its directionality falls to the engine's institutional fallback. Civil-society organizations are excluded rather than targeted: they neither collect nor pay directly, and their objections are kept out of the decision structure.
 *
 * MANDATROPHY ANALYSIS:
 *   Read only the development language and the arrangement looks like pure coordination: a permanent accommodation adjusting obligations to capacity. Read only the enforcement record and it looks like pure extraction: a market-access regime whose development chapter is cover for asymmetric obligations. Tangled rope holds both because one structure performs genuine coordination (bound tariffs, non-discrimination, dispute settlement) and asymmetric extraction (best-endeavour development provisions, intellectual-property rents, retaliation asymmetry), and persists only with active enforcement. The R5 interview records the founding problem as contested: were it dead while the machinery persisted, the mismatch consumer would flag capture or zombie maintenance - which is exactly what the market-access reading asserts and what this reading denies. No mandatrophy is declared resolved here, and base_properties.mandatrophy_resolved is left unauthored.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where do the developmental and market-access readings of the WTO framework actually diverge: in the bindingness of differential treatment, in its permanence, or in the treaty''s primary purpose?',
    'Legal analysis of operative language across the differential-treatment provisions (shall versus should, best endeavour, transition periods, graduation clauses), together with the dispute-settlement record on their invocation and the negotiating history of Part IV and the Enabling Clause.',
    'If the divergence is only about transition timing, the two readings instantiate near-identical constraints and the extraction authored here is too high for this reading. If it is about the treaty''s purpose and the bindingness of development obligations, the readings are epsilon-distinct constraints. Under the market-access reading the beneficiary and victim structure inverts: preferences become distortions whose costs fall on developed-country consumers and competitive exporters, locating the extraction in the accommodation rather than in the obligations.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-structure omega: this file is the developmental reading of kernel wto_treaty_framework; the sibling is market_access_reading, and the disagreement is located in the bindingness and permanence of differential treatment.').

omega_variable(
    technology_transfer_operativity,
    'Are the technology-transfer obligations (Article 66.2 for least-developed members, Articles 7-8, and the Doha mandate) operative commitments or hortatory declarations?',
    'Review of least-developed members'' technology-transfer submissions and the Council for TRIPS monitoring reports, plus a search for any dispute-settlement complaint ever brought under Article 66.2.',
    'If hortatory, rights holders are effectively unconstrained and the technology-transfer pillar of this reading is aspirational, raising extraction. If operative, intellectual property rights are genuinely bounded and the beneficiary structure is closer to the reading''s own account.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(technology_transfer_operativity, empirical, 'Whether technology transfer is a real counterpart to intellectual property protection.').

omega_variable(
    sd_incidence_within_developing_members,
    'Within developing countries, who captures the benefits of differential treatment and trade preferences: producers, consumers, or state-connected exporters and elites?',
    'Distributional analysis of preference utilization, tariff-water use and quota rents across product categories and countries.',
    'If benefits concentrate in export elites, recording developing-country members as beneficiaries even secondarily overstates how widely the accommodation diffuses, and the victim set should be understood to include excluded domestic groups.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sd_incidence_within_developing_members, empirical, 'Incidence of the accommodation within developing members.').

omega_variable(
    policy_space_location_outside_the_wto,
    'Is the policy space the developmental reading seeks actually determined by the WTO, given tighter constraints in regional trade agreements, bilateral investment treaties, IMF conditionality and credit-rating discipline?',
    'Cross-agreement comparison in a sample of developing countries, identifying which regime binds each specific instrument (local content, compulsory licensing, capital controls, tariffs).',
    'If binding constraints sit mostly outside the WTO, the extraction is partly displaced and this reading over-attributes causation to the treaty. If the WTO anchors and legitimizes the others, the extraction is correctly located here.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(policy_space_location_outside_the_wto, empirical, 'Whether the WTO is the operative locus of the policy-space constraint.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(wto_treaty_framework__developmental_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(wto__tr_t0, wto_treaty_framework__developmental_reading, theater_ratio, 0, 0.35).
narrative_ontology:measurement(wto__tr_t6, wto_treaty_framework__developmental_reading, theater_ratio, 6, 0.38).
narrative_ontology:measurement(wto__tr_t12, wto_treaty_framework__developmental_reading, theater_ratio, 12, 0.44).
narrative_ontology:measurement(wto__tr_t18, wto_treaty_framework__developmental_reading, theater_ratio, 18, 0.49).
narrative_ontology:measurement(wto__tr_t24, wto_treaty_framework__developmental_reading, theater_ratio, 24, 0.53).
narrative_ontology:measurement(wto__tr_t30, wto_treaty_framework__developmental_reading, theater_ratio, 30, 0.55).

% Extraction over time
narrative_ontology:measurement(wto__be_t0, wto_treaty_framework__developmental_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(wto__be_t6, wto_treaty_framework__developmental_reading, base_extractiveness, 6, 0.45).
narrative_ontology:measurement(wto__be_t12, wto_treaty_framework__developmental_reading, base_extractiveness, 12, 0.49).
narrative_ontology:measurement(wto__be_t18, wto_treaty_framework__developmental_reading, base_extractiveness, 18, 0.53).
narrative_ontology:measurement(wto__be_t24, wto_treaty_framework__developmental_reading, base_extractiveness, 24, 0.56).
narrative_ontology:measurement(wto__be_t30, wto_treaty_framework__developmental_reading, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(wto__su_t0, wto_treaty_framework__developmental_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(wto__su_t6, wto_treaty_framework__developmental_reading, suppression_requirement, 6, 0.48).
narrative_ontology:measurement(wto__su_t12, wto_treaty_framework__developmental_reading, suppression_requirement, 12, 0.53).
narrative_ontology:measurement(wto__su_t18, wto_treaty_framework__developmental_reading, suppression_requirement, 18, 0.58).
narrative_ontology:measurement(wto__su_t24, wto_treaty_framework__developmental_reading, suppression_requirement, 24, 0.61).
narrative_ontology:measurement(wto__su_t30, wto_treaty_framework__developmental_reading, suppression_requirement, 30, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(wto_treaty_framework__developmental_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(wto_treaty_framework__developmental_reading, wto_treaty_framework__market_access_reading).

% DUAL FORMULATION NOTE:
% The WTO treaty framework decomposes into readings, not separate mechanisms: the developmental and market-access readings share one text and one kernel but instantiate distinct constraints with distinct epsilon, beneficiary and victim structures. This file is the developmental reading; the market-access reading is the sibling constraint, and the disagreement is located in the bindingness and permanence of differential treatment rather than in the surrounding trade rules.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
