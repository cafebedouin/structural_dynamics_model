% ============================================================================
% CONSTRAINT STORY: ai_governance_legitimacy__market_libertarian_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_governance_legitimacy__market_libertarian_reading, []).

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
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: ai_governance_legitimacy__market_libertarian_reading
 *   human_readable: Market-Libertarian Legitimation Order for AI Governance
 *   domain: theological_ethics/technology_governance/political_theology
 *
 * SUMMARY:
 *   This story is the market-libertarian reading of the
 *   ai_governance_legitimacy kernel: legitimacy derives from voluntary
 *   exchange and secure property, innovation flourishes without collective
 *   mandates, and dignity is protected by exit rather than oversight. The
 *   reading accepts the encyclical's subsidiarity but rejects its solidarity
 *   demands as coercion. It is authored as a clean reading of its own: the
 *   claimed type is mountain (property rights treated as pre-political),
 *   while the metrics describe a property order that coordinates exchange
 *   genuinely and concentrates its gains. The claim and the metrics are
 *   independent authored facts; where they diverge, the divergence is the
 *   measurement.
 *
 * KEY AGENTS:
 *   - ai_entrepreneurs: beneficiary (moderate/mobile) â title, contract, and jurisdictional choice as the conditions of building
 *   - venture_investors: beneficiary (powerful/arbitrage) â capital allocation across regimes, returns sensitive to mandate burden
 *   - high_autonomy_individuals: beneficiary (moderate/mobile) â dignity carried by the ability to leave
 *   - platform_and_compute_incumbents: beneficiary capturing the surplus (institutional/arbitrage) â access positions convert into rents
 *   - monopsony_exposed_workers: primary cost bearer (powerless/constrained) â concentrated buyers set the terms
 *   - market_powerless_consumers: cost bearer (powerless/constrained) â standard terms, thin practical exit
 *   - coordination_strained_communities: cost bearer (organized/constrained) â externalities without exit or contract standing
 *   - contract_and_arbitration_institutions: administrator (institutional/constrained) â enforce title and forum rules they cannot exit
 *   - magisterial_teaching_authority: excluded voice (institutional/constrained) â solidarity claims denied standing as governance terms
 *   - ai_safety_and_public_interest_advocates: excluded voice (organized/constrained) â third-party harms without authority to set terms
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_governance_legitimacy__market_libertarian_reading, 0.3).
domain_priors:suppression_score(ai_governance_legitimacy__market_libertarian_reading, 0.35).
domain_priors:theater_ratio(ai_governance_legitimacy__market_libertarian_reading, 0.12).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_governance_legitimacy__market_libertarian_reading, extractiveness, 0.3).
narrative_ontology:constraint_metric(ai_governance_legitimacy__market_libertarian_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(ai_governance_legitimacy__market_libertarian_reading, theater_ratio, 0.12).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_governance_legitimacy__market_libertarian_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(ai_governance_legitimacy__market_libertarian_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_governance_legitimacy__market_libertarian_reading, mountain).
narrative_ontology:human_readable(ai_governance_legitimacy__market_libertarian_reading, "Market-Libertarian Legitimation Order for AI Governance").
narrative_ontology:topic_domain(ai_governance_legitimacy__market_libertarian_reading, "theological_ethics/technology_governance/political_theology").

domain_priors:requires_active_enforcement(ai_governance_legitimacy__market_libertarian_reading).
domain_priors:emerges_naturally(ai_governance_legitimacy__market_libertarian_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_governance_legitimacy__market_libertarian_reading, '0737193b-9927-4a2e-ac04-901c4c8964b9').
narrative_ontology:cs_kernel_codification('0737193b-9927-4a2e-ac04-901c4c8964b9', formalized).
narrative_ontology:cs_authority_grounding('0737193b-9927-4a2e-ac04-901c4c8964b9', practice).
narrative_ontology:cs_interpretation_layer_present('0737193b-9927-4a2e-ac04-901c4c8964b9').
narrative_ontology:cs_reading_relation('0737193b-9927-4a2e-ac04-901c4c8964b9', ai_governance_legitimacy__magisterial_subsidiarity_reading, coexists_with).
narrative_ontology:cs_reading_relation('0737193b-9927-4a2e-ac04-901c4c8964b9', ai_governance_legitimacy__technocratic_optimization_reading, coexists_with).
narrative_ontology:cs_reading_relation('0737193b-9927-4a2e-ac04-901c4c8964b9', ai_governance_legitimacy__democratic_pluralist_reading, influences).
narrative_ontology:cs_axiom('0737193b-9927-4a2e-ac04-901c4c8964b9', foundational, voluntary_exchange_grounds_legitimacy).
narrative_ontology:cs_axiom_status(voluntary_exchange_grounds_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('0737193b-9927-4a2e-ac04-901c4c8964b9', voluntary_exchange_grounds_legitimacy, deontological).
narrative_ontology:cs_axiom('0737193b-9927-4a2e-ac04-901c4c8964b9', secondary, exit_options_protect_dignity).
narrative_ontology:cs_axiom_status(exit_options_protect_dignity, holdable).
narrative_ontology:cs_axiom_grounding('0737193b-9927-4a2e-ac04-901c4c8964b9', exit_options_protect_dignity, instrumental).
narrative_ontology:cs_reference_frame('0737193b-9927-4a2e-ac04-901c4c8964b9', pre_political_property_and_voluntary_exchange).
narrative_ontology:cs_drift_state('0737193b-9927-4a2e-ac04-901c4c8964b9', contemporary_regulatory_expansion, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('0737193b-9927-4a2e-ac04-901c4c8964b9', '').
narrative_ontology:cs_kernel_id(ai_governance_legitimacy__market_libertarian_reading, ai_governance_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__market_libertarian_reading, ai_entrepreneurs).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__market_libertarian_reading, venture_investors).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__market_libertarian_reading, high_autonomy_individuals).
narrative_ontology:constraint_beneficiary(ai_governance_legitimacy__market_libertarian_reading, platform_and_compute_incumbents).
narrative_ontology:constraint_victim(ai_governance_legitimacy__market_libertarian_reading, monopsony_exposed_workers).
narrative_ontology:constraint_victim(ai_governance_legitimacy__market_libertarian_reading, market_powerless_consumers).
narrative_ontology:constraint_victim(ai_governance_legitimacy__market_libertarian_reading, coordination_strained_communities).
narrative_ontology:constraint_vindicates(ai_governance_legitimacy__market_libertarian_reading, subsidiarity_principle).
narrative_ontology:constraint_vindicates(ai_governance_legitimacy__market_libertarian_reading, market_price_discovery).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Found and build AI systems and depend on secure title to models, weights, and data, on enforceable contracts with customers and suppliers, and on the ability to move to jurisdictions with lighter mandates. They experience governance obligations as fixed costs that fall hardest on small firms, and market access as the main route to reaching users.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__market_libertarian_reading, ai_entrepreneurs, beneficiary,
    moderate, biographical, mobile, global).

% Supply capital for equity and expect returns that depend on light regulatory burden and on eventual sale or listing. They allocate across jurisdictions and sectors and price regulatory regimes as one input among several, so they can decline to fund any particular place or project.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__market_libertarian_reading, venture_investors, beneficiary,
    powerful, biographical, arbitrage, global).

% Choose among platforms, employers, providers, and jurisdictions, and rely on the ability to leave as their main protection against being governed by someone else's conception of the good. Their protection depends on enough competing options existing for departure to mean anything.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__market_libertarian_reading, high_autonomy_individuals, beneficiary,
    moderate, biographical, mobile, global).

% Hold contractual, computational, and intellectual-property positions from which others must obtain access. They set standard terms, choose arbitration venues, and retain the surplus that flows through their infrastructure; their position is the one every other seat has to transact with.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__market_libertarian_reading, platform_and_compute_incumbents, beneficiary,
    institutional, generational, arbitrage, global).

% Sell labor, annotation, and content work to a small number of buyers who set rates and terms. They cannot readily relocate or refuse, bear the income and health costs of the work, and have little sight of or voice in the terms that govern it.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__market_libertarian_reading, monopsony_exposed_workers, payer,
    powerless, biographical, constrained, global).

% Use AI-enabled services under terms they did not negotiate, exchange data for access, and have few alternatives when the services they need come from a handful of providers. Leaving is formally open but practically thin.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__market_libertarian_reading, market_powerless_consumers, payer,
    powerless, biographical, constrained, global).

% Bear the effects of automated decisions, labor displacement, and infrastructure concentration without being party to the contracts that produce them. They can organize and object, but they cannot leave the region or the data environment, and their claims reach decision-makers only through the political process.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__market_libertarian_reading, coordination_strained_communities, payer,
    organized, generational, constrained, regional).

% Define and enforce title, contract, liability, and forum selection. They administer the rules under which the other seats transact, cannot leave the legal order they apply, and decide which claims count when parties dispute terms they did not individually negotiate.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__market_libertarian_reading, contract_and_arbitration_institutions, agenda_setter,
    institutional, generational, constrained, national).

% Speaks to AI governance with a rival account of legitimacy grounded in the common good, solidarity, and the universal destination of goods. It is present in public discourse, but solidarity obligations are treated here as moral suasion only, so it holds no standing within the arrangement's authority structure.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__market_libertarian_reading, magisterial_teaching_authority, excluded,
    institutional, civilizational, constrained, global).

% Argue that harms from AI deployment fall on third parties who never transacted, and that reputational and contractual mechanisms cannot price them. They have voice in public debate and some regulatory venues but no authority within the property-and-contract order to set terms.
narrative_ontology:constraint_stakeholder(ai_governance_legitimacy__market_libertarian_reading, ai_safety_and_public_interest_advocates, excluded,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_governance_legitimacy__market_libertarian_reading, platform_and_compute_incumbents).
narrative_ontology:fixing_cost_class(ai_governance_legitimacy__market_libertarian_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Lets dispersed parties who disagree about the good still invest in, build, and deploy AI: title secures resources, contract aligns plans, arbitration settles disputes, and exit lets people avoid terms they reject without having to capture a central authority.
% TRANSFER_FUNCTION: Moves surplus and decision authority from those with less market power (workers facing concentrated buyers, consumers under standard terms, communities bearing unpriced effects) toward title holders and capital providers, and from political bodies toward property holders and contractual counterparties.
% ABSENT_VOICES: Those who bear concentrated harms and cannot exit: monopsony-exposed workers, market-powerless consumers, and coordination-strained communities appear mainly as cost bearers rather than as parties. The magisterial teaching authority and public-interest advocates argue for common-good limits but are excluded from the arrangement's authority structure. Future generations, who bear AI externalities, have no seat at all.
% DISAPPEARANCE_RATIONALE: If title, contract, and arbitration vanished overnight, exchange would stop at once: investment would collapse, ownership of models and data would become indeterminate, and allocation would revert to whoever could hold assets physically or politically. The seats that depend on the order would need some other allocation mechanism within days.
% FOUNDING_PROBLEM: How to govern a transformative technology among people who disagree about the good, without giving any one authority the power to impose its conception, while still protecting individuals from coercion.
% FOUNDING_PROBLEM_CORROBORATION: The beneficiaries attest that the problem is live and that only exchange-based governance respects disagreement. Outside the beneficiary set, labor economists and consumer advocates document monopsony and contracts of adhesion, Catholic social teaching argues that solidarity obligations are conditions of dignity rather than coercion, and the democratic reading argues that exit cannot answer the claims of the governed. No independent party attests that the arrangement currently solves the problem for those without market power.
narrative_ontology:disappearance_verdict(ai_governance_legitimacy__market_libertarian_reading, world_rearranges).
narrative_ontology:founding_problem_status(ai_governance_legitimacy__market_libertarian_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_governance_legitimacy__market_libertarian_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_governance_legitimacy__market_libertarian_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_governance_legitimacy__market_libertarian_reading, 0.3, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_governance_legitimacy__market_libertarian_reading_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(ai_governance_legitimacy__market_libertarian_reading, ExtMetricName, E),
    domain_priors:suppression_score(ai_governance_legitimacy__market_libertarian_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(ai_governance_legitimacy__market_libertarian_reading),
    narrative_ontology:constraint_metric(ai_governance_legitimacy__market_libertarian_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(ai_governance_legitimacy__market_libertarian_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(ai_governance_legitimacy__market_libertarian_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.30: most exchange is mutually beneficial, so the property order is predominantly coordination, but title-based exclusion, monopsony, and unpriced externalities give it a real extractive component that rises over the interval as AI capacity concentrates. Suppression is 0.35: alternatives are not destroyed but are legally foreclosed at the point of access, and the requirement rises as standard terms, arbitration clauses, and intellectual-property enforcement harden. Theater is 0.12: contract enforcement is functional rather than performative, though the rhetoric of pure voluntariness diverges from contracts of adhesion. Accessibility collapse is 0.45 and resistance 0.40: commons, public provision, and expropriation remain live alternatives, and the order meets substantive normative resistance from Catholic social teaching, labor movements, and commons advocates. The drift declared in cs_structure is practice_drift, substantial, unacknowledged: mandate-based AI governance treats itself as legitimate rather than as a departure from exchange-based legitimation. All three metric series share one time grid.
 *
 * PERSPECTIVAL GAP:
 *   From the entrepreneur, investor, and autonomy-seeking seats the order is a background fact that enables action and whose costs are the price of cooperation. From the worker and consumer seats the same order is a set of terms already fixed, with departure formally open and practically unavailable. From the community seat it is an externalizing machine whose decisions are not addressable where they are made. From the excluded teaching authority, the order's claim to neutrality is itself a substantive moral position that has already decided against solidarity. The engine computes these per-seat divergences from the declarations; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the beneficiary end: the order subsidizes their action by securing what they already hold or can move. Cost bearers sit near the target end, and trapped or constrained exit pushes them further toward it: they pay without being able to leave. The contract and arbitration institutions are neither collectors nor payers in the same sense; they administer the rules and cannot exit them, so their position should read near the middle rather than at either pole. The excluded voices are not extracted from by this arrangement so much as denied standing within it.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (coordinating AI development among people who disagree about the good) may be partly dead in its original form: the coordination that open exchange once performed is now increasingly performed by platform infrastructure and compute positions that the founders of the order did not intend to privilege. If the mandate has outlived its function while the rhetoric of voluntariness persists, the arrangement drifts toward inert maintenance; but the receipt surface shows the gains landing with a named seat, which is capture rather than mere inertia. The classification question the metrics answer is whether the property order still coordinates or now mainly collects.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    naturalness_of_property_order,
    'Is the property-and-contract order a pre-political feature of human coordination, or a legally constructed arrangement whose incidence falls on identifiable parties?',
    'Compare property regimes across societies and periods: if exchange and possession appear everywhere but title-based exclusion varies with legal design, the order is constructed in its incidence even if exchange is natural.',
    'If constructed, the mountain claim is a false summit and the arrangement computes as a hybrid of coordination and extraction; if natural, the extractive component is the price of coordination itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(naturalness_of_property_order, conceptual, 'Natural-law versus constructed-order ambiguity behind the mountain claim.').

omega_variable(
    exit_availability_asymmetry,
    'Is exit real for agents without market power, or merely nominal?',
    'Measure switching costs, geographic and occupational mobility, and the number of viable alternatives for workers, consumers, and communities, and compare with the options held by entrepreneurs and investors.',
    'If exit is nominal for the powerless, the reading''s dignity-through-exit claim holds only for the already mobile, and effective extraction on the trapped seats rises toward the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exit_availability_asymmetry, empirical, 'Whether exit protects dignity symmetrically or only for the mobile.').

omega_variable(
    subsidiarity_solidarity_boundary,
    'Can solidarity obligations be carried by non-coercive means (persuasion, voluntary association, gift), or do they require collective mandate?',
    'Compare voluntary and mandated provision of the same goods: mutual aid, cooperatives, and parish institutions against statutory redistribution, measured on coverage of the vulnerable.',
    'If voluntary forms suffice, the reading''s rejection of solidarity as coercion is overstated; if they do not, solidarity demands do impose costs on dissenters that the market reading rightly names.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(subsidiarity_solidarity_boundary, preference, 'Whether solidarity can be non-coercive, which decides if the market reading''s rejection is warranted.').

omega_variable(
    authority_locus_under_determination,
    'Where does legitimate authority over AI governance actually reside: in exchange, in Magisterial interpretation, in democratic deliberation, or in technical expertise?',
    'Observe which decisions the governed accept as legitimate across cases: where parties comply without enforcement, that authority is doing the legitimating work.',
    'This constraint is one reading of the ai_governance_legitimacy kernel; if another reading''s locus secures acceptance better, this reading''s claim is correspondingly weakened.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_locus_under_determination, conceptual, 'The kernel question this reading answers one way; sibling readings locate authority elsewhere.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_governance_legitimacy__market_libertarian_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_g_tr_t0, ai_governance_legitimacy__market_libertarian_reading, theater_ratio, 0, 0.05).
narrative_ontology:measurement(ai_g_tr_t6, ai_governance_legitimacy__market_libertarian_reading, theater_ratio, 6, 0.06).
narrative_ontology:measurement(ai_g_tr_t12, ai_governance_legitimacy__market_libertarian_reading, theater_ratio, 12, 0.08).
narrative_ontology:measurement(ai_g_tr_t18, ai_governance_legitimacy__market_libertarian_reading, theater_ratio, 18, 0.09).
narrative_ontology:measurement(ai_g_tr_t24, ai_governance_legitimacy__market_libertarian_reading, theater_ratio, 24, 0.11).
narrative_ontology:measurement(ai_g_tr_t30, ai_governance_legitimacy__market_libertarian_reading, theater_ratio, 30, 0.12).

% Extraction over time
narrative_ontology:measurement(ai_g_be_t0, ai_governance_legitimacy__market_libertarian_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(ai_g_be_t6, ai_governance_legitimacy__market_libertarian_reading, base_extractiveness, 6, 0.14).
narrative_ontology:measurement(ai_g_be_t12, ai_governance_legitimacy__market_libertarian_reading, base_extractiveness, 12, 0.18).
narrative_ontology:measurement(ai_g_be_t18, ai_governance_legitimacy__market_libertarian_reading, base_extractiveness, 18, 0.22).
narrative_ontology:measurement(ai_g_be_t24, ai_governance_legitimacy__market_libertarian_reading, base_extractiveness, 24, 0.26).
narrative_ontology:measurement(ai_g_be_t30, ai_governance_legitimacy__market_libertarian_reading, base_extractiveness, 30, 0.3).

% Suppression requirement over time
narrative_ontology:measurement(ai_g_su_t0, ai_governance_legitimacy__market_libertarian_reading, suppression_requirement, 0, 0.18).
narrative_ontology:measurement(ai_g_su_t6, ai_governance_legitimacy__market_libertarian_reading, suppression_requirement, 6, 0.22).
narrative_ontology:measurement(ai_g_su_t12, ai_governance_legitimacy__market_libertarian_reading, suppression_requirement, 12, 0.26).
narrative_ontology:measurement(ai_g_su_t18, ai_governance_legitimacy__market_libertarian_reading, suppression_requirement, 18, 0.29).
narrative_ontology:measurement(ai_g_su_t24, ai_governance_legitimacy__market_libertarian_reading, suppression_requirement, 24, 0.32).
narrative_ontology:measurement(ai_g_su_t30, ai_governance_legitimacy__market_libertarian_reading, suppression_requirement, 30, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_governance_legitimacy__market_libertarian_reading, resource_allocation).
narrative_ontology:affects_constraint(ai_governance_legitimacy__market_libertarian_reading, ai_governance_legitimacy__magisterial_subsidiarity_reading).
narrative_ontology:affects_constraint(ai_governance_legitimacy__market_libertarian_reading, ai_governance_legitimacy__technocratic_optimization_reading).
narrative_ontology:affects_constraint(ai_governance_legitimacy__market_libertarian_reading, ai_governance_legitimacy__democratic_pluralist_reading).

% DUAL FORMULATION NOTE:
% Decomposition of the ai_governance_legitimacy kernel into its declared readings; this file is the market-libertarian reading. Sibling readings differ on the locus of legitimate authority, so each carries its own extractiveness, beneficiary structure, and type rather than sharing one.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
