% ============================================================================
% CONSTRAINT STORY: gdpr_article_3_scope__market_access_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gdpr_article_3_scope__market_access_reading, []).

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
 *   constraint_id: gdpr_article_3_scope__market_access_reading
 *   human_readable: GDPR Article 3 Scope as Conditional Market Access (Brussels Effect Standard-Setting)
 *   domain: technology governance / international law / privacy regulation
 *
 * SUMMARY:
 *   This constraint is the market-access reading of the gdpr_article_3_scope
 *   kernel. Article 3 extends the GDPR to processors established outside the
 *   Union, and the contested question is what that extension is. On this
 *   reading it is not a jurisdictional assertion: the Union conditions access
 *   to its market on data-protection adequacy, and firms everywhere adopt
 *   GDPR-compatible practice because they want to keep selling into that
 *   market. Extraterritorial reach is then the visible surface of the
 *   Brussels Effect, EU standard-setting diffused through commercial practice
 *   rather than through assertions of adjudicative power. The reading is
 *   generated as one clean constraint and does not average over its siblings,
 *   the effects_jurisdiction and territorial_sovereignty readings, which
 *   appear here only as reading relations and as omega content. Structurally
 *   the arrangement is a tangled rope rather than a rope or a snare: it
 *   performs genuine coordination (one interoperable privacy standard across
 *   a global market) while concentrating compliance cost on third-country
 *   firms and smaller enterprises, and it is held in place by active
 *   enforcement, including adequacy decisions, transfer suspensions and
 *   fines.
 *
 * KEY AGENTS:
 *   - eu_data_protection_authorities: Agenda setter and primary beneficiary (institutional/arbitrage) â administer adequacy, transfer mechanisms and enforcement; gain standard-setting influence.
 *   - global_platform_operators: Beneficiary and payer (powerful/constrained) â absorb compliance cost but gain scale advantage.
 *   - third_country_midmarket_firms: Payer (moderate/constrained) â carry full obligations with less capacity to shape them.
 *   - third_country_smes_and_startups: Payer (powerless/trapped) â least capacity, most concentrated cost.
 *   - non_eu_data_subjects: Payer (powerless/trapped) â regulated as transfer objects without receiving enforceable rights.
 *   - eu_residents_data_subjects: Beneficiary (powerless/constrained) â receive protection, supply legitimacy.
 *   - compliance_services_and_privacy_tech_industry: Beneficiary (organized/mobile) â collect compliance spend downstream of EU power.
 *   - third_country_governments: Excluded (institutional/constrained) â contest the lever without setting the agenda.
 *   - global_privacy_ngos_and_scholars: Analytical observer (analytical/analytical) â litigate and document the gap between the accounts.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gdpr_article_3_scope__market_access_reading, 0.55).
domain_priors:suppression_score(gdpr_article_3_scope__market_access_reading, 0.45).
domain_priors:theater_ratio(gdpr_article_3_scope__market_access_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gdpr_article_3_scope__market_access_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(gdpr_article_3_scope__market_access_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(gdpr_article_3_scope__market_access_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gdpr_article_3_scope__market_access_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(gdpr_article_3_scope__market_access_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gdpr_article_3_scope__market_access_reading, tangled_rope).
narrative_ontology:human_readable(gdpr_article_3_scope__market_access_reading, "GDPR Article 3 Scope as Conditional Market Access (Brussels Effect Standard-Setting)").
narrative_ontology:topic_domain(gdpr_article_3_scope__market_access_reading, "technology governance / international law / privacy regulation").

domain_priors:requires_active_enforcement(gdpr_article_3_scope__market_access_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gdpr_article_3_scope__market_access_reading, '4ae9c3ad-d17e-4d94-9b3a-cb6727896165').
narrative_ontology:cs_kernel_codification('4ae9c3ad-d17e-4d94-9b3a-cb6727896165', fixed_text).
narrative_ontology:cs_authority_grounding('4ae9c3ad-d17e-4d94-9b3a-cb6727896165', practice).
narrative_ontology:cs_interpretation_layer_present('4ae9c3ad-d17e-4d94-9b3a-cb6727896165').
narrative_ontology:cs_reading_relation('4ae9c3ad-d17e-4d94-9b3a-cb6727896165', gdpr_article_3_scope__effects_jurisdiction_reading, coexists_with).
narrative_ontology:cs_reading_relation('4ae9c3ad-d17e-4d94-9b3a-cb6727896165', gdpr_article_3_scope__territorial_sovereignty_reading, influences).
narrative_ontology:cs_axiom('4ae9c3ad-d17e-4d94-9b3a-cb6727896165', foundational, market_access_conditioning_is_territorial_authority).
narrative_ontology:cs_axiom_status(market_access_conditioning_is_territorial_authority, holdable).
narrative_ontology:cs_axiom_grounding('4ae9c3ad-d17e-4d94-9b3a-cb6727896165', market_access_conditioning_is_territorial_authority, conventional).
narrative_ontology:cs_axiom('4ae9c3ad-d17e-4d94-9b3a-cb6727896165', foundational, voluntary_market_compliance_diffuses_standards).
narrative_ontology:cs_axiom_status(voluntary_market_compliance_diffuses_standards, holdable).
narrative_ontology:cs_axiom_grounding('4ae9c3ad-d17e-4d94-9b3a-cb6727896165', voluntary_market_compliance_diffuses_standards, empirically_contingent).
narrative_ontology:cs_reference_frame('4ae9c3ad-d17e-4d94-9b3a-cb6727896165', market_access_conditionality).
narrative_ontology:cs_drift_state('4ae9c3ad-d17e-4d94-9b3a-cb6727896165', post_schrems_ii_surveillance_contestation, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('4ae9c3ad-d17e-4d94-9b3a-cb6727896165', '').
narrative_ontology:cs_kernel_id(gdpr_article_3_scope__market_access_reading, gdpr_article_3_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gdpr_article_3_scope__market_access_reading, eu_residents_data_subjects).
narrative_ontology:constraint_beneficiary(gdpr_article_3_scope__market_access_reading, eu_data_protection_authorities).
narrative_ontology:constraint_beneficiary(gdpr_article_3_scope__market_access_reading, compliance_services_and_privacy_tech_industry).
narrative_ontology:constraint_beneficiary(gdpr_article_3_scope__market_access_reading, global_platform_operators).
narrative_ontology:constraint_victim(gdpr_article_3_scope__market_access_reading, third_country_midmarket_firms).
narrative_ontology:constraint_victim(gdpr_article_3_scope__market_access_reading, third_country_smes_and_startups).
narrative_ontology:constraint_victim(gdpr_article_3_scope__market_access_reading, non_eu_data_subjects).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(gdpr_article_3_scope__market_access_reading, global_platform_operators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the adequacy power, the transfer mechanisms and the enforcement of the GDPR, and interpret what Article 3 covers. On this reading their leverage is not a claim of adjudicative jurisdiction but the ability to condition access to a market of hundreds of millions: a third country or a firm that wants in must accept the standard's substance. They can substitute instruments (adequacy decisions, standard contractual clauses, binding corporate rules), which is their arbitrage. What flows to them is regulatory influence and the deference of foreign firms; what flows from them is certification of who may participate.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__market_access_reading, eu_data_protection_authorities, agenda_setter,
    institutional, generational, arbitrage, continental).

% Receive the protection the arrangement is justified by: access, erasure and redress against any processor handling their data, wherever it sits. They do not run the regime and cannot waive it collectively; their exit from the data economy is constrained in practice, and consent interfaces are the main place they meet it. What flows to them is protection; what flows from them is the legitimacy the regime claims.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__market_access_reading, eu_residents_data_subjects, beneficiary,
    powerless, biographical, constrained, continental).

% Handle EU users' data at scale and must either adopt GDPR-compatible practice everywhere or segment their systems, which is expensive. They pay substantial compliance costs (privacy engineering, legal analysis, data mapping, transfer mechanisms), yet the fixed-cost structure advantages them over smaller rivals, and they participate in shaping the standard through the interpretive process. They cannot exit the EU market, so their exit is constrained: what flows to them is market position, what flows from them is compliance spend.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__market_access_reading, global_platform_operators, beneficiary,
    powerful, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(gdpr_article_3_scope__market_access_reading, global_platform_operators, payer).

% Law firms, consultancies, privacy-tech vendors and certification bodies sell the means of compliance. The standard creates their demand: every firm seeking market access needs assessments, records, transfer instruments and tooling. They are mobile in that they can follow the standard into any jurisdiction that adopts it, and their rents are downstream of the EU's standard-setting power rather than their source. What flows to them is the compliance spend; what flows from them is the professional infrastructure that makes the standard operational.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__market_access_reading, compliance_services_and_privacy_tech_industry, beneficiary,
    organized, biographical, mobile, global).

% Firms headquartered outside the Union with meaningful EU revenue must implement the standard, execute transfer mechanisms and absorb audit exposure to keep market access. They carry the same obligations as the platforms with less capacity to shape them. Their exit is constrained: leaving the EU market is possible but costly enough that almost no one does it. What flows from them is compliance cost and the export of their data-governance practice to the EU standard; what flows to them is continued market access.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__market_access_reading, third_country_midmarket_firms, payer,
    moderate, biographical, constrained, global).

% Small firms outside the Union selling into the EU market face the same obligations with the least capacity to meet them. They rarely litigate, rarely petition for adequacy findings for their home jurisdiction, and typically adopt template instruments. Their exit is effectively trapped: the EU share of revenue is often decisive, the cost of abandoning it exceeds the cost of complying, and compliance is a larger fraction of their margin than of a platform's. What flows from them is compliance cost and, frequently, withdrawn product features; what flows to them is market access they cannot easily replace.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__market_access_reading, third_country_smes_and_startups, payer,
    powerless, biographical, trapped, global).

% People outside the Union whose data moves under the transfer chapter. The standard regulates the conditions of the transfer, not their rights: they are the object of the adequacy analysis rather than its beneficiary, and they have no effective standing in the EU system or in their own. Their exit is trapped, since the data flows are structured by firms and jurisdictions they do not choose. What flows from them is the risk exposure that makes the transfer rules meaningful; what flows to them is the uneven indirect protection of firms applying GDPR practice globally, without enforceable rights.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__market_access_reading, non_eu_data_subjects, payer,
    powerless, biographical, trapped, global).

% Governments outside the Union whose firms must comply and whose legal systems are assessed for adequacy. They enter the conversation as objects of assessment or as negotiating partners when a decision is on the table; they do not set the agenda. They contest the market-access lever as extraterritorial lawmaking, yet many of them also copy the standard domestically. Their exit is constrained: they can litigate or negotiate, but they cannot opt their firms out of the EU market. What flows from them is contestation and often emulation.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__market_access_reading, third_country_governments, excluded,
    institutional, generational, constrained, global).

% Document enforcement gaps, challenge transfer mechanisms in court (the Schrems litigation originated with an Austrian activist), and argue that the market-access reading describes the mechanism while underselling the power asymmetry it carries. They have no power to set the standard but real power to destabilize its legal instruments. What flows to them is information and standing; what flows from them is contestation of both the jurisdictional and the standard-setting accounts.
narrative_ontology:constraint_stakeholder(gdpr_article_3_scope__market_access_reading, global_privacy_ngos_and_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gdpr_article_3_scope__market_access_reading, eu_data_protection_authorities).
narrative_ontology:fixing_cost_class(gdpr_article_3_scope__market_access_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one interoperable data-protection standard for cross-border commerce: a firm handling EU residents' data faces a single rule-set rather than twenty-seven national regimes, and data subjects get a common baseline of rights whether the processor sits in Dublin or San Francisco. Under this reading the transfer rules coordinate on adequacy assessment rather than on asserted jurisdiction.
% TRANSFER_FUNCTION: Moves compliance cost and data-governance obligation from EU residents and regulators onto any firm seeking EU market access, and moves the EU's regulatory standard outward into third-country corporate practice. Money flows from firms to compliance providers and to member-state budgets through fines; status flows to the EU regulatory project as standard-setting influence.
% ABSENT_VOICES: Third-country governments and non-EU data subjects are outside the rule-making conversation: they bear the standard's reach without a vote in it. Third-country SMEs rarely litigate adequacy or petition their own governments for a finding. They would argue that a market-access condition is lawmaking by other means, and that the transfer rules protect EU residents while leaving their own data unprotected.
% DISAPPEARANCE_RATIONALE: If Article 3 and the transfer chapter vanished overnight, the adequacy power, the clause and binding-rules apparatus, the compliance industry and the EU's standard-setting influence would all reorganize: firms would revert to fragmented national rules, data flows would reopen, and the diffusion mechanism this reading identifies would lose its engine. The protection-coordination function would be re-solved by another standard or by none.
% FOUNDING_PROBLEM: Fragmented national data-protection law made cross-border data flows legally uncertain and left EU residents' data unprotected once processed abroad; the pre-GDPR patchwork also imposed divergent implementation costs on firms operating in the single market.
% FOUNDING_PROBLEM_CORROBORATION: The Commission and the EDPB attest the problem is live, citing third-country surveillance exposure. Independent scholars analyzing the Brussels Effect, third-country trade associations and non-EU governments attest that the founding problem for EU residents is substantially addressed at the standard level while the arrangement persists as regulatory influence and compliance rent. No association of non-EU data subjects is in the room to attest either way.
narrative_ontology:disappearance_verdict(gdpr_article_3_scope__market_access_reading, world_rearranges).
narrative_ontology:founding_problem_status(gdpr_article_3_scope__market_access_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gdpr_article_3_scope__market_access_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gdpr_article_3_scope__market_access_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gdpr_article_3_scope__market_access_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gdpr_article_3_scope__market_access_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gdpr_article_3_scope__market_access_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gdpr_article_3_scope__market_access_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.55: compliance cost, transfer-mechanism uncertainty and audit exposure are real and recurring, while the arrangement also delivers a standard firms would otherwise have to negotiate bilaterally with twenty-seven regulators. Suppression is 0.45 rather than higher because the pressure is market-shaped: a firm needing EU revenue faces a condition, not a command, and firms without EU exposure are largely untouched. Theater is 0.45: consent banners, cookie notices and paper compliance are the visible performance layer while substantive data-flow decisions happen elsewhere. Accessibility collapse is 0.60: adequacy, standard clauses, binding rules and localization are real alternatives, but none restores market access without adopting the standard's substance. Resistance is 0.40: third-country governments and trade associations contest the transfer chapter and firms contest specific mechanisms, but almost no one contests the underlying privacy norm. The three temporal series share one grid (0, 2, 4, 6, 8, 10): extractiveness rises as enforcement and transfer conditionality mature, theater rises as compliance formularies proliferate, and suppression peaks mid-interval when the transfer regime was invalidated and then partially stabilizes after a replacement adequacy framework, each series ending at its authored scalar.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural rather than attitudinal. From the EU authority seat the arrangement is a legitimate market rule that protects residents and exports a good standard at low enforcement cost. From the third-country SME seat the same arrangement is an entry tax administered by a regulator the firm cannot vote for or petition. From the platform seat it is a fixed cost that doubles as a moat. From the non-EU data subject seat it is a protective perimeter that regulates their data flows while giving them no rights. The engine computes these per-seat classifications from power, exit and role; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations: EU residents receive protection; the EU data-protection authorities receive standard-setting influence and compliance without the cost of coercive enforcement; the compliance industry receives the compliance spend; large platform operators receive a scale advantage because fixed compliance costs fall proportionally harder on smaller rivals. Victim declarations: third-country mid-market firms and SMEs pay compliance and transfer costs while needing EU market access; non-EU data subjects bear the transfer restrictions on their data without receiving the protections those restrictions are justified by. Beneficiaries sit toward the low-d end (extraction damped, arrangement subsidizes them); victims sit toward the high-d end. The excluded seat, third-country governments, is not a beneficiary or victim declaration and does not enter the derivation; it is recorded because it would object if it had a vote. The receipt of the arrangement's gains is authored to the EU authority seat: standard-setting influence and compliance obtained without coercive enforcement accrue there, while the compliance spend is a downstream transfer to service providers.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested rather than dead on the parties' own accounts, so mandatrophy is not declared. The classification matters because two misreadings are available: reading the arrangement as a rope would take the standard-setting framing at face value and lose the asymmetric payers; reading it as a snare would take the jurisdictional-assertion framing at face value and lose the genuine coordination the standard performs. Tangled rope holds both: the coordination function is real, the extraction is real, and the enforcement machinery exists to keep the two fused. The market-access reading lowers the suppression estimate relative to the territorial-sovereignty reading without eliminating the extraction, which is exactly the shape the tangled-rope type is meant to record.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_mechanism_market_access_or_effects,
    'This story is one reading of the gdpr_article_3_scope kernel: does the Union''s reach over third-country processors operate as a condition on market access or as an assertion of jurisdiction over conduct affecting EU residents?',
    'Trace what actually generates compliance: whether firms with no EU assets and no enforcement exposure still adopt the standard (market access doing the work), or whether behavior tracks DPA orders, fines and CJEU rulings (effects jurisdiction doing the work).',
    'If effects jurisdiction is the binding mechanism, this reading''s lower suppression estimate and its standard-diffusion beneficiary structure would be wrong, and the sibling effects_jurisdiction_reading would carry the correct epsilon and victim set.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_mechanism_market_access_or_effects, conceptual, 'Which mechanism binds third-country processors: market access or effects jurisdiction.').

omega_variable(
    voluntary_compliance_vs_penalty_avoidance,
    'Do firms adopt GDPR-aligned practice as a market strategy, or only where they face enforcement risk?',
    'Compare privacy practice across product lines that are and are not sold into the EU and across firms with different EU revenue exposure; check whether practice persists where enforcement exposure is negligible.',
    'If compliance is penalty-driven rather than market-driven, the arrangement is closer to an enforcement snare than to standard-setting and the compliance-as-market-strategy premise of this reading weakens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(voluntary_compliance_vs_penalty_avoidance, empirical, 'Whether compliance is market-driven or penalty-driven.').

omega_variable(
    brussels_effect_causality,
    'Is global convergence on GDPR-style privacy law caused by the EU market-access lever, or by independent domestic politics in each jurisdiction?',
    'Compare adoption timing, text similarity and firm lobbying records across jurisdictions such as Brazil, California, India and Japan; check whether multinationals pushed for GDPR-compatible rules in their home markets.',
    'If convergence is largely independent, the EU regulatory influence this reading names as the beneficiary is overstated and the diffusion mechanism is closer to coincidence than to leverage.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(brussels_effect_causality, empirical, 'Whether the EU market lever causes global privacy convergence.').

omega_variable(
    compliance_rent_recipients,
    'Who receives the compliance spend: service providers, member-state budgets through fines, or incumbents through scale advantages?',
    'Audit compliance spending flows, fine revenue allocation and market concentration in privacy services.',
    'If a concentrated compliance industry captures the spend, the arrangement has a rent-extraction structure this reading does not name, and the receipt of gains would move away from the EU authority seat.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(compliance_rent_recipients, empirical, 'Where the compliance spend actually lands.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gdpr_article_3_scope__market_access_reading, 0, 10).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gdpr_tr_t0, gdpr_article_3_scope__market_access_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(gdpr_tr_t2, gdpr_article_3_scope__market_access_reading, theater_ratio, 2, 0.26).
narrative_ontology:measurement(gdpr_tr_t4, gdpr_article_3_scope__market_access_reading, theater_ratio, 4, 0.34).
narrative_ontology:measurement(gdpr_tr_t6, gdpr_article_3_scope__market_access_reading, theater_ratio, 6, 0.39).
narrative_ontology:measurement(gdpr_tr_t8, gdpr_article_3_scope__market_access_reading, theater_ratio, 8, 0.43).
narrative_ontology:measurement(gdpr_tr_t10, gdpr_article_3_scope__market_access_reading, theater_ratio, 10, 0.45).

% Extraction over time
narrative_ontology:measurement(gdpr_be_t0, gdpr_article_3_scope__market_access_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(gdpr_be_t2, gdpr_article_3_scope__market_access_reading, base_extractiveness, 2, 0.38).
narrative_ontology:measurement(gdpr_be_t4, gdpr_article_3_scope__market_access_reading, base_extractiveness, 4, 0.46).
narrative_ontology:measurement(gdpr_be_t6, gdpr_article_3_scope__market_access_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(gdpr_be_t8, gdpr_article_3_scope__market_access_reading, base_extractiveness, 8, 0.53).
narrative_ontology:measurement(gdpr_be_t10, gdpr_article_3_scope__market_access_reading, base_extractiveness, 10, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(gdpr_su_t0, gdpr_article_3_scope__market_access_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(gdpr_su_t2, gdpr_article_3_scope__market_access_reading, suppression_requirement, 2, 0.45).
narrative_ontology:measurement(gdpr_su_t4, gdpr_article_3_scope__market_access_reading, suppression_requirement, 4, 0.55).
narrative_ontology:measurement(gdpr_su_t6, gdpr_article_3_scope__market_access_reading, suppression_requirement, 6, 0.5).
narrative_ontology:measurement(gdpr_su_t8, gdpr_article_3_scope__market_access_reading, suppression_requirement, 8, 0.48).
narrative_ontology:measurement(gdpr_su_t10, gdpr_article_3_scope__market_access_reading, suppression_requirement, 10, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gdpr_article_3_scope__market_access_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(gdpr_article_3_scope__market_access_reading, effects_jurisdiction_reading).
narrative_ontology:affects_constraint(gdpr_article_3_scope__market_access_reading, territorial_sovereignty_reading).

% DUAL FORMULATION NOTE:
% The gdpr_article_3_scope kernel decomposes into three linked readings: effects_jurisdiction_reading (reach follows effects on EU residents through a targeting/monitoring test), market_access_reading (this story: reach is a condition on access to the EU market and extraterritoriality is Brussels Effect standard-setting) and territorial_sovereignty_reading (reach bounded by territory; unilateral extension exceeds legitimate authority). The readings share a kernel but differ in epsilon, beneficiary set and suppression profile, so they are linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
