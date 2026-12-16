% ============================================================================
% CONSTRAINT STORY: dual_class_legitimacy__founder_stewardship
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dual_class_legitimacy__founder_stewardship, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: dual_class_legitimacy__founder_stewardship
 *   human_readable: Dual-Class Founder Control Charter (Stewardship Legitimacy Reading)
 *   domain: corporate_governance/securities_law/organizational_economics
 *
 * SUMMARY:
 *   A founder-led company sells Class A stock to the public while retaining a
 *   high-vote Class B block that guarantees control of the board and of any
 *   charter amendment. This story instantiates the stewardship reading:
 *   unequal voting rights are legitimate because they let a fiduciary
 *   controller execute a mission whose payoff horizon exceeds the market's
 *   evaluation cycle, and because Class A holders share in the mission's
 *   success. The constraint is authored as a hybrid rather than as pure
 *   coordination or pure capture: the mission-insulation function is real,
 *   and so is the governance asymmetry it carries. Metrics are authored
 *   independently of the claimed type, so the engine can measure where the
 *   stewardship justification and the observed operation diverge.
 *
 * KEY AGENTS:
 *   - founder_controllers: agenda setter and primary beneficiary (powerful/identity_locked)
 *   - class_a_public_holders: primary target, capital providers without proportional voice (moderate/constrained)
 *   - mission_aligned_investors: beneficiary by endorsement of the mission horizon (organized/mobile)
 *   - proxy_advisory_firms: analytical observer shaping the legitimacy contest (organized/analytical)
 *   - securities_regulators_and_exchanges: institutional agenda setters through listing and disclosure rules (institutional/analytical)
 *   - hostile_acquirers_and_activists: structurally excluded from the market for control (powerful/trapped)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dual_class_legitimacy__founder_stewardship, 0.42).
domain_priors:suppression_score(dual_class_legitimacy__founder_stewardship, 0.3).
domain_priors:theater_ratio(dual_class_legitimacy__founder_stewardship, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dual_class_legitimacy__founder_stewardship, extractiveness, 0.42).
narrative_ontology:constraint_metric(dual_class_legitimacy__founder_stewardship, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(dual_class_legitimacy__founder_stewardship, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dual_class_legitimacy__founder_stewardship, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(dual_class_legitimacy__founder_stewardship, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dual_class_legitimacy__founder_stewardship, tangled_rope).
narrative_ontology:human_readable(dual_class_legitimacy__founder_stewardship, "Dual-Class Founder Control Charter (Stewardship Legitimacy Reading)").
narrative_ontology:topic_domain(dual_class_legitimacy__founder_stewardship, "corporate_governance/securities_law/organizational_economics").

domain_priors:requires_active_enforcement(dual_class_legitimacy__founder_stewardship).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dual_class_legitimacy__founder_stewardship, '94d0fb5a-31d0-4f10-9e1d-23a531fded8d').
narrative_ontology:cs_kernel_codification('94d0fb5a-31d0-4f10-9e1d-23a531fded8d', formalized).
narrative_ontology:cs_authority_grounding('94d0fb5a-31d0-4f10-9e1d-23a531fded8d', practice).
narrative_ontology:cs_interpretation_layer_present('94d0fb5a-31d0-4f10-9e1d-23a531fded8d').
narrative_ontology:cs_reading_relation('94d0fb5a-31d0-4f10-9e1d-23a531fded8d', dual_class_legitimacy__minority_extraction, coexists_with).
narrative_ontology:cs_reading_relation('94d0fb5a-31d0-4f10-9e1d-23a531fded8d', dual_class_legitimacy__disclosure_consent, influences).
narrative_ontology:cs_axiom('94d0fb5a-31d0-4f10-9e1d-23a531fded8d', foundational, stewardship_control_serves_the_whole_shareholder_body).
narrative_ontology:cs_axiom_status(stewardship_control_serves_the_whole_shareholder_body, holdable).
narrative_ontology:cs_axiom_grounding('94d0fb5a-31d0-4f10-9e1d-23a531fded8d', stewardship_control_serves_the_whole_shareholder_body, instrumental).
narrative_ontology:cs_axiom('94d0fb5a-31d0-4f10-9e1d-23a531fded8d', foundational, controller_power_is_bounded_by_fiduciary_duty).
narrative_ontology:cs_axiom_status(controller_power_is_bounded_by_fiduciary_duty, holdable).
narrative_ontology:cs_axiom_grounding('94d0fb5a-31d0-4f10-9e1d-23a531fded8d', controller_power_is_bounded_by_fiduciary_duty, deontological).
narrative_ontology:cs_created_at('94d0fb5a-31d0-4f10-9e1d-23a531fded8d', '').
narrative_ontology:cs_kernel_id(dual_class_legitimacy__founder_stewardship, dual_class_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dual_class_legitimacy__founder_stewardship, founder_controllers).
narrative_ontology:constraint_beneficiary(dual_class_legitimacy__founder_stewardship, mission_aligned_investors).
narrative_ontology:constraint_victim(dual_class_legitimacy__founder_stewardship, class_a_public_holders).
narrative_ontology:constraint_vindicates(dual_class_legitimacy__founder_stewardship, founder_fiduciary_stewardship_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold high-vote shares that carry board control and cannot be outvoted on charter matters. They set strategy, choose successors, and defend the structure as the condition for pursuing a mission whose payoff horizon is longer than a quarterly reporting cycle. Their identity is fused with the enterprise: leaving would mean abandoning the mission, and the control block cannot be sold without converting to low-vote stock.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__founder_stewardship, founder_controllers, agenda_setter,
    powerful, generational, identity_locked, global).

% Supply most of the equity capital while holding one vote per share. They can sell in the market, but they cannot amend the charter, replace the board against the controller's will, or vote on most of the matters the controller decides. They carry the governance discount in the share price and the risk that the controller's judgment is wrong, while receiving cash-flow participation in whatever the mission produces.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__founder_stewardship, class_a_public_holders, payer,
    moderate, biographical, constrained, global).

% Buy and hold because they endorse the mission and believe the long-horizon payoff justifies the governance arrangement. They can sell at any time and typically hold diversified positions, but they back the controller in proxy fights and treat the unequal voting structure as an asset rather than a cost.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__founder_stewardship, mission_aligned_investors, beneficiary,
    organized, generational, mobile, global).

% Publish vote recommendations and governance scores that treat unequal voting rights as a discount factor. They neither collect from the structure nor bear its costs directly, but their recommendations shape how institutional holders vote on director elections and shareholder proposals, and their opposition marks the legitimacy contest over sunsets and controller succession.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__founder_stewardship, proxy_advisory_firms, observer,
    organized, generational, analytical, global).

% Set the conditions under which dual-class stock can be listed and sold: disclosure requirements, index-eligibility rules, and the legal permissibility of unequal voting rights. They can alter the arrangement through listing standards or rulemaking, and they receive testimony from every other seat.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__founder_stewardship, securities_regulators_and_exchanges, agenda_setter,
    institutional, generational, analytical, national).

% Would contest control, force a sale, or replace the board if the votes were available. The high-vote block makes them unable to prevail no matter how much capital they assemble, so their activity is confined to arguing for sunset provisions or charter changes they cannot pass.
narrative_ontology:constraint_stakeholder(dual_class_legitimacy__founder_stewardship, hostile_acquirers_and_activists, excluded,
    powerful, biographical, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dual_class_legitimacy__founder_stewardship, founder_controllers).
narrative_ontology:fixing_cost_class(dual_class_legitimacy__founder_stewardship, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Aligns decision rights with the holders and managers whose payoff horizon is long, so capital can be committed to projects that take years to mature without being repriced or contested every quarter. It also gives one decision-maker authority to settle internal disputes and to make credible long-term commitments to employees, partners, and customers.
% TRANSFER_FUNCTION: Moves voting control from the public shareholders who supply most of the equity to a founder group holding a minority of the cash-flow rights. Class A holders transfer governance authority while retaining residual cash-flow claims and residual risk; the controller receives decision rights and the entrenchment value those rights carry.
% ABSENT_VOICES: Dissident Class A holders who want a say in strategy or succession, hostile acquirers who would bid for the company, and future shareholders who buy without ever voting on whether the structure should continue. They are absent because charter amendment requires controller consent: they sit outside the room where the terms are set, represented only indirectly by proxy advisors and index-governance campaigns.
% DISAPPEARANCE_RATIONALE: If the structure vanished overnight, the controller's control would evaporate and the company would join the ordinary market for corporate control: boards would become contestable, takeover and activist campaigns would become possible, and the long-horizon projects that depend on insulation from quarterly pressure would be repriced or abandoned. The arrangement is what maintains the mission horizon, so its disappearance would reorganize both the firm's strategy and the market for its shares.
% FOUNDING_PROBLEM: How can a founder raise public capital to scale a mission while keeping control of the mission's direction, given that dispersed shareholders and the takeover market evaluate the firm on horizons shorter than the mission's payoff?
% FOUNDING_PROBLEM_CORROBORATION: The founder group attests the problem is live, citing continued quarterly pressure and takeover threats. Outside the benefiting parties, empirical corporate-governance research and institutional investors attest the opposite: studies of dual-class firms report mixed and often discounted valuations, several firms with the structure show worse capital allocation after the founder departs, and index providers have excluded non-sunset dual-class issuers. Regulators hear both accounts at SEC roundtables; no neutral party confirms that the mission payoff requires perpetual control rather than a time-based sunset.
narrative_ontology:disappearance_verdict(dual_class_legitimacy__founder_stewardship, world_rearranges).
narrative_ontology:founding_problem_status(dual_class_legitimacy__founder_stewardship, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dual_class_legitimacy__founder_stewardship, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dual_class_legitimacy__founder_stewardship, 'none', 1).
narrative_ontology:epsilon_provenance(dual_class_legitimacy__founder_stewardship, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dual_class_legitimacy__founder_stewardship_tests).
:- end_tests(dual_class_legitimacy__founder_stewardship_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42) because the arrangement genuinely coordinates commitment to long-horizon projects while transferring voting control away from the majority of the capital. Suppression is comparatively low (0.30) since Class A holders can sell their shares at any time; what they cannot do is repeal the charter, which is why accessibility_collapse is 0.38 rather than near zero. Theater is 0.30: the mission-protection rationale is real at the outset but increasingly serves to defend entrenchment as the firm matures and the founding mission is largely realized. Resistance (0.45) reflects sustained institutional-holder campaigns for sunsets. The measurement series run on one shared time grid, showing extraction and performative justification both drifting upward across the interval as control entrenches.
 *
 * PERSPECTIVAL GAP:
 *   From the controller's seat the structure is coordination it built and maintains, and the Class A holders are voluntary participants who bought with the charter on file. From the Class A seat the same structure is a fixed charter term they cannot renegotiate, priced into their shares but not consented to continuously. From the excluded acquirer's seat it is a barrier with no market substitute. The engine computes these divergences from power, exit options, and role; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The founder group collects control and entrenchment value while bearing little of the governance discount, placing it near the beneficiary end. Mission-aligned investors also sit near the beneficiary end because they hold the same Class A claims as other public holders but endorse the mission that the control block protects, and they retain a mobile exit. Class A public holders sit near the target end: they supply the capital, carry the discount and the controller-risk, and are constrained in governance even though they can sell in the market. Proxy advisors and regulators are analytical seats with no structural d. Acquirers are excluded rather than governed, so their exclusion is the enforcement object itself.
 *
 * MANDATROPHY ANALYSIS:
 *   The stewardship mandate may outlive its function: mission protection is most defensible while the founding project is unproven, and the justification weakens once the mission is realized or the founder departs while the control block remains. Classifying this as a hybrid rather than as pure coordination keeps that possibility open: if the mission-insulation function is causal, the extraction measured is largely the price of the coordination; if it is not, the same structure is entrenchment wearing a mission narrative. The omega variables record both readings of the evidence rather than resolving them here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the dual_class_legitimacy kernel: is the legitimacy of unequal voting rights located in stewardship of a mission, in informed consent at sale, or in proportionality to capital?',
    'Compare the sibling readings'' constraints (dual_class_legitimacy__minority_extraction, dual_class_legitimacy__disclosure_consent) on their authored extractiveness and beneficiary/victim sets. The structural disagreement is located in the status of Class A holders: indirect beneficiaries under this reading, consenting parties under disclosure_consent, net payers under minority_extraction.',
    'Adopting a sibling reading reclassifies Class A holders from indirect beneficiaries to victims, raising effective extraction for that seat and shifting the constraint toward extraction-dominant classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the legitimacy of dual-class control is located across the three readings of the kernel.').

omega_variable(
    mission_protection_causality,
    'Does concentrated control actually protect long-horizon mission execution, or does it mainly insulate the controller from accountability while the mission proceeds for other reasons?',
    'Compare project horizon and research spending in dual-class and single-class founder-led firms matched on mission type, and examine what happens to strategy at the founder''s departure (a reverse natural experiment).',
    'If control is not causal for mission execution, the coordination function collapses to entrenchment and the constraint reclassifies toward extraction-dominant.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(mission_protection_causality, empirical, 'Whether dual-class control causally protects mission horizons or merely entrenches the controller.').

omega_variable(
    class_a_beneficiary_status,
    'Do Class A holders benefit indirectly from mission success enough to offset the governance discount they bear?',
    'Measure total shareholder return and governance discount across dual-class firms against mission-completion outcomes, decomposing the discount into control premium and agency cost.',
    'If indirect benefit exceeds the discount, Class A holders sit nearer the beneficiary end and effective extraction falls; if not, they sit nearer the full-target end.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(class_a_beneficiary_status, empirical, 'Whether indirect mission benefit offsets the governance discount for Class A holders.').

omega_variable(
    sunset_necessity,
    'Is perpetual control necessary for the stewardship claim, or does a time-based sunset preserve the mission horizon while restoring proportionality?',
    'Evaluate firms with mandatory sunsets: whether mission continuity survives the transition to ordinary voting.',
    'If sunsets preserve the coordination function, the perpetual form is surplus extraction and the constraint''s suppression and extractiveness should be read higher.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sunset_necessity, conceptual, 'Whether stewardship legitimacy requires perpetual control or is compatible with sunset provisions.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dual_class_legitimacy__founder_stewardship, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dual_tr_t0, dual_class_legitimacy__founder_stewardship, theater_ratio, 0, 0.15).
narrative_ontology:measurement(dual_tr_t6, dual_class_legitimacy__founder_stewardship, theater_ratio, 6, 0.18).
narrative_ontology:measurement(dual_tr_t12, dual_class_legitimacy__founder_stewardship, theater_ratio, 12, 0.2).
narrative_ontology:measurement(dual_tr_t18, dual_class_legitimacy__founder_stewardship, theater_ratio, 18, 0.24).
narrative_ontology:measurement(dual_tr_t24, dual_class_legitimacy__founder_stewardship, theater_ratio, 24, 0.27).
narrative_ontology:measurement(dual_tr_t30, dual_class_legitimacy__founder_stewardship, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(dual_be_t0, dual_class_legitimacy__founder_stewardship, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(dual_be_t6, dual_class_legitimacy__founder_stewardship, base_extractiveness, 6, 0.33).
narrative_ontology:measurement(dual_be_t12, dual_class_legitimacy__founder_stewardship, base_extractiveness, 12, 0.36).
narrative_ontology:measurement(dual_be_t18, dual_class_legitimacy__founder_stewardship, base_extractiveness, 18, 0.39).
narrative_ontology:measurement(dual_be_t24, dual_class_legitimacy__founder_stewardship, base_extractiveness, 24, 0.41).
narrative_ontology:measurement(dual_be_t30, dual_class_legitimacy__founder_stewardship, base_extractiveness, 30, 0.42).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(dual_class_legitimacy__founder_stewardship, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dual_class_legitimacy__founder_stewardship, resource_allocation).
narrative_ontology:affects_constraint(dual_class_legitimacy__founder_stewardship, dual_class_legitimacy__minority_extraction).
narrative_ontology:affects_constraint(dual_class_legitimacy__founder_stewardship, dual_class_legitimacy__disclosure_consent).

% DUAL FORMULATION NOTE:
% The dual_class_legitimacy kernel decomposes into three readings of one charter structure: founder_stewardship (control as mission coordination), disclosure_consent (legitimacy through informed consent under securities disclosure), and minority_extraction (governance proportional to capital and risk). Each reading shares the kernel referent but authors its own extractiveness and beneficiary/victim structure, since the readings disagree about who bears the costs of unequal voting rights.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
