% ============================================================================
% CONSTRAINT STORY: nafta_jurisdictional_boundary__embedded_liberalism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-20
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_nafta_jurisdictional_boundary__embedded_liberalism_reading, []).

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
 *   constraint_id: nafta_jurisdictional_boundary__embedded_liberalism_reading
 *   human_readable: NAFTA Jurisdictional Boundary: Market Access Discipline and Domestic Policy Space (Embedded-Liberalism Reading)
 *   domain: international_trade_law/political_economy
 *
 * SUMMARY:
 *   The North American Free Trade Agreement draws a jurisdictional boundary
 *   between market-access discipline and domestic regulatory authority, and
 *   the boundary is contested: it is not a single rule but an allocation of
 *   final say among tribunals, panels, governments, and agencies. This
 *   constraint is the embedded-liberalism reading of that kernel. On this
 *   reading the agreement is a framework for market access that disciplines
 *   discrimination and arbitrary treatment while presuming that
 *   non-discriminatory environmental, labor, health, and land-use measures
 *   pursue legitimate objectives and survive challenge. The reading does not
 *   deny adjudication; it locates authority in a tribunal-mediated boundary
 *   that carries a presumption in favor of domestic measures. Parallel labor
 *   and environmental accords handle the same subject matter through
 *   consultation rather than remedy. The extraction this reading authors is
 *   moderate: the largest transfers are litigation costs borne by the public
 *   and the regulatory chill that precedes any claim, while the coordination
 *   gain is real market-access predictability and a shared non-discrimination
 *   standard across three regulatory regimes.
 *
 * KEY AGENTS:
 *   - foreign_investor_claimants: Primary beneficiary (powerful/mobile) â hold exclusive standing and capture the protection and settlement gains
 *   - nafta_party_governments: Agenda setters and secondary beneficiaries (institutional/arbitrage) â write, interpret, amend, and defend
 *   - tribunal_panels_and_arbitrators: Agenda setters (institutional/analytical) â constitute the operative boundary through accumulated interpretation
 *   - export_oriented_firms: Beneficiaries (powerful/mobile) â gain from market access rather than investment protection
 *   - arbitration_and_trade_law_practice: Beneficiary (moderate/mobile) â captures a share of the litigation-cost transfer regardless of outcome
 *   - domestic_regulatory_agencies: Primary targets (organized/constrained) â bear defense costs and chill without forum access
 *   - subnational_governments: Targets (organized/trapped) â bound without negotiation, no exit
 *   - affected_local_communities: Targets and excluded (powerless/trapped) â bear environmental consequences with no standing
 *   - labor_unions_and_environmental_organizations: Excluded (organized/constrained) â voice without remedy through the side processes
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(nafta_jurisdictional_boundary__embedded_liberalism_reading, 0.42).
domain_priors:suppression_score(nafta_jurisdictional_boundary__embedded_liberalism_reading, 0.35).
domain_priors:theater_ratio(nafta_jurisdictional_boundary__embedded_liberalism_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__embedded_liberalism_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__embedded_liberalism_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__embedded_liberalism_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__embedded_liberalism_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(nafta_jurisdictional_boundary__embedded_liberalism_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(nafta_jurisdictional_boundary__embedded_liberalism_reading, tangled_rope).
narrative_ontology:human_readable(nafta_jurisdictional_boundary__embedded_liberalism_reading, "NAFTA Jurisdictional Boundary: Market Access Discipline and Domestic Policy Space (Embedded-Liberalism Reading)").
narrative_ontology:topic_domain(nafta_jurisdictional_boundary__embedded_liberalism_reading, "international_trade_law/political_economy").

domain_priors:requires_active_enforcement(nafta_jurisdictional_boundary__embedded_liberalism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(nafta_jurisdictional_boundary__embedded_liberalism_reading, 'c01ca96e-cef0-490b-b4f0-3381a7c232ba').
narrative_ontology:cs_kernel_codification('c01ca96e-cef0-490b-b4f0-3381a7c232ba', fixed_text).
narrative_ontology:cs_authority_grounding('c01ca96e-cef0-490b-b4f0-3381a7c232ba', practice).
narrative_ontology:cs_interpretation_layer_present('c01ca96e-cef0-490b-b4f0-3381a7c232ba').
narrative_ontology:cs_reading_relation('c01ca96e-cef0-490b-b4f0-3381a7c232ba', nafta_jurisdictional_boundary__capital_supremacy_reading, influences).
narrative_ontology:cs_reading_relation('c01ca96e-cef0-490b-b4f0-3381a7c232ba', nafta_jurisdictional_boundary__sovereignty_primacy_reading, coexists_with).
narrative_ontology:cs_axiom('c01ca96e-cef0-490b-b4f0-3381a7c232ba', foundational, nondiscriminatory_regulation_presumed_compatible).
narrative_ontology:cs_axiom_status(nondiscriminatory_regulation_presumed_compatible, holdable).
narrative_ontology:cs_axiom_grounding('c01ca96e-cef0-490b-b4f0-3381a7c232ba', nondiscriminatory_regulation_presumed_compatible, conventional).
narrative_ontology:cs_axiom('c01ca96e-cef0-490b-b4f0-3381a7c232ba', secondary, policy_space_sustains_liberalization).
narrative_ontology:cs_axiom_status(policy_space_sustains_liberalization, holdable).
narrative_ontology:cs_axiom_grounding('c01ca96e-cef0-490b-b4f0-3381a7c232ba', policy_space_sustains_liberalization, instrumental).
narrative_ontology:cs_reference_frame('c01ca96e-cef0-490b-b4f0-3381a7c232ba', market_access_with_policy_space_balance).
narrative_ontology:cs_drift_state('c01ca96e-cef0-490b-b4f0-3381a7c232ba', post_usmca_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('c01ca96e-cef0-490b-b4f0-3381a7c232ba', '').
narrative_ontology:cs_kernel_id(nafta_jurisdictional_boundary__embedded_liberalism_reading, nafta_jurisdictional_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(nafta_jurisdictional_boundary__embedded_liberalism_reading, foreign_investor_claimants).
narrative_ontology:constraint_beneficiary(nafta_jurisdictional_boundary__embedded_liberalism_reading, export_oriented_firms).
narrative_ontology:constraint_beneficiary(nafta_jurisdictional_boundary__embedded_liberalism_reading, nafta_party_governments).
narrative_ontology:constraint_beneficiary(nafta_jurisdictional_boundary__embedded_liberalism_reading, arbitration_and_trade_law_practice).
narrative_ontology:constraint_victim(nafta_jurisdictional_boundary__embedded_liberalism_reading, domestic_regulatory_agencies).
narrative_ontology:constraint_victim(nafta_jurisdictional_boundary__embedded_liberalism_reading, subnational_governments).
narrative_ontology:constraint_victim(nafta_jurisdictional_boundary__embedded_liberalism_reading, affected_local_communities).
narrative_ontology:constraint_vindicates(nafta_jurisdictional_boundary__embedded_liberalism_reading, non_discrimination_principle).
narrative_ontology:constraint_vindicates(nafta_jurisdictional_boundary__embedded_liberalism_reading, police_powers_presumption).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Negotiated the text, staff the panels, and retain the power to issue binding interpretations, to amend, and to withdraw. Their firms gain market access while their treasuries pay to defend the measures their agencies adopt, so they are simultaneously rule-setters, defendants, and enforcers.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__embedded_liberalism_reading, nafta_party_governments, agenda_setter,
    institutional, generational, arbitrage, continental).
narrative_ontology:stakeholder_secondary_role(nafta_jurisdictional_boundary__embedded_liberalism_reading, nafta_party_governments, beneficiary).

% Adjudicate disputes and interpret the boundary between investment protection and domestic regulatory authority case by case. They decide what counts as a legitimate objective, and their accumulated rulings, more than the text, constitute the operative boundary. They hold no enforcement power of their own and depend on the parties' acceptance of their decisions.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__embedded_liberalism_reading, tribunal_panels_and_arbitrators, agenda_setter,
    institutional, generational, analytical, global).

% Hold the only standing to bring investment claims. They decide whether to file, can recover damages or negotiate settlements, and can relocate capital, which gives them leverage before any claim is filed. Market access and protection flow to them; they do not administer the agreement.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__embedded_liberalism_reading, foreign_investor_claimants, beneficiary,
    powerful, biographical, mobile, global).

% Depend on predictable tariff treatment and rules of origin and use the inter-state dispute machinery to contest partner-country measures. They gain from the market-access half of the bargain rather than the investment-protection half, and their exit is real: they can shift production among the three territories.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__embedded_liberalism_reading, export_oriented_firms, beneficiary,
    powerful, biographical, mobile, continental).

% Set environmental, health, and labor standards and must defend them when challenged, absorbing legal costs and political risk. They cannot choose the forum, cannot bring claims in their own name, and their standards can be delayed or diluted by the prospect of a claim. They administer regulation but do not set the boundary that governs them.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__embedded_liberalism_reading, domestic_regulatory_agencies, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(nafta_jurisdictional_boundary__embedded_liberalism_reading, domestic_regulatory_agencies, agenda_setter).

% Did not negotiate the text but are bound by it. Their zoning, land-use, and resource decisions can be challenged, and their budgets bear the cost of defense. They have no seat at the table where the boundary is set and no way to leave the arrangement.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__embedded_liberalism_reading, subnational_governments, payer,
    organized, generational, trapped, regional).

% Have no standing before the investment tribunals. They can file submissions through the side processes, which produce consultations and reports but no enforceable remedy. They bear the consequences of weakened standards and can influence only through politics, publicity, and litigation in other forums.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__embedded_liberalism_reading, labor_unions_and_environmental_organizations, excluded,
    organized, biographical, constrained, national).

% Live with the land, water, and livelihood consequences of resource and infrastructure projects whose permits can be challenged. They can neither claim nor defend in the tribunals, and their objections enter the record, if at all, through organizations that do not represent them directly.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__embedded_liberalism_reading, affected_local_communities, payer,
    powerless, generational, trapped, local).
narrative_ontology:stakeholder_secondary_role(nafta_jurisdictional_boundary__embedded_liberalism_reading, affected_local_communities, excluded).

% Retained by both claimant investors and defending states, billing regardless of outcome. The absence of loser-pays cost rules expands billable work, so the practice captures a share of every claim no matter who prevails.
narrative_ontology:constraint_stakeholder(nafta_jurisdictional_boundary__embedded_liberalism_reading, arbitration_and_trade_law_practice, beneficiary,
    moderate, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(nafta_jurisdictional_boundary__embedded_liberalism_reading, foreign_investor_claimants).
narrative_ontology:fixing_cost_class(nafta_jurisdictional_boundary__embedded_liberalism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a single predictable framework for cross-border market access and investment protection, reconciling three states' regulatory regimes through non-discrimination rules and a shared dispute forum, while leaving each state free to choose its own level of environmental, labor, and health protection.
% TRANSFER_FUNCTION: Moves market-access certainty to exporters and investors, adjudicative authority over regulatory measures from domestic agencies to treaty tribunals and panels, and litigation costs from claimant firms to public treasuries and to the legal practice retained by both sides.
% ABSENT_VOICES: Workers in exporting sectors, indigenous and resource communities, and the regulators of future standards would object that the boundary is drawn without them. They are absent because standing before investment tribunals is limited to investors and states; the side accords admit their submissions but deliver consultations and reports rather than remedies, so their objection reaches the record only as petition, never as claim.
% DISAPPEARANCE_RATIONALE: If the agreement and its tribunal system vanished overnight, tariff schedules and rules of origin would have to be rebuilt, the arbitration practice would lose its forum, defending agencies would regain unchallengeable discretion, and the investment patterns organized around the three-country market would be reconfigured. The labor and environmental side processes would also vanish, removing even the consultation channel.
% FOUNDING_PROBLEM: Post-war policy faced a double problem: discriminatory protectionism fragmented markets, and unilateral liberalization threatened to undercut the domestic welfare and regulatory objectives that made open markets politically sustainable. The agreement was built to hold both: discipline barriers to market access while preserving each state's authority to pursue legitimate non-economic objectives non-discriminatorily.
% FOUNDING_PROBLEM_CORROBORATION: The party governments attest the problem is still live, citing continuing barriers and the need for enforceable investment protection. Labor federations, environmental organizations, and subnational governments attest that the balance has shifted and the problem now runs the other way: independent case records and academic analyses of claims against environmental review, waste permits, and land-use decisions, plus the non-binding character of the side accords, corroborate the shifted-balance account from outside the beneficiary set. No party disputes that both halves existed in the original design.
narrative_ontology:disappearance_verdict(nafta_jurisdictional_boundary__embedded_liberalism_reading, world_rearranges).
narrative_ontology:founding_problem_status(nafta_jurisdictional_boundary__embedded_liberalism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(nafta_jurisdictional_boundary__embedded_liberalism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(nafta_jurisdictional_boundary__embedded_liberalism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(nafta_jurisdictional_boundary__embedded_liberalism_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(nafta_jurisdictional_boundary__embedded_liberalism_reading_tests).
:- end_tests(nafta_jurisdictional_boundary__embedded_liberalism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored descriptively and independently of the claimed type. Extractiveness is moderate (0.42 at the end of the interval) because the largest transfers are the public cost of defending measures and the pre-emptive adjustment of standards rather than direct payments to a single capturer; the legitimate-objectives presumption does defeat some claims, which bounds epsilon well below what a reading treating domestic standards as subordinate to treaty discipline would author for the same referent. Suppression is low-to-moderate (0.35): participation is voluntary for firms and states, coercion is legal rather than physical, but exit is expensive for subnational units and impossible for communities, and the side accords route dissent into consultation. Theater is moderate (0.30): boundary language is invoked in every defense and honored unevenly, and the side accords perform participation without supplying a remedy. Alternatives are only partially collapsed (0.45): withdrawal, renegotiation, and domestic litigation remain available, which is why the constraint is not a closed trap. Resistance is substantial (0.55) from labor, environmental, sovereignty, and subnational actors, which is why the arrangement requires active administration. The three series are authored on one shared grid (years 0, 6, 12, 18, 24, 30 from entry into force) so that no metric's end-state value is substituted at an earlier time point.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute differently from the same structure. From the claimant-investor seat the agreement provides a protective service and a unilateral forum. From the agency seat the identical provisions are a contingent liability attaching to ordinary rulemaking, in a forum the agency cannot enter as a claimant. From the tribunal seat the boundary is an interpretive monopoly exercised case by case. From the local-community seat every forum is closed while the costs arrive regardless of outcome. From the party governments' seat the arrangement is a managed equilibrium they can adjust when pressure accumulates. The divergence is structural, not attitudinal: it follows from standing, cost allocation, and exit options, which is why the engine should compute different per-seat results from the same declared data.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary and victim declarations plus exit options drive the derived d. Claimant investors and export firms are declared beneficiaries with mobile exit, so their d sits near the beneficiary end; party governments are agenda setters and beneficiaries with arbitrage exit, so their d is also low, though less so because they pay defense costs. Regulatory agencies and subnational governments are declared victims with constrained or absent exit, so their d sits near the target end; local communities, powerless and without exit, are the most target-like. Labor and environmental organizations are structurally excluded rather than dosed: they bear costs but are not in the conversation, and no derived d represents that position adequately, which is why the absent-voices answer carries it. No directionality override is declared: the power-atom-keyed override mechanism cannot distinguish an agency from a union at the same power level, so an override would correct one seat by mis-correcting another, and the structural derivation already produces the correct ordering.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification must not collapse a hybrid into either pure form. The coordination function is real and attested by all three governments: a shared non-discrimination standard, a common forum, and reciprocal market access that no single state could have produced alone. The extraction is equally real and rides on the same structure: standing is unilateral, defense costs fall on the public, the side accords admit voice without remedy, and subnational units are bound without consent. Calling it pure coordination would mislabel the cost transfer as the price of a public good; calling it pure extraction would mislabel a reciprocal arrangement that participants voluntarily maintain and that preserves substantial regulatory authority as a one-sided trap. The founding-problem status is contested for exactly this reason: the origin problem is agreed, but whether the balance still holds or has inverted is what the parties dispute. Fixing the residual extraction is formally possible through renegotiation but costly relative to the moderate benefit, which is why the arrangement persists in hybrid form.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading (embedded_liberalism_reading) of the contested kernel nafta_jurisdictional_boundary. On what structural element do the readings disagree, and what would the sibling readings change?',
    'Locate the disagreement on the finality of interpretation. capital_supremacy_reading assigns finality to treaty discipline over domestic standards, which raises epsilon over the same referent because the police-powers presumption is read as inoperative and harmonization is treated as mandatory. sovereignty_primacy_reading assigns finality to the state, which lowers epsilon for the tribunal-mediated portion because the treaty is read as subordinate coordination. This reading assigns finality to a tribunal-mediated boundary carrying a presumption for legitimate objectives. Outcome data on legitimate-objective defenses would discriminate among them.',
    'If the legitimate-objectives boundary proves inoperative in practice, this reading''s epsilon is too low and the constraint computes toward the capital-supremacy reading; if states prove able to ignore adverse interpretations, epsilon is too high and it computes toward sovereignty primacy.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Records that this constraint is one reading of a kernel and locates the structural disagreement among readings.').

omega_variable(
    legitimate_objectives_boundary_operativity,
    'Is the legitimate-objectives boundary an operative jurisdictional limit that actually defeats claims, or a deferential surface that tribunals interpret narrowly in practice?',
    'Case-level analysis of measures defended as non-discriminatory environmental, labor, or health regulation: dismissal rates, damages awarded, and settlement pressure compared with the merits.',
    'If the boundary rarely defeats claims, extraction through litigation costs and regulatory chill is higher than the authored metrics, and the constraint drifts toward the capital-supremacy reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(legitimate_objectives_boundary_operativity, empirical, 'Whether the declared boundary functions as a limit or as a surface.').

omega_variable(
    cost_allocation_asymmetry,
    'Does each party bearing its own costs convert the process into a net transfer from public treasuries to claimant firms and the arbitration practice, independent of the merits?',
    'Aggregate cost data from concluded claims: tribunal and legal costs against awards and settlements recovered, compared with the public benefit of the measures defended.',
    'Where costs exceed recoveries, a process the state ultimately wins is still net extractive, which is the mechanism by which the boundary is under-enforced before any ruling.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cost_allocation_asymmetry, empirical, 'Whether cost rules make even successful defenses expensive.').

omega_variable(
    side_accord_effectiveness,
    'Do the labor and environmental accords function as genuine complementary coordination, or as a compensatory surface for the absence of standing?',
    'Track petitions filed, ministerial consultations, arbitration panels, and any monetary enforcement assessment in the labor and environmental processes.',
    'If the side process yields no enforceable remedy, the coordination function claimed for workers and environmentalists is largely performative and the excluded-voice cost is higher than the metrics suggest.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(side_accord_effectiveness, empirical, 'Whether the side accords deliver enforceable coordination or only consultation.').

omega_variable(
    chill_attribution_baseline,
    'When a regulator delays or weakens a standard after a claim, is that chill attributable to the agreement, or to ordinary political cost accounting that would exist under any trade regime?',
    'Case studies and interviews with regulators who altered measures, compared with jurisdictions not bound by investor-state arbitration.',
    'If the counterfactual baseline already contains high regulatory caution, the marginal extraction is lower than authored; if the prospect of arbitration itself changed the decision, it is higher.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(chill_attribution_baseline, preference, 'The counterfactual baseline against which regulatory chill is attributed.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(nafta_jurisdictional_boundary__embedded_liberalism_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(naft_tr_t0, nafta_jurisdictional_boundary__embedded_liberalism_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(naft_tr_t6, nafta_jurisdictional_boundary__embedded_liberalism_reading, theater_ratio, 6, 0.17).
narrative_ontology:measurement(naft_tr_t12, nafta_jurisdictional_boundary__embedded_liberalism_reading, theater_ratio, 12, 0.22).
narrative_ontology:measurement(naft_tr_t18, nafta_jurisdictional_boundary__embedded_liberalism_reading, theater_ratio, 18, 0.26).
narrative_ontology:measurement(naft_tr_t24, nafta_jurisdictional_boundary__embedded_liberalism_reading, theater_ratio, 24, 0.28).
narrative_ontology:measurement(naft_tr_t30, nafta_jurisdictional_boundary__embedded_liberalism_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(naft_be_t0, nafta_jurisdictional_boundary__embedded_liberalism_reading, base_extractiveness, 0, 0.26).
narrative_ontology:measurement(naft_be_t6, nafta_jurisdictional_boundary__embedded_liberalism_reading, base_extractiveness, 6, 0.31).
narrative_ontology:measurement(naft_be_t12, nafta_jurisdictional_boundary__embedded_liberalism_reading, base_extractiveness, 12, 0.35).
narrative_ontology:measurement(naft_be_t18, nafta_jurisdictional_boundary__embedded_liberalism_reading, base_extractiveness, 18, 0.38).
narrative_ontology:measurement(naft_be_t24, nafta_jurisdictional_boundary__embedded_liberalism_reading, base_extractiveness, 24, 0.4).
narrative_ontology:measurement(naft_be_t30, nafta_jurisdictional_boundary__embedded_liberalism_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(naft_su_t0, nafta_jurisdictional_boundary__embedded_liberalism_reading, suppression_requirement, 0, 0.18).
narrative_ontology:measurement(naft_su_t6, nafta_jurisdictional_boundary__embedded_liberalism_reading, suppression_requirement, 6, 0.24).
narrative_ontology:measurement(naft_su_t12, nafta_jurisdictional_boundary__embedded_liberalism_reading, suppression_requirement, 12, 0.29).
narrative_ontology:measurement(naft_su_t18, nafta_jurisdictional_boundary__embedded_liberalism_reading, suppression_requirement, 18, 0.33).
narrative_ontology:measurement(naft_su_t24, nafta_jurisdictional_boundary__embedded_liberalism_reading, suppression_requirement, 24, 0.36).
narrative_ontology:measurement(naft_su_t30, nafta_jurisdictional_boundary__embedded_liberalism_reading, suppression_requirement, 30, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(nafta_jurisdictional_boundary__embedded_liberalism_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(nafta_jurisdictional_boundary__embedded_liberalism_reading, nafta_jurisdictional_boundary__capital_supremacy_reading).
narrative_ontology:affects_constraint(nafta_jurisdictional_boundary__embedded_liberalism_reading, nafta_jurisdictional_boundary__sovereignty_primacy_reading).

% DUAL FORMULATION NOTE:
% The three stories are one constraint family decomposing the kernel nafta_jurisdictional_boundary into readings. They share a referent (the boundary as it operates) but not an epsilon: each reading assesses that referent by its own lights under the epsilon-invariance principle, so they are separate constraints rather than one constraint carrying a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
