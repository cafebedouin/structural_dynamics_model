% ============================================================================
% CONSTRAINT STORY: ecb_mandate_article_127__climate_incorporation
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ecb_mandate_article_127__climate_incorporation, []).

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
 *   constraint_id: ecb_mandate_article_127__climate_incorporation
 *   human_readable: ECB Climate-Risk Integration Requirement in Asset Purchases and Collateral Frameworks
 *   domain: monetary_policy/constitutional_law/eu_institutional_governance
 *
 * SUMMARY:
 *   The constraint is the treaty-derived requirement that the ECB's
 *   balance-sheet operations integrate climate risk. It is grounded in
 *   Article 11 TFEU's integration clause read with Article 127's mandate, and
 *   it operates through the collateral framework (eligibility, haircuts,
 *   valuation), the asset-purchase programmes (issuer and sector tilts), and
 *   counterparty disclosure obligations. It coordinates a real function: the
 *   euro area has one monetary policy implemented through one harmonized
 *   collateral and liquidity pool, and a common valuation of risk is a
 *   genuine collective-action good. It also distributes costs asymmetrically:
 *   carbon-intensive issuers lose a large price-insensitive buyer and face
 *   wider spreads, the banks holding their debt must substitute collateral or
 *   accept lower valuations, and fossil-dependent localities absorb the
 *   employment and fiscal consequences. The beneficiaries are low-carbon
 *   issuers, who gain eligibility and cheaper funding, and the intermediaries
 *   who supply the climate-risk data, taxonomies and certification on which
 *   the framework depends. Enforcement is active and administrative rather
 *   than statutory prohibition, which is why its suppression is hard to see:
 *   allocation changes quietly while the rhetoric is about risk management
 *   and mandate compliance.
 *
 * KEY AGENTS:
 *   - ecb_governing_council: Agenda setter (institutional/generational) - calibrates haircuts, eligibility and tilts
 *   - eurosystem_national_central_banks: Co-administrators and risk bearers (institutional/generational) - implement purchases, contest the mandate
 *   - fossil_fuel_issuers: Payers (organized/biographical) - lose eligibility and face wider spreads
 *   - carbon_intensive_collateral_holders: Payers (organized/biographical) - substitute collateral or accept haircuts
 *   - low_carbon_issuers: Beneficiaries (moderate/biographical) - gain eligible collateral and cheaper funding
 *   - green_finance_intermediaries: Beneficiaries (organized/biographical) - supply the data and certification the framework depends on
 *   - eu_court_of_justice: Observer (institutional/generational) - sets the boundary of mandate review
 *   - european_parliament: Excluded (institutional/generational) - no binding role over collateral design
 *   - fossil_dependent_regions: Payers (powerless/generational) - bear territorial costs without a seat
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ecb_mandate_article_127__climate_incorporation, 0.55).
domain_priors:suppression_score(ecb_mandate_article_127__climate_incorporation, 0.62).
domain_priors:theater_ratio(ecb_mandate_article_127__climate_incorporation, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ecb_mandate_article_127__climate_incorporation, extractiveness, 0.55).
narrative_ontology:constraint_metric(ecb_mandate_article_127__climate_incorporation, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(ecb_mandate_article_127__climate_incorporation, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ecb_mandate_article_127__climate_incorporation, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(ecb_mandate_article_127__climate_incorporation, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ecb_mandate_article_127__climate_incorporation, tangled_rope).
narrative_ontology:human_readable(ecb_mandate_article_127__climate_incorporation, "ECB Climate-Risk Integration Requirement in Asset Purchases and Collateral Frameworks").
narrative_ontology:topic_domain(ecb_mandate_article_127__climate_incorporation, "monetary_policy/constitutional_law/eu_institutional_governance").

domain_priors:requires_active_enforcement(ecb_mandate_article_127__climate_incorporation).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ecb_mandate_article_127__climate_incorporation, '119f88f8-ef40-43d6-ac6a-23fc8d738f05').
narrative_ontology:cs_kernel_codification('119f88f8-ef40-43d6-ac6a-23fc8d738f05', fixed_text).
narrative_ontology:cs_authority_grounding('119f88f8-ef40-43d6-ac6a-23fc8d738f05', lineage).
narrative_ontology:cs_interpretation_layer_present('119f88f8-ef40-43d6-ac6a-23fc8d738f05').
narrative_ontology:cs_reading_relation('119f88f8-ef40-43d6-ac6a-23fc8d738f05', ecb_mandate_article_127__orthodox_price_stability, influences).
narrative_ontology:cs_reading_relation('119f88f8-ef40-43d6-ac6a-23fc8d738f05', ecb_mandate_article_127__expansive_secondary_objectives, coexists_with).
narrative_ontology:cs_axiom('119f88f8-ef40-43d6-ac6a-23fc8d738f05', foundational, article_11_integration_binds_monetary_policy).
narrative_ontology:cs_axiom_status(article_11_integration_binds_monetary_policy, holdable).
narrative_ontology:cs_axiom_grounding('119f88f8-ef40-43d6-ac6a-23fc8d738f05', article_11_integration_binds_monetary_policy, conventional).
narrative_ontology:cs_axiom('119f88f8-ef40-43d6-ac6a-23fc8d738f05', secondary, climate_risk_materiality_is_price_stability_relevant).
narrative_ontology:cs_axiom_status(climate_risk_materiality_is_price_stability_relevant, holdable).
narrative_ontology:cs_axiom_grounding('119f88f8-ef40-43d6-ac6a-23fc8d738f05', climate_risk_materiality_is_price_stability_relevant, empirically_contingent).
narrative_ontology:cs_axiom('119f88f8-ef40-43d6-ac6a-23fc8d738f05', secondary, market_neutrality_excludes_climate_considerations).
narrative_ontology:cs_axiom_status(market_neutrality_excludes_climate_considerations, overridden).
narrative_ontology:cs_axiom_grounding('119f88f8-ef40-43d6-ac6a-23fc8d738f05', market_neutrality_excludes_climate_considerations, conventional).
narrative_ontology:cs_reference_frame('119f88f8-ef40-43d6-ac6a-23fc8d738f05', integration_principle_baseline).
narrative_ontology:cs_drift_state('119f88f8-ef40-43d6-ac6a-23fc8d738f05', contemporary_eurosystem_practice, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('119f88f8-ef40-43d6-ac6a-23fc8d738f05', '').
narrative_ontology:cs_kernel_id(ecb_mandate_article_127__climate_incorporation, ecb_mandate_article_127).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ecb_mandate_article_127__climate_incorporation, low_carbon_issuers).
narrative_ontology:constraint_beneficiary(ecb_mandate_article_127__climate_incorporation, green_finance_intermediaries).
narrative_ontology:constraint_victim(ecb_mandate_article_127__climate_incorporation, fossil_fuel_issuers).
narrative_ontology:constraint_victim(ecb_mandate_article_127__climate_incorporation, carbon_intensive_collateral_holders).
narrative_ontology:constraint_victim(ecb_mandate_article_127__climate_incorporation, fossil_dependent_regions).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(ecb_mandate_article_127__climate_incorporation, eurosystem_national_central_banks).
narrative_ontology:constraint_vindicates(ecb_mandate_article_127__climate_incorporation, article_11_integration_obligation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets collateral eligibility, haircuts, and the pace of purchase tilts for the Eurosystem, and defines internally what counts as climate risk. It answers to the Court of Justice and the European Parliament for how it reads the mandate while keeping independence over the instruments. It does not exit the arrangement; it rewrites the rules it administers, and it can shift between risk-management, market-failure, and treaty-obligation justifications as political conditions change.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__climate_incorporation, ecb_governing_council, agenda_setter,
    institutional, generational, arbitrage, continental).

% Execute purchases and hold collateral and credit risk on their own balance sheets under rules set collectively, while their governors vote on those rules. Several of them dispute the legal basis of climate tilts in public even as their staffs implement them. They cannot leave the currency union; their influence runs through voice, dissent, and internal delay rather than exit.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__climate_incorporation, eurosystem_national_central_banks, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(ecb_mandate_article_127__climate_incorporation, eurosystem_national_central_banks, payer).

% Issue bonds that now carry higher haircuts or lose eligibility in Eurosystem operations, which removes a large buyer indifferent to price and widens their spreads relative to low-carbon peers. They can borrow from other investors, currencies, and markets, but at a cost, and their capital stock is long-lived and cannot be relocated quickly. They contest the classifications through industry associations, litigation, and the argument that the framework makes credit decisions belonging to elected bodies.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__climate_incorporation, fossil_fuel_issuers, payer,
    organized, biographical, constrained, global).

% Hold carbon-intensive debt against central bank liquidity and must substitute it, accept lower valuation, or invest in the disclosure and risk models the framework now demands. Leaving the liquidity facilities would undermine their funding base, so they stay and adjust. They negotiate through banking associations for grandfathering, transition periods, and recognition of their own risk models.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__climate_incorporation, carbon_intensive_collateral_holders, payer,
    organized, biographical, constrained, continental).

% Their debt is eligible and favored, so they fund more cheaply and can pledge collateral at better terms. They administer nothing and hold no seat in the decision; the gain arrives as a spread advantage and a stable buyer. Because they can raise capital globally, the advantage is comparative rather than a dependency.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__climate_incorporation, low_carbon_issuers, beneficiary,
    moderate, biographical, mobile, continental).

% Supply the climate-risk data, taxonomies, ratings, verification, and green-bond structuring that the framework needs in order to define eligibility and measure exposure. They collect fees and shape the categories their clients must satisfy. Their exit is easy: if this framework narrows, they move to another jurisdiction's disclosure apparatus.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__climate_incorporation, green_finance_intermediaries, beneficiary,
    organized, biographical, arbitrage, global).

% Reviews ECB acts for proportionality and mandate compliance when parties challenge them, and has so far deferred to the ECB's own assessment of monetary necessity. It neither collects nor pays under the arrangement, but its rulings decide whether this reading is legally stable or exposed, and its deference is what makes internal interpretation decisive.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__climate_incorporation, eu_court_of_justice, observer,
    institutional, generational, analytical, continental).

% Has no binding authority over collateral design or portfolio tilts and participates through monetary dialogue, resolutions, and the appointment process. Many members would contest the distributional choices embedded in the framework, but those choices are made in a body the Parliament does not control. Its exclusion is formal rather than accidental.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__climate_incorporation, european_parliament, excluded,
    institutional, generational, constrained, continental).

% Localities whose tax base, employment, and public services depend on carbon-intensive industry. They absorb the territorial consequences of tighter financing for those firms but have no seat in central bank decisions and cannot relocate their asset base. The adjustment arrives through the employers they depend on.
narrative_ontology:constraint_stakeholder(ecb_mandate_article_127__climate_incorporation, fossil_dependent_regions, payer,
    powerless, generational, trapped, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ecb_mandate_article_127__climate_incorporation, low_carbon_issuers).
narrative_ontology:fixing_cost_class(ecb_mandate_article_127__climate_incorporation, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single harmonized collateral and liquidity pool for the euro area so that one monetary policy can be implemented across heterogeneous banking systems, with comparable valuation of risk and a common set of eligible assets.
% TRANSFER_FUNCTION: Moves financing terms - eligibility, collateral value, and spread - from carbon-intensive issuers and the banks holding their debt toward low-carbon issuers, and moves authority over the definition of climate risk toward the ECB and the data and certification intermediaries it relies on.
% ABSENT_VOICES: Fossil-dependent regions and their workers, energy-poor households who bear transition costs without a seat, future generations, and the European Parliament as a co-legislator excluded from collateral design; also non-euro-area debtors exposed to spillovers. The regions are the most structurally silent because they are territorial and cannot exit.
% DISAPPEARANCE_RATIONALE: Without the climate-integration requirement, eligibility would revert to rating-based rules, spreads on carbon-intensive debt would compress relative to low-carbon debt, the composition of the ECB's balance sheet and collateral pool would change, and the legal contest over the mandate would lose its object while keeping its underlying dispute about who decides central bank policy.
% FOUNDING_PROBLEM: How to implement one monetary policy across heterogeneous euro-area bond markets without making political credit decisions or concentrating risk on the public balance sheet.
% FOUNDING_PROBLEM_CORROBORATION: The ECB attests that climate risk is material to its mandate, citing its own strategy review, supervisory findings, and the central bank research networks it convenes. Outside the beneficiary set, several national central banks, finance ministries, and academic economists attest the opposite: that the founding problem concerns neutral liquidity provision and that climate integration converts the central bank into an allocator. No independent adjudicator has settled it; the Court of Justice has deferred rather than corroborated.
narrative_ontology:disappearance_verdict(ecb_mandate_article_127__climate_incorporation, world_rearranges).
narrative_ontology:founding_problem_status(ecb_mandate_article_127__climate_incorporation, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ecb_mandate_article_127__climate_incorporation, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ecb_mandate_article_127__climate_incorporation, 'none', 1).
narrative_ontology:epsilon_provenance(ecb_mandate_article_127__climate_incorporation, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ecb_mandate_article_127__climate_incorporation_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ecb_mandate_article_127__climate_incorporation, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ecb_mandate_article_127__climate_incorporation_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.55: the differential burden on carbon-intensive issuers and their creditors is real but bounded, since the ECB is one buyer among many, most of its balance sheet is sovereign debt, and issuers can reach non-euro-area markets. Suppression is 0.62 and higher, because the mechanism is allocative rather than prohibitive and the decision environment is insulated: no rule bans fossil issuance, but eligibility is a central bank monopoly, climate risk is framed as technical risk management, and channels for dissent inside a one-voice Governing Council are thin. Theater is 0.45: the disclosure, net-zero and greening apparatus is large relative to the balance-sheet effect, though the collateral changes are not merely performative. Accessibility collapse is 0.48 because issuers can seek other investors, banks can substitute collateral, parliaments can legislate, and courts can review; alternatives are narrowed, not closed. Resistance is 0.58, from the fossil sector, dissenting national central banks, and legal challengers. The referent is the standing arrangement the story assesses - the Eurosystem's collateral and asset-purchase framework with climate integration in force - assessed by this reading's own lights, not the arrangement this reading would prefer.
 *
 * PERSPECTIVAL GAP:
 *   From the Governing Council's seat the arrangement is a required integration of treaty obligations with a manageable technical implementation; its directionality sits near the beneficiary end because it sets rules, gains institutional legitimacy, and can adjust the framework. From the fossil issuer's seat the same rules arrive as an unappealable cost with no seat at the table; from the collateral holder's seat as a mandatory portfolio adjustment; from the national central bank's seat as a policy it must execute while its leadership disputes it. The powerless regions experience the widest gap: they are the residual bearer of territorial adjustment costs and have no channel to contest a decision framed as risk management. The engine computes these divergences from the declared roles and exit options.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (low_carbon_issuers, green_finance_intermediaries) receive eligibility, comparative spread advantage, and data rents with mobile or arbitrage exit, so their directionality sits near the beneficiary end. Victims (fossil_fuel_issuers, carbon_intensive_collateral_holders, fossil_dependent_regions) bear the transfer, and their exit options differentiate them: issuers and collateral holders are constrained because they can still reach other markets, while fossil-dependent regions are trapped because their asset base is territorial and immobile, pushing them nearest the full-target end. Agenda setters (the Governing Council and the national central banks) sit toward the beneficiary end by rule-setting power, though the national central banks' secondary payer position pulls them toward symmetry.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate's founding problem - a single monetary policy in heterogeneous bond markets - is live, so the arrangement is not clearly mandatrophic. But the climate-integration interpretation raises the classic mandatrophy question: has the instrument outlived the function it was built for? If Article 11 integration was meant to keep environmental externalities from being ignored, and the tilts now allocate credit without measurable climate effect, the remaining activity would be institutional maintenance. The classification resists both mislabels: pure extraction would ignore the real liquidity-coordination function, and pure coordination would ignore the asymmetric, actively enforced distribution. Tangled rope records that both operate through the same structure, and the incidence omega keeps the question open rather than settled.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_ecb_mandate_reading_contest,
    'Which reading of Article 127 TFEU governs ECB market operations: climate incorporation through Article 11 integration, expansive operational weight on secondary objectives, or exclusive price-stability focus?',
    'A Court of Justice reference that squarely addresses Article 11''s reach into monetary operations, or stable institutional practice plus the Parliament''s monetary dialogue record. Structurally: comparison of collateral and tilt metrics across the sibling readings of the same kernel.',
    'If the exclusive price-stability reading prevails, the collateral tilts are ultra vires and the burden measured here is unlawful coercion rather than mandated allocation; if the expansive-secondary reading prevails, climate integration is one discretionary objective among others rather than a binding integration obligation; if this reading prevails, the burden is a treaty obligation the ECB cannot decline.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_ecb_mandate_reading_contest, conceptual, 'This story is the climate_incorporation reading of kernel ecb_mandate_article_127; the disagreement is located in whether Article 11 TFEU''s integration obligation reaches monetary policy instruments or is subordinate to the Article 127(1) price-stability hierarchy.').

omega_variable(
    article_11_tfeu_justiciability,
    'Is Article 11 TFEU a reviewable legal obligation or an integration clause that courts decline to enforce against the ECB?',
    'Review of Court of Justice case law applying Article 11 to other Union policies, admissibility of annulment actions against collateral decisions, and the standard of review the General Court applies to mandate questions.',
    'If non-justiciable, the requirement persists only by internal ECB choice, suppression is effectively higher than the structural measure (the ECB defines its own compliance), and the arrangement is better classified as an administered policy than a treaty-bound one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article_11_tfeu_justiciability, empirical, 'Whether the integration clause binds the ECB justiciably or expresses aspiration.').

omega_variable(
    extraction_incidence,
    'Who ultimately bears the cost of carbon-sensitive haircuts and purchase tilts?',
    'Spread decomposition for eligible versus ineligible carbon-intensive bonds, bank-level collateral substitution data, and evidence on whether issuers shift to non-euro-area investors or private credit at unchanged cost of capital.',
    'If holders substitute collateral and issuers access other markets, the burden is a redistribution among financial intermediaries and regions rather than pressure on fossil capital, lowering effective extraction and shifting the victim set. If costs pass through to fossil-dependent regions and workers, the powerless seats sit nearer the full-target end.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(extraction_incidence, empirical, 'Incidence of the haircut and tilt burden.').

omega_variable(
    green_definitions_capture,
    'Are the technical definitions of climate risk and green eligibility captured by the intermediaries that profit from the disclosure apparatus?',
    'Provenance audit of ECB climate-risk methodologies (external data vendors, rating agencies, index providers) and whether eligibility criteria track the taxonomy those intermediaries construct.',
    'If captured, the coordination function serves the beneficiary intermediaries more than the transition, strengthening the extraction characterization and raising effective extraction for issuers that cannot afford certification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(green_definitions_capture, empirical, 'Capture of climate-risk definitions by green finance intermediaries.').

omega_variable(
    portfolio_tilt_coercion_ambiguity,
    'Is portfolio tilting non-coercive market allocation or coercive given the ECB''s price-insensitive role and its monopoly over collateral eligibility?',
    'Comparison of carbon-intensive spreads in jurisdictions without central bank climate tilts, measurement of how far marginal funding for eligible collateral depends on the central bank, and assessment of realistic substitution by counterparties.',
    'If coercive, suppression is higher than the market-based description suggests and the fossil sector''s exit is trapped rather than constrained; if non-coercive, the arrangement operates as pricing plus coordination and its extraction is lower.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(portfolio_tilt_coercion_ambiguity, conceptual, 'Whether tilting is allocation or coercion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ecb_mandate_article_127__climate_incorporation, 2015, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ecb__tr_t2015, ecb_mandate_article_127__climate_incorporation, theater_ratio, 2015, 0.12).
narrative_ontology:measurement(ecb__tr_t2019, ecb_mandate_article_127__climate_incorporation, theater_ratio, 2019, 0.2).
narrative_ontology:measurement(ecb__tr_t2020, ecb_mandate_article_127__climate_incorporation, theater_ratio, 2020, 0.24).
narrative_ontology:measurement(ecb__tr_t2021, ecb_mandate_article_127__climate_incorporation, theater_ratio, 2021, 0.32).
narrative_ontology:measurement(ecb__tr_t2022, ecb_mandate_article_127__climate_incorporation, theater_ratio, 2022, 0.38).
narrative_ontology:measurement(ecb__tr_t2023, ecb_mandate_article_127__climate_incorporation, theater_ratio, 2023, 0.42).
narrative_ontology:measurement(ecb__tr_t2025, ecb_mandate_article_127__climate_incorporation, theater_ratio, 2025, 0.45).

% Extraction over time
narrative_ontology:measurement(ecb__be_t2015, ecb_mandate_article_127__climate_incorporation, base_extractiveness, 2015, 0.22).
narrative_ontology:measurement(ecb__be_t2019, ecb_mandate_article_127__climate_incorporation, base_extractiveness, 2019, 0.28).
narrative_ontology:measurement(ecb__be_t2020, ecb_mandate_article_127__climate_incorporation, base_extractiveness, 2020, 0.32).
narrative_ontology:measurement(ecb__be_t2021, ecb_mandate_article_127__climate_incorporation, base_extractiveness, 2021, 0.38).
narrative_ontology:measurement(ecb__be_t2022, ecb_mandate_article_127__climate_incorporation, base_extractiveness, 2022, 0.45).
narrative_ontology:measurement(ecb__be_t2023, ecb_mandate_article_127__climate_incorporation, base_extractiveness, 2023, 0.5).
narrative_ontology:measurement(ecb__be_t2025, ecb_mandate_article_127__climate_incorporation, base_extractiveness, 2025, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(ecb__su_t2015, ecb_mandate_article_127__climate_incorporation, suppression_requirement, 2015, 0.18).
narrative_ontology:measurement(ecb__su_t2019, ecb_mandate_article_127__climate_incorporation, suppression_requirement, 2019, 0.22).
narrative_ontology:measurement(ecb__su_t2020, ecb_mandate_article_127__climate_incorporation, suppression_requirement, 2020, 0.25).
narrative_ontology:measurement(ecb__su_t2021, ecb_mandate_article_127__climate_incorporation, suppression_requirement, 2021, 0.3).
narrative_ontology:measurement(ecb__su_t2022, ecb_mandate_article_127__climate_incorporation, suppression_requirement, 2022, 0.4).
narrative_ontology:measurement(ecb__su_t2023, ecb_mandate_article_127__climate_incorporation, suppression_requirement, 2023, 0.5).
narrative_ontology:measurement(ecb__su_t2025, ecb_mandate_article_127__climate_incorporation, suppression_requirement, 2025, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ecb_mandate_article_127__climate_incorporation, resource_allocation).
narrative_ontology:affects_constraint(ecb_mandate_article_127__climate_incorporation, ecb_mandate_article_127__orthodox_price_stability).
narrative_ontology:affects_constraint(ecb_mandate_article_127__climate_incorporation, ecb_mandate_article_127__expansive_secondary_objectives).

% DUAL FORMULATION NOTE:
% This story is one reading of the ecb_mandate_article_127 kernel. The sibling readings share the same treaty text but instantiate different constraints with different epsilon values and stakeholder structures; they are linked here so that mandate drift or contamination in one propagates to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
