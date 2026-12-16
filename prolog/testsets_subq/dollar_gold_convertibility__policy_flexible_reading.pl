% ============================================================================
% CONSTRAINT STORY: dollar_gold_convertibility__policy_flexible_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dollar_gold_convertibility__policy_flexible_reading, []).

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
 *   constraint_id: dollar_gold_convertibility__policy_flexible_reading
 *   human_readable: Dollar-Gold Convertibility as Conditional Obligation Subordinate to Domestic Economic Stability
 *   domain: international_political_economy/monetary_history/international_law
 *
 * SUMMARY:
 *   From the restoration of official convertibility to the closing of the
 *   gold window in 1971, the dollar-gold standard operated as a conditional
 *   obligation: the U.S. Treasury honored gold claims of foreign monetary
 *   authorities only as domestic stability and reserve adequacy permitted,
 *   and Article IV's par-value machinery carried enough discretion
 *   (scarce-currency provisions, 'fundamental disequilibrium', exchange
 *   controls) for the issuer to treat convertibility as an administered
 *   promise rather than a binding rule. This story is the
 *   policy_flexible_reading of the dollar_gold_convertibility kernel: the
 *   obligation is real but subordinate to domestic economic stability. Under
 *   that reading the arrangement is neither a natural limit nor a pure
 *   extraction device: it genuinely coordinated postwar trade and reserve
 *   provision while the adjustment burden and devaluation risk fell
 *   asymmetrically on foreign dollar holders. The claimed type is
 *   tangled_rope and the authored metrics describe extraction rising as the
 *   dollar overhang grew; the claim and the numbers are independent authored
 *   facts.
 *
 * KEY AGENTS:
 *   - us_monetary_authorities: agenda setter and structural beneficiary (institutional/arbitrage) - administers the gold window and sets its terms
 *   - us_domestic_policy_coalition: beneficiary (organized/constrained) - gains monetary autonomy and cheap credit
 *   - surplus_creditor_central_banks: primary target (institutional/constrained) - holds dollar reserves, bears devaluation risk
 *   - peripheral_dollar_holders: target (moderate/trapped) - reserve holders with no practical conversion route
 *   - private_dollar_holders: excluded (powerless/constrained) - no gold redemption right, bears devaluation
 *   - eurodollar_market_banks: beneficiary (organized/mobile) - profits from the offshore circuit that evades controls
 *   - imf_article_iv_secretariat: analytical observer (institutional/analytical) - adjudicates the obligation's meaning
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dollar_gold_convertibility__policy_flexible_reading, 0.68).
domain_priors:suppression_score(dollar_gold_convertibility__policy_flexible_reading, 0.62).
domain_priors:theater_ratio(dollar_gold_convertibility__policy_flexible_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dollar_gold_convertibility__policy_flexible_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(dollar_gold_convertibility__policy_flexible_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(dollar_gold_convertibility__policy_flexible_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dollar_gold_convertibility__policy_flexible_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(dollar_gold_convertibility__policy_flexible_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dollar_gold_convertibility__policy_flexible_reading, tangled_rope).
narrative_ontology:human_readable(dollar_gold_convertibility__policy_flexible_reading, "Dollar-Gold Convertibility as Conditional Obligation Subordinate to Domestic Economic Stability").
narrative_ontology:topic_domain(dollar_gold_convertibility__policy_flexible_reading, "international_political_economy/monetary_history/international_law").

domain_priors:requires_active_enforcement(dollar_gold_convertibility__policy_flexible_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dollar_gold_convertibility__policy_flexible_reading, '1cdcc21d-3bc6-47c5-851a-29b82ab1a99d').
narrative_ontology:cs_kernel_codification('1cdcc21d-3bc6-47c5-851a-29b82ab1a99d', fixed_text).
narrative_ontology:cs_authority_grounding('1cdcc21d-3bc6-47c5-851a-29b82ab1a99d', practice).
narrative_ontology:cs_interpretation_layer_present('1cdcc21d-3bc6-47c5-851a-29b82ab1a99d').
narrative_ontology:cs_reading_relation('1cdcc21d-3bc6-47c5-851a-29b82ab1a99d', dollar_gold_convertibility__strict_convertibility_reading, coexists_with).
narrative_ontology:cs_reading_relation('1cdcc21d-3bc6-47c5-851a-29b82ab1a99d', dollar_gold_convertibility__triffin_structural_reading, influences).
narrative_ontology:cs_axiom('1cdcc21d-3bc6-47c5-851a-29b82ab1a99d', foundational, convertibility_subordinate_to_domestic_stability).
narrative_ontology:cs_axiom_status(convertibility_subordinate_to_domestic_stability, holdable).
narrative_ontology:cs_axiom_grounding('1cdcc21d-3bc6-47c5-851a-29b82ab1a99d', convertibility_subordinate_to_domestic_stability, instrumental).
narrative_ontology:cs_axiom('1cdcc21d-3bc6-47c5-851a-29b82ab1a99d', secondary, external_creditors_bear_adjustment_residual).
narrative_ontology:cs_axiom_status(external_creditors_bear_adjustment_residual, holdable).
narrative_ontology:cs_axiom_grounding('1cdcc21d-3bc6-47c5-851a-29b82ab1a99d', external_creditors_bear_adjustment_residual, empirically_contingent).
narrative_ontology:cs_reference_frame('1cdcc21d-3bc6-47c5-851a-29b82ab1a99d', conditional_convertibility_administered_regime).
narrative_ontology:cs_drift_state('1cdcc21d-3bc6-47c5-851a-29b82ab1a99d', post_second_amendment_floating_era, gap(codification_collapse, substantial, true)).
narrative_ontology:cs_created_at('1cdcc21d-3bc6-47c5-851a-29b82ab1a99d', '').
narrative_ontology:cs_kernel_id(dollar_gold_convertibility__policy_flexible_reading, dollar_gold_convertibility).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dollar_gold_convertibility__policy_flexible_reading, us_monetary_authorities).
narrative_ontology:constraint_beneficiary(dollar_gold_convertibility__policy_flexible_reading, us_domestic_policy_coalition).
narrative_ontology:constraint_victim(dollar_gold_convertibility__policy_flexible_reading, surplus_creditor_central_banks).
narrative_ontology:constraint_victim(dollar_gold_convertibility__policy_flexible_reading, peripheral_dollar_holders).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(dollar_gold_convertibility__policy_flexible_reading, eurodollar_market_banks).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the official gold price and the gold window: decides which foreign holders may convert, negotiates Roosa-bond and swap arrangements, and interprets Article IV. Its domestic mandate (maximum employment, stable prices) competes directly with the parity, and it controls the terms on which the rest of the world holds dollars.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__policy_flexible_reading, us_monetary_authorities, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(dollar_gold_convertibility__policy_flexible_reading, us_monetary_authorities, beneficiary).

% Labor unions, farm organizations, and expansion-minded industries that press for cheap credit and full employment. A binding parity would force deflation and unemployment on them; they gain when the external obligation yields to domestic priorities, and they have no direct seat at the gold-window negotiations.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__policy_flexible_reading, us_domestic_policy_coalition, beneficiary,
    organized, biographical, constrained, national).

% Central banks of surplus countries (Germany, Japan, France, Italy) that accumulate dollar claims from trade and capital surpluses. They can present dollars for gold, but doing so destroys the reserve asset they hold; they bear devaluation risk when the parity changes and are courted, resisted, or converted with one by one by the U.S. authorities.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__policy_flexible_reading, surplus_creditor_central_banks, payer,
    institutional, generational, constrained, global).

% Central banks of the sterling area, oil exporters, and developing countries that hold dollars as their only practical reserve. They cannot convert in practice, have no alternative deep market, and see the real value of their reserves set by decisions they do not attend. Their reserves are their import capacity.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__policy_flexible_reading, peripheral_dollar_holders, payer,
    moderate, biographical, trapped, global).

% Individuals, firms, and foreign nationals who hold dollar balances without any gold redemption right, which the 1934 Gold Reserve Act confined to foreign monetary authorities. They carry the purchasing-power losses of devaluation and inflation without a seat where convertibility is negotiated.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__policy_flexible_reading, private_dollar_holders, excluded,
    powerless, biographical, constrained, global).

% Banks operating the offshore dollar deposit market that lets capital circuit around U.S. balance-of-payments controls. They profit from the regulatory gap and from intermediating the very dollar balances that make the official gold window untenable.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__policy_flexible_reading, eurodollar_market_banks, beneficiary,
    organized, biographical, mobile, global).

% The Fund's staff and Executive Board, which consult with members, record par values, administer the scarce-currency clause, and adjudicate what Article IV means. Its authority depends on convertibility remaining a live obligation rather than an administered discretion.
narrative_ontology:constraint_stakeholder(dollar_gold_convertibility__policy_flexible_reading, imf_article_iv_secretariat, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dollar_gold_convertibility__policy_flexible_reading, us_monetary_authorities).
narrative_ontology:fixing_cost_class(dollar_gold_convertibility__policy_flexible_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single deep reserve asset and payments unit for postwar trade and capital flows, and a mechanism for settling balance-of-payments imbalances without competitive devaluation or an immediate scramble for a finite gold stock.
% TRANSFER_FUNCTION: Moves real resources and claims on real output from foreign dollar holders to the United States: creditors accumulate dollar liabilities at a fixed gold price, financing U.S. deficits (military deployment, aid, investment) and absorbing devaluation losses when the parity changes, in exchange for liquidity services and a safe nominal asset whose issuer controls its terms.
% ABSENT_VOICES: Private dollar holders (individuals, firms, foreign nationals) had no gold conversion right under the 1934 Gold Reserve Act yet bore devaluation losses; peripheral reserve holders had no practical conversion route; gold-producing states and non-U.S. workers whose real wages adjusted to U.S. inflation had no seat at the gold-window table. They would argue that convertibility was already conditional for everyone who never held the redemption right.
% DISAPPEARANCE_RATIONALE: If the conditional-convertibility arrangement vanished overnight, creditor central banks would have to price reserve risk explicitly, the Eurodollar circuit's role would change, the U.S. would lose cheap external financing, and Article IV would lose its operative content, as it did by the 1978 Second Amendment. Exchange rates, trade patterns, and reserve composition would reorganize within months.
% FOUNDING_PROBLEM: The interwar collapse of the gold standard left no stable international payments system: competitive devaluations, trade blocs, deflationary adjustment under gold discipline, and no mechanism to supply reserves to a growing world economy.
% FOUNDING_PROBLEM_CORROBORATION: Academic economic historians and the Fund's archival record attest the liquidity-and-adjustment problem survives in altered form; creditor central-bank histories (France, Germany, Japan) attest the adjustment burden remained unresolved for surplus countries; the U.S. Treasury attests the problem was solved for domestic stability purposes. No source outside the benefiting parties attests that convertibility itself still serves the stated purpose.
narrative_ontology:disappearance_verdict(dollar_gold_convertibility__policy_flexible_reading, world_rearranges).
narrative_ontology:founding_problem_status(dollar_gold_convertibility__policy_flexible_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dollar_gold_convertibility__policy_flexible_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dollar_gold_convertibility__policy_flexible_reading, 'none', 1).
narrative_ontology:epsilon_provenance(dollar_gold_convertibility__policy_flexible_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dollar_gold_convertibility__policy_flexible_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dollar_gold_convertibility__policy_flexible_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dollar_gold_convertibility__policy_flexible_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as the arrangement actually operates under the policy-flexible reading, not as the issuer's justification describes it. Extractiveness rises across the interval (0.28 to 0.68) because the share of foreign dollar claims that could never be redeemed in gold at the stated price grows steadily: by the late 1960s U.S. gold stock covered a small fraction of official dollar liabilities, so each additional dollar abroad was a claim on an administered promise whose real value the issuer controlled. Suppression (0.20 to 0.62) tracks the enforcement machinery that held the appearance together: the London Gold Pool, the Interest Equalization Tax and voluntary capital-restraint programs, Roosa-bond placements giving central banks non-gold alternatives, moral suasion against conversion, and the two-tier gold market of 1968. Theater ratio (0.10 to 0.48) rises steeply after 1968 because the official window serviced an ever smaller set of holders at a price the private market had abandoned, while par values and consultations continued as ritual. Accessibility collapse (0.55) reflects that no rival reserve asset of comparable depth existed, though SDRs and floating rates were intellectually available; resistance (0.45) is the real contestation mounted by converting central banks, gold-market pressure, and congressional gold hawks. All three series share one eight-point time grid so no metric is sampled at points where another is not. The claim (tangled_rope) is authored independently of these numbers: the issuer's reading treats the arrangement as legitimate stewardship, the converting creditors' reading treats it as pure extraction, and the engine's per-seat computation is exactly the measurement of that divergence.
 *
 * PERSPECTIVAL GAP:
 *   From the U.S. authorities' seat the structure looks like stewardship: they supply the world's reserve asset, must keep the domestic economy stable for that asset to be credible, and treat gold redemption as a technical accommodation for a shrinking set of official holders. From the surplus creditor central bank's seat it looks like a promise that dissolves exactly when it becomes costly: dollars are frozen in place by the fear that converting would destroy the asset they hold, and devaluation transfers their reserves' real value to the issuer. From the peripheral holder's seat even that option is unavailable: no conversion route, no alternative market, reserves set by decisions taken elsewhere. These are same-level actors (central-bank reserve holders) whose constraint-specific exit options differ - constrained versus trapped - which is why their power differs despite equal nominal standing; coalition among them (through the Fund, UNCTAD, or SDR demands) was conceivable but never commanded the leverage of the creditor core. The private holder, formally outside the gold window altogether, bears the purchasing-power loss with no seat at all.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary and victim declarations drive the derivation and match structural position: us_monetary_authorities and us_domestic_policy_coalition are beneficiaries (the issuer controls the liability's terms and gains policy autonomy; domestic borrowers gain cheap credit). Surplus creditor central banks and peripheral dollar holders are victims (they hold claims whose real value and convertibility the issuer sets, and they finance the issuer's deficits). Mobile agents such as the Eurodollar banks sit near the beneficiary end without being targets, and the analytical seat (the Fund) is neutral. The counterintuitive part is that the U.S. Treasury is the legal debtor of the convertibility obligation yet derives nearest the beneficiary end: legal obligor and structural beneficiary are different positions, and the derivation follows the structural one because the issuer can redefine the obligation unilaterally while creditors cannot enforce it without destroying their own asset. No explicit overrides are needed - the derivation from beneficiary/victim status plus exit options already encodes the asymmetry.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading matters because it prevents two mislabelings. Treating the convertibility regime as pure coordination would count the liquidity services and ignore that the adjustment burden was assigned asymmetrically and enforced by capital controls and conversion resistance. Treating it as pure extraction would ignore that the reserve system solved a real payments and liquidity problem and that creditors kept holding dollars for reasons beyond coercion. The tangled-rope classification keeps both: genuine coordination plus asymmetric extraction requiring active enforcement, which is also why fixing_cost is prohibitive - neither the issuer could bear the deflationary cost of keeping the parity nor the creditors the reserve destruction of enforcing it. Mandatrophy enters at the end of the interval: by 1968-71 the gold-convertibility mechanism's mandate had outlived its function while the institution was maintained theatrically, yet the underlying reserve-currency asymmetry survived the mechanism's abolition in 1978, which is why the founding-problem status is contested rather than dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_convertibility,
    'This constraint is one reading of kernel dollar_gold_convertibility: where does the policy_flexible_reading locate the disagreement with its siblings?',
    'Compare the sibling readings strict_convertibility_reading and triffin_structural_reading on the same structural element: whether Article IV''s convertibility obligation bound U.S. monetary policy, and who bore the adjustment residual.',
    'If the strict reading is right, the U.S. belongs in the victim set (external constraint on domestic policy) and creditor central banks are beneficiaries of discipline; if the Triffin reading is right, the system''s design flaw rather than either party''s conduct is the extraction mechanism. This reading''s beneficiary/victim assignment would be displaced in both cases.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_convertibility, conceptual, 'Committer structure: which reading of the convertibility kernel is operative.').

omega_variable(
    devaluation_incidence_who_bore_the_loss,
    'Who actually bore the real losses from the 1971-1973 devaluations and the subsequent inflation of dollar balances?',
    'Reserve-composition and real-value accounting of central-bank dollar holdings 1971-1976, combined with foreign-exchange archival records of individual holders.',
    'If creditor central banks bore most of the loss, the victim declaration is confirmed; if losses were passed through to private holders and to developing-country consumers, the victim set should be widened and the peripheral seat''s payer status strengthened.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(devaluation_incidence_who_bore_the_loss, empirical, 'Incidence of devaluation losses across dollar-holding seats.').

omega_variable(
    conditional_obligation_legal_status,
    'Was Article IV''s convertibility obligation legally conditional on U.S. domestic stability, or was the policy-flexible reading a post-hoc rationalization of unilateral action?',
    'Textual and travaux preparatoires analysis of Articles IV and VII (scarce-currency clause), the Fund''s interpretive practice, and the 1978 Second Amendment''s response.',
    'If the obligation was unconditional, the policy-flexible reading describes extraction under legal cover; if conditional, the U.S. was administering a legitimate discretion and the extraction is a distributional consequence rather than a breach.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(conditional_obligation_legal_status, conceptual, 'Legal character of the convertibility obligation.').

omega_variable(
    adjustment_burden_counterfactual,
    'Would maintaining convertibility (deflationary adjustment) have cost the U.S. domestic economy more than it cost external creditors to bear the devaluation?',
    'Counterfactual macro simulation of the unemployment and output path under sustained parity versus the observed 1971-1975 path.',
    'If parity maintenance had been cheaper, subordinating convertibility is self-serving extraction; if costlier, the arrangement is closer to coordination with an unavoidable distributional choice between two sets of losers.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(adjustment_burden_counterfactual, preference, 'Distributional justification of the adjustment choice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dollar_gold_convertibility__policy_flexible_reading, 0, 27).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(doll_tr_t0, dollar_gold_convertibility__policy_flexible_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(doll_tr_t4, dollar_gold_convertibility__policy_flexible_reading, theater_ratio, 4, 0.12).
narrative_ontology:measurement(doll_tr_t8, dollar_gold_convertibility__policy_flexible_reading, theater_ratio, 8, 0.15).
narrative_ontology:measurement(doll_tr_t12, dollar_gold_convertibility__policy_flexible_reading, theater_ratio, 12, 0.18).
narrative_ontology:measurement(doll_tr_t16, dollar_gold_convertibility__policy_flexible_reading, theater_ratio, 16, 0.22).
narrative_ontology:measurement(doll_tr_t20, dollar_gold_convertibility__policy_flexible_reading, theater_ratio, 20, 0.28).
narrative_ontology:measurement(doll_tr_t24, dollar_gold_convertibility__policy_flexible_reading, theater_ratio, 24, 0.38).
narrative_ontology:measurement(doll_tr_t27, dollar_gold_convertibility__policy_flexible_reading, theater_ratio, 27, 0.48).

% Extraction over time
narrative_ontology:measurement(doll_be_t0, dollar_gold_convertibility__policy_flexible_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(doll_be_t4, dollar_gold_convertibility__policy_flexible_reading, base_extractiveness, 4, 0.32).
narrative_ontology:measurement(doll_be_t8, dollar_gold_convertibility__policy_flexible_reading, base_extractiveness, 8, 0.38).
narrative_ontology:measurement(doll_be_t12, dollar_gold_convertibility__policy_flexible_reading, base_extractiveness, 12, 0.44).
narrative_ontology:measurement(doll_be_t16, dollar_gold_convertibility__policy_flexible_reading, base_extractiveness, 16, 0.5).
narrative_ontology:measurement(doll_be_t20, dollar_gold_convertibility__policy_flexible_reading, base_extractiveness, 20, 0.56).
narrative_ontology:measurement(doll_be_t24, dollar_gold_convertibility__policy_flexible_reading, base_extractiveness, 24, 0.62).
narrative_ontology:measurement(doll_be_t27, dollar_gold_convertibility__policy_flexible_reading, base_extractiveness, 27, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(doll_su_t0, dollar_gold_convertibility__policy_flexible_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(doll_su_t4, dollar_gold_convertibility__policy_flexible_reading, suppression_requirement, 4, 0.25).
narrative_ontology:measurement(doll_su_t8, dollar_gold_convertibility__policy_flexible_reading, suppression_requirement, 8, 0.3).
narrative_ontology:measurement(doll_su_t12, dollar_gold_convertibility__policy_flexible_reading, suppression_requirement, 12, 0.35).
narrative_ontology:measurement(doll_su_t16, dollar_gold_convertibility__policy_flexible_reading, suppression_requirement, 16, 0.42).
narrative_ontology:measurement(doll_su_t20, dollar_gold_convertibility__policy_flexible_reading, suppression_requirement, 20, 0.5).
narrative_ontology:measurement(doll_su_t24, dollar_gold_convertibility__policy_flexible_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(doll_su_t27, dollar_gold_convertibility__policy_flexible_reading, suppression_requirement, 27, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dollar_gold_convertibility__policy_flexible_reading, global_infrastructure).
narrative_ontology:affects_constraint(dollar_gold_convertibility__policy_flexible_reading, dollar_gold_convertibility__strict_convertibility_reading).
narrative_ontology:affects_constraint(dollar_gold_convertibility__policy_flexible_reading, dollar_gold_convertibility__triffin_structural_reading).

% DUAL FORMULATION NOTE:
% dollar_gold_convertibility decomposes into three structurally distinct constraints because the label covers different epsilon: the strict reading measures the binding legal obligation (low extraction if it truly bound, high suppression of domestic policy), the policy-flexible reading measures the administered discretion (extraction from external holders, autonomy for the issuer), and the Triffin reading measures the system's inherent instability (extraction from all reserve holders, no seat able to sustain it). Each has its own beneficiaries, victims, and failure modes; they are not one constraint viewed from three angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
