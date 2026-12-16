% ============================================================================
% CONSTRAINT STORY: gold_fiat_transition_mechanism__creditor_discipline_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gold_fiat_transition_mechanism__creditor_discipline_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: gold_fiat_transition_mechanism__creditor_discipline_reading
 *   human_readable: Elimination of Creditor Redemption Discipline in the Gold-to-Fiat Transition (Creditor-Discipline Reading)
 *   domain: economic/political/monetary
 *
 * SUMMARY:
 *   The gold-to-fiat transition of 1971-76 is read here through the
 *   creditor-discipline lens: the operative change was the elimination of the
 *   creditor's redemption veto. Under the gold-exchange standard, foreign
 *   holders of dollar claims could present them for gold, and that threat
 *   functioned as balance-of-payments discipline over the issuer's fiscal and
 *   monetary policy. Suspending convertibility in August 1971 and legalizing
 *   floating in the 1976 Jamaica amendment removed that veto for the reserve
 *   issuer while leaving non-reserve borrowers exposed to a
 *   dollar-denominated discipline administered through conditionality. The
 *   reading locates the transition's significance in a redistribution of
 *   monetary power from creditor nations to debtor nations and, above all, to
 *   the reserve-currency issuer. The constraint is claimed as tangled rope:
 *   the dollar system performs a genuine settlement coordination function
 *   while transferring real resources and policy space, and it is held in
 *   place by active enforcement rather than by participant preference alone.
 *
 * KEY AGENTS:
 *   - reserve_currency_issuer: agenda setter and beneficiary (institutional/arbitrage) - administers the reserve asset and captures seigniorage and cheap financing
 *   - debtor_nations: beneficiary (moderate/constrained) - gain fiscal room once the redemption threat is gone
 *   - creditor_nations: payer (powerful/constrained) - held redeemable claims, now hold non-redeemable reserves and bear inflation erosion
 *   - non_reserve_currency_debtors: payer (powerless/trapped) - face the discipline the issuer escaped, through dollar debt and conditionality
 *   - dollar_invoiced_trade_participants: beneficiary (moderate/mobile) - gain from a single deep settlement asset
 *   - multilateral_conditionality_lenders: agenda setter (institutional/mobile) - administer the discipline that returns for non-reserve borrowers
 *   - gold_redemption_claimants: excluded (organized/trapped) - held the redemption right that was suspended without their consent
 *   - monetary_regime_historians: observer (analytical/analytical) - reconstruct and dispute the causal account
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gold_fiat_transition_mechanism__creditor_discipline_reading, 0.78).
domain_priors:suppression_score(gold_fiat_transition_mechanism__creditor_discipline_reading, 0.62).
domain_priors:theater_ratio(gold_fiat_transition_mechanism__creditor_discipline_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__creditor_discipline_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__creditor_discipline_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__creditor_discipline_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__creditor_discipline_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(gold_fiat_transition_mechanism__creditor_discipline_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gold_fiat_transition_mechanism__creditor_discipline_reading, tangled_rope).
narrative_ontology:human_readable(gold_fiat_transition_mechanism__creditor_discipline_reading, "Elimination of Creditor Redemption Discipline in the Gold-to-Fiat Transition (Creditor-Discipline Reading)").
narrative_ontology:topic_domain(gold_fiat_transition_mechanism__creditor_discipline_reading, "economic/political/monetary").

domain_priors:requires_active_enforcement(gold_fiat_transition_mechanism__creditor_discipline_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gold_fiat_transition_mechanism__creditor_discipline_reading, 'baeca6e5-7807-4c94-b0f7-9f30f0c33cdd').
narrative_ontology:cs_kernel_codification('baeca6e5-7807-4c94-b0f7-9f30f0c33cdd', formalized).
narrative_ontology:cs_authority_grounding('baeca6e5-7807-4c94-b0f7-9f30f0c33cdd', distributed).
narrative_ontology:cs_reading_relation('baeca6e5-7807-4c94-b0f7-9f30f0c33cdd', gold_fiat_transition_mechanism__automatic_constraint_reading, influences).
narrative_ontology:cs_reading_relation('baeca6e5-7807-4c94-b0f7-9f30f0c33cdd', gold_fiat_transition_mechanism__composite_overdetermination_reading, coexists_with).
narrative_ontology:cs_axiom('baeca6e5-7807-4c94-b0f7-9f30f0c33cdd', foundational, gold_redemption_operated_as_creditor_veto).
narrative_ontology:cs_axiom_status(gold_redemption_operated_as_creditor_veto, holdable).
narrative_ontology:cs_axiom_grounding('baeca6e5-7807-4c94-b0f7-9f30f0c33cdd', gold_redemption_operated_as_creditor_veto, empirically_contingent).
narrative_ontology:cs_axiom('baeca6e5-7807-4c94-b0f7-9f30f0c33cdd', foundational, monetary_sovereignty_rests_with_the_issuing_polity).
narrative_ontology:cs_axiom_status(monetary_sovereignty_rests_with_the_issuing_polity, holdable).
narrative_ontology:cs_axiom_grounding('baeca6e5-7807-4c94-b0f7-9f30f0c33cdd', monetary_sovereignty_rests_with_the_issuing_polity, deontological).
narrative_ontology:cs_created_at('baeca6e5-7807-4c94-b0f7-9f30f0c33cdd', '').
narrative_ontology:cs_kernel_id(gold_fiat_transition_mechanism__creditor_discipline_reading, gold_fiat_transition_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gold_fiat_transition_mechanism__creditor_discipline_reading, debtor_nations).
narrative_ontology:constraint_beneficiary(gold_fiat_transition_mechanism__creditor_discipline_reading, reserve_currency_issuer).
narrative_ontology:constraint_beneficiary(gold_fiat_transition_mechanism__creditor_discipline_reading, dollar_invoiced_trade_participants).
narrative_ontology:constraint_victim(gold_fiat_transition_mechanism__creditor_discipline_reading, creditor_nations).
narrative_ontology:constraint_victim(gold_fiat_transition_mechanism__creditor_discipline_reading, non_reserve_currency_debtors).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The US Treasury and Federal Reserve issue the dollar balances the rest of the world holds as reserves, set the interest paid on them, and supply dollar liquidity in crises. Since convertibility was suspended they are not obliged to deliver gold on demand, so budget and rate decisions are not bounded by a redemption threat, and their liabilities are payable in a currency they produce. They also operate the clearing system through which dollar payments pass, which gives them a chokepoint over other states' access to trade finance and settlement.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__creditor_discipline_reading, reserve_currency_issuer, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(gold_fiat_transition_mechanism__creditor_discipline_reading, reserve_currency_issuer, beneficiary).

% Sovereigns carrying large external or domestic debts, including the reserve issuer itself. With no redemption threat, creditors cannot force a devaluation by demanding metal, so these governments can refinance, inflate, or run deficits with less fear of a balance-of-payments run. Many of them still borrow in dollars, which limits how much of that flexibility they actually get.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__creditor_discipline_reading, debtor_nations, beneficiary,
    moderate, generational, constrained, national).

% Sovereign creditors and their central banks that accumulated dollar claims under Bretton Woods and still hold them as reserves. Before 1971 they could threaten to redeem in gold, which constrained the issuer's policy. Their claims are now non-redeemable balances: they can diversify into gold or other currencies, or keep holding the reserve asset, but they cannot force a settlement. Their claims erode with the issuer's inflation while their exports remain invoiced in the issuer's currency.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__creditor_discipline_reading, creditor_nations, payer,
    powerful, generational, constrained, global).

% Emerging-market and developing sovereigns that must borrow externally in dollars or euro because their own currencies are not accepted for external debt. They face the balance-of-payments discipline the issuer escaped: exchange-rate crises, IMF programs, and conditions on fiscal and monetary policy. Their policy space is bounded by creditors in a way the issuer's is not.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__creditor_discipline_reading, non_reserve_currency_debtors, payer,
    powerless, biographical, trapped, national).

% Banks, importers, exporters and shippers that price and settle goods in dollars. They get one deep market, cheap hedging and a uniform unit of account, which lowers transaction costs relative to a fragmented multi-currency system. Their benefit comes from the same network that gives the issuer its privilege; they can switch currency for many transactions but not for all.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__creditor_discipline_reading, dollar_invoiced_trade_participants, beneficiary,
    moderate, biographical, mobile, global).

% The IMF and associated official lenders administer the discipline that reappears for non-reserve borrowers. They write program conditions on deficits, exchange rates and structural policy in exchange for dollar liquidity, and their lending capacity depends on quota contributions from the reserve issuer and creditor states.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__creditor_discipline_reading, multilateral_conditionality_lenders, agenda_setter,
    institutional, generational, mobile, global).

% Foreign central banks and governments that held the redemption right before 1971. They were notified rather than consulted: convertibility was suspended by executive action and the right was later eliminated by treaty amendment. They may still hold gold, but they have no claim on the issuer.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__creditor_discipline_reading, gold_redemption_claimants, excluded,
    organized, generational, trapped, global).

% Economic historians and monetary economists who reconstruct the transition from archives, central-bank records and price data. They dispute causality, sequence and magnitude, and their competing readings are what the constraint family records.
narrative_ontology:constraint_stakeholder(gold_fiat_transition_mechanism__creditor_discipline_reading, monetary_regime_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gold_fiat_transition_mechanism__creditor_discipline_reading, reserve_currency_issuer).
narrative_ontology:fixing_cost_class(gold_fiat_transition_mechanism__creditor_discipline_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the international settlement and liquidity problem: a single unit of account and a deep, liquid safe asset let traders, banks and sovereign borrowers settle without matching every currency pair, and let a lender of last resort supply dollar funding in a crisis. The reserve issuer also supplies the safe asset that reserve portfolios need.
% TRANSFER_FUNCTION: Moves real resources and policy space: seigniorage and inflation erosion of reserve balances from creditor nations to the issuer; cheap external financing to the issuer and to dollar debtors; and dollar-denominated borrowing conditions plus conditionality onto non-reserve debtors. Creditors lose the redemption option; the periphery gets the dollar option at the price of IMF programs.
% ABSENT_VOICES: Gold claimants and creditor central banks, whose redemption right was suspended by executive action and later abolished by treaty amendment without their consent; the non-reserve periphery, which has almost no voice in IMF quota decisions relative to the reserve issuer and creditor states; domestic savers in creditor nations, who bear the inflation tax silently. The excluded claimant seat is represented in this story but not in the decision.
% DISAPPEARANCE_RATIONALE: Overnight disappearance would mean a credible replacement reserve asset or a loss of the issuer's capacity to borrow in its own currency. Dollar-denominated debt across the periphery would be repriced, reserve portfolios rebalanced, trade invoicing fragmented, the issuer's financing cost would jump, and conditionality would lose its anchor currency. The seats in this story are organized around the arrangement; it is not a natural fact whose removal leaves the world unchanged.
% FOUNDING_PROBLEM: Under the gold-exchange standard the reserve issuer's domestic policy was bounded by foreign creditors' gold redemption option: war finance, full-employment deficits and Vietnam-era inflation could be disciplined at any moment by a run. The transition aimed at removing that veto and preserving policy autonomy while continuing to supply global liquidity.
% FOUNDING_PROBLEM_CORROBORATION: Reserve-issuer officials, in Treasury and Federal Reserve records around the 1971 suspension, attest the autonomy motive. Outside the beneficiary set, creditor-nation central banks (Bundesbank, Swiss National Bank, Banque de France) attest that the discipline was not solved but shifted onto holders, and IMF staff documents record the conditionality that returned for non-reserve borrowers. Economic historians working from the same archives dispute the causal weight of each account.
narrative_ontology:disappearance_verdict(gold_fiat_transition_mechanism__creditor_discipline_reading, world_rearranges).
narrative_ontology:founding_problem_status(gold_fiat_transition_mechanism__creditor_discipline_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gold_fiat_transition_mechanism__creditor_discipline_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gold_fiat_transition_mechanism__creditor_discipline_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gold_fiat_transition_mechanism__creditor_discipline_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gold_fiat_transition_mechanism__creditor_discipline_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gold_fiat_transition_mechanism__creditor_discipline_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gold_fiat_transition_mechanism__creditor_discipline_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim and the metrics are authored independently. The claim is tangled rope because the structure has all three components: a real coordination function (a deep settlement and safe asset), asymmetric transfer (seigniorage, inflation erosion and cheap financing for the issuer against lost redemption leverage for creditors and dollar debt service for the periphery), and active enforcement (legal tender, clearing access, conditionality, sanctions capacity). Extractiveness = 0.78: in this reading the extraction is high because removing the creditor veto is itself the extraction mechanism - the issuer's liabilities are no longer convertible into an asset it cannot produce, so part of the adjustment burden moves to holders and to dollar borrowers. Suppression = 0.62: not physical coercion of creditors but a narrow alternative set - no substitute safe asset of comparable depth exists, diversification is partial, and non-reserve borrowers face conditionality if dollar access is lost. Theater = 0.35: the legitimating discourse (sound money, central-bank independence, the 'temporary' framing of the 1971 suspension that became permanent, debt-ceiling ritual) is substantial, but the function is real, so theater is moderate rather than dominant. Accessibility collapse = 0.5: once the arrangement is understood, alternatives (gold, euro, SDR, swap lines, local-currency borrowing) are visible and partly usable, but none reproduces the network. Resistance = 0.45: creditor reserve diversification, de-dollarization initiatives and heterodox critique are real but uncoordinated, and none proposes a workable successor. The measurement series sit on one shared grid (0, 10, 20, 30, 40, 50) so every tracked metric is authored at every time point; they record monotone drift as the enforcement apparatus matured after 1971, and the final values equal the base properties.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural rather than a matter of opinion. From the issuer's seat the arrangement looks like the supply of a global public good (safe assets, last-resort liquidity) with modest compensation. From creditor nations' seat it is a transfer plus a lost veto, softened by the liquidity they still consume. From the periphery's seat it is a tightened discipline administered in a currency they cannot print. From traders' seat it is a cheap, deep standard. The engine computes each seat's classification from the declared structural data; this story does not decide which experience is authoritative.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations push debtor nations, the reserve issuer and dollar-invoiced traders toward the beneficiary end (low d): the arrangement subsidizes their financing and settlement. Victim declarations push creditor nations and non-reserve debtors toward the target end (high d). One override is authored: the powerful atom (creditor nations) gets d = 0.6 rather than a near-full-target derivation. They are declared victims with constrained exit, but they hold the reserve asset voluntarily, earn liquidity and safety services from it, and can diversify part of their portfolio, so their net position is close to symmetric and clearly below the periphery's. The powerless atom (non-reserve debtors) keeps the near-full-target derivation: their external debt must be serviced in a currency they cannot issue, and conditionality is the price of liquidity.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was creditor discipline over the issuer. It is dead as a constraint on the reserve issuer and alive as a constraint on non-reserve borrowers: the redemption mechanism was retired for the issuer in 1971-76, while conditionality and dollar-denominated debt re-instantiated an equivalent discipline for the periphery. That asymmetry is why this story is not a piton: the issuer actively maintains the arrangement and captures its rents, and the periphery cannot fix it. The mandatrophy is local to the creditor seat: creditor nations still hold the reserves and still speak the language of discipline, but the mechanism they relied on no longer operates. That is real institutional inertia, but it is a seat-level effect, not a system-level one.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading (creditor_discipline_reading) of the kernel gold_fiat_transition_mechanism; what would the sibling readings (automatic_constraint_reading, composite_overdetermination_reading) change structurally, and where is the disagreement located?',
    'Compare the three readings against the same archival record: Treasury and Federal Reserve decision documents around 1971, the IMF amendment negotiations, and gold convertibility data. If the swap of constraint type (material to institutional) explains more variance than the redistribution of veto power, the automatic reading should carry the kernel; if no single mechanism dominates, the composite reading should.',
    'If the automatic reading is correct, epsilon should be low (a technical constraint was relaxed) and creditor nations would not appear as victims; if this creditor reading is correct, epsilon is high and the victim set is creditor nations plus the non-reserve periphery. Reading selection changes the beneficiary/victim structure, not merely the narrative.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Kernel-reading under-determination among three accounts of the gold-to-fiat transition.').

omega_variable(
    creditor_veto_versus_material_reserve_constraint,
    'Was the binding constraint on the issuer in 1960-71 the physical gold reserve (a material limit) or the creditor''s willingness to hold versus redeem (a political veto)?',
    'Examine whether the issuer could have continued running deficits had foreign creditors simply held dollars (as several did until 1971), and compare with reserve-adequacy data: if reserve levels were never binding but redemption expectations were, the veto was political.',
    'If material, the transition relaxed a physical limit (low epsilon, mountain-like); if political, it redistributed power (high epsilon, with creditor nations as victims).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(creditor_veto_versus_material_reserve_constraint, empirical, 'Whether the pre-1971 constraint was a reserve limit or a creditor veto.').

omega_variable(
    inflation_tax_on_reserve_holders,
    'How large is the real transfer from reserve-holding creditors to the issuer after 1971 (seigniorage plus inflation erosion minus the liquidity services they receive)?',
    'Estimate the holder''s real return on reserves relative to the issuer''s borrowing cost; published estimates of the exorbitant privilege range from tens to hundreds of basis points, and the liquidity premium offsets part of it.',
    'If the net transfer is small, the creditor-victim designation rests on lost leverage rather than material extraction and epsilon should be lower; if large, creditor nations are materially as well as politically targeted.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(inflation_tax_on_reserve_holders, empirical, 'Magnitude of the post-1971 transfer from reserve holders to the issuer.').

omega_variable(
    tightened_discipline_for_non_reserve_borrowers,
    'Did the transition tighten balance-of-payments discipline for non-reserve-currency borrowers, as this reading claims?',
    'Compare crisis frequency, conditionality incidence and borrowing spreads for countries issuing in their own currency versus those borrowing in dollars, 1960-2000.',
    'If discipline tightened for the periphery, the arrangement transfers coordination gains to the issuer while concentrating extraction on the periphery; if not, this reading overstates the redistribution.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(tightened_discipline_for_non_reserve_borrowers, empirical, 'Whether the eliminated discipline reappeared for non-reserve borrowers.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gold_fiat_transition_mechanism__creditor_discipline_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gold_tr_t0, gold_fiat_transition_mechanism__creditor_discipline_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(gold_tr_t10, gold_fiat_transition_mechanism__creditor_discipline_reading, theater_ratio, 10, 0.18).
narrative_ontology:measurement(gold_tr_t20, gold_fiat_transition_mechanism__creditor_discipline_reading, theater_ratio, 20, 0.24).
narrative_ontology:measurement(gold_tr_t30, gold_fiat_transition_mechanism__creditor_discipline_reading, theater_ratio, 30, 0.28).
narrative_ontology:measurement(gold_tr_t40, gold_fiat_transition_mechanism__creditor_discipline_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement(gold_tr_t50, gold_fiat_transition_mechanism__creditor_discipline_reading, theater_ratio, 50, 0.35).

% Extraction over time
narrative_ontology:measurement(gold_be_t0, gold_fiat_transition_mechanism__creditor_discipline_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(gold_be_t10, gold_fiat_transition_mechanism__creditor_discipline_reading, base_extractiveness, 10, 0.62).
narrative_ontology:measurement(gold_be_t20, gold_fiat_transition_mechanism__creditor_discipline_reading, base_extractiveness, 20, 0.68).
narrative_ontology:measurement(gold_be_t30, gold_fiat_transition_mechanism__creditor_discipline_reading, base_extractiveness, 30, 0.72).
narrative_ontology:measurement(gold_be_t40, gold_fiat_transition_mechanism__creditor_discipline_reading, base_extractiveness, 40, 0.75).
narrative_ontology:measurement(gold_be_t50, gold_fiat_transition_mechanism__creditor_discipline_reading, base_extractiveness, 50, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(gold_su_t0, gold_fiat_transition_mechanism__creditor_discipline_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(gold_su_t10, gold_fiat_transition_mechanism__creditor_discipline_reading, suppression_requirement, 10, 0.38).
narrative_ontology:measurement(gold_su_t20, gold_fiat_transition_mechanism__creditor_discipline_reading, suppression_requirement, 20, 0.47).
narrative_ontology:measurement(gold_su_t30, gold_fiat_transition_mechanism__creditor_discipline_reading, suppression_requirement, 30, 0.54).
narrative_ontology:measurement(gold_su_t40, gold_fiat_transition_mechanism__creditor_discipline_reading, suppression_requirement, 40, 0.58).
narrative_ontology:measurement(gold_su_t50, gold_fiat_transition_mechanism__creditor_discipline_reading, suppression_requirement, 50, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gold_fiat_transition_mechanism__creditor_discipline_reading, resource_allocation).
narrative_ontology:affects_constraint(gold_fiat_transition_mechanism__creditor_discipline_reading, gold_fiat_transition_mechanism__automatic_constraint_reading).
narrative_ontology:affects_constraint(gold_fiat_transition_mechanism__creditor_discipline_reading, gold_fiat_transition_mechanism__composite_overdetermination_reading).

% DUAL FORMULATION NOTE:
% One kernel (the gold-to-fiat transition) is decomposed into three readings that share a referent but not an epsilon. This creditor-discipline reading authors high epsilon with creditor nations and non-reserve debtors as victims; the automatic-constraint reading authors low epsilon (a material limit relaxed into discretion); the composite-overdetermination reading authors moderate epsilon (several independent changes converging). Because changing the reading changes epsilon, these are separate constraint stories linked by this edge set rather than one story with a framing parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(gold_fiat_transition_mechanism__creditor_discipline_reading, powerful, 0.6).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
