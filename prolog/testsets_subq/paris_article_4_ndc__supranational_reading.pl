% ============================================================================
% CONSTRAINT STORY: paris_article_4_ndc__supranational_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_paris_article_4_ndc__supranational_reading, []).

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
 *   constraint_id: paris_article_4_ndc__supranational_reading
 *   human_readable: Paris Agreement Article 4 NDC Ratchet (Supranational Reading)
 *   domain: international_climate_governance/treaty_law/political_economy
 *
 * SUMMARY:
 *   Article 4 of the Paris Agreement requires every party to prepare,
 *   communicate, and maintain a nationally determined contribution (NDC), to
 *   pursue domestic mitigation measures with the aim of achieving it, and to
 *   update it with a progression clause that excludes backsliding. This story
 *   instantiates ONE reading of that kernel: the supranational reading, in
 *   which NDCs are binding commitments on a ratcheting trajectory toward net
 *   zero, backed by international accountability. Under this reading the
 *   transparency framework, the global stocktake, the compliance committee,
 *   and the finance commitments form a governance architecture above national
 *   energy policy: states face reputational and financial consequences for
 *   non-compliance, carbon-intensive industry faces regulatory extinction,
 *   and North-South wealth transfers become institutionalized. Sibling
 *   readings of the same text are the sovereigntist reading (NDCs as
 *   voluntary, self-determined pledges preserving energy sovereignty) and the
 *   equity reading (NDCs interpreted through common but differentiated
 *   responsibilities). The readings are not one constraint seen from
 *   different angles: they disagree about legal form, differentiation, and
 *   accountability, and therefore about epsilon, beneficiary structure, and
 *   authority grounding.
 *
 * KEY AGENTS:
 *   - - unfccc_secretariat: administrator of the ratchet (institutional/constrained) â compiles, verifies, and publishes; cannot compel
 *   - - annex_i_developed_parties: finance payer and rule author (institutional/constrained) â bears the deepest targets and the transfer obligation
 *   - - developing_country_parties: declared beneficiary (organized/constrained) â receives finance and technology, submits NDCs and reports
 *   - - climate_vulnerable_states: declared beneficiary and moral claimant (organized/trapped) â no exit from physical exposure
 *   - - clean_energy_finance_sector: transition-rent recipient (powerful/arbitrage) â captures the re-pricing the ratchet induces
 *   - - carbon_intensive_incumbents: declared payer (powerful/constrained) â faces regulatory extinction on immobile assets
 *   - - fossil_exporting_states: declared payer (powerful/constrained) â contests the transition language inside a consensus process
 *   - - subnational_governments: excluded seat (organized/constrained) â no NDC submission right
 *   - - scientific_assessment_bodies: analytical observer (analytical/analytical) â sets the ambition benchmark
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(paris_article_4_ndc__supranational_reading, 0.72).
domain_priors:suppression_score(paris_article_4_ndc__supranational_reading, 0.58).
domain_priors:theater_ratio(paris_article_4_ndc__supranational_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(paris_article_4_ndc__supranational_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(paris_article_4_ndc__supranational_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(paris_article_4_ndc__supranational_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(paris_article_4_ndc__supranational_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(paris_article_4_ndc__supranational_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(paris_article_4_ndc__supranational_reading, tangled_rope).
narrative_ontology:human_readable(paris_article_4_ndc__supranational_reading, "Paris Agreement Article 4 NDC Ratchet (Supranational Reading)").
narrative_ontology:topic_domain(paris_article_4_ndc__supranational_reading, "international_climate_governance/treaty_law/political_economy").

domain_priors:requires_active_enforcement(paris_article_4_ndc__supranational_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(paris_article_4_ndc__supranational_reading, 'dc3e6105-118b-4311-8d65-ad77483c6be0').
narrative_ontology:cs_kernel_codification('dc3e6105-118b-4311-8d65-ad77483c6be0', fixed_text).
narrative_ontology:cs_authority_grounding('dc3e6105-118b-4311-8d65-ad77483c6be0', lineage).
narrative_ontology:cs_interpretation_layer_present('dc3e6105-118b-4311-8d65-ad77483c6be0').
narrative_ontology:cs_reading_relation('dc3e6105-118b-4311-8d65-ad77483c6be0', paris_article_4_ndc__sovereigntist_reading, forecloses).
narrative_ontology:cs_reading_relation('dc3e6105-118b-4311-8d65-ad77483c6be0', paris_article_4_ndc__equity_reading, influences).
narrative_ontology:cs_axiom('dc3e6105-118b-4311-8d65-ad77483c6be0', foundational, ratchet_obligations_bind_party_conduct).
narrative_ontology:cs_axiom_status(ratchet_obligations_bind_party_conduct, holdable).
narrative_ontology:cs_axiom_grounding('dc3e6105-118b-4311-8d65-ad77483c6be0', ratchet_obligations_bind_party_conduct, conventional).
narrative_ontology:cs_axiom('dc3e6105-118b-4311-8d65-ad77483c6be0', foundational, international_accountability_legitimately_constrains_energy_sovereignty).
narrative_ontology:cs_axiom_status(international_accountability_legitimately_constrains_energy_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('dc3e6105-118b-4311-8d65-ad77483c6be0', international_accountability_legitimately_constrains_energy_sovereignty, deontological).
narrative_ontology:cs_reference_frame('dc3e6105-118b-4311-8d65-ad77483c6be0', treaty_based_multilateral_ratchet).
narrative_ontology:cs_drift_state('dc3e6105-118b-4311-8d65-ad77483c6be0', post_glasgow_pact_contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('dc3e6105-118b-4311-8d65-ad77483c6be0', '').
narrative_ontology:cs_kernel_id(paris_article_4_ndc__supranational_reading, paris_article_4_ndc).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(paris_article_4_ndc__supranational_reading, developing_country_parties).
narrative_ontology:constraint_beneficiary(paris_article_4_ndc__supranational_reading, climate_vulnerable_states).
narrative_ontology:constraint_beneficiary(paris_article_4_ndc__supranational_reading, clean_energy_finance_sector).
narrative_ontology:constraint_victim(paris_article_4_ndc__supranational_reading, annex_i_developed_parties).
narrative_ontology:constraint_victim(paris_article_4_ndc__supranational_reading, carbon_intensive_incumbents).
narrative_ontology:constraint_victim(paris_article_4_ndc__supranational_reading, fossil_exporting_states).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the machinery the ratchet depends on: the NDC registry, the technical review of biennial transparency reports, the global stocktake synthesis, and the CMA's agenda. It cannot compel a party or fine one; its power is that it compiles, verifies, and publishes, which is what makes one pledge comparable to another. Its budget and mandate are set by the same parties it reviews, so its room to maneuver narrows whenever a major party treats the process as optional.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__supranational_reading, unfccc_secretariat, agenda_setter,
    institutional, generational, constrained, global).

% Carry the deepest mitigation targets and the finance obligation (the 100 billion dollar goal and the post-2025 NCQG), and host most of the capital markets that price a credible transition signal. They wrote much of the accounting architecture and benefit from it when it works. Withdrawal is legally available after a waiting period, but the economic and diplomatic cost is high; domestically, carbon prices and North-South transfers are the politically expensive part.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__supranational_reading, annex_i_developed_parties, payer,
    institutional, generational, constrained, global).

% Receive adaptation finance, technology support, and an institutionalized claim on Northern resources; in exchange they submit NDCs, report through the same transparency framework, and are expected to peak emissions. Their NDCs are often formally conditional on support, which is leverage and dependency at once: the expectation to decarbonize arrives before the finance does.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__supranational_reading, developing_country_parties, beneficiary,
    organized, generational, constrained, global).

% Small islands, low-lying states, and least-developed countries whose survival is at stake in the mitigation ratchet, and who therefore press hardest for binding obligations and for loss-and-damage finance. They have moral authority disproportionate to their emissions and no exit at all from the physical exposure; their leverage is the legitimacy they lend to, or withhold from, the process.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__supranational_reading, climate_vulnerable_states, beneficiary,
    organized, civilizational, trapped, global).

% Renewable developers, battery and grid firms, and asset managers with net-zero mandates. They do not write the NDCs, but every tightened target, disclosure rule, and carbon price re-prices their competitors' assets and expands their addressable market. They are mobile across jurisdictions and capture the transition rents the ratchet creates.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__supranational_reading, clean_energy_finance_sector, beneficiary,
    powerful, biographical, arbitrage, global).

% Fossil fuel producers, coal-heavy utilities, and energy-intensive manufacturers facing carbon pricing, phase-out language, stranded-asset write-downs, and disclosure regimes. They can relocate some operations, litigate, and lobby against tightening, but their physical assets cannot exit; they bear the regulatory-extinction risk the ratchet names.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__supranational_reading, carbon_intensive_incumbents, payer,
    powerful, biographical, constrained, global).

% Petrostates whose fiscal base depends on continued hydrocarbon exports, and who therefore contest the transition-away-from-fossil-fuels language, the scope of the stocktake, and any sectoral obligation. They are inside the room with veto-like procedural leverage in a consensus process, and they face the ratchet as a slow expropriation of their resource rents.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__supranational_reading, fossil_exporting_states, payer,
    powerful, generational, constrained, global).

% Cities, states, and regions that often adopt deeper targets than their national governments but have no NDC submission seat: the Paris architecture addresses parties only. They work through non-party processes, city networks, and domestic litigation, and cannot hold their national government's NDC accountable in the international forum.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__supranational_reading, subnational_governments, excluded,
    organized, biographical, constrained, national).

% The IPCC and comparable assessment bodies. They set the benchmark against which ambition is judged: each assessment cycle redefines what counts as adequate, but the consensus rule makes their findings slow and negotiated line by line. They do not decide policy and do not collect from it; they supply the evidence the ratchet uses to justify itself.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__supranational_reading, scientific_assessment_bodies, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(paris_article_4_ndc__supranational_reading, clean_energy_finance_sector).
narrative_ontology:fixing_cost_class(paris_article_4_ndc__supranational_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a global-commons collective-action problem that has no world government: it gives states a common accounting framework, a shared ambition benchmark, and a recurring cycle in which pledges can be compared, revised, and defended, so that one state's mitigation can be made conditional on others' observable effort.
% TRANSFER_FUNCTION: Moves money, technology, carbon space, and regulatory risk: finance from developed parties to developing and vulnerable ones; compliance costs from states and carbon-intensive firms toward clean energy and low-carbon producers; and sovereignty from national energy policy toward the collective review process.
% ABSENT_VOICES: Subnational governments, indigenous peoples, and future generations have no NDC submission seat; the first can only lobby from outside, and the last two cannot appear at all. Fossil-exporting states are present but often cast as the obstruction, while the people living on the land targeted for transition finance are rarely in the room.
% DISAPPEARANCE_RATIONALE: If the NDC ratchet vanished overnight, national climate law in many states would persist but the common benchmark, the transparency reports, and the finance claim would fragment. Carbon border measures and club agreements would multiply without a shared accounting standard, vulnerable states would lose the formal claim they hold against major emitters, and transition capital would re-price sharply. The world would not stay the same; arrangements built on the ratchet would have to be rebuilt in some other form.
% FOUNDING_PROBLEM: Climate change is the archetypal global commons externality: no state can solve it alone, no state can be excluded from the benefit of others' mitigation, and there is no world government to enforce a solution. The Paris architecture was built to make credible commitments possible without ceding sovereignty outright: self-determined pledges, common accounting, and an iterative review that raises ambition over time.
% FOUNDING_PROBLEM_CORROBORATION: The physical and economic case is attested from outside the benefiting parties by the IPCC assessment reports and the UNEP Emissions Gap Reports, which independently find the collective-action problem unresolved. Legal scholarship outside the regime's beneficiaries attests the sovereignty-diffusion design of Article 4. Sovereigntist critics corroborate the problem's existence while disputing the remedy, which strengthens the problem claim while weakening the arrangement's justification.
narrative_ontology:disappearance_verdict(paris_article_4_ndc__supranational_reading, world_rearranges).
narrative_ontology:founding_problem_status(paris_article_4_ndc__supranational_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(paris_article_4_ndc__supranational_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(paris_article_4_ndc__supranational_reading, 'none', 1).
narrative_ontology:epsilon_provenance(paris_article_4_ndc__supranational_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(paris_article_4_ndc__supranational_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(paris_article_4_ndc__supranational_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(paris_article_4_ndc__supranational_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type tangled_rope: the arrangement performs genuine coordination (a commons problem with no enforcer, addressed through common accounting, mutual assurance, and iteration) and simultaneously extracts asymmetrically (sovereignty from all parties, finance from developed parties, asset value from carbon-intensive incumbents, regulatory risk transferred to clean-energy capital), and it persists only because it is actively administered. Extractiveness is 0.72 because compliance costs are real and rise with each ratchet cycle; suppression is 0.58 because the coercive force is indirect (transparency, market access, border measures, finance conditionality) rather than a hard legal sanction; theater is 0.44 because the pledge-and-review cycle produces substantial documentation whose delivery lags, though the machinery is not merely performative; accessibility_collapse is 0.55 because exit is legal but slow and costly; resistance is 0.62 because petrostates, carbon-intensive incumbents, and populist governments actively contest tightening. The claim and the metrics are authored independently: the claim is what I believe is structurally true, the metrics what I believe is descriptively true. The suppression_requirement series is authored because enforcement capacity genuinely changed over the interval: the transparency framework, Article 6 rules, the global stocktake, and external trade measures hardened the compliance environment; all three series share one time grid.
 *
 * PERSPECTIVAL GAP:
 *   Seats should diverge strongly. From the secretariat and the clean-energy/finance seat the same structure reads as a working coordination mechanism that pays for itself. From the carbon-intensive incumbent and the fossil-exporting state it reads as enforced expropriation of asset value and fiscal base, dressed as science-based policy. From the climate-vulnerable state it reads as the only legitimate claim they hold against major emitters, and simultaneously as insufficient. From the developed-party seat it reads as a burden accepted for mutual assurance and diplomatic standing. The engine computes these divergent seat classifications from power, exit, and beneficiary/victim declarations; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are developing_country_parties (recipients of institutionalized finance and technology transfers), climate_vulnerable_states (recipients of adaptation finance and the residual mitigation benefit, with the strongest moral claim), and clean_energy_finance_sector (recipients of transition rents and re-priced competitor assets). Declared victims are annex_i_developed_parties (bear the deepest targets and the finance transfer), carbon_intensive_incumbents (bear regulatory-extinction risk on immobile physical assets), and fossil_exporting_states (bear the slow expropriation of resource rents). Developing parties are dual-positioned in reality (they receive transfers and are expected to decarbonize); they are declared once, as beneficiaries, and their compliance burden is described in their stakeholder situation rather than duplicated into the victims array. Directionality follows from exit: the trapped vulnerable states and the constrained incumbents sit nearer the target end than the mobile clean-energy seat, which sits nearer the beneficiary end.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (a commons externality with no enforcer) is live, not dead, so this is not a mandatrophy case and no mandatrophy declaration is made. The test that matters is the piton test: is the NDC machinery largely theatrical? The rising theater ratio (0.44) and the documented gap between pledged and delivered mitigation are real evidence for that hypothesis. But the structural test for a piton is cost-asymmetry without any concentrated beneficiary, and here there are concentrated beneficiaries (transition capital, vulnerable states) and an administrator (the secretariat) with no independent power to change the arrangement. The classification therefore separates: not a piton (there are beneficiaries and real enforcement through non-treaty channels), not a rope (extraction and suppression are substantial), not a pure snare (the commons coordination is genuine), leaving tangled_rope as the honest structural type.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the supranational, sovereigntist, and equity readings located structurally?',
    'Compare the three readings'' stories on the same kernel: the legal-form element (Article 4(2) self-determination versus the Article 4(3), 13, and 15 obligations), the differentiation element (Article 4(4) and CBDR), and the accountability element (the non-punitive Article 15 committee). Whichever element the readings score differently is the location.',
    'If the disagreement is at the legal-form element, the readings are genuinely incompatible accounts of bindingness; if at the differentiation element, the supranational and equity readings may be compatible and the sovereigntist reading is the outlier.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Structural location of the kernel dispute across sibling readings.').

omega_variable(
    sibling_reading_delta,
    'What would the sovereigntist reading change structurally if it were the reading instantiated?',
    'Author the sibling story and diff it against this one: the sovereigntist reading would re-declare state exit options as effectively mobile (withdrawal as a legitimate option), lower suppression and extractiveness, and shift beneficiary structure toward fossil-exporting states and energy consumers.',
    'If the delta concentrates in exit options, the disagreement is about the cost of exit; if it concentrates in beneficiary structure, the disagreement is about who the regime serves.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_delta, conceptual, 'What the sibling sovereignist reading would change structurally.').

omega_variable(
    bindingness_of_substance,
    'Does Article 4''s legal architecture bind conduct or only procedure?',
    'Examine the text and its interpretation by the compliance committee, domestic courts, and international judicial proceedings: whether any body has treated an NDC as a legal obligation of result rather than an obligation to submit and report.',
    'If procedural only, the supranational reading''s binding claim is aspirational and the constraint''s extractiveness operates through reputational and market channels rather than legal ones.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(bindingness_of_substance, empirical, 'Whether NDC obligations bind substance or procedure.').

omega_variable(
    finance_conditionality,
    'Are the North-South transfers real compliance transfers or accounting entries?',
    'Trace the 100 billion dollar goal and the NCQG against independent tallies: grant equivalence, loan shares, and whether transfers actually change developing parties'' NDC conditionalities.',
    'If the transfers are largely loans and re-labeled, the developing-country beneficiary seat is partly a payer seat and the equity reading''s structural claim gains force.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(finance_conditionality, empirical, 'Whether climate finance is a real transfer or accounting.').

omega_variable(
    sanction_reality,
    'Do states actually face financial or reputational sanctions for NDC non-compliance?',
    'Assess the treaty''s own machinery (the compliance committee is facilitative and non-punitive) against indirect costs from trade measures, capital markets, litigation, and reputational indices, and compare NDC delivery against each channel.',
    'If indirect sanctions are doing the work, the constraint''s enforcement is external to the treaty and the supranational reading''s authority claim rests on non-treaty institutions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sanction_reality, empirical, 'Whether accountability is real or facilitative.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(paris_article_4_ndc__supranational_reading, 2015, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pari_tr_t2015, paris_article_4_ndc__supranational_reading, theater_ratio, 2015, 0.22).
narrative_ontology:measurement(pari_tr_t2018, paris_article_4_ndc__supranational_reading, theater_ratio, 2018, 0.27).
narrative_ontology:measurement(pari_tr_t2020, paris_article_4_ndc__supranational_reading, theater_ratio, 2020, 0.31).
narrative_ontology:measurement(pari_tr_t2021, paris_article_4_ndc__supranational_reading, theater_ratio, 2021, 0.33).
narrative_ontology:measurement(pari_tr_t2023, paris_article_4_ndc__supranational_reading, theater_ratio, 2023, 0.38).
narrative_ontology:measurement(pari_tr_t2024, paris_article_4_ndc__supranational_reading, theater_ratio, 2024, 0.41).
narrative_ontology:measurement(pari_tr_t2025, paris_article_4_ndc__supranational_reading, theater_ratio, 2025, 0.44).

% Extraction over time
narrative_ontology:measurement(pari_be_t2015, paris_article_4_ndc__supranational_reading, base_extractiveness, 2015, 0.48).
narrative_ontology:measurement(pari_be_t2018, paris_article_4_ndc__supranational_reading, base_extractiveness, 2018, 0.53).
narrative_ontology:measurement(pari_be_t2020, paris_article_4_ndc__supranational_reading, base_extractiveness, 2020, 0.57).
narrative_ontology:measurement(pari_be_t2021, paris_article_4_ndc__supranational_reading, base_extractiveness, 2021, 0.61).
narrative_ontology:measurement(pari_be_t2023, paris_article_4_ndc__supranational_reading, base_extractiveness, 2023, 0.66).
narrative_ontology:measurement(pari_be_t2024, paris_article_4_ndc__supranational_reading, base_extractiveness, 2024, 0.69).
narrative_ontology:measurement(pari_be_t2025, paris_article_4_ndc__supranational_reading, base_extractiveness, 2025, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(pari_su_t2015, paris_article_4_ndc__supranational_reading, suppression_requirement, 2015, 0.28).
narrative_ontology:measurement(pari_su_t2018, paris_article_4_ndc__supranational_reading, suppression_requirement, 2018, 0.36).
narrative_ontology:measurement(pari_su_t2020, paris_article_4_ndc__supranational_reading, suppression_requirement, 2020, 0.4).
narrative_ontology:measurement(pari_su_t2021, paris_article_4_ndc__supranational_reading, suppression_requirement, 2021, 0.46).
narrative_ontology:measurement(pari_su_t2023, paris_article_4_ndc__supranational_reading, suppression_requirement, 2023, 0.52).
narrative_ontology:measurement(pari_su_t2024, paris_article_4_ndc__supranational_reading, suppression_requirement, 2024, 0.55).
narrative_ontology:measurement(pari_su_t2025, paris_article_4_ndc__supranational_reading, suppression_requirement, 2025, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(paris_article_4_ndc__supranational_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(paris_article_4_ndc__supranational_reading, paris_article_4_ndc__sovereigntist_reading).
narrative_ontology:affects_constraint(paris_article_4_ndc__supranational_reading, paris_article_4_ndc__equity_reading).

% DUAL FORMULATION NOTE:
% Kernel family: Article 4's NDCs are one kernel read three ways. This supranational reading treats the ratchet as binding; the sovereigntist reading treats it as voluntary; the equity reading reads it through CBDR. They share the kernel text but differ in epsilon, beneficiary structure, and authority grounding, so they are three constraints, not one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
