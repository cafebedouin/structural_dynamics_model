% ============================================================================
% CONSTRAINT STORY: paris_article_4_ndc__equity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_paris_article_4_ndc__equity_reading, []).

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
 *   constraint_id: paris_article_4_ndc__equity_reading
 *   human_readable: Article 4 NDC Architecture under the CBDR / Equity Interpretation
 *   domain: international_climate_governance/treaty_law/political_economy
 *
 * SUMMARY:
 *   Article 4 of the Paris Agreement requires every party to submit a
 *   nationally determined contribution and to ratchet it forward. The same
 *   article says NDCs 'apply to all' (4.2), asks developed countries to
 *   'lead' with economy-wide absolute targets (4.4), and supports developing
 *   countries' continued efforts in light of their circumstances. The equity
 *   reading holds that these are not a political balance to be struck case by
 *   case but a structural instruction: the Convention's common but
 *   differentiated responsibilities principle is the interpretive frame, so
 *   every NDC is read against a differentiation requirement between developed
 *   and developing states. Under this reading developed states carry assessed
 *   leadership and transfer obligations, developing states retain
 *   development-shaped policy space, and the equity coalitions that police
 *   the line acquire effective veto power over any ratchet that tries to
 *   override differentiation. This file is ONE reading of the
 *   paris_article_4_ndc kernel; the sibling readings (sovereigntist,
 *   supranational) are separate constraints with their own epsilon and their
 *   own beneficiary structure, linked through network.affects_constraints.
 *
 * KEY AGENTS:
 *   - developed_state_parties: beneficiary in operation, obligation-bearer on paper (institutional/mobile) - keeps flexibility now, would pay assessed transfers under the equity reading
 *   - high_emitting_emerging_economies: beneficiary (powerful/constrained) - holds the developing classification while emitting the most in absolute terms
 *   - developing_state_parties: beneficiary and residual cost-bearer (organized/constrained) - policy space plus unmet finance claims
 *   - least_developed_countries_and_sids: primary target (powerless/trapped) - carries adaptation cost, holds moral authority only
 *   - climate_vulnerable_populations: primary target (powerless/trapped) - absorbs the physical and economic residual
 *   - equity_coalitions: agenda setter (organized/constrained) - enforces differentiation through the consensus veto
 *   - un_climate_secretariat: agenda setter and administrator (institutional/constrained) - runs the registry, transparency and synthesis machinery
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(paris_article_4_ndc__equity_reading, 0.62).
domain_priors:suppression_score(paris_article_4_ndc__equity_reading, 0.55).
domain_priors:theater_ratio(paris_article_4_ndc__equity_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(paris_article_4_ndc__equity_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(paris_article_4_ndc__equity_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(paris_article_4_ndc__equity_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(paris_article_4_ndc__equity_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(paris_article_4_ndc__equity_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(paris_article_4_ndc__equity_reading, tangled_rope).
narrative_ontology:human_readable(paris_article_4_ndc__equity_reading, "Article 4 NDC Architecture under the CBDR / Equity Interpretation").
narrative_ontology:topic_domain(paris_article_4_ndc__equity_reading, "international_climate_governance/treaty_law/political_economy").

domain_priors:requires_active_enforcement(paris_article_4_ndc__equity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(paris_article_4_ndc__equity_reading, 'e2322faa-7ba1-4b11-a47a-f3c33f3cc03a').
narrative_ontology:cs_kernel_codification('e2322faa-7ba1-4b11-a47a-f3c33f3cc03a', fixed_text).
narrative_ontology:cs_authority_grounding('e2322faa-7ba1-4b11-a47a-f3c33f3cc03a', distributed).
narrative_ontology:cs_reading_relation('e2322faa-7ba1-4b11-a47a-f3c33f3cc03a', paris_article_4_ndc__sovereigntist_reading, coexists_with).
narrative_ontology:cs_reading_relation('e2322faa-7ba1-4b11-a47a-f3c33f3cc03a', paris_article_4_ndc__supranational_reading, influences).
narrative_ontology:cs_axiom('e2322faa-7ba1-4b11-a47a-f3c33f3cc03a', foundational, differentiation_is_structural_not_discretionary).
narrative_ontology:cs_axiom_status(differentiation_is_structural_not_discretionary, holdable).
narrative_ontology:cs_axiom_grounding('e2322faa-7ba1-4b11-a47a-f3c33f3cc03a', differentiation_is_structural_not_discretionary, deontological).
narrative_ontology:cs_axiom('e2322faa-7ba1-4b11-a47a-f3c33f3cc03a', secondary, assessed_transfer_obligations_bind_developed_parties).
narrative_ontology:cs_axiom_status(assessed_transfer_obligations_bind_developed_parties, holdable).
narrative_ontology:cs_axiom_grounding('e2322faa-7ba1-4b11-a47a-f3c33f3cc03a', assessed_transfer_obligations_bind_developed_parties, conventional).
narrative_ontology:cs_reference_frame('e2322faa-7ba1-4b11-a47a-f3c33f3cc03a', cbdr_differentiation_framework).
narrative_ontology:cs_drift_state('e2322faa-7ba1-4b11-a47a-f3c33f3cc03a', post_glasgow_universal_ndc_practice, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e2322faa-7ba1-4b11-a47a-f3c33f3cc03a', '').
narrative_ontology:cs_kernel_id(paris_article_4_ndc__equity_reading, paris_article_4_ndc).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(paris_article_4_ndc__equity_reading, developed_state_parties).
narrative_ontology:constraint_beneficiary(paris_article_4_ndc__equity_reading, high_emitting_emerging_economies).
narrative_ontology:constraint_beneficiary(paris_article_4_ndc__equity_reading, developing_state_parties).
narrative_ontology:constraint_victim(paris_article_4_ndc__equity_reading, least_developed_countries_and_sids).
narrative_ontology:constraint_victim(paris_article_4_ndc__equity_reading, climate_vulnerable_populations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(paris_article_4_ndc__equity_reading, developed_state_parties).
narrative_ontology:constraint_victim(paris_article_4_ndc__equity_reading, developing_state_parties).
narrative_ontology:constraint_vindicates(paris_article_4_ndc__equity_reading, common_but_differentiated_responsibilities).
narrative_ontology:constraint_vindicates(paris_article_4_ndc__equity_reading, historical_responsibility_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Industrialized parties with the largest cumulative emissions and the highest capacity. Their NDCs are self-determined and their finance commitments are negotiated rather than assessed, so they keep room to pace their own decarbonization while holding the economic advantage built on historical emissions. Article 4.4 asks them to lead with economy-wide absolute targets and Article 9 asks them to provide finance; under the equity reading those would become quantified, assessed obligations. Exit from the arrangement is available in practice: alternative venues (minilateral clubs, border adjustment, bilateral deals) exist, and withdrawal has already been exercised once at real but survivable reputational cost.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__equity_reading, developed_state_parties, beneficiary,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(paris_article_4_ndc__equity_reading, developed_state_parties, payer).

% Large emerging economies holding the developing classification while containing the world's biggest absolute emitters. They defend annex-based differentiation, cite per-capita emissions and development need, and condition ambition on finance and technology transfer. The classification buys policy space and a standing claim on transfers; leaving the arrangement would forfeit the finance channel and expose their exports to trade measures, so they stay and negotiate over the interpretation instead.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__equity_reading, high_emitting_emerging_economies, beneficiary,
    powerful, generational, constrained, global).

% The broad non-Annex I bloc. Differentiation preserves their development space and gives them standing to demand support, while climate impacts and the rising pressure to raise mitigation ambition land on them inside the same arrangement. Their pledges are frequently conditional on finance, and their exit options are limited by dependence on that finance and on export markets.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__equity_reading, developing_state_parties, beneficiary,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(paris_article_4_ndc__equity_reading, developing_state_parties, payer).

% Low-emitting, high-vulnerability states and island coalitions. They carry adaptation costs now and hold moral weight but little material leverage. They argue for high ambition and for a differentiation that does not let major emitters off, and they are often last in line for finance. Leaving is not available: their territory is the thing at stake, so they stay and trade political support for adaptation provisions.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__equity_reading, least_developed_countries_and_sids, payer,
    powerless, generational, trapped, global).

% People in low-lying, drought-exposed and heat-exposed regions who absorb the physical and economic cost of the gap between pledged and adequate mitigation. They appear in the negotiations only indirectly, through states and observer organizations. Individual migration is available to some; exit from the climate system is not, and communities and the states they live in cannot relocate.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__equity_reading, climate_vulnerable_populations, payer,
    powerless, generational, trapped, local).

% Negotiating blocs that make differentiation the price of consensus. Because decisions are taken by consensus, they can block rules that would override the developed/developing distinction; that blocking power is the mechanism by which the equity reading is enforced in practice. Member states can switch blocs, but the leverage depends on the coalition holding together, and the coalition's own members differ on how far differentiation should shield ambition.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__equity_reading, equity_coalitions, agenda_setter,
    organized, generational, constrained, global).

% Administers the NDC registry, the transparency reporting system and the synthesis products that aggregate pledges. It does not adjudicate differentiation and has no enforcement power, but its synthesis work makes the aggregate ambition gap visible and its mandate and budget depend on the parties it serves.
narrative_ontology:constraint_stakeholder(paris_article_4_ndc__equity_reading, un_climate_secretariat, agenda_setter,
    institutional, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(paris_article_4_ndc__equity_reading, diffuse).
narrative_ontology:fixing_cost_class(paris_article_4_ndc__equity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a collective-action problem with unequal capacity and unequal historical contribution: it gives every state a common pledge-and-review frame so mitigation is comparable and aggregate, allocates effort by responsibility and capacity so low-capacity states can participate without abandoning development, and offers high-vulnerability states a claim on support in exchange for their participation.
% TRANSFER_FUNCTION: Moves mitigation effort, finance and technology across states. In the standing arrangement the largest actual transfer runs as risk: the cost of the gap between pledged and adequate mitigation lands on climate-vulnerable states and populations. Under the equity reading the intended transfer runs from developed states to developing states as assessed finance and technology, and from the global ratchet back to national policy space for developing states.
% ABSENT_VOICES: Climate-vulnerable populations speak only through states and observer organizations; future generations have no seat at all; fossil-fuel workers and communities are represented only through their governments' energy ministries. The objectors who are structurally absent from the room are those who would ask for mitigation rather than differentiation.
% DISAPPEARANCE_RATIONALE: If the Article 4 NDC architecture vanished overnight, every party's pledge, the registry, the transparency reports and the stocktake cycle would go with it, and finance negotiations would lose their anchor. Domestic climate law would survive in places (an emissions trading system here, state-level programs there, a peaking target elsewhere), but the comparable-pledge architecture would have to be rebuilt, and the differentiation dispute would simply relocate to whatever replaced it.
% FOUNDING_PROBLEM: The 1992 Convention faced a collective-action problem with radically unequal contributions and capacities: how to commit every state to mitigation without freezing development in poor states. Article 4's NDC architecture added the second half of the problem: after annex-based quantified targets left the largest emitters outside, how to universalize participation while preserving differentiation.
% FOUNDING_PROBLEM_CORROBORATION: Equity coalitions and the LDC/SIDS groups attest that the differentiation problem is live and has been eroded in practice; developed-state parties attest that it is substantially solved and that universal participation is the achievement worth protecting. From outside the benefiting parties, the UNEP Emissions Gap Report, the Climate Action Tracker consortium and the UNFCCC synthesis reports attest an ongoing ambition gap against the temperature goal. No beneficiary-independent source attests that the differentiation dispute is settled.
narrative_ontology:disappearance_verdict(paris_article_4_ndc__equity_reading, world_rearranges).
narrative_ontology:founding_problem_status(paris_article_4_ndc__equity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(paris_article_4_ndc__equity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(paris_article_4_ndc__equity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(paris_article_4_ndc__equity_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(paris_article_4_ndc__equity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(paris_article_4_ndc__equity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(paris_article_4_ndc__equity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for the standing arrangement under contest (the universal NDC architecture as operated), assessed from the equity reading's own seat, not for the arrangement the reading would put in place. Interval 0-30 spans 1992 (Convention adoption) to 2022 (post-Glasgow implementation), with the shared six-point grid at 0/6/12/18/24/30. Extractiveness 0.62: the arrangement does real coordinating work (comparable pledges, a shared temperature goal, a transparency system), but the residual between pledged and adequate mitigation is left to the parties least responsible for it, and differentiation is discretionary rather than structural. Suppression 0.55: no state is coerced, but the consensus rule, the conditionality of finance and the cost of exit constrain the vulnerable more than the powerful, and that pressure has risen as universal obligation-setting displaced annex-based differentiation. Theater 0.55: the pledge-and-review cycle produces real information and real naming, while announcement, registration and synthesis absorb a large share of the effort that would otherwise go to mitigation. Accessibility collapse 0.40: alternatives (annex-based targets, minilateral clubs, border adjustment, litigation) remain available, so this architecture is not the only path. Resistance 0.65: differentiation claims are fought from both sides, by developed states seeking flexibility and by vulnerable states seeking ambition. The claim (tangled_rope) and the metrics are authored independently: the claim records the structural judgment that this is genuine coordination carrying asymmetric distribution; the metrics record how much extraction and theater are actually present.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently. Developed-state parties sit near the beneficiary end on the standing arrangement (self-determined pledges, retained economic advantage) while carrying the largest declared obligations, so their directionality is the most reading-dependent of any seat. High-emitting emerging economies sit close to beneficiary with constrained exit: policy space and a finance claim on one side, exposure to trade measures and stocktake ambition pressure on the other. LDC/SIDS parties and vulnerable populations sit near the full-target end: they bear impacts, receive less finance than they need, and hold only moral leverage. Equity coalitions sit between - they hold the veto that makes the equity reading enforceable, which is itself a benefit they draw from the arrangement.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where the standing arrangement's avoided obligations and retained policy space actually accrue: developed-state parties (historical advantage, unenforceable pledges, negotiated rather than assessed finance), high-emitting emerging economies (developing classification with the largest absolute emissions), and developing-state parties (development space plus a finance claim). Victims are declared where the unallocated cost lands: LDC/SIDS parties and climate-vulnerable populations. Developed parties also carry the secondary payer role because under the equity reading they would hold assessed transfer obligations; the primary beneficiary role describes the standing arrangement, the secondary payer role describes the reading's program. That split is already encoded in the role structure, so no directionality override is declared: the derivation from beneficiary/victim declarations plus exit options separates these positions without one.
 *
 * MANDATROPHY ANALYSIS:
 *   The equity interpretation can be mislabeled in both directions. Read as pure coordination, it looks like functional differentiation that lets low-capacity states join; the extraction it carries - the shield it gives the largest emitters, the veto it gives coalitions, the residual burden on the vulnerable - disappears from view. Read as pure extraction, it looks like a rent-seeking shield; the genuine coordination function (participation by low-capacity states, a shared effort metric, an adaptation claim for those bearing impacts) disappears instead. The tangled_rope claim holds both: real coordination distributed asymmetrically. The mandate is not atrophied - the differentiation norm is still actively enforced through consensus politics and still delivers real participation benefits. The receipt surface is authored independently: gain_flow is diffuse because the avoided-mitigation rent accrues across every high-emitting economy regardless of annex classification, while the extraction's incidence is concentrated on the vulnerable. That combination (diffuse capture with prohibitive fixing cost) is piton-adjacent on the receipt cell reading, but the constraint is not a piton: the coordination function is live, the beneficiaries actively maintain the arrangement, and the payers resist it enough that the conflict is ongoing rather than inert.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This file is one reading (equity_reading) of the paris_article_4_ndc kernel: where exactly does the disagreement with the sibling readings sit - in what the text means, or in who has authority to interpret it?',
    'Code each reading''s axioms, reference frame and drift state against the others; if the equity and sovereigntist readings share an authority premise and differ only on differentiation strictness, while the supranational reading differs on authority, the disagreement is two-dimensional.',
    'If the disagreement is over the locus of authority rather than over the text''s meaning, the kernel decomposes along two axes (differentiation strictness x authority locus) and the three readings are not points on a single line; family-level analysis would then be more informative than pairwise comparison.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the equity reading diverges from its sibling readings of the same kernel.').

omega_variable(
    sibling_structural_delta,
    'What would the sibling readings change structurally if a party adopted them instead?',
    'Author the sibling stories and diff the structural fields: the sovereigntist reading would drop active enforcement of differentiation and move equity coalitions from agenda setter toward excluded; the supranational reading would make the ratchet binding and push developed and developing parties toward symmetric accountability, collapsing the differentiation-based beneficiary structure.',
    'If the sibling readings keep the same beneficiary structure despite opposite authority claims, the kernel''s extraction is located in the architecture rather than in the reading, and reading-level decomposition is less informative than family-level analysis.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sibling_structural_delta, conceptual, 'Structural consequences of the sibling readings.').

omega_variable(
    annex_binary_adequacy,
    'Is the two-category developed/developing distinction, rooted in 1992 annexes, still an adequate proxy for responsibility and capacity, given that the largest absolute emitter is classified as developing while per-capita and historical gaps remain wide?',
    'Compare cumulative-emission shares, per-capita emissions and capacity indicators; test whether a gradient formula reproduces the same equity ranking without the binary.',
    'If the binary is a poor proxy, the equity reading''s structural distinction carries distributional error in both directions - over-shielding large emerging emitters and under-crediting poor states - which raises effective extraction under the equity reading''s own criterion.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(annex_binary_adequacy, empirical, 'Whether the annex binary still tracks responsibility and capacity.').

omega_variable(
    equity_veto_enforcement_status,
    'Is the equity norm actually enforced by coalition veto power, or is the veto mostly rhetorical while the ratchet proceeds?',
    'Trace consensus-blocking instances (market mechanism rules, fossil-fuel language, adaptation finance) and measure how often differentiation claims changed an outcome versus being recorded and absorbed.',
    'If the veto is weak, requires_active_enforcement should be lower and the constraint drifts toward an inert, theatrically maintained norm rather than a live tangled structure - which would change the classification materially.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(equity_veto_enforcement_status, empirical, 'Whether the equity norm''s enforcement is real or performative.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(paris_article_4_ndc__equity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pari_tr_t0, paris_article_4_ndc__equity_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(pari_tr_t6, paris_article_4_ndc__equity_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement(pari_tr_t12, paris_article_4_ndc__equity_reading, theater_ratio, 12, 0.35).
narrative_ontology:measurement(pari_tr_t18, paris_article_4_ndc__equity_reading, theater_ratio, 18, 0.45).
narrative_ontology:measurement(pari_tr_t24, paris_article_4_ndc__equity_reading, theater_ratio, 24, 0.5).
narrative_ontology:measurement(pari_tr_t30, paris_article_4_ndc__equity_reading, theater_ratio, 30, 0.55).

% Extraction over time
narrative_ontology:measurement(pari_be_t0, paris_article_4_ndc__equity_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(pari_be_t6, paris_article_4_ndc__equity_reading, base_extractiveness, 6, 0.42).
narrative_ontology:measurement(pari_be_t12, paris_article_4_ndc__equity_reading, base_extractiveness, 12, 0.45).
narrative_ontology:measurement(pari_be_t18, paris_article_4_ndc__equity_reading, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(pari_be_t24, paris_article_4_ndc__equity_reading, base_extractiveness, 24, 0.57).
narrative_ontology:measurement(pari_be_t30, paris_article_4_ndc__equity_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(pari_su_t0, paris_article_4_ndc__equity_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(pari_su_t6, paris_article_4_ndc__equity_reading, suppression_requirement, 6, 0.35).
narrative_ontology:measurement(pari_su_t12, paris_article_4_ndc__equity_reading, suppression_requirement, 12, 0.4).
narrative_ontology:measurement(pari_su_t18, paris_article_4_ndc__equity_reading, suppression_requirement, 18, 0.46).
narrative_ontology:measurement(pari_su_t24, paris_article_4_ndc__equity_reading, suppression_requirement, 24, 0.5).
narrative_ontology:measurement(pari_su_t30, paris_article_4_ndc__equity_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(paris_article_4_ndc__equity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(paris_article_4_ndc__equity_reading, paris_article_4_ndc__sovereigntist_reading).
narrative_ontology:affects_constraint(paris_article_4_ndc__equity_reading, paris_article_4_ndc__supranational_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposed from the single colloquial claim 'NDCs mean X'. The kernel paris_article_4_ndc supports at least three structurally distinct readings with different epsilon, different beneficiary sets and different authority loci: equity (differentiation is structural, authority stays with the parties and their coalitions), sovereigntist (pledges are voluntary and self-determined, authority stays with the state), supranational (pledges are binding on a ratcheting trajectory, authority migrates to international accountability). Per the epsilon-invariance principle these are separate stories, not one story with an observer parameter; they are linked here rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
