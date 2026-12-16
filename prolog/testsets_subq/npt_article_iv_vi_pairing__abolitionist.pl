% ============================================================================
% CONSTRAINT STORY: npt_article_iv_vi_pairing__abolitionist
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_npt_article_iv_vi_pairing__abolitionist, []).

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
 *   constraint_id: npt_article_iv_vi_pairing__abolitionist
 *   human_readable: NPT Article IV/VI Pairing - Abolitionist Reading
 *   domain: international_law/nuclear_governance
 *
 * SUMMARY:
 *   The NPT's Article IV ('inalienable right' to peaceful use) and Article VI
 *   (disarmament) together form the treaty's central exchange. This story is
 *   the abolitionist reading of that kernel: Article VI is a
 *   complete-disarmament mandate, Article IV cannot be legitimate insofar as
 *   it perpetuates dual-use proliferation risk, and the authoritative sources
 *   are humanitarian law and the weapons-prohibition precedent of the TPNW
 *   rather than the treaty's own discriminatory structure. The reading is
 *   authored as one constraint with a single epsilon, whose referent is the
 *   standing arrangement under contest (the pairing as it operates), assessed
 *   by the abolitionist's own lights. Sibling readings
 *   (nonproliferation_primary, grand_bargain) are separate constraints, not
 *   perspectives folded into this one.
 *
 * KEY AGENTS:
 *   - nuclear_weapon_states_p5: agenda setter and beneficiary (institutional / arbitrage) - holds the arsenals and blocks interpretation
 *   - nuclear_enrichment_suppliers: beneficiary (powerful / mobile) - collects the dual-use market opened by Article IV
 *   - non_nuclear_weapon_states: primary payer (organized / constrained) - renounced and verified, with no enforcement of Article VI
 *   - tpnw_states_parties: payer with an excluded voice (organized / constrained) - normative exit without decision power
 *   - hibakusha_and_test_downwinders: full target (powerless / trapped) - bears bodily harm with no legal lever
 *   - iaea_secretariat: agenda setter (institutional / constrained) - administers verification, cannot enforce disarmament
 *   - international_court_of_justice: analytical observer (institutional / analytical) - interprets the obligation without executing it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(npt_article_iv_vi_pairing__abolitionist, 0.76).
domain_priors:suppression_score(npt_article_iv_vi_pairing__abolitionist, 0.65).
domain_priors:theater_ratio(npt_article_iv_vi_pairing__abolitionist, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__abolitionist, extractiveness, 0.76).
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__abolitionist, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__abolitionist, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__abolitionist, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(npt_article_iv_vi_pairing__abolitionist, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(npt_article_iv_vi_pairing__abolitionist, tangled_rope).
narrative_ontology:human_readable(npt_article_iv_vi_pairing__abolitionist, "NPT Article IV/VI Pairing - Abolitionist Reading").
narrative_ontology:topic_domain(npt_article_iv_vi_pairing__abolitionist, "international_law/nuclear_governance").

domain_priors:requires_active_enforcement(npt_article_iv_vi_pairing__abolitionist).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(npt_article_iv_vi_pairing__abolitionist, 'bdb0ec06-b743-4ae9-99e2-0282e8c1cff2').
narrative_ontology:cs_kernel_codification('bdb0ec06-b743-4ae9-99e2-0282e8c1cff2', fixed_text).
narrative_ontology:cs_authority_grounding('bdb0ec06-b743-4ae9-99e2-0282e8c1cff2', practice).
narrative_ontology:cs_interpretation_layer_present('bdb0ec06-b743-4ae9-99e2-0282e8c1cff2').
narrative_ontology:cs_reading_relation('bdb0ec06-b743-4ae9-99e2-0282e8c1cff2', npt_article_iv_vi_pairing__nonproliferation_primary, forecloses).
narrative_ontology:cs_reading_relation('bdb0ec06-b743-4ae9-99e2-0282e8c1cff2', npt_article_iv_vi_pairing__grand_bargain, influences).
narrative_ontology:cs_axiom('bdb0ec06-b743-4ae9-99e2-0282e8c1cff2', foundational, weapon_possession_categorically_illegal).
narrative_ontology:cs_axiom_status(weapon_possession_categorically_illegal, holdable).
narrative_ontology:cs_axiom_grounding('bdb0ec06-b743-4ae9-99e2-0282e8c1cff2', weapon_possession_categorically_illegal, deontological).
narrative_ontology:cs_axiom('bdb0ec06-b743-4ae9-99e2-0282e8c1cff2', foundational, article_vi_complete_disarmament_duty).
narrative_ontology:cs_axiom_status(article_vi_complete_disarmament_duty, holdable).
narrative_ontology:cs_axiom_grounding('bdb0ec06-b743-4ae9-99e2-0282e8c1cff2', article_vi_complete_disarmament_duty, conventional).
narrative_ontology:cs_axiom('bdb0ec06-b743-4ae9-99e2-0282e8c1cff2', secondary, no_peaceful_military_program_distinction).
narrative_ontology:cs_axiom_status(no_peaceful_military_program_distinction, holdable).
narrative_ontology:cs_axiom_grounding('bdb0ec06-b743-4ae9-99e2-0282e8c1cff2', no_peaceful_military_program_distinction, empirically_contingent).
narrative_ontology:cs_reference_frame('bdb0ec06-b743-4ae9-99e2-0282e8c1cff2', article_vi_complete_disarmament_mandate).
narrative_ontology:cs_drift_state('bdb0ec06-b743-4ae9-99e2-0282e8c1cff2', post_tpnw_entry_into_force, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('bdb0ec06-b743-4ae9-99e2-0282e8c1cff2', '').
narrative_ontology:cs_kernel_id(npt_article_iv_vi_pairing__abolitionist, npt_article_iv_vi_pairing).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(npt_article_iv_vi_pairing__abolitionist, nuclear_weapon_states_p5).
narrative_ontology:constraint_beneficiary(npt_article_iv_vi_pairing__abolitionist, nuclear_enrichment_suppliers).
narrative_ontology:constraint_victim(npt_article_iv_vi_pairing__abolitionist, non_nuclear_weapon_states).
narrative_ontology:constraint_victim(npt_article_iv_vi_pairing__abolitionist, tpnw_states_parties).
narrative_ontology:constraint_victim(npt_article_iv_vi_pairing__abolitionist, hibakusha_and_test_downwinders).
narrative_ontology:constraint_vindicates(npt_article_iv_vi_pairing__abolitionist, nuclear_deterrence_doctrine).
narrative_ontology:constraint_vindicates(npt_article_iv_vi_pairing__abolitionist, inalienable_peaceful_use_right).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the only arsenals the treaty recognizes and controls the consensus procedure through which the pairing is interpreted. Reads Article VI as a step-by-step process conditioned on strategic stability, and Article IV as a guaranteed right extending to the full fuel cycle. Can block any interpretive outcome; Article X withdrawal is legally open and politically nearly costless to it. Nothing in the arrangement can compel it to disarm.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__abolitionist, nuclear_weapon_states_p5, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(npt_article_iv_vi_pairing__abolitionist, nuclear_weapon_states_p5, beneficiary).

% Sells reactors, fuel, enrichment and reprocessing services under the Article IV umbrella. The 'inalienable right' is its commercial charter, while export-control cartels decide which customers qualify. It profits from the ambiguity that a civilian program is also an option on a weapon, and loses if a prohibition norm collapses the dual-use market. Exit is mobile: it can relocate to whichever jurisdiction keeps the market open.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__abolitionist, nuclear_enrichment_suppliers, beneficiary,
    powerful, biographical, mobile, global).

% Renounced the weapons option, accepted IAEA safeguards, and carries the risk of a nuclear exchange it cannot influence. Receives the Article IV technology channel and the security benefit of the nonproliferation norm, but has no mechanism to enforce Article VI. Exit means leaving the treaty and inviting sanctions and pariah status; staying means paying into a bargain with no deadline on the other side.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__abolitionist, non_nuclear_weapon_states, payer,
    organized, generational, constrained, global).

% Signed the prohibition treaty to make possession illegal and to move the legal baseline away from the NPT's discriminatory structure. Remains inside the NPT and bears its costs, pressing the abolitionist reading of Article VI in review conferences where consensus rules let one state block the outcome. In the room, but not in the decision.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__abolitionist, tpnw_states_parties, payer,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(npt_article_iv_vi_pairing__abolitionist, tpnw_states_parties, excluded).

% Carry the bodily consequences of the programs the pairing legitimizes: Hiroshima and Nagasaki survivors, Marshallese, Kazakhstani, Australian, US and Japanese downwinders. They testify in treaty bodies and hold moral authority but no legal lever; the exposure cannot be exited, and their harm is booked as historical accident rather than as a structural cost of the arrangement.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__abolitionist, hibakusha_and_test_downwinders, payer,
    powerless, biographical, trapped, regional).

% Administers safeguards, inspections and the Additional Protocol: the operative machinery that makes the Article IV channel conditional on verification. Its budget and mandates depend on member states including the weapons states, so it can certify compliance but cannot enforce disarmament. This is the seat where the pairing's technical function is real and its political limits are most visible.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__abolitionist, iaea_secretariat, agenda_setter,
    institutional, generational, constrained, global).

% Advisory jurisdiction only, and no case without state consent. Its 1996 opinion found a good-faith obligation to bring disarmament negotiations to a conclusion, which the abolitionist reading cites as authoritative and the weapons states read as non-justiciable. Its authority is interpretive, not operational: it can name the obligation but cannot execute it.
narrative_ontology:constraint_stakeholder(npt_article_iv_vi_pairing__abolitionist, international_court_of_justice, observer,
    institutional, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(npt_article_iv_vi_pairing__abolitionist, nuclear_weapon_states_p5).
narrative_ontology:fixing_cost_class(npt_article_iv_vi_pairing__abolitionist, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates a near-universal restraint norm against acquisition, a verified safeguards system, a civilian nuclear cooperation channel, and a standing disarmament commitment: non-nuclear states forgo the weapons option and accept inspection, and in exchange receive technology access and a promise of elimination.
% TRANSFER_FUNCTION: Moves legitimacy and security from non-nuclear states to the five recognized weapons states, which keep their arsenals while the disarmament obligation stays unenforced; and moves nuclear technology and materials from suppliers to recipients through Article IV, with access allocated by political alignment rather than by the prohibition norm.
% ABSENT_VOICES: Hibakusha and test downwinders, prohibition states' legal argument, and future generations are absent or non-binding in the consensus rooms where the pairing is interpreted. They would argue that a legal framework cannot simultaneously protect a capability as 'peaceful' and treat the weapon it produces as lawful. They appear as testimony, never as decision-makers.
% DISAPPEARANCE_RATIONALE: If the pairing vanished overnight, safeguards commitments and the civilian cooperation regime would have to be renegotiated bilaterally, several states would revisit restraint, and the disarmament commitment would lose its only universal treaty hook. Even on the abolitionist reading that the pairing is discriminatory and insufficient, the nonproliferation and civilian-cooperation arrangements depend on it, so the world would rearrange rather than stay the same.
% FOUNDING_PROBLEM: A world with five nuclear-armed states and a spreading civilian fuel cycle needed a universal framework that would stop further acquisition, share the benefits of nuclear energy, and commit everyone to eventual elimination.
% FOUNDING_PROBLEM_CORROBORATION: The weapons states attest the problem is live and the bargain functioning, which is self-serving testimony from inside the benefiting set. Outside that set, the ICJ's 1996 advisory opinion attests a good-faith obligation to conclude disarmament negotiations, the 2000 and 2010 review conference consensus documents attest agreed benchmarks that were not implemented, and the TPNW preamble attests that the disarmament half is unfulfilled. The nonproliferation half is corroborated as live by the IAEA safeguards record; the disarmament half is corroborated as dead by the same external record. The parties dispute which half defines the arrangement.
narrative_ontology:disappearance_verdict(npt_article_iv_vi_pairing__abolitionist, world_rearranges).
narrative_ontology:founding_problem_status(npt_article_iv_vi_pairing__abolitionist, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(npt_article_iv_vi_pairing__abolitionist, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(npt_article_iv_vi_pairing__abolitionist, 'none', 1).
narrative_ontology:epsilon_provenance(npt_article_iv_vi_pairing__abolitionist, 0.76, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(npt_article_iv_vi_pairing__abolitionist_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(npt_article_iv_vi_pairing__abolitionist, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(npt_article_iv_vi_pairing__abolitionist_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness 0.76 is the abolitionist assessment of the arrangement as it operates: possession is legitimized for five states, Article IV keeps the dual-use channel open, and Article VI has no deadline, no verification and no consequence. Suppression 0.65 records the exit costs that hold the structure together - withdrawal invites sanctions and pariah status, prohibition states face diplomatic pressure, and breakout means war. Theater 0.55 records that the disarmament half is mostly performance: review cycles, action plans and 'step-by-step' language have produced a CTBT that is not in force and no negotiated elimination, while the safeguards half is genuinely operative; the series rises as modernization proceeds and the review process fails (2015, 2022 without consensus). Accessibility collapse 0.5: alternatives exist (TPNW, withdrawal, clandestine breakout) but are all blocked or costly. Resistance 0.45: the humanitarian coalition and TPNW are real and growing pressure that has not displaced the arrangement. The claimed type is tangled_rope because a genuine coordination function (restraint norm, verification, civilian cooperation) and asymmetric extraction are carried by the same structure and held by active enforcement. All temporal metrics share one grid (1968, 1995, 2000, 2010, 2017, 2021, 2025) so no metric is sampled at a point another is not. gain_flow names nuclear_weapon_states_p5 because the extraction demonstrably accrues to the seat that holds the arsenals and controls interpretation; fixing_cost is prohibitive because no outside party can compel the change and the seat's cost of compliance exceeds its benefit.
 *
 * PERSPECTIVAL GAP:
 *   From the weapons states' seat the pairing is a working bargain they built and maintain, and Article VI compliance is a matter of strategic judgment. From the non-nuclear states' seat it is an unenforced promise paid for in advance. From the prohibition states' seat it is a delegitimized but still operative grammar. From the hibakusha seat it is a legal vocabulary that books their harm as accident. The engine computes each seat's classification from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   nuclear_weapon_states_p5 is a declared beneficiary and computes near the beneficiary end despite setting the agenda: it collects the security dividend and the legitimacy of possession, and its arbitrage-grade exit means no exit cost is charged to it. nuclear_enrichment_suppliers is a partial beneficiary: mobile, commercially dependent on the Article IV channel, and not itself a possessor. non_nuclear_weapon_states is a target with constrained exit. tpnw_states_parties is a target with a partial normative exit, which should damp its directionality relative to the non-nuclear states without moving it to the beneficiary side. hibakusha_and_test_downwinders is a full target: powerless, trapped, and not counted in the arrangement's ledger at all. The IAEA seats near symmetric: it administers a real function and is constrained by the same member states. No directionality overrides are authored because beneficiary/victim status plus exit options already express these relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The pairing is claimed as tangled_rope rather than snare because the coordination function is real and actively maintained: acquisition restraint, safeguards, and civilian cooperation solve a genuine collective-action problem. It is not rope either, because the disarmament half is unenforced, the possession asymmetry is legitimized by the same instrument, and the beneficiaries defend that asymmetry procedurally. The mandatrophy is localized in Article VI: its mandate (negotiate elimination) has been subordinated to its function (legitimize possession under deterrence) for the weapons states, while remaining a live normative demand for everyone else. The high theater ratio records that. The arrangement is not a piton because the beneficiaries are concentrated and actively maintain it, and not a pure snare because the coordination function would survive the extraction's removal only with difficulty - which is exactly why the abolitionist reading rejects the framework rather than merely reforming it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_location_bargain_versus_grant,
    'Where is the kernel''s contested commitment located: is the Article IV/VI pairing a reciprocal bargain whose terms are mutually enforceable, or a discriminatory grant that legitimizes possession in exchange for paper promises?',
    'Read the negotiating record, the 1995 indefinite-extension decision, the 2000 and 2010 consensus documents, and the ICJ 1996 opinion against each other: if the pairing is a bargain, breach of Article VI should have consequences for Article IV access; if a grant, Article IV should be unconditional and Article VI non-justiciable, which is exactly what the nonproliferation_primary reading asserts.',
    'On the bargain reading, the abolitionist reading forecloses nonproliferation_primary and influences grand_bargain. On the grant reading, all three readings coexist as competing descriptions of a structure none of them can adjudicate, and the abolitionist claim becomes a rejection of the framework rather than an interpretation of it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_location_bargain_versus_grant, conceptual, 'Location of the kernel disagreement: reciprocal bargain versus discriminatory grant.').

omega_variable(
    npt_sufficiency_versus_complementarity,
    'Does the TPNW supersede the NPT''s disarmament framework, or complement it as a floor?',
    'Track whether prohibition states stay in the NPT, whether the TPNW''s review process displaces the NPT''s, and whether weapons states modify their Article VI interpretation in response to the prohibition norm.',
    'If superseding, the abolitionist claim that the NPT is delegitimized as insufficient is structural and the pairing''s extraction is total; if complementary, the pairing remains the operative coordination and the TPNW is normative pressure on it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(npt_sufficiency_versus_complementarity, conceptual, 'Whether the prohibition treaty supersedes or complements the NPT.').

omega_variable(
    dual_use_separability,
    'Can peaceful nuclear cooperation be separated from weapons capability development, or does the Article IV channel necessarily create a weapons option?',
    'Technical assessment of enrichment and reprocessing capability plus historical conversion cases (Japan, Brazil, Iran, South Korea, South Africa, Libya), tracking which civilian programs converted and under what safeguards intensity.',
    'If inseparable, the abolitionist claim that Article IV is illegitimate when it perpetuates proliferation risk holds structurally and the discrimination cannot be fixed by safeguards alone; if separable, the extraction is confined to the political allocation of access rather than to the technology itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dual_use_separability, empirical, 'Whether civilian and military nuclear capability are technically separable.').

omega_variable(
    customary_legality_of_possession,
    'Has possession become categorically illegal under customary international law, or does the NPT''s de facto legitimacy of the five arsenals still govern?',
    'State practice and opinio juris after the TPNW''s entry into force: UN General Assembly votes, domestic implementing statutes, declarations by weapons states, and whether the ICJ treats the prohibition norm as lex lata or lex ferenda.',
    'If possession is customary-illegal, the abolitionist reading''s foundational axiom holds and the pairing''s legitimation of the five arsenals is void; if not, the pairing remains the operative legal grammar and the axiom is aspirational.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(customary_legality_of_possession, conceptual, 'Whether possession is now categorically illegal or still legally tolerated.').

omega_variable(
    authority_grounding_practice_versus_distributed,
    'Is the NPT''s interpretive authority a practice of the parties (review conferences, IAEA, ICJ) or a distributed field with no authoritative interpreter?',
    'Test whether any body''s interpretation binds: consensus review documents are non-binding, the IAEA interprets only safeguards, the ICJ is advisory, and the Security Council is veto-bound. If no interpretation binds, the distributed framing describes the structure better.',
    'If practice, the interpretation layer absorbs drift without revising the kernel (the abolitionist diagnosis of unfulfilled disarmament); if distributed, the pairing is structurally brittle and the abolitionist reading is one unadjudicable reading among several.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_grounding_practice_versus_distributed, conceptual, 'Whether the NPT has an authoritative interpreter or a distributed interpretive field.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(npt_article_iv_vi_pairing__abolitionist, 1968, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(npt__tr_t1968, npt_article_iv_vi_pairing__abolitionist, theater_ratio, 1968, 0.22).
narrative_ontology:measurement(npt__tr_t1995, npt_article_iv_vi_pairing__abolitionist, theater_ratio, 1995, 0.33).
narrative_ontology:measurement(npt__tr_t2000, npt_article_iv_vi_pairing__abolitionist, theater_ratio, 2000, 0.4).
narrative_ontology:measurement(npt__tr_t2010, npt_article_iv_vi_pairing__abolitionist, theater_ratio, 2010, 0.45).
narrative_ontology:measurement(npt__tr_t2017, npt_article_iv_vi_pairing__abolitionist, theater_ratio, 2017, 0.5).
narrative_ontology:measurement(npt__tr_t2021, npt_article_iv_vi_pairing__abolitionist, theater_ratio, 2021, 0.52).
narrative_ontology:measurement(npt__tr_t2025, npt_article_iv_vi_pairing__abolitionist, theater_ratio, 2025, 0.55).

% Extraction over time
narrative_ontology:measurement(npt__be_t1968, npt_article_iv_vi_pairing__abolitionist, base_extractiveness, 1968, 0.6).
narrative_ontology:measurement(npt__be_t1995, npt_article_iv_vi_pairing__abolitionist, base_extractiveness, 1995, 0.64).
narrative_ontology:measurement(npt__be_t2000, npt_article_iv_vi_pairing__abolitionist, base_extractiveness, 2000, 0.66).
narrative_ontology:measurement(npt__be_t2010, npt_article_iv_vi_pairing__abolitionist, base_extractiveness, 2010, 0.69).
narrative_ontology:measurement(npt__be_t2017, npt_article_iv_vi_pairing__abolitionist, base_extractiveness, 2017, 0.71).
narrative_ontology:measurement(npt__be_t2021, npt_article_iv_vi_pairing__abolitionist, base_extractiveness, 2021, 0.73).
narrative_ontology:measurement(npt__be_t2025, npt_article_iv_vi_pairing__abolitionist, base_extractiveness, 2025, 0.76).

% Suppression requirement over time
narrative_ontology:measurement(npt__su_t1968, npt_article_iv_vi_pairing__abolitionist, suppression_requirement, 1968, 0.4).
narrative_ontology:measurement(npt__su_t1995, npt_article_iv_vi_pairing__abolitionist, suppression_requirement, 1995, 0.5).
narrative_ontology:measurement(npt__su_t2000, npt_article_iv_vi_pairing__abolitionist, suppression_requirement, 2000, 0.54).
narrative_ontology:measurement(npt__su_t2010, npt_article_iv_vi_pairing__abolitionist, suppression_requirement, 2010, 0.58).
narrative_ontology:measurement(npt__su_t2017, npt_article_iv_vi_pairing__abolitionist, suppression_requirement, 2017, 0.62).
narrative_ontology:measurement(npt__su_t2021, npt_article_iv_vi_pairing__abolitionist, suppression_requirement, 2021, 0.64).
narrative_ontology:measurement(npt__su_t2025, npt_article_iv_vi_pairing__abolitionist, suppression_requirement, 2025, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(npt_article_iv_vi_pairing__abolitionist, enforcement_mechanism).
narrative_ontology:affects_constraint(npt_article_iv_vi_pairing__abolitionist, npt_article_iv_vi_pairing__nonproliferation_primary).
narrative_ontology:affects_constraint(npt_article_iv_vi_pairing__abolitionist, npt_article_iv_vi_pairing__grand_bargain).

% DUAL FORMULATION NOTE:
% The IV/VI pairing is one kernel with three live readings: abolitionist (this story), grand_bargain, and nonproliferation_primary. Each is a separate constraint with its own epsilon because the readings disagree about what the pairing IS (a complete-disarmament mandate, a reciprocal exchange, or a nonproliferation instrument), not merely about whether it is good. This reading forecloses nonproliferation_primary and influences grand_bargain; all three share the same treaty text and the same standing arrangement as referent.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
