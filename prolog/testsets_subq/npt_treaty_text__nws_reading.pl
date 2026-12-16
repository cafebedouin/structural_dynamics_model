% ============================================================================
% CONSTRAINT STORY: npt_treaty_text__nws_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_npt_treaty_text__nws_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: npt_treaty_text__nws_reading
 *   human_readable: NPT Non-Proliferation Core with Aspirational Article VI Disarmament (NWS Reading)
 *   domain: international_law/arms_control/treaty_interpretation
 *
 * SUMMARY:
 *   The NPT's non-proliferation core is operationalized through IAEA
 *   safeguards, export controls, and Security Council-backed compliance
 *   pressure on non-nuclear-weapon states. In this reading, Article VI's
 *   disarmament language is a long-term aspiration whose timing and
 *   implementation remain with the nuclear-weapon states, while NNWS bear
 *   binding verification obligations. The arrangement has a genuine
 *   coordination function -- reducing the number of nuclear-armed states and
 *   providing a trusted verification framework -- but it also concentrates
 *   interpretive authority and security benefit in the NWS. The claimed type
 *   is tangled_rope because coordination and asymmetric extraction coexist;
 *   the metrics are authored independently and describe substantial
 *   extractiveness and moderate-to-high suppression.
 *
 * KEY AGENTS:
 *   - nuclear_weapon_states: agenda-setter and beneficiary (institutional/arbitrage) -- interpretive control of Article VI
 *   - non_nuclear_weapon_states: primary payer (organized/constrained) -- safeguards obligations without reciprocal enforcement
 *   - iaea_secretariat: safeguards administrator (institutional/constrained) -- verification capacity concentrated on horizontal proliferation
 *   - nuclear_supplier_group: export-control enforcer (organized/constrained)
 *   - disarmament_coalition: excluded claimant (organized/constrained)
 *   - international_court_of_justice: analytical observer (institutional/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(npt_treaty_text__nws_reading, 0.8).
domain_priors:suppression_score(npt_treaty_text__nws_reading, 0.68).
domain_priors:theater_ratio(npt_treaty_text__nws_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(npt_treaty_text__nws_reading, extractiveness, 0.8).
narrative_ontology:constraint_metric(npt_treaty_text__nws_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(npt_treaty_text__nws_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(npt_treaty_text__nws_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(npt_treaty_text__nws_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(npt_treaty_text__nws_reading, tangled_rope).
narrative_ontology:human_readable(npt_treaty_text__nws_reading, "NPT Non-Proliferation Core with Aspirational Article VI Disarmament (NWS Reading)").
narrative_ontology:topic_domain(npt_treaty_text__nws_reading, "international_law/arms_control/treaty_interpretation").

domain_priors:requires_active_enforcement(npt_treaty_text__nws_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(npt_treaty_text__nws_reading, '0dfb454a-41a5-4dc3-9cfc-8fed2a846dec').
narrative_ontology:cs_kernel_codification('0dfb454a-41a5-4dc3-9cfc-8fed2a846dec', fixed_text).
narrative_ontology:cs_authority_grounding('0dfb454a-41a5-4dc3-9cfc-8fed2a846dec', extraction).
narrative_ontology:cs_interpretation_layer_present('0dfb454a-41a5-4dc3-9cfc-8fed2a846dec').
narrative_ontology:cs_reading_relation('0dfb454a-41a5-4dc3-9cfc-8fed2a846dec', npt_treaty_text__nnws_reading, forecloses).
narrative_ontology:cs_reading_relation('0dfb454a-41a5-4dc3-9cfc-8fed2a846dec', npt_treaty_text__withdrawal_threshold_reading, influences).
narrative_ontology:cs_axiom('0dfb454a-41a5-4dc3-9cfc-8fed2a846dec', foundational, nonproliferation_obligations_bind_nnws_operationally).
narrative_ontology:cs_axiom_status(nonproliferation_obligations_bind_nnws_operationally, holdable).
narrative_ontology:cs_axiom_grounding('0dfb454a-41a5-4dc3-9cfc-8fed2a846dec', nonproliferation_obligations_bind_nnws_operationally, conventional).
narrative_ontology:cs_axiom('0dfb454a-41a5-4dc3-9cfc-8fed2a846dec', foundational, article_vi_disarmament_is_progressive_aspiration).
narrative_ontology:cs_axiom_status(article_vi_disarmament_is_progressive_aspiration, holdable).
narrative_ontology:cs_axiom_grounding('0dfb454a-41a5-4dc3-9cfc-8fed2a846dec', article_vi_disarmament_is_progressive_aspiration, conventional).
narrative_ontology:cs_created_at('0dfb454a-41a5-4dc3-9cfc-8fed2a846dec', '').
narrative_ontology:cs_kernel_id(npt_treaty_text__nws_reading, npt_treaty_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(npt_treaty_text__nws_reading, nuclear_weapon_states).
narrative_ontology:constraint_victim(npt_treaty_text__nws_reading, non_nuclear_weapon_states).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Are recognized nuclear-weapon states under the treaty, interpret Article VI's timing language, and condition disarmament steps on strategic stability. They retain nuclear arsenals while NNWS accept safeguards, and they shape IAEA budgets and review-conference outcomes.
narrative_ontology:constraint_stakeholder(npt_treaty_text__nws_reading, nuclear_weapon_states, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(npt_treaty_text__nws_reading, nuclear_weapon_states, beneficiary).

% Forgo nuclear weapons, accept IAEA safeguards and inspections, and remain dependent on security guarantees or alliances. They can invoke Article X withdrawal but face diplomatic, economic, and security costs; their Article VI expectations have no enforcement channel.
narrative_ontology:constraint_stakeholder(npt_treaty_text__nws_reading, non_nuclear_weapon_states, payer,
    organized, generational, constrained, global).

% Administers safeguards, verifies declared nuclear material, and reports to the Board of Governors. Its safeguards budget and inspection capacity are overwhelmingly directed at NNWS horizontal-proliferation verification, while NWS facilities and disarmament monitoring fall outside comparable routine inspection.
narrative_ontology:constraint_stakeholder(npt_treaty_text__nws_reading, iaea_secretariat, agenda_setter,
    institutional, generational, constrained, global).

% Coordinates export controls and technology denial to prevent proliferation. Its restrictions reinforce the NPT's non-proliferation core but also entrench the divide between nuclear possessors and non-possessors.
narrative_ontology:constraint_stakeholder(npt_treaty_text__nws_reading, nuclear_supplier_group, agenda_setter,
    organized, generational, constrained, global).

% Includes NNWS delegations, the Non-Aligned Movement, and civil-society campaigns that read Article VI as a binding obligation. They speak in review conferences and treaty meetings but cannot compel NWS compliance or access comparable enforcement institutions.
narrative_ontology:constraint_stakeholder(npt_treaty_text__nws_reading, disarmament_coalition, excluded,
    organized, generational, constrained, global).

% Provides advisory opinions on treaty obligations, including nuclear weapons questions, but its opinions lack direct enforcement. It is an analytical seat that can name legal obligations without changing the operational asymmetry.
narrative_ontology:constraint_stakeholder(npt_treaty_text__nws_reading, international_court_of_justice, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(npt_treaty_text__nws_reading, nuclear_weapon_states).
narrative_ontology:fixing_cost_class(npt_treaty_text__nws_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared non-proliferation norm, a verified safeguards system, and a diplomatic framework that reduces the number of nuclear-armed states and makes proliferation visible.
% TRANSFER_FUNCTION: Moves security restraint and verification burdens from NNWS to the NPT regime while leaving nuclear arsenals with NWS; transfers interpretive authority and security benefit toward NWS, and transfers inspection and compliance costs onto NNWS.
% ABSENT_VOICES: The NNWS disarmament coalition and civil-society observers argue Article VI is binding and that the bargain is conditioned on disarmament; they are present in review conferences but excluded from enforcement decisions. Would-be nuclear states outside the treaty are also absent from the safeguards bargain.
% DISAPPEARANCE_RATIONALE: Without the NPT and its safeguards/export-control network, NNWS would face different security calculations, the IAEA's verification mandate would change, and NWS would lose a central legitimacy framework. The likely result is not a single stable order but a rearrangement toward more proliferation risk and ad hoc security arrangements.
% FOUNDING_PROBLEM: Prevent the spread of nuclear weapons after 1945 while managing the existing nuclear arsenals and creating a verification framework for peaceful nuclear cooperation.
% FOUNDING_PROBLEM_CORROBORATION: NWS governments and IAEA safeguards reporting attest that the non-proliferation problem remains live. NNWS delegations, the Non-Aligned Movement, and disarmament NGOs attest that the founding bargain included disarmament and that the NWS reading is a later interpretive narrowing. No party outside the NWS beneficiary set corroborates the claim that Article VI is merely aspirational; the ICJ has treated Article VI as an obligation, though without enforcement.
narrative_ontology:disappearance_verdict(npt_treaty_text__nws_reading, world_rearranges).
narrative_ontology:founding_problem_status(npt_treaty_text__nws_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(npt_treaty_text__nws_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(npt_treaty_text__nws_reading, 'none', 1).
narrative_ontology:epsilon_provenance(npt_treaty_text__nws_reading, 0.8, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(npt_treaty_text__nws_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(npt_treaty_text__nws_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(npt_treaty_text__nws_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.80) because the treaty's obligations are asymmetric: NNWS accept safeguards and forgo weapons while NWS retain arsenals and face no comparable enforcement. Suppression (0.68) is moderate-high because exit via Article X is legally available but costly; IAEA verification and export controls make noncompliance visible and punishable. Theater ratio (0.45) reflects the review-conference cycle, where Article VI is repeatedly reaffirmed in language without operational enforcement. Accessibility collapse (0.52) and resistance (0.58) reflect that alternatives -- withdrawal, nuclear pursuit, alternative security arrangements -- remain imaginable but constrained, and that NNWS and civil society actively contest the reading. The claim (tangled_rope) and the metrics are independent: the engine may compute a more extractive seat-level type, which is the measurement of interest.
 *
 * PERSPECTIVAL GAP:
 *   From the NWS seat, the treaty is a successful non-proliferation regime with Article VI as progressive implementation; from the NNWS payer seat, it is a conditional bargain whose disarmament side is unenforced; from the IAEA seat, it is a technical verification mandate with a budget that follows the non-proliferation mandate. The engine computes these seat-level differences from power, exit, and role data.
 *
 * DIRECTIONALITY LOGIC:
 *   NWS are declared beneficiaries and occupy the agenda-setter seat with arbitrage-grade exit; their d sits near the beneficiary end. NNWS are declared victims and occupy the payer seat with constrained exit; their d sits near the target end. The IAEA secretariat is an agenda-setter but not a declared beneficiary; its d is intermediate. The disarmament coalition is excluded rather than seated as a target; its exclusion is part of the enforcement asymmetry. No directionality overrides are needed because the beneficiary/victim declarations and exit options already differentiate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The non-proliferation mandate is live: horizontal proliferation risk and verification needs persist. The disarmament mandate has atrophied into review-conference language without enforcement. This reading treats that atrophy as stable rather than as a defect. The classification prevents mislabeling the regime as pure coordination: the safeguards and export-control machinery are real, but they operate alongside an asymmetric interpretive order. If the non-proliferation function also decayed while review rituals continued, the constraint would drift toward piton; if Article VI were made enforceable, the extraction would fall and the arrangement would move toward rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_npt_treaty_text_nws_reading,
    'This constraint is one reading of kernel npt_treaty_text (nws_reading). What structural differences would sibling readings nnws_reading and withdrawal_threshold_reading produce?',
    'Author and compare the sibling constraint stories; trace each reading''s Article II/III/IV/VI/X commitments, beneficiary sets, and enforcement mechanisms.',
    'If nnws_reading prevails, Article VI becomes a binding obligation and directionality shifts toward NWS as targets; if withdrawal_threshold_reading prevails, Article X exit options for NNWS change and the suppression metric must be re-read.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_npt_treaty_text_nws_reading, conceptual, 'Committer-frame under-determination across NPT treaty readings.').

omega_variable(
    article_vi_early_date_ambiguity,
    'Does Article VI''s ''at an early date'' create a measurable temporal obligation or only a good-faith aspiration?',
    'Review the negotiating record, ICJ advisory opinion, subsequent Review Conference commitments, and state practice; compare NWS and NNWS legal interpretations.',
    'If binding, the NWS reading''s asymmetry is substantially extractive and possibly snare-like; if aspirational, the arrangement remains a tangled coordination/extraction hybrid.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(article_vi_early_date_ambiguity, conceptual, 'Enforceability of Article VI''s timing language.').

omega_variable(
    iaea_safeguards_budget_incidence,
    'How much IAEA safeguards capacity is allocated to NNWS horizontal-proliferation verification versus NWS facilities or disarmament monitoring?',
    'Analyze IAEA budget documents, safeguards expenditure categories, Board of Governors reports, and inspection statistics by state category.',
    'Concentration on NNWS supports the high-extraction reading; comparable NWS monitoring or disarmament verification would lower the asymmetry.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(iaea_safeguards_budget_incidence, empirical, 'Distribution of safeguards resources across NPT state categories.').

omega_variable(
    article_vi_enforcement_absence,
    'Is there any institutional mechanism capable of enforcing Article VI disarmament obligations against NWS?',
    'Map ICJ jurisdiction, UN Security Council practice, review-conference decisions, and any bilateral or multilateral verification arrangements.',
    'If none exists, the NWS reading''s suppression and extraction are high; if a mechanism exists but is unused, the classification shifts toward piton or contested enforcement.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(article_vi_enforcement_absence, empirical, 'Enforceability of disarmament obligations.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(npt_treaty_text__nws_reading, 0, 56).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(npt__tr_t0, npt_treaty_text__nws_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(npt__tr_t10, npt_treaty_text__nws_reading, theater_ratio, 10, 0.24).
narrative_ontology:measurement(npt__tr_t20, npt_treaty_text__nws_reading, theater_ratio, 20, 0.3).
narrative_ontology:measurement(npt__tr_t30, npt_treaty_text__nws_reading, theater_ratio, 30, 0.36).
narrative_ontology:measurement(npt__tr_t40, npt_treaty_text__nws_reading, theater_ratio, 40, 0.41).
narrative_ontology:measurement(npt__tr_t56, npt_treaty_text__nws_reading, theater_ratio, 56, 0.45).

% Extraction over time
narrative_ontology:measurement(npt__be_t0, npt_treaty_text__nws_reading, base_extractiveness, 0, 0.58).
narrative_ontology:measurement(npt__be_t10, npt_treaty_text__nws_reading, base_extractiveness, 10, 0.64).
narrative_ontology:measurement(npt__be_t20, npt_treaty_text__nws_reading, base_extractiveness, 20, 0.69).
narrative_ontology:measurement(npt__be_t30, npt_treaty_text__nws_reading, base_extractiveness, 30, 0.73).
narrative_ontology:measurement(npt__be_t40, npt_treaty_text__nws_reading, base_extractiveness, 40, 0.77).
narrative_ontology:measurement(npt__be_t56, npt_treaty_text__nws_reading, base_extractiveness, 56, 0.8).

% Suppression requirement over time
narrative_ontology:measurement(npt__su_t0, npt_treaty_text__nws_reading, suppression_requirement, 0, 0.48).
narrative_ontology:measurement(npt__su_t10, npt_treaty_text__nws_reading, suppression_requirement, 10, 0.54).
narrative_ontology:measurement(npt__su_t20, npt_treaty_text__nws_reading, suppression_requirement, 20, 0.59).
narrative_ontology:measurement(npt__su_t30, npt_treaty_text__nws_reading, suppression_requirement, 30, 0.63).
narrative_ontology:measurement(npt__su_t40, npt_treaty_text__nws_reading, suppression_requirement, 40, 0.66).
narrative_ontology:measurement(npt__su_t56, npt_treaty_text__nws_reading, suppression_requirement, 56, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(npt_treaty_text__nws_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(npt_treaty_text__nws_reading, npt_treaty_text__nnws_reading).
narrative_ontology:affects_constraint(npt_treaty_text__nws_reading, npt_treaty_text__withdrawal_threshold_reading).

% DUAL FORMULATION NOTE:
% The NPT treaty text is a kernel with multiple readings. This story is the NWS reading; it shares the kernel with nnws_reading and withdrawal_threshold_reading but has a different epsilon, beneficiary structure, and enforcement account. The NWS reading influences the withdrawal-threshold reading by framing non-proliferation as the regime's binding core.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
