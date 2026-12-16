% ============================================================================
% CONSTRAINT STORY: marriage_commitment_legitimacy__endogenous_reinterpretation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-06
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_commitment_legitimacy__endogenous_reinterpretation_reading, []).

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
 *   constraint_id: marriage_commitment_legitimacy__endogenous_reinterpretation_reading
 *   human_readable: Latter-day Saint Marriage-Sealing Legitimacy Regime (Endogenous Reinterpretation Reading)
 *   domain: religious/political
 *
 * SUMMARY:
 *   In October 1890 Wilford Woodruff issued a declaration advising Latter-day
 *   Saints to refrain from marriages forbidden by law; it was canonized in
 *   1908 as Official Declaration 1 and followed in 1904 by a second statement
 *   and a decade of excommunications. The arrangement under contest is the
 *   Church's authority to define and redefine marriage commitments: the
 *   sealing office canonized in its 1843 revelation on marriage, criminalized
 *   by federal statute, and reinterpreted by the Manifesto. This story
 *   instantiates the endogenous_reinterpretation_reading: the Manifesto is
 *   genuine prophetic revelation, God commanded the reversal to preserve the
 *   Church for higher purposes, and theological continuity is preserved by
 *   reframing monogamy as a new covenant stage. Federal pressure is a
 *   catalyst, not the cause. The epsilon referent is the standing arrangement
 *   under contest, the marriage-legitimacy regime, assessed by this reading's
 *   own lights.
 *
 * KEY AGENTS:
 *   - prophetic_leadership: agenda setter (institutional/constrained) - issues and interprets the Manifesto
 *   - lds_church_institution: primary beneficiary (institutional/constrained) - survives and collects legitimacy
 *   - plural_wives: primary target and excluded voice (powerless/trapped) - bear the costs of the reversal
 *   - post_manifesto_practitioners: target (moderate/identity_locked) - expelled for practicing the retained doctrine
 *   - monogamous_member_families: beneficiary (organized/constrained) - gain standing from the new order
 *   - federal_officials_and_courts: external agenda setter (institutional/mobile) - legal coercion
 *   - mormon_studies_histories_analysts: analytical observer (analytical/analytical) - contest the causal attribution
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, 0.28).
domain_priors:suppression_score(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, 0.42).
domain_priors:theater_ratio(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, extractiveness, 0.28).
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, tangled_rope).
narrative_ontology:human_readable(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, "Latter-day Saint Marriage-Sealing Legitimacy Regime (Endogenous Reinterpretation Reading)").
narrative_ontology:topic_domain(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, "religious/political").

domain_priors:requires_active_enforcement(marriage_commitment_legitimacy__endogenous_reinterpretation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, '5c2b31b2-7a65-466e-a0a8-febfedf67d72').
narrative_ontology:cs_kernel_codification('5c2b31b2-7a65-466e-a0a8-febfedf67d72', fixed_text).
narrative_ontology:cs_authority_grounding('5c2b31b2-7a65-466e-a0a8-febfedf67d72', lineage).
narrative_ontology:cs_interpretation_layer_present('5c2b31b2-7a65-466e-a0a8-febfedf67d72').
narrative_ontology:cs_reading_relation('5c2b31b2-7a65-466e-a0a8-febfedf67d72', marriage_commitment_legitimacy__exogenous_override_reading, coexists_with).
narrative_ontology:cs_reading_relation('5c2b31b2-7a65-466e-a0a8-febfedf67d72', marriage_commitment_legitimacy__hybrid_pragmatic_reading, influences).
narrative_ontology:cs_axiom('5c2b31b2-7a65-466e-a0a8-febfedf67d72', foundational, living_prophetic_authority_governs_covenant_practice).
narrative_ontology:cs_axiom_status(living_prophetic_authority_governs_covenant_practice, holdable).
narrative_ontology:cs_axiom_grounding('5c2b31b2-7a65-466e-a0a8-febfedf67d72', living_prophetic_authority_governs_covenant_practice, theological).
narrative_ontology:cs_axiom('5c2b31b2-7a65-466e-a0a8-febfedf67d72', foundational, covenant_dispensation_unfolds_in_stages).
narrative_ontology:cs_axiom_status(covenant_dispensation_unfolds_in_stages, holdable).
narrative_ontology:cs_axiom_grounding('5c2b31b2-7a65-466e-a0a8-febfedf67d72', covenant_dispensation_unfolds_in_stages, theological).
narrative_ontology:cs_axiom('5c2b31b2-7a65-466e-a0a8-febfedf67d72', secondary, plural_sealing_ordinance_retained_without_practice).
narrative_ontology:cs_axiom_status(plural_sealing_ordinance_retained_without_practice, holdable).
narrative_ontology:cs_axiom_grounding('5c2b31b2-7a65-466e-a0a8-febfedf67d72', plural_sealing_ordinance_retained_without_practice, theological).
narrative_ontology:cs_reference_frame('5c2b31b2-7a65-466e-a0a8-febfedf67d72', continuous_revelatory_covenant_order).
narrative_ontology:cs_drift_state('5c2b31b2-7a65-466e-a0a8-febfedf67d72', contemporary_sealing_practice, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('5c2b31b2-7a65-466e-a0a8-febfedf67d72', '').
narrative_ontology:cs_kernel_id(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, marriage_commitment_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, lds_church_institution).
narrative_ontology:constraint_beneficiary(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, monogamous_member_families).
narrative_ontology:constraint_victim(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, plural_wives).
narrative_ontology:constraint_victim(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, post_manifesto_practitioners).
narrative_ontology:constraint_vindicates(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, prophetic_sealing_authority).
narrative_ontology:constraint_vindicates(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, continuous_revelation_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The First Presidency and Quorum of the Twelve hold and exercise the sealing keys. They issued the 1890 declaration, canonized it as Official Declaration 1, issued the 1904 statement, and continue to interpret what the marriage covenant permits through handbook policy and ordinance rules. Their authority rests on continuity with the founding revelations and on the survival of the institution that transmits it; they can reinterpret the covenant but cannot renounce the claim that sealing power is real without dissolving their own office.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, prophetic_leadership, agenda_setter,
    institutional, generational, constrained, global).

% Retained its corporate existence, recovered escheated property, and moved from a federally disfranchised polity to a state and a national denomination. It collects legitimacy from the reversal: the arrangement under contest is the office that defines marriage commitments, and the institution is the seat that keeps the office. Its exit from the sealing order is unavailable because the order is its distinctive claim.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, lds_church_institution, beneficiary,
    institutional, generational, constrained, global).

% Entered plural marriages under a covenant they understood as eternal. After 1890 no new plural marriages were sanctioned, existing households were expected to be quietly wound down, and their sealing status remained contingent on a husband's standing and on later ecclesiastical permission. They were not consulted and had no vote in the declaration. Exit meant losing sealing, family, and community; staying meant carrying the social cost of a practice the institution was publicly disavowing.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, plural_wives, payer,
    powerless, biographical, trapped, regional).
narrative_ontology:stakeholder_secondary_role(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, plural_wives, excluded).

% Continued to contract or solemnize plural marriages after 1890 and especially after 1904. They faced excommunication, disfranchisement, and prosecution during the Senate hearings era, and many later formed separate fundamentalist communities. Their covenants were formed under doctrine the Church continued to teach in modified form while they were expelled for acting on it. Exit was identity-dissolving because the covenant was the core of their salvation.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, post_manifesto_practitioners, payer,
    moderate, generational, identity_locked, national).

% The lay majority whose marriages were monogamous. After the reversal their households aligned with national norms, their temple access and community standing went unchallenged, and their children's legitimacy became socially secure. They remain under the same sealing order, including its asymmetric rules, but do not carry the particular costs of plural marriage.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, monogamous_member_families, beneficiary,
    organized, biographical, constrained, regional).

% Enforced the Morrill, Edmunds, and Edmunds-Tucker acts, drove the 1887 receivership and escheat, disfranchised polygamists, and conditioned statehood and Senate seating on the end of plural marriage. They sought conformity of practice to law rather than theological change, and their pressure relaxed once the practice ended, which is exactly what makes the causal attribution contestable.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, federal_officials_and_courts, agenda_setter,
    institutional, generational, mobile, national).

% Analyze the reversal using council minutes, Woodruff's journals, federal court records, sealing records, and demographic data. They dispute whether it was revelation, capitulation, or strategic reframing, and whether new plural sealings continued after 1890. Their work is the principal non-beneficiary attestation of the founding problem's status.
narrative_ontology:constraint_stakeholder(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, mormon_studies_historians, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, lds_church_institution).
narrative_ontology:fixing_cost_class(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains an authoritative cross-generational account of who is bound to whom: it resolves marriage and sealing claims, assigns kinship and inheritance status, and preserves a covenant community's continuity past death. The 1890 reversal adjusts which marriage forms are legitimate without dissolving the sealing office that performs the coordination.
% TRANSFER_FUNCTION: Moves authority over marriage commitments from households to a hierarchical priesthood office, and moves the costs of the adjustment from the institution onto the women and men whose plural households were redefined. After 1890 it also moves social and legal standing from plural households to monogamous ones and to the institution.
% ABSENT_VOICES: Plural wives were not consulted in 1890 and had no vote in the declaration; women still cannot be sealed to more than one man while men may be sealed to several women; post-Manifesto practitioners were excommunicated before they could contest the ruling from inside the Church; the descendants of plural households appear in the record mainly as demographic categories.
% DISAPPEARANCE_RATIONALE: If the sealing office and the marriage-legitimacy regime vanished overnight, Latter-day Saint kinship would reorganize: temple sealings, eternal-family doctrine, membership records, and the inheritance and legitimacy claims tied to sealing would lose their adjudicating authority, and the Church's distinctive claim to bind on earth and in heaven would go with them.
% FOUNDING_PROBLEM: How to hold an eternally valid covenant marriage order for a growing community when one of its central practices is criminalized by the surrounding legal order, and how to transmit sealing authority across generations while the practice is under legal attack.
% FOUNDING_PROBLEM_CORROBORATION: The Church attests that the founding problem remains live and was answered by revelation. No party outside the beneficiary set attests the revelatory account as such: secular historians document the federal coercion and the institutional reframing; the Community of Christ attests a separate lineage of reinterpretation; fundamentalist groups attest that the founding problem was betrayed rather than solved. The three readings of the kernel disagree precisely on whether it was solved or merely suppressed.
narrative_ontology:disappearance_verdict(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, 0.28, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_commitment_legitimacy__endogenous_reinterpretation_reading_tests).
:- end_tests(marriage_commitment_legitimacy__endogenous_reinterpretation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Interval unit is years since 1890 (0 = 1890, 130 = 2020). Extractiveness is authored low (0.28) because this reading sees the arrangement as a covenant order whose burdens are sacrificial rather than rent-seeking, but not zero: the reversal was executed on households that did not consent, and the sealing asymmetry persisted after it. Suppression is moderate (0.42): the 1890-1910 period shows real enforcement capacity (excommunication, disfellowship, prosecution, Senate hearings), which the suppression series records as a peak at t=20 and a long decay to a residual present-day level tied to temple-recommend discipline. Theater is low (0.22) but rises through the mid twentieth century, when the public performance of monogamy coexisted with a sealing theology that still permitted a man to be sealed to several women. Accessibility collapse is 0.45: a member can leave, marry civilly, or join another tradition, but all of those cost sealing and community. Resistance is 0.38: fundamentalist persistence, women's petitions, and historical critique. The claim is tangled_rope: there is a genuine coordination function (kinship, sealing, community continuity) and a genuine asymmetric extraction carried by the same structure, actively enforced. The claim is authored from structural judgment and the metrics from descriptive judgment; they are not reconciled to each other.
 *
 * PERSPECTIVAL GAP:
 *   From the prophetic leadership seat the arrangement is a covenant order whose costs are sanctifying and whose reversal was instruction. From the plural wives seat the same structure redefined their marriages without their consent and left their sealing status contingent on others. From the post-Manifesto practitioner seat the institution kept teaching the doctrine while punishing its practice. From the federal seat it was a legal-compliance problem. From the monogamous family seat it was protection. The engine computes per-seat classifications from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (the institution and monogamous families) receive the arrangement's legitimacy and sit toward the beneficiary end. Victims (plural wives and post-Manifesto practitioners) bear its costs and sit toward the target end. Plural wives are trapped, since exit costs sealing, family, and community, so they sit nearest the full-target end. Post-Manifesto practitioners are identity_locked, since the covenant was their salvation, which also pushes them toward the target end despite their moderate power. The federal officials are institutional in power but external to the arrangement's benefit structure, and the historians are an analytical seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The genealogy question is whether the mandate has outlived its function. This reading says the founding problem, preserving the covenant order, is live and was served by the reversal. The structural record is mixed: plural marriage practice ended while the sealing asymmetry that organized it persists. Founding problem status is contested and the disappearance verdict is world_rearranges, so the mismatch consumer records no zombie verdict. The classification also guards against two mislabels: this is not pure extraction, since real kinship coordination persists across the reversal, and it is not pure coordination, since the costs fall on specific seats rather than being shared.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of marriage_commitment_legitimacy is correct: endogenous revelation, exogenous coercion, or hybrid strategy?',
    'Archival comparison of the 1889-90 council deliberations and Woodruff''s journals with sealing records after 1890, plus comparison with the separate trajectory of the Community of Christ.',
    'If the exogenous reading holds, extractiveness rises and the arrangement moves toward extraction concentrated on the institution; if the endogenous reading holds, extractiveness stays low and the arrangement reads as covenant coordination with residual asymmetry.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'This story instantiates one reading of the kernel; the disagreement is located in the causal attribution of the 1890 reversal, not in the observable practice change.').

omega_variable(
    divine_authority_beneficiary_status,
    'Can divine authority be a beneficiary, or is the beneficiary always an earthly actor?',
    'Keep non-actors in vindicated propositions or in stakeholders marked as non-agents, and test whether the doctrinal order itself collects anything independent of the institution that administers it.',
    'If the doctrinal order counts as a beneficiary, the reading''s benefit structure shifts away from the institution; if only earthly actors benefit, the institution carries the directionality.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(divine_authority_beneficiary_status, conceptual, 'Category question about attributing benefit to God rather than to the institution that speaks for God.').

omega_variable(
    sealing_asymmetry_residual_extraction,
    'Does the continued asymmetry in sealing, where a man may be sealed to multiple women and a woman may not be sealed to multiple men, indicate residual extraction from women that the reversal did not address?',
    'Analysis of ordinance policy and sealing records, review of handbook changes, and interviews with women requesting sealing cancellation or clearance.',
    'If yes, extractiveness should be revised upward and the arrangement moves toward extraction at the female-member seat; if no, the asymmetry is a bounded theological order rather than extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sealing_asymmetry_residual_extraction, empirical, 'Whether the post-1890 sealing order retains the extractive structure the reversal left untouched.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression borne by plural wives and post-Manifesto practitioners structural or internalized?',
    'Post-exit trajectories of excommunicated practitioners and descendants of plural wives, compared with those who stayed, including whether suppression persisted after the ecclesiastical mechanism was removed.',
    'If internalized, effective suppression is higher than the structural measure and the payer seats sit nearer the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression in the marriage-legitimacy regime.').

omega_variable(
    counterfactual_without_federal_pressure,
    'Would the reversal have occurred without the 1887-90 federal receivership and statehood pressure?',
    'Counterfactual comparison with the Church''s trajectory before 1885, with other polygynous communities under state pressure, and with the sequence of council deliberations.',
    'A low counterfactual probability supports the exogenous reading and raises extractiveness; a high one supports the endogenous reading and leaves it low.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(counterfactual_without_federal_pressure, empirical, 'Causal weight of federal coercion versus internal theological development.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, 0, 130).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(marr_tr_t20, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, theater_ratio, 20, 0.18).
narrative_ontology:measurement(marr_tr_t40, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, theater_ratio, 40, 0.25).
narrative_ontology:measurement(marr_tr_t60, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, theater_ratio, 60, 0.3).
narrative_ontology:measurement(marr_tr_t80, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, theater_ratio, 80, 0.33).
narrative_ontology:measurement(marr_tr_t100, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, theater_ratio, 100, 0.27).
narrative_ontology:measurement(marr_tr_t130, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, theater_ratio, 130, 0.22).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(marr_be_t20, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, base_extractiveness, 20, 0.4).
narrative_ontology:measurement(marr_be_t40, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, base_extractiveness, 40, 0.33).
narrative_ontology:measurement(marr_be_t60, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, base_extractiveness, 60, 0.27).
narrative_ontology:measurement(marr_be_t80, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, base_extractiveness, 80, 0.24).
narrative_ontology:measurement(marr_be_t100, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, base_extractiveness, 100, 0.26).
narrative_ontology:measurement(marr_be_t130, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, base_extractiveness, 130, 0.28).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t0, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(marr_su_t20, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, suppression_requirement, 20, 0.78).
narrative_ontology:measurement(marr_su_t40, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, suppression_requirement, 40, 0.52).
narrative_ontology:measurement(marr_su_t60, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, suppression_requirement, 60, 0.36).
narrative_ontology:measurement(marr_su_t80, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, suppression_requirement, 80, 0.3).
narrative_ontology:measurement(marr_su_t100, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, suppression_requirement, 100, 0.36).
narrative_ontology:measurement(marr_su_t130, marriage_commitment_legitimacy__endogenous_reinterpretation_reading, suppression_requirement, 130, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, identity_coordination).
narrative_ontology:affects_constraint(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, marriage_commitment_legitimacy__exogenous_override_reading).
narrative_ontology:affects_constraint(marriage_commitment_legitimacy__endogenous_reinterpretation_reading, marriage_commitment_legitimacy__hybrid_pragmatic_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of one kernel into three readings that share the same epsilon referent (the marriage-legitimacy regime) but differ in what they attribute the reversal to: endogenous revelation (this story, low extractiveness), exogenous coercion (higher extractiveness concentrated on the institution), and hybrid strategy (middle extractiveness located in the scope ambiguity between doctrine and practice). They are linked for contamination propagation; they are not measurement variants of one constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
