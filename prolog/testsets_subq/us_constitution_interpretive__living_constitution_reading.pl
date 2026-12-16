% ============================================================================
% CONSTRAINT STORY: us_constitution_interpretive__living_constitution_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_us_constitution_interpretive__living_constitution_reading, []).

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
 *   constraint_id: us_constitution_interpretive__living_constitution_reading
 *   human_readable: Living Constitution Interpretive Authority
 *   domain: legal/constitutional
 *
 * SUMMARY:
 *   Interpretive authority over the US Constitution exercised through
 *   reasoned adaptation to contemporary conditions: the meaning of the text
 *   is read as evolving with societal values, mediated by judicial
 *   reason-giving, precedent, and doctrine. The reading treats the
 *   Constitution as a charter whose authority depends on its continued
 *   responsiveness to the polity it governs. In operation the arrangement
 *   settles fundamental disputes and simultaneously distributes rights and
 *   burdens: claimant groups gain enforceable protections, states lose
 *   sovereign sphere, rival interpretive communities lose contests despite
 *   institutional power, and parties reached by expanded federal authority
 *   have no exit. The metrics describe that dual operation honestly rather
 *   than resolving whether it is coordination or extraction.
 *
 * KEY AGENTS:
 *   - supreme_court_interpreters: Primary agenda-setter (institutional/constrained) - administers interpretation and accrues authority
 *   - civil_rights_expansion_claimants: Primary beneficiary group (organized/constrained) - gains enforceable rights through evolving meaning
 *   - reproductive_autonomy_advocates: Beneficiary group (organized/constrained) - depends on unenumerated-rights reasoning and bears reversal costs
 *   - lgbtq_rights_claimants: Beneficiary group (moderate/constrained) - uses the same method that can be turned against them
 *   - states_rights_advocates: Target group (organized/constrained) - bears loss of sovereign sphere
 *   - original_meaning_textualists: Interpretive rival with institutional power (powerful/constrained) - bears adverse rulings like everyone else
 *   - parties_under_expanded_federal_reach: Target (moderate/trapped) - subject to expanded federal jurisdiction without exit
 *   - non_litigant_public: Excluded seat (powerless/trapped) - no practical amendment route or standing
 *   - constitutional_law_scholars: Analytical observer (analytical/analytical) - documents consequences without authority to settle
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(us_constitution_interpretive__living_constitution_reading, 0.42).
domain_priors:suppression_score(us_constitution_interpretive__living_constitution_reading, 0.55).
domain_priors:theater_ratio(us_constitution_interpretive__living_constitution_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(us_constitution_interpretive__living_constitution_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(us_constitution_interpretive__living_constitution_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(us_constitution_interpretive__living_constitution_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(us_constitution_interpretive__living_constitution_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(us_constitution_interpretive__living_constitution_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(us_constitution_interpretive__living_constitution_reading, tangled_rope).
narrative_ontology:human_readable(us_constitution_interpretive__living_constitution_reading, "Living Constitution Interpretive Authority").
narrative_ontology:topic_domain(us_constitution_interpretive__living_constitution_reading, "legal/constitutional").

domain_priors:requires_active_enforcement(us_constitution_interpretive__living_constitution_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(us_constitution_interpretive__living_constitution_reading, 'dfa23b76-577c-4e7b-be18-e04bf12d54d6').
narrative_ontology:cs_kernel_codification('dfa23b76-577c-4e7b-be18-e04bf12d54d6', fixed_text).
narrative_ontology:cs_authority_grounding('dfa23b76-577c-4e7b-be18-e04bf12d54d6', practice).
narrative_ontology:cs_interpretation_layer_present('dfa23b76-577c-4e7b-be18-e04bf12d54d6').
narrative_ontology:cs_reading_relation('dfa23b76-577c-4e7b-be18-e04bf12d54d6', us_constitution_interpretive__originalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('dfa23b76-577c-4e7b-be18-e04bf12d54d6', us_constitution_interpretive__popular_constitutionalism_reading, influences).
narrative_ontology:cs_axiom('dfa23b76-577c-4e7b-be18-e04bf12d54d6', foundational, constitutional_meaning_tracks_contemporary_values).
narrative_ontology:cs_axiom_status(constitutional_meaning_tracks_contemporary_values, holdable).
narrative_ontology:cs_axiom_grounding('dfa23b76-577c-4e7b-be18-e04bf12d54d6', constitutional_meaning_tracks_contemporary_values, conventional).
narrative_ontology:cs_axiom('dfa23b76-577c-4e7b-be18-e04bf12d54d6', foundational, reasoned_judicial_adaptation_is_authoritative).
narrative_ontology:cs_axiom_status(reasoned_judicial_adaptation_is_authoritative, holdable).
narrative_ontology:cs_axiom_grounding('dfa23b76-577c-4e7b-be18-e04bf12d54d6', reasoned_judicial_adaptation_is_authoritative, instrumental).
narrative_ontology:cs_reference_frame('dfa23b76-577c-4e7b-be18-e04bf12d54d6', living_charter_reasoned_adaptation).
narrative_ontology:cs_drift_state('dfa23b76-577c-4e7b-be18-e04bf12d54d6', contemporary_originalist_majority, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('dfa23b76-577c-4e7b-be18-e04bf12d54d6', '').
narrative_ontology:cs_kernel_id(us_constitution_interpretive__living_constitution_reading, us_constitution_interpretive).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(us_constitution_interpretive__living_constitution_reading, civil_rights_expansion_claimants).
narrative_ontology:constraint_beneficiary(us_constitution_interpretive__living_constitution_reading, reproductive_autonomy_advocates).
narrative_ontology:constraint_beneficiary(us_constitution_interpretive__living_constitution_reading, lgbtq_rights_claimants).
narrative_ontology:constraint_victim(us_constitution_interpretive__living_constitution_reading, states_rights_advocates).
narrative_ontology:constraint_victim(us_constitution_interpretive__living_constitution_reading, original_meaning_textualists).
narrative_ontology:constraint_victim(us_constitution_interpretive__living_constitution_reading, parties_under_expanded_federal_reach).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the final interpretive word on the Constitution's meaning. Adapts doctrine to contemporary conditions through reasoned opinion-writing, and its institutional authority grows when adaptation is accepted as legitimate. It is bound by the order it interprets: it cannot leave the framework, and its rulings depend on the political branches and the public continuing to comply.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__living_constitution_reading, supreme_court_interpreters, agenda_setter,
    institutional, generational, constrained, national).

% Bring claims that constitutional guarantees reach situations the drafters did not contemplate: desegregation, voting rights, equal protection. Evolving-meaning interpretation is the route by which their claims become enforceable, but they bear years of litigation, hostile precedent, and the risk that a later court reverses an expansion.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__living_constitution_reading, civil_rights_expansion_claimants, beneficiary,
    organized, biographical, constrained, national).

% Rely on unenumerated-rights reasoning to ground bodily autonomy against state regulation. They gain from a method that reads privacy and dignity into the text; they lose when the court repudiates that reading, and the reversal costs fall on them directly.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__living_constitution_reading, reproductive_autonomy_advocates, beneficiary,
    organized, biographical, constrained, national).

% Seek recognition under evolving equal-protection and dignity reasoning. The living method supplies the doctrinal path, but they remain exposed to the same method being turned against them and to a slow, costly route through the courts.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__living_constitution_reading, lgbtq_rights_claimants, beneficiary,
    moderate, biographical, constrained, national).

% Defend state sovereign authority against federal expansion under evolving Commerce Clause and implied-powers readings. Each adaptation narrows the sphere they claim, and their main corrective route, formal amendment, requires supermajorities they rarely command.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__living_constitution_reading, states_rights_advocates, payer,
    organized, generational, constrained, national).

% Argue that the Constitution's meaning was fixed at ratification and that judges who adapt it are legislating. They hold real institutional power when their jurists command majorities, but they must operate inside the same interpretive system, and adverse rulings bind them like everyone else.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__living_constitution_reading, original_meaning_textualists, payer,
    powerful, generational, constrained, national).

% Individuals and firms whose conduct is reached by federal power expanded through evolving readings. They must comply with rules they never consented to under interpretations they cannot practically challenge; jurisdiction and enforcement leave them no exit.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__living_constitution_reading, parties_under_expanded_federal_reach, payer,
    moderate, biographical, trapped, national).

% Has no standing to interpret and no practical route to formal amendment. Members of the public would object to specific decisions, but the conversation is conducted by courts, litigants, and organized advocates; their role is largely retrospective and electoral.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__living_constitution_reading, non_litigant_public, excluded,
    powerless, biographical, trapped, national).

% Studies the competing methods, documents their consequences, and cannot itself settle the contest. Has exit into the academic record and comparative systems, but no authority to change an interpretation.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__living_constitution_reading, constitutional_law_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(us_constitution_interpretive__living_constitution_reading, supreme_court_interpreters).
narrative_ontology:fixing_cost_class(us_constitution_interpretive__living_constitution_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single authoritative procedure for settling constitutional disputes that binds legislatures, executives, states, and citizens to one answer, so governance can proceed without renegotiating fundamental rules each generation.
% TRANSFER_FUNCTION: Moves interpretive authority from the constitutional text and its ratifiers to contemporary judicial interpreters, and through that authority redistributes legal rights and burdens: rights expansions flow to claimant groups, while compliance costs and losses of sovereign sphere fall on states and on interpretive communities whose reading does not command a majority.
% ABSENT_VOICES: Non-litigants without standing, future generations who inherit the precedent, and democratic majorities who could in principle correct interpretation through Article V but face supermajority thresholds that make formal correction practically unavailable. They would contest the judiciary's final say but are structurally absent from the interpretive conversation.
% DISAPPEARANCE_RATIONALE: If this reading's interpretive practice vanished overnight, the body of rights doctrine grounded in evolving meaning (privacy, reproductive autonomy, LGBTQ+ recognition) would lose its interpretive basis, the federal-state power balance would shift toward the states, and litigants, courts, and legislatures would reorganize around a different method of reading the same text. The constitutional order would not be unchanged; it would be a different order.
% FOUNDING_PROBLEM: A fixed eighteenth-century text must govern a polity whose technology, economy, and moral commitments changed beyond what its drafters could anticipate; the founding problem is how the text can retain authority without freezing the polity in the past.
% FOUNDING_PROBLEM_CORROBORATION: Living-constitutionalist jurists and constitutional historians attest that the adaptation problem is live; originalists and states' rights advocates attest that it was solved by the text plus the Article V amendment process and that the arrangement now persists as judicial policy-making. Legal historians outside the benefiting parties document the difficulty of formal amendment, which corroborates that adaptation pressure is real even while its proper institutional channel is disputed.
narrative_ontology:disappearance_verdict(us_constitution_interpretive__living_constitution_reading, world_rearranges).
narrative_ontology:founding_problem_status(us_constitution_interpretive__living_constitution_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(us_constitution_interpretive__living_constitution_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(us_constitution_interpretive__living_constitution_reading, 'none', 1).
narrative_ontology:epsilon_provenance(us_constitution_interpretive__living_constitution_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(us_constitution_interpretive__living_constitution_reading_tests).
:- end_tests(us_constitution_interpretive__living_constitution_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.42): the arrangement enables governance and settles disputes, but it also transfers interpretive authority from the text's ratifiers to contemporary interpreters and distributes real rights and burdens. It is not near-zero because losers are bound by answers they reject; it is not near-maximal because most constitutional governance runs through accepted procedures participants use voluntarily. Suppression (0.55) exceeds extraction: exit from a judicial interpretation is practically closed by Article V's supermajority thresholds, standing doctrine, and the finality of judgments, so compliance is structural rather than chosen. Theater (0.35): reasoned opinion-writing does real work, but a substantial share of doctrinal elaboration rationalizes outcomes reached on other grounds. Accessibility collapse (0.45) and resistance (0.60): alternatives (formal amendment, state autonomy, rival interpretive methods) remain visible and are actively pursued, so collapse is partial and resistance substantial. The measurement series share one time grid across all three tracked metrics, so no metric is silently backfilled at an earlier point.
 *
 * PERSPECTIVAL GAP:
 *   From the supreme_court_interpreters seat the same structure is coordination: it supplies one authoritative answer that lets legislatures, executives, and states act without renegotiating fundamentals. From the payer seats (states_rights_advocates, original_meaning_textualists, parties_under_expanded_federal_reach) the identical structure is extraction: an unelected body imposes answers they reject and they cannot exit. The beneficiaries sit between: they receive enforceable rights but depend on the same authority that can be turned against them, so the benefit is real but revocable.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary groups are structurally subsidized: evolving-meaning interpretation is the mechanism by which their claims become enforceable, so their directionality sits near the beneficiary end. Victim groups are structurally targeted: states_rights_advocates lose sovereign sphere, original_meaning_textualists lose interpretive contests despite institutional power, and parties_under_expanded_federal_reach face jurisdiction they cannot escape, which pushes the last group nearest the full-target end. The supreme_court_interpreters seat is not a beneficiary in the declared sense but administers the constraint and accrues interpretive authority, so the gain_flow names it while its role remains agenda_setter. The non_litigant_public is excluded rather than targeted, but its exit options are the most closed of any seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is adaptation of a fixed text, and it is contested whether that problem is live. The classification prevents mislabeling in both directions: reading the arrangement as pure coordination would ignore that losers are bound without exit and that beneficiaries are selected by interpreters' policy choices; reading it as pure extraction would ignore the genuine dispute-settling service even the losers rely on. Tangled rope keeps both. If the adaptation function were shown to be dead while authority persisted for its own sake, the theater ratio would rise and the arrangement would drift toward a piton; if the extraction were shown to be mostly the price of coordination, it would drift toward rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement located between this reading and its siblings of the us_constitution_interpretive kernel?',
    'Structural comparison across the kernel''s readings: this story authors the living_constitution_reading; the originalist_reading fixes meaning at ratification and the popular_constitutionalism_reading locates meaning in popular contestation. Comparing same-power seats across the three stories shows the disagreement sits at the site of interpretive authority: judicial adaptation versus textual fidelity versus popular politics.',
    'If the disagreement is primarily about the locus of authority rather than about the fact of adaptation, the living and popular readings are structurally closer to each other than either is to originalism, and the kernel''s extraction profile would cluster accordingly.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: one reading of the us_constitution_interpretive kernel; siblings differ on the locus of interpretive authority.').

omega_variable(
    countermajoritarian_extraction_component,
    'How much of the extraction measured here is inherent to any authoritative interpretation of a written constitution, and how much is discretionary policy-making by unelected judges?',
    'Compare outcomes across jurisdictions and across interpretive methods: if outcomes diverge substantially with the method while the text stays fixed, the method-dependent share is policy-making rather than coordination cost.',
    'If most of the extraction is method-discretionary, the coordination justification weakens and the classification moves toward extraction; if most is inherent, it stays closer to coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(countermajoritarian_extraction_component, empirical, 'Whether the measured extraction is the cost of constitutional coordination or discretionary judicial policy.').

omega_variable(
    judicial_supremacy_vs_popular_authority,
    'Is interpretive authority ultimately settled by courts or by popular political contestation?',
    'Observe episodes where sustained popular mobilization has reversed judicial doctrine: if doctrine eventually follows mobilized majorities, the popular account describes the real authority even under a judicial-supremacy practice.',
    'If popular contestation ultimately determines meaning, the court-centered account overstates judicial authority and part of the extraction attributed to the judiciary is displaced onto political movements.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(judicial_supremacy_vs_popular_authority, conceptual, 'Whether the authoritative locus of constitutional meaning is judicial or popular.').

omega_variable(
    suppression_mechanism_structural_vs_internalized,
    'Is the suppression this reading imposes structural (Article V thresholds, judicial finality, standing rules) or internalized (acceptance of the Court''s legitimacy as the proper interpreter)?',
    'Observe compliance behavior when judicial legitimacy is openly contested: if compliance persists despite declining institutional trust, suppression is structural; if compliance tracks trust, it is internalized legitimacy.',
    'If internalized, the effective suppression is higher than the structural measure suggests and would travel with the parties even if institutional authority were removed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_vs_internalized, empirical, 'Structural versus internalized suppression mechanism in constitutional compliance.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(us_constitution_interpretive__living_constitution_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(us_c_tr_t0, us_constitution_interpretive__living_constitution_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(us_c_tr_t6, us_constitution_interpretive__living_constitution_reading, theater_ratio, 6, 0.22).
narrative_ontology:measurement(us_c_tr_t12, us_constitution_interpretive__living_constitution_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(us_c_tr_t18, us_constitution_interpretive__living_constitution_reading, theater_ratio, 18, 0.3).
narrative_ontology:measurement(us_c_tr_t24, us_constitution_interpretive__living_constitution_reading, theater_ratio, 24, 0.33).
narrative_ontology:measurement(us_c_tr_t30, us_constitution_interpretive__living_constitution_reading, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(us_c_be_t0, us_constitution_interpretive__living_constitution_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(us_c_be_t6, us_constitution_interpretive__living_constitution_reading, base_extractiveness, 6, 0.33).
narrative_ontology:measurement(us_c_be_t12, us_constitution_interpretive__living_constitution_reading, base_extractiveness, 12, 0.37).
narrative_ontology:measurement(us_c_be_t18, us_constitution_interpretive__living_constitution_reading, base_extractiveness, 18, 0.4).
narrative_ontology:measurement(us_c_be_t24, us_constitution_interpretive__living_constitution_reading, base_extractiveness, 24, 0.41).
narrative_ontology:measurement(us_c_be_t30, us_constitution_interpretive__living_constitution_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(us_c_su_t0, us_constitution_interpretive__living_constitution_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(us_c_su_t6, us_constitution_interpretive__living_constitution_reading, suppression_requirement, 6, 0.44).
narrative_ontology:measurement(us_c_su_t12, us_constitution_interpretive__living_constitution_reading, suppression_requirement, 12, 0.5).
narrative_ontology:measurement(us_c_su_t18, us_constitution_interpretive__living_constitution_reading, suppression_requirement, 18, 0.54).
narrative_ontology:measurement(us_c_su_t24, us_constitution_interpretive__living_constitution_reading, suppression_requirement, 24, 0.55).
narrative_ontology:measurement(us_c_su_t30, us_constitution_interpretive__living_constitution_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(us_constitution_interpretive__living_constitution_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(us_constitution_interpretive__living_constitution_reading, originalist_reading).
narrative_ontology:affects_constraint(us_constitution_interpretive__living_constitution_reading, popular_constitutionalism_reading).

% DUAL FORMULATION NOTE:
% This constraint is one member of the us_constitution_interpretive kernel family; siblings originalist_reading and popular_constitutionalism_reading instantiate structurally distinct constraints over the same constitutional text, each with its own extraction profile and beneficiary/victim set.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
