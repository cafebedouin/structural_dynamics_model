% ============================================================================
% CONSTRAINT STORY: common_article_3_scope__icrc_customary_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_common_article_3_scope__icrc_customary_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: common_article_3_scope__icrc_customary_reading
 *   human_readable: Common Article 3 scope fixed by customary tracking of state practice and opinio juris (ICRC reading)
 *   domain: legal/international-humanitarian-law
 *
 * SUMMARY:
 *   Common Article 3 of the 1949 Geneva Conventions is the minimum provision
 *   for armed conflict not of an international character, and it never says
 *   what counts as such a conflict. This constraint is the ICRC's reading:
 *   that the answer is produced by customary international law, i.e. by
 *   evolving state practice and opinio juris as documented in the ICRC's
 *   Practice database and Customary IHL Study, and applied in the 2020 update
 *   of the Commentary on Common Article 3. Under this reading the scope of
 *   the article is not a threshold declared once but a procedure: practice
 *   and acceptance are recorded, coded, and restated as customary rule, and
 *   the restatement then feeds back into what courts, manuals, and advocates
 *   cite. The procedure is genuinely coordinating (there is no other shared
 *   referent for what binds parties to a non-international conflict) and
 *   genuinely asymmetric (the compiler is a single non-state actor, the
 *   record counts some actors' conduct and not others', and the obligations
 *   fall on parties who did not write the record). The metrics are authored
 *   independently of the claim: the engine decides the seat-level
 *   classifications.
 *
 * KEY AGENTS:
 *   - icrc_legal_division: agenda setter and authoritative compiler (institutional / constrained) - records practice and opinio juris and restates them as customary rule
 *   - state_armed_forces: primary obligor among states (powerful / constrained) - bears compliance cost and legal exposure while contributing to the record
 *   - non_state_armed_groups: bound but excluded from law-making (moderate / trapped) - obligations without standing
 *   - protected_persons_in_niac: intended beneficiary (powerless / trapped) - receives the protective output without voice
 *   - international_criminal_tribunals: enforcement and ratification node (institutional / analytical) - applies the corpus and adds judicial weight
 *   - contrary_practice_states: dissenting practice, structurally discounted (powerful / constrained) - loudest voice, coded as breach
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(common_article_3_scope__icrc_customary_reading, 0.42).
domain_priors:suppression_score(common_article_3_scope__icrc_customary_reading, 0.3).
domain_priors:theater_ratio(common_article_3_scope__icrc_customary_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(common_article_3_scope__icrc_customary_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(common_article_3_scope__icrc_customary_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(common_article_3_scope__icrc_customary_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(common_article_3_scope__icrc_customary_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(common_article_3_scope__icrc_customary_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(common_article_3_scope__icrc_customary_reading, tangled_rope).
narrative_ontology:human_readable(common_article_3_scope__icrc_customary_reading, "Common Article 3 scope fixed by customary tracking of state practice and opinio juris (ICRC reading)").
narrative_ontology:topic_domain(common_article_3_scope__icrc_customary_reading, "legal/international-humanitarian-law").

domain_priors:requires_active_enforcement(common_article_3_scope__icrc_customary_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(common_article_3_scope__icrc_customary_reading, '6ab8fbf1-e9f8-4453-8c89-fab3e2468b46').
narrative_ontology:cs_kernel_codification('6ab8fbf1-e9f8-4453-8c89-fab3e2468b46', fixed_text).
narrative_ontology:cs_authority_grounding('6ab8fbf1-e9f8-4453-8c89-fab3e2468b46', practice).
narrative_ontology:cs_interpretation_layer_present('6ab8fbf1-e9f8-4453-8c89-fab3e2468b46').
narrative_ontology:cs_reading_relation('6ab8fbf1-e9f8-4453-8c89-fab3e2468b46', common_article_3_scope__state_centric_reading, coexists_with).
narrative_ontology:cs_reading_relation('6ab8fbf1-e9f8-4453-8c89-fab3e2468b46', common_article_3_scope__expansive_human_rights_reading, influences).
narrative_ontology:cs_axiom('6ab8fbf1-e9f8-4453-8c89-fab3e2468b46', foundational, customary_formation_determines_scope).
narrative_ontology:cs_axiom_status(customary_formation_determines_scope, holdable).
narrative_ontology:cs_axiom_grounding('6ab8fbf1-e9f8-4453-8c89-fab3e2468b46', customary_formation_determines_scope, conventional).
narrative_ontology:cs_axiom('6ab8fbf1-e9f8-4453-8c89-fab3e2468b46', secondary, scope_evolves_without_treaty_amendment).
narrative_ontology:cs_axiom_status(scope_evolves_without_treaty_amendment, holdable).
narrative_ontology:cs_axiom_grounding('6ab8fbf1-e9f8-4453-8c89-fab3e2468b46', scope_evolves_without_treaty_amendment, instrumental).
narrative_ontology:cs_reference_frame('6ab8fbf1-e9f8-4453-8c89-fab3e2468b46', customary_practice_scope_determination).
narrative_ontology:cs_drift_state('6ab8fbf1-e9f8-4453-8c89-fab3e2468b46', contemporary_contestation, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('6ab8fbf1-e9f8-4453-8c89-fab3e2468b46', '').
narrative_ontology:cs_kernel_id(common_article_3_scope__icrc_customary_reading, common_article_3_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(common_article_3_scope__icrc_customary_reading, icrc_legal_division).
narrative_ontology:constraint_beneficiary(common_article_3_scope__icrc_customary_reading, protected_persons_in_niac).
narrative_ontology:constraint_victim(common_article_3_scope__icrc_customary_reading, non_state_armed_groups).
narrative_ontology:constraint_victim(common_article_3_scope__icrc_customary_reading, state_armed_forces).
narrative_ontology:constraint_vindicates(common_article_3_scope__icrc_customary_reading, customary_formation_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Records, codes, and publishes state practice and statements of legal obligation in the Practice database, the Customary IHL Study, and the Commentary on Common Article 3. Its lawyers decide what counts as practice, how it is weighted, and what rule it supports. It gains standing and authority from the corpus: courts, militaries, and advocates cite its products, and donor governments fund the work. It enforces nothing itself and cannot compel any party to accept a finding.
narrative_ontology:constraint_stakeholder(common_article_3_scope__icrc_customary_reading, icrc_legal_division, agenda_setter,
    institutional, generational, constrained, global).

% Bound by the customary rules the corpus identifies, and trained against manuals that cite it. They bear the cost of compliance and of legal exposure: conduct is measured against findings that may not appear in the treaties their state ratified. They feed the record through official statements, manuals, and operational conduct, and their objections are registered but are not decisive. Leaving the regime would mean repudiating the Conventions.
narrative_ontology:constraint_stakeholder(common_article_3_scope__icrc_customary_reading, state_armed_forces, payer,
    powerful, generational, constrained, national).

% Bound by Common Article 3 and the customary rules attached to it, but without standing in the formation of that custom: their conduct is largely not counted as practice, their consent is not sought, and their leaders are subject to prosecution. Exit from the obligation is not available; the only real change of position is leaving the conflict, which is usually not possible. Their legal advisers work from a corpus written about them rather than by them.
narrative_ontology:constraint_stakeholder(common_article_3_scope__icrc_customary_reading, non_state_armed_groups, payer,
    moderate, biographical, trapped, regional).

% Civilians, detainees, and the wounded in non-international conflicts. They receive the protective output of the corpus: whether the scope findings apply determines whether Common Article 3's guarantees reach them at all. They are represented as beneficiaries but have no voice in the procedure, and they cannot exit the conflict. Their protection depends on whether the parties and the courts accept the reading.
narrative_ontology:constraint_stakeholder(common_article_3_scope__icrc_customary_reading, protected_persons_in_niac, beneficiary,
    powerless, biographical, trapped, local).

% Apply Common Article 3 and the customary findings in individual prosecutions, most influentially in the ICTY's TadiÄ jurisdiction decision, and later in hybrid and domestic courts. Each application ratifies the corpus and adds judicial weight while the tribunal itself depends on the corpus for its law. Their mandates are finite, their dockets selective, and their authority is borrowed from the states that created them.
narrative_ontology:constraint_stakeholder(common_article_3_scope__icrc_customary_reading, international_criminal_tribunals, agenda_setter,
    institutional, generational, analytical, global).

% States whose manuals, statements, or conduct contradict particular customary findings or the method itself. They argue for a stricter practice-based scope, and they are the loudest voices in the record; but under the reading their contrary conduct is coded as breach or as non-compliance rather than as law-forming dissent, so their objection confirms the rule instead of narrowing it. They can reject individual findings, but repudiating the general regime would mean repudiating the Conventions.
narrative_ontology:constraint_stakeholder(common_article_3_scope__icrc_customary_reading, contrary_practice_states, excluded,
    powerful, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(common_article_3_scope__icrc_customary_reading, icrc_legal_division).
narrative_ontology:fixing_cost_class(common_article_3_scope__icrc_customary_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared method for fixing the scope of Common Article 3 and the customary rules that travel with it, so that states, courts, armed groups' legal advisers, and humanitarian actors can converge on the same body of obligation without convening a diplomatic conference or reopening the Conventions.
% TRANSFER_FUNCTION: Moves interpretive authority from state parties collectively to the ICRC's documented corpus, and moves compliance obligations onto the parties to non-international conflicts; the protective output flows to civilians and detainees, and institutional standing flows to the compiler.
% ABSENT_VOICES: Non-state armed groups are bound but absent from the formation of the custom that binds them; affected populations appear only as beneficiaries, never as participants; and dissenting states are heard but their contrary practice is coded as non-compliance rather than as law-forming practice, which is the exclusion the method performs.
% DISAPPEARANCE_RATIONALE: If the customary tracking mechanism vanished overnight, Common Article 3's scope would revert to contested treaty reading plus ad hoc state interpretation: the Practice database, the Customary IHL Study, the 2020 Commentary, and the customary findings cited by the ICC and domestic courts would lose their common referent, and parties would relitigate scope conflict by conflict. Nothing about armed conflict itself would change; the legal machinery around it would reorganize.
% FOUNDING_PROBLEM: Common Article 3 states no criteria for what counts as a non-international armed conflict, and states have never agreed on thresholds; without a method for updating scope without amendment, the floor would have frozen at its 1949 meaning while the forms of armed conflict changed.
% FOUNDING_PROBLEM_CORROBORATION: The ICRC attests it from the benefit side. Outside that set: states' written objections to the Customary IHL Study attest that the problem of unsettled scope is real while disputing that the ICRC's method answers it; the ICTY in TadiÄ attested it when it used Common Article 3 as a minimum-standards code; academic critics in international law journals attest both halves. No party attests that the problem is dead.
narrative_ontology:disappearance_verdict(common_article_3_scope__icrc_customary_reading, world_rearranges).
narrative_ontology:founding_problem_status(common_article_3_scope__icrc_customary_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(common_article_3_scope__icrc_customary_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(common_article_3_scope__icrc_customary_reading, 'none', 1).
narrative_ontology:epsilon_provenance(common_article_3_scope__icrc_customary_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(common_article_3_scope__icrc_customary_reading_tests).
:- end_tests(common_article_3_scope__icrc_customary_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The base metrics describe the operation of the customary-tracking procedure at the end of the interval, not the protection it delivers. Extractiveness is moderate (0.42): the corpus converts state conduct and statements into binding obligation, and interpretive authority over what Common Article 3 covers is concentrated in a single non-state compiler; but the obligations it identifies are largely protective in content, so the extraction is authority-and-compliance rather than rent. Suppression is low (0.30): nothing is enforced by sanction against states that disagree; the mechanism works by documentation and uptake. Theater is substantial (0.45) because a large share of the evidentiary base is declaratory (manual language, ratification, resolutions) rather than operational, and because the parties most bound, non-state armed groups, contribute almost nothing to the practice that determines their obligations. Accessibility collapse (0.45): a state can contest a finding or claim objector status, but no alternative authoritative restatement exists. Resistance (0.60) is high: states reject specific findings and the method itself, and every application re-litigates the conclusions. The temporal series runs on one shared grid from a minimal 1949 reading to the post-TadiÄ, post-Study, post-2020-Commentary position.
 *
 * PERSPECTIVAL GAP:
 *   From the ICRC's seat the arrangement is a coordination service: the alternative is a frozen 1949 text or unilateral self-interpretation. From the non-state armed group seat the same arrangement is a one-sided imposition: obligations are read off a record the group cannot write. From a dissenting state's seat it is an authority claim by a private association with observer status. From a tribunal's seat it is a ready-made body of law with high legitimacy and low cost. The engine computes these divergences from power, exit, and role; this story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the beneficiary end: the ICRC legal division accrues interpretive authority and institutional standing from the corpus, and protected persons receive protection at no cost. Targets sit toward the target end: non-state armed groups are bound with no voice and no exit (trapped), and state armed forces are bound and exposed though they also participate in practice formation, which damps their value. Contrary-practice states sit near symmetric despite their power: their practice enters the record but is discounted, so they both shape and are shaped by the constraint. Tribunals sit beneficiary-side: they consume the corpus's authority and add to it.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the corpus's founding function - giving Common Article 3 an updatable scope - is still served, or whether the machinery now runs partly for the sake of institutional standing. The honest answer is mixed and is recorded in the R5 interview: the founding problem is live (no alternative updating mechanism exists), while the evidentiary method shows drift toward self-reinforcement (ratifications counted as practice, manuals counted as opinio juris). Classifying the constraint as hybrid coordination/extraction keeps the coordination function visible; keeping the extractive reading visible keeps the protective output from being mistaken for the whole structure. Neither a pure coordination label nor a pure extraction label survives the structural data.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_location_of_disagreement,
    'Where is the disagreement between readings of Common Article 3''s scope located: in the substantive threshold, or in the procedure for determining it?',
    'Compare the readings'' outputs on a fixed case set (gang violence, detention in non-international armed conflict, transnational strikes): if the readings converge on outcomes but diverge only on justification, the disagreement is procedural.',
    'If procedural, the readings can coexist as methods for the same text; if substantive, one reading''s scope determination displaces another''s.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_location_of_disagreement, conceptual, 'The kernel''s disagreement is located in the source of scope determination, not in the text.').

omega_variable(
    circularity_of_practice_evidence,
    'Does counting treaty ratifications, military manuals, and official statements as both practice and opinio juris make the customary finding circular?',
    'Independent coding of operational conduct separated from normative statements, compared against the Practice database entries.',
    'If circular, the reading''s extractiveness is higher than the coordination it delivers: it converts aspirational statements into binding custom.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(circularity_of_practice_evidence, empirical, 'Whether the practice evidence is independent of the norms it establishes.').

omega_variable(
    armed_group_practice_standing,
    'Should non-state armed group practice count in the formation of Common Article 3''s scope, given that armed groups are the primary parties to non-international conflict?',
    'Comparative study of the treatment of non-state practice versus state practice in the Practice database and the 2020 Commentary.',
    'If excluded without justification, the directionality for non-state armed groups moves toward the full-target end and the reading''s extractiveness rises.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(armed_group_practice_standing, preference, 'Whether the practice of non-state parties counts in customary formation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(common_article_3_scope__icrc_customary_reading, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comm_tr_t0, common_article_3_scope__icrc_customary_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(comm_tr_t15, common_article_3_scope__icrc_customary_reading, theater_ratio, 15, 0.14).
narrative_ontology:measurement(comm_tr_t30, common_article_3_scope__icrc_customary_reading, theater_ratio, 30, 0.2).
narrative_ontology:measurement(comm_tr_t45, common_article_3_scope__icrc_customary_reading, theater_ratio, 45, 0.28).
narrative_ontology:measurement(comm_tr_t60, common_article_3_scope__icrc_customary_reading, theater_ratio, 60, 0.38).
narrative_ontology:measurement(comm_tr_t75, common_article_3_scope__icrc_customary_reading, theater_ratio, 75, 0.45).

% Extraction over time
narrative_ontology:measurement(comm_be_t0, common_article_3_scope__icrc_customary_reading, base_extractiveness, 0, 0.12).
narrative_ontology:measurement(comm_be_t15, common_article_3_scope__icrc_customary_reading, base_extractiveness, 15, 0.16).
narrative_ontology:measurement(comm_be_t30, common_article_3_scope__icrc_customary_reading, base_extractiveness, 30, 0.22).
narrative_ontology:measurement(comm_be_t45, common_article_3_scope__icrc_customary_reading, base_extractiveness, 45, 0.3).
narrative_ontology:measurement(comm_be_t60, common_article_3_scope__icrc_customary_reading, base_extractiveness, 60, 0.37).
narrative_ontology:measurement(comm_be_t75, common_article_3_scope__icrc_customary_reading, base_extractiveness, 75, 0.42).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(common_article_3_scope__icrc_customary_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(common_article_3_scope__icrc_customary_reading, enforcement_mechanism).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
