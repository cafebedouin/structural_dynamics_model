% ============================================================================
% CONSTRAINT STORY: unsc_242_withdrawal_clause__maximal_withdrawal_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_unsc_242_withdrawal_clause__maximal_withdrawal_reading, []).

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
 *   constraint_id: unsc_242_withdrawal_clause__maximal_withdrawal_reading
 *   human_readable: UNSC Resolution 242 Withdrawal Clause (Maximal Withdrawal Reading)
 *   domain: international_law/diplomatic_history/treaty_interpretation
 *
 * SUMMARY:
 *   UN Security Council Resolution 242 (1967) requires 'withdrawal of Israeli
 *   armed forces from territories occupied in the recent conflict.' The
 *   English text has no definite article; the French text, equally authentic
 *   under Article 111 of the Charter, reads 'des territoires occupes.' This
 *   story is one reading of that kernel: withdrawal is mandatory and
 *   comprehensive, the French definite article controls the scope, and
 *   Article 2(4)'s territorial-integrity default resolves any residual
 *   ambiguity because an occupier has no lawful alternative to withdrawal.
 *   The rival partial reading treats the missing English article as
 *   deliberate and the 'secure and recognized boundaries' clause as
 *   permitting retention; the authority reading treats the dispute as one
 *   about who may decide. All three are separate constraints linked in a
 *   family; this file instantiates only the maximal reading, with a single
 *   extractiveness value and a single beneficiary/cost-bearer structure.
 *
 * KEY AGENTS:
 *   - occupying_state: Cost-bearer and addressee (organized/constrained) - administers the occupation; must relinquish everything under this reading
 *   - settler_population: Cost-bearer (organized/constrained) - the settlement enterprise comprehensive withdrawal would reverse
 *   - dispossessed_palestinian_population: Beneficiary (powerless/trapped) - holds the asserted enforceable legal position; receives nothing while unenforced
 *   - adjacent_claimant_states: Beneficiary (moderate/constrained) - states whose territories were occupied
 *   - palestinian_national_movement: Excluded (moderate/constrained) - not a drafting party; contests the clause's framing
 *   - security_council: Agenda setter (institutional/constrained) - author and enforcement authority
 *   - icj: Agenda setter (institutional/analytical) - interpretive authority; 2004 and 2024 advisory opinions
 *   - drafting_states: Agenda setter (institutional/analytical) - UK, US, USSR; claim intent-based authority
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(unsc_242_withdrawal_clause__maximal_withdrawal_reading, 0.72).
domain_priors:suppression_score(unsc_242_withdrawal_clause__maximal_withdrawal_reading, 0.52).
domain_priors:theater_ratio(unsc_242_withdrawal_clause__maximal_withdrawal_reading, 0.6).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__maximal_withdrawal_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__maximal_withdrawal_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__maximal_withdrawal_reading, theater_ratio, 0.6).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__maximal_withdrawal_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(unsc_242_withdrawal_clause__maximal_withdrawal_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(unsc_242_withdrawal_clause__maximal_withdrawal_reading, rope).
narrative_ontology:human_readable(unsc_242_withdrawal_clause__maximal_withdrawal_reading, "UNSC Resolution 242 Withdrawal Clause (Maximal Withdrawal Reading)").
narrative_ontology:topic_domain(unsc_242_withdrawal_clause__maximal_withdrawal_reading, "international_law/diplomatic_history/treaty_interpretation").

domain_priors:requires_active_enforcement(unsc_242_withdrawal_clause__maximal_withdrawal_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(unsc_242_withdrawal_clause__maximal_withdrawal_reading, 'fd9f22ee-71e8-47a7-a680-d25a4429392b').
narrative_ontology:cs_kernel_codification('fd9f22ee-71e8-47a7-a680-d25a4429392b', fixed_text).
narrative_ontology:cs_authority_grounding('fd9f22ee-71e8-47a7-a680-d25a4429392b', lineage).
narrative_ontology:cs_interpretation_layer_present('fd9f22ee-71e8-47a7-a680-d25a4429392b').
narrative_ontology:cs_reading_relation('fd9f22ee-71e8-47a7-a680-d25a4429392b', unsc_242_withdrawal_clause__partial_withdrawal_reading, forecloses).
narrative_ontology:cs_reading_relation('fd9f22ee-71e8-47a7-a680-d25a4429392b', unsc_242_withdrawal_clause__interpretive_authority_structure, influences).
narrative_ontology:cs_axiom('fd9f22ee-71e8-47a7-a680-d25a4429392b', foundational, withdrawal_scope_is_all_occupied_territories).
narrative_ontology:cs_axiom_status(withdrawal_scope_is_all_occupied_territories, holdable).
narrative_ontology:cs_axiom_grounding('fd9f22ee-71e8-47a7-a680-d25a4429392b', withdrawal_scope_is_all_occupied_territories, conventional).
narrative_ontology:cs_axiom('fd9f22ee-71e8-47a7-a680-d25a4429392b', foundational, occupation_confers_no_retention_right).
narrative_ontology:cs_axiom_status(occupation_confers_no_retention_right, holdable).
narrative_ontology:cs_axiom_grounding('fd9f22ee-71e8-47a7-a680-d25a4429392b', occupation_confers_no_retention_right, deontological).
narrative_ontology:cs_axiom('fd9f22ee-71e8-47a7-a680-d25a4429392b', secondary, secure_boundaries_is_consequence_not_precondition).
narrative_ontology:cs_axiom_status(secure_boundaries_is_consequence_not_precondition, holdable).
narrative_ontology:cs_axiom_grounding('fd9f22ee-71e8-47a7-a680-d25a4429392b', secure_boundaries_is_consequence_not_precondition, conventional).
narrative_ontology:cs_reference_frame('fd9f22ee-71e8-47a7-a680-d25a4429392b', mandatory_comprehensive_withdrawal_under_territorial_integrity).
narrative_ontology:cs_drift_state('fd9f22ee-71e8-47a7-a680-d25a4429392b', post_2024_icj_advisory_opinion, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('fd9f22ee-71e8-47a7-a680-d25a4429392b', '').
narrative_ontology:cs_kernel_id(unsc_242_withdrawal_clause__maximal_withdrawal_reading, unsc_242_withdrawal_clause).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(unsc_242_withdrawal_clause__maximal_withdrawal_reading, dispossessed_palestinian_population).
narrative_ontology:constraint_beneficiary(unsc_242_withdrawal_clause__maximal_withdrawal_reading, adjacent_claimant_states).
narrative_ontology:constraint_victim(unsc_242_withdrawal_clause__maximal_withdrawal_reading, occupying_state).
narrative_ontology:constraint_victim(unsc_242_withdrawal_clause__maximal_withdrawal_reading, settler_population).
narrative_ontology:constraint_vindicates(unsc_242_withdrawal_clause__maximal_withdrawal_reading, article_2_4_territorial_integrity_principle).
narrative_ontology:constraint_vindicates(unsc_242_withdrawal_clause__maximal_withdrawal_reading, inadmissibility_of_territory_acquisition_by_force).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the occupation and is the addressee of the withdrawal obligation. Under this reading it must relinquish all of the occupied territories and the settlement infrastructure built in them; it has instead maintained that the clause permits retaining some territory, and it controls the facts on the ground that determine whether withdrawal ever occurs. It retains the practical gains of the territories while the obligation is unenforced. Its exit is compliance or continued non-compliance, not escape from the legal norm.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__maximal_withdrawal_reading, occupying_state, payer,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(unsc_242_withdrawal_clause__maximal_withdrawal_reading, occupying_state, agenda_setter).

% Lives in settlements inside the occupied territories. Comprehensive withdrawal would evacuate or reverse its position; it is politically organized to prevent that and is a core constituency of the policy this reading would overturn. It bears the obligation's cost if the obligation is enforced and is a decisive domestic veto on enforcement.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__maximal_withdrawal_reading, settler_population, payer,
    organized, generational, constrained, regional).

% Bears the costs of the occupation: land expropriation, movement restrictions, displacement, and stateless legal status. Under this reading it holds the enforceable legal position that the occupier must withdraw; in practice it receives nothing while the obligation is unenforced. It has no seat at the negotiations the clause established and no capacity to enforce the obligation itself.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__maximal_withdrawal_reading, dispossessed_palestinian_population, beneficiary,
    powerless, generational, trapped, local).

% Was not a party to the drafting of 242, which speaks of 'refugees' rather than of a people or a state. It argues that the withdrawal obligation is owed to Palestinians directly and that self-determination and return are not exhausted by the withdrawal of armed forces. It has partial international recognition and limited leverage over the interpretation it contests.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__maximal_withdrawal_reading, palestinian_national_movement, excluded,
    moderate, generational, constrained, regional).

% Egypt, Syria, Jordan and Lebanon held the territories occupied in 1967. They gain territory under this reading, though Egypt recovered Sinai by separate treaty, Jordan settled separately, and the Golan and the West Bank remain contested. They are legally structured to benefit from withdrawal but have pursued bilateral settlements that decoupled their own claims from the Palestinian one.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__maximal_withdrawal_reading, adjacent_claimant_states, beneficiary,
    moderate, generational, constrained, regional).

% Authored 242 and holds Chapter VII enforcement authority. It has repeatedly reaffirmed the framework (338, 1397, 2334) while never enforcing withdrawal; permanent-member veto politics constrain it. Under this reading it has the authority to give the obligation effect and has not done so.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__maximal_withdrawal_reading, security_council, agenda_setter,
    institutional, generational, constrained, global).

% Interprets the legal framework. Its 2004 advisory opinion held the Fourth Geneva Convention applicable and treated 242's framework as governing the occupied territories; its 2024 advisory opinion held the continued occupation unlawful and requiring termination. Under this reading it is the interpretive authority confirming the obligation's comprehensiveness; the occupier and some drafting states deny that its opinions bind.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__maximal_withdrawal_reading, icj, agenda_setter,
    institutional, generational, analytical, global).

% The United Kingdom, United States and Soviet Union produced the text in 1967. Their members claim interpretive authority through authorial intent, which the partial reading uses and this reading rejects. They no longer control the clause's meaning but remain sponsors of its rival readings.
narrative_ontology:constraint_stakeholder(unsc_242_withdrawal_clause__maximal_withdrawal_reading, drafting_states, agenda_setter,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(unsc_242_withdrawal_clause__maximal_withdrawal_reading, occupying_state).
narrative_ontology:fixing_cost_class(unsc_242_withdrawal_clause__maximal_withdrawal_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Ends an armed conflict without rewarding conquest: withdrawal from occupied territory in exchange for secure and recognized boundaries and peace. It addresses the collective-action problem that no state can be secure while acquisition by force pays.
% TRANSFER_FUNCTION: Under this reading, transfers control of all occupied territories from the occupying state to the dispossessed claimants and their states, and transfers recognition and boundary security toward the occupier; the withdrawal half is mandatory and comprehensive, the security half is negotiated.
% ABSENT_VOICES: The Palestinian population and national movement were not in the drafting room; 242 names 'refugees' and no people or state. They would argue the obligation is owed to them directly and that return and self-determination are not discharged by the withdrawal of armed forces. The settler population and the occupier's domestic coalition are absent from the reading's frame but present in practice as the veto on enforcement.
% DISAPPEARANCE_RATIONALE: If the withdrawal clause and the territorial-integrity default it rests on vanished overnight, the occupier's retention would become lawful, settlement would consolidate, and the claimants would lose the legal position on which their claims rest; the Security Council framework, the Oslo process, and the ICJ's advisory jurisdiction over the occupation would lose their common referent.
% FOUNDING_PROBLEM: The 1967 war left the territories of four states under occupation and forced the international system to choose between allowing conquest to pay and constructing a durable peace settlement.
% FOUNDING_PROBLEM_CORROBORATION: The ICJ (2004 and 2024 advisory opinions) and the General Assembly attest from outside the beneficiary set that the problem persists and that the occupation is unlawful. The occupying state contests the reading but not that the dispute persists. The drafters' records attest the problem was live in 1967; whether the Egypt and Jordan treaties resolved it in part is contested.
narrative_ontology:disappearance_verdict(unsc_242_withdrawal_clause__maximal_withdrawal_reading, world_rearranges).
narrative_ontology:founding_problem_status(unsc_242_withdrawal_clause__maximal_withdrawal_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(unsc_242_withdrawal_clause__maximal_withdrawal_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(unsc_242_withdrawal_clause__maximal_withdrawal_reading, 'none', 1).
narrative_ontology:epsilon_provenance(unsc_242_withdrawal_clause__maximal_withdrawal_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(unsc_242_withdrawal_clause__maximal_withdrawal_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(unsc_242_withdrawal_clause__maximal_withdrawal_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(unsc_242_withdrawal_clause__maximal_withdrawal_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics describe the constraint's operation, not its validity. Extractiveness is high (0.72) because the obligation, on this reading, is comprehensive and mandatory: it demands the whole of the occupied territories and the dismantling of the settlement enterprise, admitting no partial compliance; measured against the occupier it is near-total, and measured against the standing arrangement it displaces it is equally large. Suppression is moderate (0.52): the norm is peremptory in this reading's account, so the occupier has no lawful alternative, yet the enforcement machinery behind it is thin and veto-constrained, so practical coercive force sits far below the legal demand. Theater is high (0.60) and rising: repeated reaffirmation (338, 1397, 2334) coexists with settlement expansion, so a growing share of activity around the clause is ritual. Accessibility collapse (0.62) and resistance (0.70) record the two sides: once the reading is understood the partial alternatives are legally closed, but the occupier and its domestic coalition actively resist implementation. The interval 0-57 indexes 1967-2024, and the series runs on one shared grid (0, 9, 19, 28, 38, 47, 57) so each metric is authored at every time point.
 *
 * PERSPECTIVAL GAP:
 *   From the claimants' seat the clause is a coordination promise never delivered; from the occupier's seat the same clause is a demand for total relinquishment dressed as reciprocity; from the drafting states' seat it is a text whose meaning they authored and no longer control; from the ICJ's seat it is a legal obligation now confirmed and unimplemented. The engine computes these per-seat types from power, exit options and declared role. This reading does not adjudicate them: it asserts that the obligation's scope is determinate while its enforcement is not.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the dispossessed Palestinian population and the adjacent claimant states: the obligation, if operative, restores territory and legal position to them, so they sit toward the beneficiary end, though the population's trapped exit keeps it from the full-beneficiary end. The occupying state and the settler population are the cost-bearing seats: comprehensive withdrawal transfers everything from them, so they sit toward the target end. The Security Council, the ICJ and the drafting states are authority seats that neither collect nor pay in the constraint's currency; the Palestinian national movement is excluded rather than seated. The cost-bearer declaration is structural, not moral: it records who bears the obligation's cost if enforced, not who is wronged. The receipt surface records the resulting asymmetry: the obligation's intended receipt is the claimants', but the operative receipt of the standing arrangement is the occupying state's, because the obligation is unenforced.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is coordination with a compliance cost (rope), coordination plus asymmetric transfer requiring enforcement (tangled rope), or extraction under a legal cover story (snare from the occupier's seat, or from the claimants' if the obligation is treated as mere theater). The reading's own claim is rope: a reciprocal exchange of withdrawal for secure boundaries in which every state, including the occupier, gains. The authored metrics do not support a clean rope: high extractiveness, high resistance and rising theater are the profile of a constraint whose coordination function is real but whose operation is captured. The omega 'coordination_or_asymmetric_transfer' records the unresolved question; the engine's per-seat computation, not this claim, decides it. The declared claim and the declared metrics are independent authored facts and are not reconciled here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_maximal_withdrawal,
    'This story is one reading of the kernel ''unsc_242_withdrawal_clause''. What would the sibling readings change structurally, and where is the disagreement located?',
    'Compare against the sibling constraints partial_withdrawal_reading and interpretive_authority_structure on the same kernel: the partial reading relocates the dispute to drafters'' intent, the English indefinite article, and the secure-boundaries clause; the authority reading relocates it to who may decide (ICJ, drafting states, occupying-state practice). This reading locates the answer in the equally authentic French text and the Article 2(4) territorial-integrity default.',
    'If the partial reading is correct, the withdrawal obligation is discretionary and the occupying state may retain strategic territory; if the authority reading is correct, the scope question is undecidable without resolving interpretive authority first. This reading asserts both a determinate scope and a determinate authority (text, general law, ICJ).',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_maximal_withdrawal, conceptual, 'Committer-frame omega: kernel identity, this reading, and the location of the disagreement.').

omega_variable(
    equally_authentic_text_control,
    'Does the French definite article (''des territoires occupes'') control over the English indefinite (''territories occupied'') given that Article 111 makes both texts equally authentic?',
    'Travaux preparatoires and drafting records; Vienna Convention on the Law of Treaties Article 33, which presumes the same meaning across authentic texts and directs recourse to object and purpose where they diverge; the ICJ''s treatment of 242 in its 2004 and 2024 advisory opinions.',
    'If the English text controls, the partial reading gains its strongest textual footing. If the texts must be reconciled toward a single meaning and the French is definite, the maximal reading follows. If the ambiguity is irreducible, the interpretive_authority_structure reading becomes the operative constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(equally_authentic_text_control, empirical, 'Whether the French definite article is controlling under equal authenticity.').

omega_variable(
    secure_boundaries_precondition_or_consequence,
    'Is ''secure and recognized boundaries'' a precondition of withdrawal, permitting retention until boundaries are secure, or a consequence of it, withdrawal to boundaries that are then recognized and secured?',
    'Textual and purposive analysis of the two clauses; the travaux; state practice, including Egypt''s 1979 treaty, where full Sinai withdrawal was implemented alongside staged security arrangements.',
    'If a precondition, the obligation becomes conditional and discretionary, which is the partial reading. If a consequence, withdrawal is unconditional and comprehensive, which is this reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(secure_boundaries_precondition_or_consequence, conceptual, 'The structural role of the secure-boundaries clause.').

omega_variable(
    coordination_or_asymmetric_transfer,
    'Is the comprehensive withdrawal obligation a reciprocal coordination norm in which every party, including the occupier, is a net beneficiary, or an asymmetric transfer enforced against one party by the others?',
    'Assess whether the occupier''s net position under full implementation is positive (security, recognition, legitimacy) or negative (territorial loss, settlement evacuation), and compare the per-seat classifications the engine computes.',
    'If reciprocal, the constraint is a rope and the high extractiveness is compliance cost. If asymmetric, it is a tangled rope, or a snare from the occupier''s seat, and the extraction is structural.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_or_asymmetric_transfer, conceptual, 'Whether the mandatory transfer is coordination or extraction.').

omega_variable(
    enforcement_theater,
    'Is the diplomatic apparatus around 242 functional enforcement in slow motion, or ritual affirmation that substitutes for enforcement?',
    'Track implementation outcomes against resolutions: Sinai withdrawal (1982) and the Jordan treaty show partial function; settlement expansion under repeated reaffirmation shows theater.',
    'High theater pushes the constraint toward piton or snare by operation; low theater supports the rope claim on which this reading''s self-description rests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_theater, empirical, 'Whether the enforcement apparatus is functional or performative.').

omega_variable(
    epsilon_referent_obligation_vs_arrangement,
    'Is extractiveness measured for the withdrawal obligation''s demand on the occupier or for the standing occupation arrangement''s extraction from the claimants?',
    'Apply the kernel-reading referent rule: the standing arrangement under contest, assessed by the reading''s own lights, never the reading''s endorsed alternative.',
    'Both referents yield high extractiveness here, but they reverse the beneficiary and cost-bearer arrays, and every seat''s directionality follows from that reversal.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(epsilon_referent_obligation_vs_arrangement, conceptual, 'Which arrangement extractiveness is measured against.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(unsc_242_withdrawal_clause__maximal_withdrawal_reading, 0, 57).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(unsc_tr_t0, unsc_242_withdrawal_clause__maximal_withdrawal_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(unsc_tr_t9, unsc_242_withdrawal_clause__maximal_withdrawal_reading, theater_ratio, 9, 0.3).
narrative_ontology:measurement(unsc_tr_t19, unsc_242_withdrawal_clause__maximal_withdrawal_reading, theater_ratio, 19, 0.42).
narrative_ontology:measurement(unsc_tr_t28, unsc_242_withdrawal_clause__maximal_withdrawal_reading, theater_ratio, 28, 0.5).
narrative_ontology:measurement(unsc_tr_t38, unsc_242_withdrawal_clause__maximal_withdrawal_reading, theater_ratio, 38, 0.55).
narrative_ontology:measurement(unsc_tr_t47, unsc_242_withdrawal_clause__maximal_withdrawal_reading, theater_ratio, 47, 0.58).
narrative_ontology:measurement(unsc_tr_t57, unsc_242_withdrawal_clause__maximal_withdrawal_reading, theater_ratio, 57, 0.6).

% Extraction over time
narrative_ontology:measurement(unsc_be_t0, unsc_242_withdrawal_clause__maximal_withdrawal_reading, base_extractiveness, 0, 0.6).
narrative_ontology:measurement(unsc_be_t9, unsc_242_withdrawal_clause__maximal_withdrawal_reading, base_extractiveness, 9, 0.63).
narrative_ontology:measurement(unsc_be_t19, unsc_242_withdrawal_clause__maximal_withdrawal_reading, base_extractiveness, 19, 0.66).
narrative_ontology:measurement(unsc_be_t28, unsc_242_withdrawal_clause__maximal_withdrawal_reading, base_extractiveness, 28, 0.68).
narrative_ontology:measurement(unsc_be_t38, unsc_242_withdrawal_clause__maximal_withdrawal_reading, base_extractiveness, 38, 0.7).
narrative_ontology:measurement(unsc_be_t47, unsc_242_withdrawal_clause__maximal_withdrawal_reading, base_extractiveness, 47, 0.71).
narrative_ontology:measurement(unsc_be_t57, unsc_242_withdrawal_clause__maximal_withdrawal_reading, base_extractiveness, 57, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(unsc_su_t0, unsc_242_withdrawal_clause__maximal_withdrawal_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(unsc_su_t9, unsc_242_withdrawal_clause__maximal_withdrawal_reading, suppression_requirement, 9, 0.3).
narrative_ontology:measurement(unsc_su_t19, unsc_242_withdrawal_clause__maximal_withdrawal_reading, suppression_requirement, 19, 0.33).
narrative_ontology:measurement(unsc_su_t28, unsc_242_withdrawal_clause__maximal_withdrawal_reading, suppression_requirement, 28, 0.38).
narrative_ontology:measurement(unsc_su_t38, unsc_242_withdrawal_clause__maximal_withdrawal_reading, suppression_requirement, 38, 0.42).
narrative_ontology:measurement(unsc_su_t47, unsc_242_withdrawal_clause__maximal_withdrawal_reading, suppression_requirement, 47, 0.46).
narrative_ontology:measurement(unsc_su_t57, unsc_242_withdrawal_clause__maximal_withdrawal_reading, suppression_requirement, 57, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(unsc_242_withdrawal_clause__maximal_withdrawal_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(unsc_242_withdrawal_clause__maximal_withdrawal_reading, unsc_242_withdrawal_clause__partial_withdrawal_reading).
narrative_ontology:affects_constraint(unsc_242_withdrawal_clause__maximal_withdrawal_reading, unsc_242_withdrawal_clause__interpretive_authority_structure).

% DUAL FORMULATION NOTE:
% The 242 withdrawal clause decomposes into three constraints by the epsilon-invariance principle: the maximal scope reading, the partial scope reading, and the authority question. Each has a different extractiveness value, beneficiary structure and failure mode; they are linked, not averaged. This file is the maximal reading only.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
