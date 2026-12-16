% ============================================================================
% CONSTRAINT STORY: geneva_conventions_protective_scope__universal_rights_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_geneva_conventions_protective_scope__universal_rights_reading, []).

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
 *   constraint_id: geneva_conventions_protective_scope__universal_rights_reading
 *   human_readable: Universal protective floor in armed conflict (Common Article 3 plus human rights law reading)
 *   domain: international_humanitarian_law/legal_theory/armed_conflict_studies
 *
 * SUMMARY:
 *   The protective scope of the Geneva Conventions is a single treaty kernel
 *   that competing readings instantiate differently. This constraint is the
 *   universal_rights_reading: protection attaches to persons affected by
 *   armed conflict regardless of combatant status, with Common Article 3 and
 *   continuing human rights law forming a non-derogable floor. The reading
 *   expands the set of persons counted as protected to include all conflict
 *   participants, and it raises the cost imposed on state military operations
 *   by restricting targeting, detention, and interrogation practice. Its
 *   beneficiaries are non-state actors and civilian populations; the seat
 *   that bears the added cost is state military operational flexibility. Îµ
 *   is authored for the standing arrangement under contest - the
 *   protective-scope regime as it operates - assessed by this reading's own
 *   lights, not for the universal floor the reading would install.
 *
 * KEY AGENTS:
 *   - state_parties_to_geneva_conventions: institutional agenda setter (treaty amendment, reservations, interpretive acceptance) - constrained exit
 *   - state_military_commands: institutional cost-bearer - the seat whose operational discretion the reading restricts, constrained exit
 *   - icrc_interpretive_authority: institutional interpreter and detainee visitor - constrained by consent of detaining powers
 *   - human_rights_treaty_bodies: institutional interpreters applying human rights law in armed conflict - uneven jurisdiction
 *   - civilians_in_conflict_zones: powerless beneficiaries - trapped by geography
 *   - non_state_armed_group_members: moderate beneficiaries who can be targeted while active and protected once hors de combat - constrained
 *   - wartime_detainees: powerless dual-positioned seat - collect the guarantee, bear the enforcement gap, trapped
 *   - detaining_non_state_armed_groups: excluded holders of prisoners - bound by the floor but not seated in its interpretation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(geneva_conventions_protective_scope__universal_rights_reading, 0.58).
domain_priors:suppression_score(geneva_conventions_protective_scope__universal_rights_reading, 0.55).
domain_priors:theater_ratio(geneva_conventions_protective_scope__universal_rights_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__universal_rights_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__universal_rights_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__universal_rights_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__universal_rights_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(geneva_conventions_protective_scope__universal_rights_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(geneva_conventions_protective_scope__universal_rights_reading, tangled_rope).
narrative_ontology:human_readable(geneva_conventions_protective_scope__universal_rights_reading, "Universal protective floor in armed conflict (Common Article 3 plus human rights law reading)").
narrative_ontology:topic_domain(geneva_conventions_protective_scope__universal_rights_reading, "international_humanitarian_law/legal_theory/armed_conflict_studies").

domain_priors:requires_active_enforcement(geneva_conventions_protective_scope__universal_rights_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(geneva_conventions_protective_scope__universal_rights_reading, '98217a91-0fe3-4f60-bb84-f67a28fc2be5').
narrative_ontology:cs_kernel_codification('98217a91-0fe3-4f60-bb84-f67a28fc2be5', fixed_text).
narrative_ontology:cs_authority_grounding('98217a91-0fe3-4f60-bb84-f67a28fc2be5', practice).
narrative_ontology:cs_interpretation_layer_present('98217a91-0fe3-4f60-bb84-f67a28fc2be5').
narrative_ontology:cs_reading_relation('98217a91-0fe3-4f60-bb84-f67a28fc2be5', geneva_conventions_protective_scope__state_centric_reading, forecloses).
narrative_ontology:cs_reading_relation('98217a91-0fe3-4f60-bb84-f67a28fc2be5', geneva_conventions_protective_scope__hybrid_proportionality_reading, influences).
narrative_ontology:cs_axiom('98217a91-0fe3-4f60-bb84-f67a28fc2be5', foundational, protection_attaches_to_personhood_not_combatant_status).
narrative_ontology:cs_axiom_status(protection_attaches_to_personhood_not_combatant_status, holdable).
narrative_ontology:cs_axiom_grounding('98217a91-0fe3-4f60-bb84-f67a28fc2be5', protection_attaches_to_personhood_not_combatant_status, deontological).
narrative_ontology:cs_axiom('98217a91-0fe3-4f60-bb84-f67a28fc2be5', secondary, human_rights_law_continues_in_armed_conflict).
narrative_ontology:cs_axiom_status(human_rights_law_continues_in_armed_conflict, holdable).
narrative_ontology:cs_axiom_grounding('98217a91-0fe3-4f60-bb84-f67a28fc2be5', human_rights_law_continues_in_armed_conflict, conventional).
narrative_ontology:cs_reference_frame('98217a91-0fe3-4f60-bb84-f67a28fc2be5', personhood_grounded_protective_floor).
narrative_ontology:cs_drift_state('98217a91-0fe3-4f60-bb84-f67a28fc2be5', contemporary_security_detention_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('98217a91-0fe3-4f60-bb84-f67a28fc2be5', '').
narrative_ontology:cs_kernel_id(geneva_conventions_protective_scope__universal_rights_reading, geneva_conventions_protective_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(geneva_conventions_protective_scope__universal_rights_reading, civilians_in_conflict_zones).
narrative_ontology:constraint_beneficiary(geneva_conventions_protective_scope__universal_rights_reading, non_state_armed_group_members).
narrative_ontology:constraint_beneficiary(geneva_conventions_protective_scope__universal_rights_reading, wartime_detainees).
narrative_ontology:constraint_victim(geneva_conventions_protective_scope__universal_rights_reading, state_military_commands).
narrative_ontology:constraint_victim(geneva_conventions_protective_scope__universal_rights_reading, wartime_detainees).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the treaty-making and interpretive seats: they drafted the Conventions, file reservations, and decide whether to accept the expanded readings offered by courts and human rights bodies. Nearly every state is a party, so leaving means denunciation with heavy reputational and reciprocity cost; reinterpreting is far cheaper than exiting, which is why they argue about meaning rather than about membership.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__universal_rights_reading, state_parties_to_geneva_conventions, agenda_setter,
    institutional, generational, constrained, global).

% Plan and conduct operations, and under this reading must treat every affected person as legally protected: targeting decisions go through distinction and proportionality review, detention needs a legal basis and periodic review, interrogation is bounded by the minimum guarantees. They carry the compliance cost directly and argue the reading converts operational necessity into legal exposure; they also depend on the same regime to protect their own captured personnel, which is why they do not simply leave it.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__universal_rights_reading, state_military_commands, payer,
    institutional, immediate, constrained, global).

% The International Committee of the Red Cross: visits detainees, writes the Commentaries that supply the treaty's operative meaning, and presses parties in confidential bilateral channels. It enforces nothing, but it holds the interpretive pen; its access depends on the consent of detaining powers, which limits how hard it can push the universal reading in public.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__universal_rights_reading, icrc_interpretive_authority, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(geneva_conventions_protective_scope__universal_rights_reading, icrc_interpretive_authority, observer).

% Treaty bodies, regional courts, and UN human rights mechanisms: they apply human rights law in armed conflict, issue general comments, and decide individual complaints. Their authority over states is derivative and uneven; some states accept their jurisdiction and others reject it precisely where the protective question is sharpest, so their reach depends on the consent they can assemble.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__universal_rights_reading, human_rights_treaty_bodies, agenda_setter,
    institutional, generational, mobile, continental).

% The people living where the fighting happens: they receive what the floor promises on paper (distinction, humane treatment, relief), and their actual safety depends on belligerents' compliance and on whether anyone with power is answerable for violations. Their only exit is displacement, which is itself frequently the harm they are trying to escape.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__universal_rights_reading, civilians_in_conflict_zones, beneficiary,
    powerless, biographical, trapped, regional).

% Fighters of armed groups that are not a state's army: under this reading they are protected persons once hors de combat or detained, entitled to humane treatment and the minimum guarantees, even while they can be lawfully targeted while active. States frequently treat them instead as security threats outside the treaty, so the protection is something they must claim from a captor that denies their standing.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__universal_rights_reading, non_state_armed_group_members, beneficiary,
    moderate, biographical, constrained, local).

% Held without charge, often without a settled legal basis in non-international conflict: the floor gives them humane treatment and, under this reading, review of their detention, but the reviewer usually remains the detaining power. They collect the guarantee and bear the gap between guarantee and remedy; their exit options are the weakest of any seat in the story.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__universal_rights_reading, wartime_detainees, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(geneva_conventions_protective_scope__universal_rights_reading, wartime_detainees, beneficiary).

% Armed groups that hold prisoners themselves: they have no seat in the interpretive conversation and no standing before the bodies that define the floor, though the universal reading would bind them too. They appear in the story as holders of detainees rather than as participants in the law's meaning, and their absence is one reason the floor is written by the parties most able to enforce it against others.
narrative_ontology:constraint_stakeholder(geneva_conventions_protective_scope__universal_rights_reading, detaining_non_state_armed_groups, excluded,
    moderate, biographical, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(geneva_conventions_protective_scope__universal_rights_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a shared, reciprocal minimum of restraint in armed conflict: a common baseline of humane treatment for the wounded, the captured, and the non-fighting that every party can expect for its own people, and that neutral intermediaries can invoke on behalf of persons with no standing of their own.
% TRANSFER_FUNCTION: Moves operational discretion from military commands toward protected persons and the interpretive institutions that administer the floor. Targeting latitude, detention discretion, and interrogation methods are given up; legal protection, prisoner exchange, and the reciprocity that safeguards one's own forces flow back; interpretive authority flows to the ICRC, treaty bodies, and courts.
% ABSENT_VOICES: Detainees without counsel and populations under armed-group control have no standing before the powers that hold them; detaining non-state armed groups are bound but not seated; and states that reject the reading's authority are absent from the bodies that produce it. Their objection would be that the floor is authored by the strongest parties and applied to the weakest.
% DISAPPEARANCE_RATIONALE: Overnight disappearance would strip wartime detention of its legal vocabulary, remove the ICRC's access basis and the tribunals' charging grammar, and eliminate the reciprocity guarantees that protect captured soldiers. Prisoner exchange, detention review, and war crimes prosecution would have to be rebuilt on some other footing, and detaining powers would gain discretion immediately.
% FOUNDING_PROBLEM: Industrial interstate warfare in the first half of the twentieth century produced mass harm to persons with no means of self-protection, while the earlier Hague regime assumed the state protected its own nationals and offered little to people in enemy hands or in internal conflict. The 1949 Conventions sought a minimal floor that would not depend on reciprocity or on status.
% FOUNDING_PROBLEM_CORROBORATION: The ICRC's field detention records, UN Security Council thematic resolutions on protection of civilians, and human rights bodies attest from outside the beneficiary set that armed conflict still produces mass unprotected harm; state parties attest it selectively, most loudly where their adversaries are the violators. No party attests that the problem is solved.
narrative_ontology:disappearance_verdict(geneva_conventions_protective_scope__universal_rights_reading, world_rearranges).
narrative_ontology:founding_problem_status(geneva_conventions_protective_scope__universal_rights_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(geneva_conventions_protective_scope__universal_rights_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(geneva_conventions_protective_scope__universal_rights_reading, 'none', 1).
narrative_ontology:epsilon_provenance(geneva_conventions_protective_scope__universal_rights_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(geneva_conventions_protective_scope__universal_rights_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(geneva_conventions_protective_scope__universal_rights_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(geneva_conventions_protective_scope__universal_rights_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Îµ is authored for the standing arrangement under contest, not for the arrangement this reading endorses. From the universal reading's seat the regime does two things at once: it imposes real restriction on military operations (targeting review, detention limits, interrogation bounds) and it leaves large classes of affected persons without an effective guarantee, because the remedy for a detainee remains the detaining power. That is why Îµ sits at 0.58 rather than near zero or near one - the cost is not pure rent, it is the price of an incomplete protection. Suppression at 0.55 reflects the absence of exit: denunciation is expensive, detainees have no exit at all, and non-state groups are bound without consent. Theater at 0.42 reflects the visible gap between compliance activity (legal reviews, ratification, rhetorical invocation) and protection outcomes; it is not high enough to read the regime as purely performative, because the coordination function is real and contested. Accessibility collapse at 0.5 and resistance at 0.55 record that alternative orderings (bilateral arrangements, ad hoc tribunals, political settlement) remain available and that the reading is actively resisted by states. The measurement series run on one shared time grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the military command's seat the same structure reads as a constraint administered by outsiders - legal advisers, treaty bodies, and courts that do not carry the consequences of a failed operation. From the detainee's seat it reads as a promise without a mechanism: the guarantee exists and the reviewer is the jailer. From the ICRC's seat it reads as a working instrument whose authority is borrowed from the parties it monitors. The engine should compute these seats differently from the same structural data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Civilians in conflict zones, non-state armed group members, and wartime detainees are declared beneficiaries because the floor runs in their favor: they collect protection without administering the regime, so their directionality sits toward the beneficiary end. State military commands are declared victims because they bear the restriction: the reading converts operational discretion into legal exposure, so their directionality sits toward the target end. Detainees appear in both declarations: they collect the guarantees and bear the enforcement gap, and because they are trapped the trap dominates - which is why their seat is authored as payer with a beneficiary secondary role rather than the reverse. The ICRC and human rights bodies are in neither declaration: they administer interpretation, so their position is institutional rather than one of collecting or paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - mass harm to persons who cannot protect themselves - is not dead, so the mandate is not atrophied; the failure is enforcement, not obsolescence. The reading therefore does not classify as degraded-inertial: the theater ratio is moderate because compliance activity partly substitutes for protection, but the function is still claimed and still contested, not merely performed. If the regime were merely theatrical, state resistance would be lower and ICRC access would be pointless; both persist.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity_and_delta,
    'This constraint is one reading of the geneva_conventions_protective_scope kernel - which structural elements would a sibling reading actually change?',
    'Compare the three reading files: state_centric_reading narrows the protected set to privileged combatants under responsible command; hybrid_proportionality_reading keeps a person-based floor but scales its content by conflict classification. The shared kernel is the treaty text; the readings differ on the scope-of-person rule and on who authoritatively resolves it.',
    'If the scope-of-person rule is the only disagreement, the readings share Îµ structure and diverge only on victim-set membership; if they also disagree on interpretive authority, they are better modeled as separate linked constraints than as readings of one kernel.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity_and_delta, conceptual, 'Where the three readings of the Geneva protective-scope kernel actually diverge.').

omega_variable(
    status_based_versus_person_based_scope,
    'Does protection attach to combatant status (privileged versus unprivileged) or to personhood?',
    'State practice and opinio juris on so-called unprivileged belligerents (detention policy, military commissions, national court rulings), alongside ICJ and human rights body jurisprudence (Nuclear Weapons advisory opinion, Hamdan, general comments on derogation).',
    'Under a status-based scope, non-state fighters fall outside treaty protection and the victim set contracts to civilians in enemy hands; under a person-based scope the victim set includes all conflict participants and state operational flexibility is materially constrained.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(status_based_versus_person_based_scope, empirical, 'Whether IHL protection is status-indexed or personhood-indexed.').

omega_variable(
    hr_law_continuity_in_armed_conflict,
    'Does human rights law continue to apply in armed conflict as a supplementary floor, or does IHL operate as lex specialis that displaces it?',
    'ICJ decisions (Nuclear Weapons 1996, Wall 2004, DRC 2005), treaty body general comments, and state derogation practice during armed conflict.',
    'If human rights law continues, the floor is non-derogable in key respects and this reading''s axiom holds; if IHL displaces it, the floor collapses toward Common Article 3''s minimal guarantees and the reading reduces to a variant of the hybrid reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(hr_law_continuity_in_armed_conflict, conceptual, 'Whether human rights law supplements IHL or is displaced by it in armed conflict.').

omega_variable(
    theater_versus_function,
    'How much of the protective regime''s activity is functional protection rather than performative compliance?',
    'Detention visitation records and follow-up, ICRC confidential versus public reporting, prosecution rates for war crimes, and remedial outcomes actually obtained by detainees.',
    'High theater would support a degraded-inertial reading of the regime; low theater would support the claim that the coordination function is live. The current estimate sits between the two and is the main reason the claim is not resolved.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(theater_versus_function, empirical, 'Whether the protective regime''s activity is functional or performative.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(geneva_conventions_protective_scope__universal_rights_reading, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gene_tr_t0, geneva_conventions_protective_scope__universal_rights_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(gene_tr_t15, geneva_conventions_protective_scope__universal_rights_reading, theater_ratio, 15, 0.21).
narrative_ontology:measurement(gene_tr_t30, geneva_conventions_protective_scope__universal_rights_reading, theater_ratio, 30, 0.27).
narrative_ontology:measurement(gene_tr_t45, geneva_conventions_protective_scope__universal_rights_reading, theater_ratio, 45, 0.33).
narrative_ontology:measurement(gene_tr_t60, geneva_conventions_protective_scope__universal_rights_reading, theater_ratio, 60, 0.39).
narrative_ontology:measurement(gene_tr_t75, geneva_conventions_protective_scope__universal_rights_reading, theater_ratio, 75, 0.42).

% Extraction over time
narrative_ontology:measurement(gene_be_t0, geneva_conventions_protective_scope__universal_rights_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(gene_be_t15, geneva_conventions_protective_scope__universal_rights_reading, base_extractiveness, 15, 0.43).
narrative_ontology:measurement(gene_be_t30, geneva_conventions_protective_scope__universal_rights_reading, base_extractiveness, 30, 0.48).
narrative_ontology:measurement(gene_be_t45, geneva_conventions_protective_scope__universal_rights_reading, base_extractiveness, 45, 0.52).
narrative_ontology:measurement(gene_be_t60, geneva_conventions_protective_scope__universal_rights_reading, base_extractiveness, 60, 0.56).
narrative_ontology:measurement(gene_be_t75, geneva_conventions_protective_scope__universal_rights_reading, base_extractiveness, 75, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(gene_su_t0, geneva_conventions_protective_scope__universal_rights_reading, suppression_requirement, 0, 0.22).
narrative_ontology:measurement(gene_su_t15, geneva_conventions_protective_scope__universal_rights_reading, suppression_requirement, 15, 0.27).
narrative_ontology:measurement(gene_su_t30, geneva_conventions_protective_scope__universal_rights_reading, suppression_requirement, 30, 0.33).
narrative_ontology:measurement(gene_su_t45, geneva_conventions_protective_scope__universal_rights_reading, suppression_requirement, 45, 0.44).
narrative_ontology:measurement(gene_su_t60, geneva_conventions_protective_scope__universal_rights_reading, suppression_requirement, 60, 0.51).
narrative_ontology:measurement(gene_su_t75, geneva_conventions_protective_scope__universal_rights_reading, suppression_requirement, 75, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(geneva_conventions_protective_scope__universal_rights_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(geneva_conventions_protective_scope__universal_rights_reading, geneva_conventions_protective_scope__state_centric_reading).
narrative_ontology:affects_constraint(geneva_conventions_protective_scope__universal_rights_reading, geneva_conventions_protective_scope__hybrid_proportionality_reading).

% DUAL FORMULATION NOTE:
% One of three readings of the same treaty kernel. The state-centric reading narrows the protected set by status; the hybrid reading scales content by conflict classification; this reading holds the person-based floor universal. They share the kernel text and diverge on scope-of-person and interpretive authority, so each is authored as its own Îµ-invariant constraint and linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
