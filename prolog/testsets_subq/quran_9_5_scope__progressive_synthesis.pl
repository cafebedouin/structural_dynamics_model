% ============================================================================
% CONSTRAINT STORY: quran_9_5_scope__progressive_synthesis
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_quran_9_5_scope__progressive_synthesis, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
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
 *   constraint_id: quran_9_5_scope__progressive_synthesis
 *   human_readable: Quran 9:5 as Expired Political Directive: Ethical Trajectory Supersession
 *   domain: religious/hermeneutical/political_theology
 *
 * SUMMARY:
 *   Verse 9:5 addresses polytheist tribes with whom treaties had been broken:
 *   'slay the polytheists wherever you find them, seize them, besiege
 *   them...'. Classical jurisprudence gave it a permanent legal role (war
 *   doctrine, apostasy, treatment of non-Muslim polities). This story is ONE
 *   reading of the quran_9_5_scope kernel: progressive_synthesis. It holds
 *   that the verse is a time-bound 7th-century political directive to a
 *   specific treaty-breaking order, not an eternal legal command, and that
 *   the Quranic ethical trajectory (justice, protection of the vulnerable,
 *   non-coercion in religion) supersedes literalist application. Under this
 *   reading the verse exits active constraint space: it binds neither
 *   polytheists nor Muslims, and its extraction on the governed is nil. The
 *   constraint whose metrics are authored here is therefore the reading
 *   itself in the interpretive field: it coordinates a shared ethic across
 *   communities while deauthorizing the textualist institutions whose office
 *   rests on the verse's permanent command. Its beneficiaries are
 *   secular-pluralist orders, conscience communities, and religious
 *   minorities; its cost-bearers are the textualist juristic establishment.
 *   The reading is one of three siblings in the kernel family; see
 *   kernel_context and the kernel omega.
 *
 * KEY AGENTS:
 *   - reformist_exegetes: Agenda setter (organized/constrained) - advance the reading through scholarship and civil society
 *   - state_religious_bureaucracies: Agenda setter (institutional/constrained) - administer public Islam and shift with political conditions
 *   - textualist_juristic_establishment: Primary cost-bearer (institutional/identity_locked) - authority constituted by the verse's ongoing command
 *   - secular_pluralist_orders: Beneficiary (institutional/mobile) - gain legal space and a coexistence argument
 *   - muslim_conscience_communities: Beneficiary (powerless/constrained) - gain breathing room at the cost of textual certainty
 *   - religious_minorities: Beneficiary (powerless/constrained) - gain safety without a voice in the contest
 *   - historical_polytheist_addressees: Excluded (powerless/trapped) - the verse's original addressees, spoken about without them
 *   - comparative_hermeneutics_scholars: Analytical observer (analytical/analytical) - supply comparative and historical evidence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quran_9_5_scope__progressive_synthesis, 0.38).
domain_priors:suppression_score(quran_9_5_scope__progressive_synthesis, 0.25).
domain_priors:theater_ratio(quran_9_5_scope__progressive_synthesis, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quran_9_5_scope__progressive_synthesis, extractiveness, 0.38).
narrative_ontology:constraint_metric(quran_9_5_scope__progressive_synthesis, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(quran_9_5_scope__progressive_synthesis, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quran_9_5_scope__progressive_synthesis, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(quran_9_5_scope__progressive_synthesis, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quran_9_5_scope__progressive_synthesis, tangled_rope).
narrative_ontology:human_readable(quran_9_5_scope__progressive_synthesis, "Quran 9:5 as Expired Political Directive: Ethical Trajectory Supersession").
narrative_ontology:topic_domain(quran_9_5_scope__progressive_synthesis, "religious/hermeneutical/political_theology").

domain_priors:requires_active_enforcement(quran_9_5_scope__progressive_synthesis).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quran_9_5_scope__progressive_synthesis, '226e9f27-30ca-4239-b7de-fe35ceb9761a').
narrative_ontology:cs_kernel_codification('226e9f27-30ca-4239-b7de-fe35ceb9761a', fixed_text).
narrative_ontology:cs_authority_grounding('226e9f27-30ca-4239-b7de-fe35ceb9761a', practice).
narrative_ontology:cs_interpretation_layer_present('226e9f27-30ca-4239-b7de-fe35ceb9761a').
narrative_ontology:cs_reading_relation('226e9f27-30ca-4239-b7de-fe35ceb9761a', quran_9_5_scope__abrogating_universal, forecloses).
narrative_ontology:cs_reading_relation('226e9f27-30ca-4239-b7de-fe35ceb9761a', quran_9_5_scope__contextual_defensive, coexists_with).
narrative_ontology:cs_axiom('226e9f27-30ca-4239-b7de-fe35ceb9761a', foundational, ethical_trajectory_governs_application).
narrative_ontology:cs_axiom_status(ethical_trajectory_governs_application, holdable).
narrative_ontology:cs_axiom_grounding('226e9f27-30ca-4239-b7de-fe35ceb9761a', ethical_trajectory_governs_application, deontological).
narrative_ontology:cs_axiom('226e9f27-30ca-4239-b7de-fe35ceb9761a', secondary, verse_directive_expired_with_political_occasion).
narrative_ontology:cs_axiom_status(verse_directive_expired_with_political_occasion, holdable).
narrative_ontology:cs_axiom_grounding('226e9f27-30ca-4239-b7de-fe35ceb9761a', verse_directive_expired_with_political_occasion, empirically_contingent).
narrative_ontology:cs_reference_frame('226e9f27-30ca-4239-b7de-fe35ceb9761a', quranic_ethical_trajectory_primacy).
narrative_ontology:cs_drift_state('226e9f27-30ca-4239-b7de-fe35ceb9761a', contemporary_pluralist_moment, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('226e9f27-30ca-4239-b7de-fe35ceb9761a', '').
narrative_ontology:cs_kernel_id(quran_9_5_scope__progressive_synthesis, quran_9_5_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quran_9_5_scope__progressive_synthesis, secular_pluralist_orders).
narrative_ontology:constraint_beneficiary(quran_9_5_scope__progressive_synthesis, muslim_conscience_communities).
narrative_ontology:constraint_beneficiary(quran_9_5_scope__progressive_synthesis, religious_minorities).
narrative_ontology:constraint_victim(quran_9_5_scope__progressive_synthesis, textualist_juristic_establishment).
narrative_ontology:constraint_vindicates(quran_9_5_scope__progressive_synthesis, quranic_ethical_trajectory_hermeneutic).
narrative_ontology:constraint_vindicates(quran_9_5_scope__progressive_synthesis, non_coercion_in_religion).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Scholars, preachers, and lay intellectuals who argue that verse 9:5 addresses a specific 7th-century political order and that the Quran's ethical direction governs its application. They advance the reading through universities, seminaries, publishing houses, and civil-society networks. They set the interpretive agenda but command no enforcement machinery; their standing depends on persuasion, and in several states they face prosecution or loss of credentials for the argument they make. Individually they can move between academic, state, and civil-society positions, but only by leaving or risking religious institutional standing.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__progressive_synthesis, reformist_exegetes, agenda_setter,
    organized, generational, constrained, global).

% State mufti offices, ministries of religious affairs, and official councils that administer public Islam. They can promote or discourage the reading through fatwas, curricula, mosque licensing, and appointments. They are constrained from both sides: they need legitimacy with textualist constituencies and with governments, so their stance shifts with political conditions more than with the argument's merits.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__progressive_synthesis, state_religious_bureaucracies, agenda_setter,
    institutional, generational, constrained, national).

% Seminaries, juristic councils, and scholars who hold that verse 9:5 retains binding legal force. Their institutional authority is constituted by the verse's ongoing command: a reading that retires it removes the ground of their interpretive office, along with the legal, educational, and political roles built on that office. They resist with exegetical argument, control of curricula and fatwas, and alliances with states. For them, exit from the position would mean abandoning the identity that makes them authorities at all.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__progressive_synthesis, textualist_juristic_establishment, payer,
    institutional, generational, identity_locked, global).

% Constitutional orders, courts, and civil-society frameworks that organize plural coexistence and freedom of conscience. They gain legal space and a usable theological argument whenever a war directive is retired from public law. They can engage the theological contest or ignore it, and they do not administer the reading or compel its acceptance; their gain is the absence of a coercion they never had to counter on their own.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__progressive_synthesis, secular_pluralist_orders, beneficiary,
    institutional, generational, mobile, global).

% Ordinary believers who live under whichever reading prevails in their communities. They carry the practical consequences of literalist enforcement (penalties for dissent, restrictions on women, pressure against leaving) and would gain breathing room from the trajectory reading. They have little voice in scholarly adjudication and cannot easily leave the religious field that defines their social world; accepting the reading also costs them a measure of textual certainty.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__progressive_synthesis, muslim_conscience_communities, beneficiary,
    powerless, biographical, constrained, national).

% Non-Muslim communities and dissenters who have historically been the object of the verse's political logic. Their safety and civic standing improve when the verse is read as expired, but they are spectators to an internal interpretive contest: they cannot vote in it, and their condition changes with rulings they do not control.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__progressive_synthesis, religious_minorities, beneficiary,
    powerless, biographical, constrained, national).

% The 7th-century tribal communities the verse originally addressed. They cannot speak in the contemporary contest; their situation is represented only by scholars. Every reading, including this one, speaks about them without them.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__progressive_synthesis, historical_polytheist_addressees, excluded,
    powerless, immediate, trapped, local).

% Historians and comparative scholars of scripture who study how communities retire or retain war directives. They do not adjudicate the theological claim; they supply the historical and comparative evidence (occasion-of-revelation research, parallel cases in other traditions) that both sides cite.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__progressive_synthesis, comparative_hermeneutics_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(quran_9_5_scope__progressive_synthesis, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps a fixed revealed text authoritative for a global community whose political and moral circumstances have changed beyond recognition: the reading indexes the verse's political directive to its occasion so that revelation remains canonical while its war logic is retired. It also coordinates a shared ethic across Muslims and non-Muslims who otherwise contest the same text.
% TRANSFER_FUNCTION: Moves interpretive authority (with the legal standing that rides on it) from textualist juristic institutions to a diffuse field of reformist exegesis, state religious administration, and pluralist legal orders. The verse's directive transfers nothing to polytheists or Muslims under this reading, because it is read as expired; what moves is authority over the text's meaning.
% ABSENT_VOICES: The 7th-century polytheist addressees and their descendants cannot speak in the contest; lay believers, especially women, are subject to rulings they do not adjudicate; and communities that reject the reading (jihadist and quietist literalists alike) are excluded from the scholarly framing that decides what counts as 'the Muslim position'. If present, the polytheists would ask by what right a verse about them is retired or retained without them.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, the interpretive field would reorganize around the literalist pole: juristic institutions would recover their monopoly on public meaning, state religious bureaucracies would shift their fatwas and curricula, pluralist legal orders would lose a theological argument they cite for coexistence, and conscience communities and minorities would face a more closed public field. The text itself would not change; what would rearrange is who may speak for it.
% FOUNDING_PROBLEM: How can a community hold a fixed revealed text as authoritative while its political directives are bound to a vanished social order? The reading addresses the problem of textual authority outlasting the circumstances that made a directive intelligible, and the further problem of a war directive that would otherwise govern relations with non-Muslims indefinitely.
% FOUNDING_PROBLEM_CORROBORATION: The problem is attested outside the beneficiary set: the textualist establishment itself concedes the tension (it answers it with abrogation, occasion, and the doctrine of applicable analogy), historians of the Quranic text document the Medinan political setting from sources independent of the reformist reading, and comparative hermeneutics scholars document the same text-versus-circumstance problem in other traditions. What is contested is the resolution, not the problem: the textualists attest the problem is live but deny that trajectory supersession is a legitimate answer.
narrative_ontology:disappearance_verdict(quran_9_5_scope__progressive_synthesis, world_rearranges).
narrative_ontology:founding_problem_status(quran_9_5_scope__progressive_synthesis, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quran_9_5_scope__progressive_synthesis, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quran_9_5_scope__progressive_synthesis, 'none', 1).
narrative_ontology:epsilon_provenance(quran_9_5_scope__progressive_synthesis, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quran_9_5_scope__progressive_synthesis_tests).
:- end_tests(quran_9_5_scope__progressive_synthesis_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. Claimed type is tangled_rope: the reading does genuine coordination work (it keeps a fixed text authoritative across a changed world and gives Muslims and non-Muslims a shared ethic to argue from) while concentrating cost on a specific institutional seat (the textualist establishment whose authority is constituted by the verse's permanent command), and it must be actively maintained by interpretive institutions against the plain text's literal force. Extraction is authored at 0.38: the reading's extractive edge falls on the textualist establishment's standing and on the interpretive labor it imposes, NOT on the verse's governed parties, who are unconstrained under this reading. Suppression is low (0.25): the reading argues rather than coerces and literalist alternatives remain fully available; the limited suppression is institutional gatekeeping (licensing, curricula, publishing). Accessibility collapse is low (0.35) for the same reason: a fixed, plain text keeps the rival reading permanently available, so acceptance requires continuous argument. Resistance is high (0.72): the textualist establishment resists with exegetical, institutional, and political resources. Theater is 0.42 and rising: a large share of the reading's public output is apologetic performance that does not alter legal structures. The measurement series run on a single shared grid (0, 6, 12, 18, 24, 30; one unit is roughly 45 years, 0 = classical consolidation, 30 = contemporary) as modeled historical estimates; the endpoint values equal the authored scalars.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is the point of the kernel. From the textualist seat the reading is an extractive secularizing move: it strips a divine command of force and transfers authority to those who deny it, and its 'trajectory' looks like preference dressed as hermeneutics. From the reformist seat it is recovery: the text's own ethic finally read as governing. From the pluralist and conscience seats it is coordination that relieves coercion, mostly invisible because its benefit is the absence of a harm. The engine computes each seat from power and exit; this story does not decide which description is true.
 *
 * DIRECTIONALITY LOGIC:
 *   The structural declarations do the work, not overrides. The textualist establishment is declared a victim and carries institutional power with identity-locked exit: its authority IS the verse's ongoing command, so the reading's success is a direct cost and it sits near the full-target end. Secular-pluralist orders are beneficiaries with mobile exit: they gain legal and cultural space without being governed by the reading, so they sit near the beneficiary end. Conscience communities and religious minorities are beneficiaries with constrained exit and no voice: they gain relief but bear the uncertainty of a contested interpretation, so they sit low but not at zero. Reformist exegetes are agenda setters who gain hearing rather than rents, and state religious bureaucracies both administer and are constrained by the contest; their positions are mixed and the engine's power-atom fallbacks apply. No overrides are authored because the beneficiary/victim declarations plus exit already capture the asymmetry.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification guards against two misreadings. Read only the reading's self-presentation (ethical coordination, no coercion, no losers) and it would look like pure coordination; read only the textualists' account (sacred authority transferred to secularizing elites) and it would look like pure extraction with a hermeneutic cover. The structural data support neither: there is a genuine coordination function AND a concentrated institutional cost AND active interpretive enforcement, which is the hybrid case. The theater ratio is authored as a symptom, not a test: performative apologetics is real and rising, but the reading is not merely theatrical (it changes curricula, fatwas, and legal arguments), so it is not a degraded/inertial case. The verse's own mandate has outlived its function under this reading (its founding problem, 7th-century treaty politics, is dead), but the READING's mandate is live: the text-circumstance problem it addresses is not resolved. That is why the founding-problem status is authored live while the verse is authored as expired.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_progressive_synthesis,
    'This constraint is one reading of kernel quran_9_5_scope (progressive_synthesis: the verse is a time-bound political directive and the ethical trajectory supersedes literalist application). Where do the sibling readings abrogating_universal and contextual_defensive diverge structurally?',
    'Compare the sibling constraints directly: abrogating_universal keeps the verse in active constraint space as a standing universal obligation (polytheists as targets, juristic-military establishment as beneficiary); contextual_defensive keeps it as a treaty-bound defensive authorization (partial re-entry, narrower target set); progressive_synthesis retires it entirely.',
    'If the verse retains binding force (contextual_defensive), the governed parties re-enter as cost-bearers and extraction rises; if it is universal (abrogating_universal), the beneficiary set inverts toward the juristic-military establishment and this reading''s beneficiaries lose standing.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_progressive_synthesis, conceptual, 'Committer-frame record: this story is the progressive_synthesis reading of the 9:5 scope kernel, and the disagreement is located in the verse''s normative duration.').

omega_variable(
    extraction_referent_ambiguity,
    'Is the extraction of this reading measured on the parties the verse governs (polytheists, Muslims) or on the authority structures it deauthorizes (the textualist establishment)?',
    'Separate the verse''s directive, which this reading retires (extraction on the governed near zero), from the reading''s operation in the interpretive field (institutional cost to the textualist establishment). The authored epsilon refers to the latter; a competing framing would measure the former.',
    'If the governed parties are the referent, the reading is near-pure coordination with negligible extraction; if the deauthorized institutions are the referent, it is a hybrid that redistributes authority and concentrates cost on one seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_referent_ambiguity, conceptual, 'Which seat bears the extraction under a retirement reading.').

omega_variable(
    trajectory_selection_criterion,
    'By what non-circular criterion is the Quran''s ethical trajectory identified, given that the same text contains both warlike and merciful material?',
    'Test competing orderings (chronological revelation order, maqasid hierarchy, community consensus) against each other: convergence gives the reading an independent basis; divergence shows the trajectory is selected by prior moral preference.',
    'If no independent criterion exists, the reading''s coordination function is weaker and its theater ratio higher: it becomes a position maintained by institutional preference rather than by the text''s own direction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(trajectory_selection_criterion, conceptual, 'Whether the ethical trajectory is discovered in the text or imposed on it.').

omega_variable(
    verse_exit_completeness,
    'Does verse 9:5 exit active constraint space entirely, or does it retain an ethical residue (honoring treaties, condemning treachery) that still binds?',
    'Examine the verse''s internal conditions (the treaty clause of 9:4), the surah''s structure, and whether any legal practice continues to cite the verse for defensive or punitive purposes.',
    'A residual binding would return the verse to partial constraint space and push this reading toward the contextual_defensive sibling; complete exit leaves the textualist establishment as the only payer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(verse_exit_completeness, empirical, 'Whether the directive is fully retired or leaves a normative remainder.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quran_9_5_scope__progressive_synthesis, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qura_tr_t0, quran_9_5_scope__progressive_synthesis, theater_ratio, 0, 0.18).
narrative_ontology:measurement(qura_tr_t6, quran_9_5_scope__progressive_synthesis, theater_ratio, 6, 0.22).
narrative_ontology:measurement(qura_tr_t12, quran_9_5_scope__progressive_synthesis, theater_ratio, 12, 0.29).
narrative_ontology:measurement(qura_tr_t18, quran_9_5_scope__progressive_synthesis, theater_ratio, 18, 0.35).
narrative_ontology:measurement(qura_tr_t24, quran_9_5_scope__progressive_synthesis, theater_ratio, 24, 0.4).
narrative_ontology:measurement(qura_tr_t30, quran_9_5_scope__progressive_synthesis, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(qura_be_t0, quran_9_5_scope__progressive_synthesis, base_extractiveness, 0, 0.12).
narrative_ontology:measurement(qura_be_t6, quran_9_5_scope__progressive_synthesis, base_extractiveness, 6, 0.17).
narrative_ontology:measurement(qura_be_t12, quran_9_5_scope__progressive_synthesis, base_extractiveness, 12, 0.24).
narrative_ontology:measurement(qura_be_t18, quran_9_5_scope__progressive_synthesis, base_extractiveness, 18, 0.31).
narrative_ontology:measurement(qura_be_t24, quran_9_5_scope__progressive_synthesis, base_extractiveness, 24, 0.36).
narrative_ontology:measurement(qura_be_t30, quran_9_5_scope__progressive_synthesis, base_extractiveness, 30, 0.38).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(quran_9_5_scope__progressive_synthesis, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quran_9_5_scope__progressive_synthesis, identity_coordination).
narrative_ontology:affects_constraint(quran_9_5_scope__progressive_synthesis, quran_9_5_scope__abrogating_universal).
narrative_ontology:affects_constraint(quran_9_5_scope__progressive_synthesis, quran_9_5_scope__contextual_defensive).

% DUAL FORMULATION NOTE:
% Kernel quran_9_5_scope decomposes into three readings (abrogating_universal, contextual_defensive, progressive_synthesis), each a separate constraint with its own epsilon and beneficiary/victim structure. The edges record family membership: this reading pressures the contextual reading's legitimacy conditions and directly contests the abrogating reading's permanence premise. They are not one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
