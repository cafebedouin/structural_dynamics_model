% ============================================================================
% CONSTRAINT STORY: quranic_gender_verses__progressive_abrogation
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_quranic_gender_verses__progressive_abrogation, []).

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
 *   constraint_id: quranic_gender_verses__progressive_abrogation
 *   human_readable: Gender-Differentiated Guardianship, Testimony, and Inheritance Regime under the Qur'anic gender verses (progressive-abrogation reading)
 *   domain: religious law/hermeneutics/gender
 *
 * SUMMARY:
 *   This story is the progressive_abrogation reading of the kernel
 *   quranic_gender_verses, and it is about the standing arrangement that the
 *   reading contests: the gender-differentiated legal regime (guardianship
 *   consent, unequal inheritance, discounted testimony, unilateral divorce,
 *   obedience and discipline rules) built by classical jurisprudence from the
 *   verses that address women directly. The reading holds that the corpus is
 *   an incomplete trajectory rather than a settled code: earlier
 *   gender-specific rules are particulars whose normative force is superseded
 *   by later egalitarian principles (49:13 universal human dignity; 9:71
 *   mutual alliance of believing men and women; 33:35 paired virtues), by
 *   extending naskh from legal rulings to ethical principles. Per the
 *   kernel-reading rule, the referent for the metrics is the standing
 *   arrangement assessed by this reading's lights, not the egalitarian
 *   alternative it endorses.
 *
 * KEY AGENTS:
 *   - women_under_guardianship: primary target (powerless/trapped) â bears the permission regime, inheritance discount, and obedience obligations; excluded from the bodies that interpret the verses.
 *   - women_reformist_scholars: secondary target (moderate/identity_locked) â bears credentialing and heresy costs for advancing the trajectory reading.
 *   - male_guardians: primary beneficiary (organized/constrained) â collects authority, mobility, and the larger inheritance share.
 *   - traditional_fuqaha: agenda setter and secondary beneficiary (institutional/constrained) â administers the doctrine and collects deference.
 *   - state_religious_establishments: agenda setter (institutional/constrained) â enforces through courts, registries, and police.
 *   - reformist_state_legislatures: agenda setter (institutional/arbitrage) â edits at the margin with school-shopping latitude.
 *   - communities_bound_to_literal_reading: beneficiary (organized/constrained) â collects identity and order; would bear disruption from a reversal.
 *   - transnational_human_rights_bodies: analytical observer (institutional/analytical) â monitors without enforcement power.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quranic_gender_verses__progressive_abrogation, 0.8).
domain_priors:suppression_score(quranic_gender_verses__progressive_abrogation, 0.78).
domain_priors:theater_ratio(quranic_gender_verses__progressive_abrogation, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quranic_gender_verses__progressive_abrogation, extractiveness, 0.8).
narrative_ontology:constraint_metric(quranic_gender_verses__progressive_abrogation, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(quranic_gender_verses__progressive_abrogation, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quranic_gender_verses__progressive_abrogation, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(quranic_gender_verses__progressive_abrogation, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quranic_gender_verses__progressive_abrogation, tangled_rope).
narrative_ontology:human_readable(quranic_gender_verses__progressive_abrogation, "Gender-Differentiated Guardianship, Testimony, and Inheritance Regime under the Qur'anic gender verses (progressive-abrogation reading)").
narrative_ontology:topic_domain(quranic_gender_verses__progressive_abrogation, "religious law/hermeneutics/gender").

domain_priors:requires_active_enforcement(quranic_gender_verses__progressive_abrogation).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quranic_gender_verses__progressive_abrogation, '1e46358b-797c-4e6b-a9e6-9da6a40466f6').
narrative_ontology:cs_kernel_codification('1e46358b-797c-4e6b-a9e6-9da6a40466f6', fixed_text).
narrative_ontology:cs_authority_grounding('1e46358b-797c-4e6b-a9e6-9da6a40466f6', expertise).
narrative_ontology:cs_interpretation_layer_present('1e46358b-797c-4e6b-a9e6-9da6a40466f6').
narrative_ontology:cs_reading_relation('1e46358b-797c-4e6b-a9e6-9da6a40466f6', quranic_gender_verses__literal_hierarchical, forecloses).
narrative_ontology:cs_reading_relation('1e46358b-797c-4e6b-a9e6-9da6a40466f6', quranic_gender_verses__contextual_egalitarian, coexists_with).
narrative_ontology:cs_axiom('1e46358b-797c-4e6b-a9e6-9da6a40466f6', foundational, quranic_ethical_trajectory_abrogates_earlier_rules).
narrative_ontology:cs_axiom_status(quranic_ethical_trajectory_abrogates_earlier_rules, holdable).
narrative_ontology:cs_axiom_grounding('1e46358b-797c-4e6b-a9e6-9da6a40466f6', quranic_ethical_trajectory_abrogates_earlier_rules, theological).
narrative_ontology:cs_axiom('1e46358b-797c-4e6b-a9e6-9da6a40466f6', secondary, universal_human_dignity_outranks_gendered_particulars).
narrative_ontology:cs_axiom_status(universal_human_dignity_outranks_gendered_particulars, holdable).
narrative_ontology:cs_axiom_grounding('1e46358b-797c-4e6b-a9e6-9da6a40466f6', universal_human_dignity_outranks_gendered_particulars, deontological).
narrative_ontology:cs_reference_frame('1e46358b-797c-4e6b-a9e6-9da6a40466f6', quranic_ethical_trajectory).
narrative_ontology:cs_drift_state('1e46358b-797c-4e6b-a9e6-9da6a40466f6', contemporary_fiqh_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('1e46358b-797c-4e6b-a9e6-9da6a40466f6', '').
narrative_ontology:cs_kernel_id(quranic_gender_verses__progressive_abrogation, quranic_gender_verses).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quranic_gender_verses__progressive_abrogation, male_guardians).
narrative_ontology:constraint_beneficiary(quranic_gender_verses__progressive_abrogation, communities_bound_to_literal_reading).
narrative_ontology:constraint_victim(quranic_gender_verses__progressive_abrogation, women_under_guardianship).
narrative_ontology:constraint_victim(quranic_gender_verses__progressive_abrogation, women_reformist_scholars).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(quranic_gender_verses__progressive_abrogation, traditional_fuqaha).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interpret the verses into positive doctrine across the schools of law, staff courts and seminaries, issue fatwas, and control credentials. Their standing rests on continuity with the settled reading, so a trajectory reading delegitimizes the corpus they administer. Individual jurists can dissent, but the institutions they serve are bound to the settled reading.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__progressive_abrogation, traditional_fuqaha, agenda_setter,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(quranic_gender_verses__progressive_abrogation, traditional_fuqaha, beneficiary).

% Courts, muftis, ministries, and morality police enforce the rules through marriage registration, guardianship permissions, inheritance adjudication, and penalties for disobedience or dress violations. They draw legitimacy from custodianship of religion and are pressed by both reformist and conservative constituencies; the state can select among school opinions when it wants.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__progressive_abrogation, state_religious_establishments, agenda_setter,
    institutional, generational, constrained, national).

% Select among school opinions to codify family law (Tunisia 1956, Morocco 2004, Egypt's expansion of khul', Jordan 2019), claiming religious legitimacy while reducing the costliest rules. They have not equalized inheritance and cannot repudiate the corpus wholesale without a legitimacy crisis, so they edit at the margin with considerable latitude.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__progressive_abrogation, reformist_state_legislatures, agenda_setter,
    institutional, generational, arbitrage, national).

% Fathers, husbands, and brothers hold authority over marriage, travel, work, and some medical decisions, take the larger inheritance share as agnates, and hold unilateral divorce. They also carry maintenance obligations and honor expectations. Stepping out of the role costs social standing more than material position.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__progressive_abrogation, male_guardians, beneficiary,
    organized, biographical, constrained, national).

% Congregations, families, and networks whose moral identity and daily practice are organized around the literal reading. They receive a legible gendered order, honor codes, and continuity with ancestors; a normative reversal would destabilize their self-understanding. They are not a monolith, but as a class they collect the arrangement's stability.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__progressive_abrogation, communities_bound_to_literal_reading, beneficiary,
    organized, generational, constrained, global).

% Need a male relative's consent for marriage, travel, work, and in some states medical care; receive half a brother's inheritance share; face higher evidentiary thresholds and restricted divorce access; in some states face penalties for disobedience or dress violations. Marriage transfers the guardian without removing the structure, and emigration is rarely available.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__progressive_abrogation, women_under_guardianship, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(quranic_gender_verses__progressive_abrogation, women_under_guardianship, excluded).

% Exegetes and academics who read the verses as a trajectory toward egalitarian dignity, whether by reordering naskh or by maqasid reasoning. They face accusations of heresy, exclusion from mosque boards and state institutions, loss of posts in conservative institutions, and in some countries security risk. Their faith and scholarship are fused with the tradition they critique, so exit would mean leaving community or the enterprise itself.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__progressive_abrogation, women_reformist_scholars, payer,
    moderate, biographical, identity_locked, global).

% CEDAW committee members, UN special rapporteurs, and human-rights courts monitor reservations to CEDAW Article 16 and family-law discriminations; they can name, shame, and fund advocacy but cannot enforce. Their categories are received as external pressure by state establishments.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__progressive_abrogation, transnational_human_rights_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(quranic_gender_verses__progressive_abrogation, male_guardians).
narrative_ontology:fixing_cost_class(quranic_gender_verses__progressive_abrogation, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Orders marriage, divorce, maintenance, paternity, custody, and inheritance across generations so that households can form, dissolve, and transfer property without ad hoc dispute; supplies a shared legal-moral vocabulary for millions of families.
% TRANSFER_FUNCTION: Moves authority, mobility, and property from women to male guardians and to the juristic institutions that adjudicate: guardianship consent over marriage and travel, the greater inheritance share to male agnates, unilateral divorce to husbands, discounted testimony, maintenance obligations in the other direction, and deference to the interpreters.
% ABSENT_VOICES: Women governed by the arrangement are largely absent from the bodies that interpret it; reformist exegetes are marginal in most seminaries and state establishments; the trajectory reading itself is cited mostly as dissent. Internal critics and non-Muslim observers are heard mainly through transnational human-rights channels.
% DISAPPEARANCE_RATIONALE: Inheritance, custody, marriage validity, divorce access, and maintenance would redistribute immediately; states that derive legitimacy from custodianship of the law would face a legitimacy crisis; millions of household arrangements would reorganize. The coordination function would not vanish but would be re-instantiated on different terms.
% FOUNDING_PROBLEM: A new polity in 7th-century Arabia needed legible rules for inheritance, marriage dissolution, maintenance, paternity, and custody, in a setting where prior practice varied among tribal custom, late antique provincial law, and existing Jewish and Christian communities; the verses supplied differentiated rules that fit that setting's household structure.
% FOUNDING_PROBLEM_CORROBORATION: Historians of Islamic law (outside the beneficiary set) attest the problem-solving genealogy; traditional authorities attest instead a revelatory origin whose problem is moral order; the progressive reading attests that the original problem has transformed and the differentiated rules are obsolete. No party outside the beneficiary set attests that the gender-differentiated rules remain necessary to the coordination problem.
narrative_ontology:disappearance_verdict(quranic_gender_verses__progressive_abrogation, world_rearranges).
narrative_ontology:founding_problem_status(quranic_gender_verses__progressive_abrogation, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quranic_gender_verses__progressive_abrogation, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quranic_gender_verses__progressive_abrogation, 'none', 1).
narrative_ontology:epsilon_provenance(quranic_gender_verses__progressive_abrogation, 0.8, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quranic_gender_verses__progressive_abrogation_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(quranic_gender_verses__progressive_abrogation, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(quranic_gender_verses__progressive_abrogation_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high (0.80) because the arrangement transfers authority, mobility, and property from women to guardians and to the juristic institutions that adjudicate; suppression is higher (0.78) because persistence in the core jurisdictions depends on courts, guardians, and police rather than on the governed population's preference. Theater is moderate (0.42 at the end of the interval) and rising: courts and registries do real work, but a growing share of enforcement activity is symbolic policing of dress, obedience, and public morality. Accessibility collapse (0.65) and resistance (0.55) are middling because reformist jurisdictions (Tunisia, Morocco, Turkey) have opened real exits while core jurisdictions (Iran, Afghanistan, Saudi Arabia until the 2018-19 reforms) have closed them. All three series share one time grid so no metric is sampled where another is missing; suppression_requirement is non-monotone (falling with state secularization, rising with Islamist mobilization, dipping with reform, rising again after 2021) and is authored because enforcement capacity is the dynamic being traced, not a stable background. The claim (tangled_rope) and the metrics are authored independently: I believe the family-law core does genuine coordination work and that the gender differentiation is a separable, heavily extracted layer; the engine may compute otherwise. The receipt surface records male_guardians as the seat where the extraction lands, and 'prohibitive' as the cost class of comprehensive fixing: partial fixes have been cheap where executives had mandates (Tunisia 1956, Turkey's 1926 civil-code adoption), but full removal including inheritance equality has nowhere been carried through the religious legal apparatus itself, because the authorities who could fix it derive legitimacy from not fixing it.
 *
 * PERSPECTIVAL GAP:
 *   From the jurist's seat the arrangement is a functioning legal-moral order that has handled inheritance, paternity, and marital dissolution for centuries. From the woman's seat the same structure is a permission regime, a property discount, and an obedience obligation backed by courts. From the reformist legislature's seat it is a set of rules to be selectively edited without repudiating the corpus. From the reformist scholar's seat it is a misreading whose correction costs community standing. The engine computes these seats from power, exit, and role; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   male_guardians and communities_bound_to_literal_reading sit near the beneficiary end: they collect authority, property, identity, and order, and their exit from the arrangement costs comparatively little. traditional_fuqaha also collect deference while administering, which is why they carry agenda_setter as primary role and beneficiary as secondary. women_under_guardianship sit at the target end: trapped exit, powerless, with the costs landing directly. women_reformist_scholars are targets with identity_locked exit, which pushes them further toward the target end than their moderate power would otherwise suggest, because the constraint operates through the tradition they remain inside.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification risk here lies between two misreadings: treating the family-law coordination as decisive (which would make the arrangement look like pure coordination and erase the asymmetric extraction), or treating the extraction as decisive (which would erase the genuine allocation work the rules do). A tangled-rope characterization keeps both. The rising theater ratio is the drift signal: as the coordination function is progressively handled by civil registries and reformed codes, the remaining enforcement is increasingly performative. The founding-problem status is 'contested' rather than 'dead' because the parties dispute whether the original household-ordering problem still exists in the form the verses addressed.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This story is one reading (progressive_abrogation) of kernel quranic_gender_verses: which structural elements does the reading fix, and which remain open to its siblings?',
    'Compare the sibling constraints quranic_gender_verses__literal_hierarchical and quranic_gender_verses__contextual_egalitarian: same verse corpus, different normative ordering and different beneficiary/victim structure.',
    'Under literal_hierarchical the referent would be assessed as near-zero extraction (divine ordinance, women protected rather than extracted); under contextual_egalitarian extraction would remain high but the remedy would be gradualist reinterpretation rather than complete normative reversal. Only one reading''s epsilon can be true of the same arrangement at once, which is why the readings are separate constraints.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Reading identity within kernel quranic_gender_verses.').

omega_variable(
    naskh_direction_determinacy,
    'Is the abrogation direction determinate? Classical naskh requires chronological priority, and 49:13 (Al-Hujurat) is not chronologically later than the Medinan gender rules; this reading orders verses axially (ethical priority) instead.',
    'Examination of revelation chronology and the classical naskh literature: whether naskh can apply to non-legal moral statements, and whether axiological priority is a legitimate extension of the mechanism or a different mechanism carrying the same name.',
    'If chronology is required, the reading collapses toward contextual_egalitarian or loses its textual warrant; if axiological naskh is accepted, the gender rules lose legal force rather than being reinterpreted.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(naskh_direction_determinacy, conceptual, 'Where the disagreement with siblings is located: the abrogation mechanism.').

omega_variable(
    reversal_identity_cost,
    'What does the normative reversal cost communities whose identity is bound to the literal reading, and does that cost constrain how the reading''s extractiveness should be assessed?',
    'Empirical study of identity disruption under legal-normative reversal (post-colonial legal transplants, secularization episodes) plus testimony from the affected communities.',
    'If the reversal imposes substantial identity costs on non-beneficiary communities, the reading''s own operation carries extraction that the referent-based measure does not capture.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(reversal_identity_cost, preference, 'Whether reversal costs to literal-reading communities count against the reading.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the measured suppression structural (courts, guardians, police) or internalized (women''s own acceptance of guardianship as protection and honor)?',
    'Post-reform trajectories in jurisdictions that removed guardianship rules (Tunisia; Saudi Arabia''s 2018-19 reforms): if behavior and self-reporting shift quickly, suppression was mostly structural; if they persist, it is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests, and legal reform alone would understate the arrangement''s durability.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    instantiation_heterogeneity,
    'The arrangement spans Afghanistan, Iran, Saudi Arabia, Egypt, Pakistan, Indonesia, Morocco, and Tunisia: is one aggregate metric honest, or does this story conflate several structurally distinct constraints?',
    'Jurisdiction-level comparison of formal rules, enforcement intensity, and women''s exit options; decompose into separate stories if epsilon differs substantially across jurisdictions.',
    'If cross-jurisdiction variance exceeds over-time variance, the aggregate is the mean of distinct constraints and the epsilon-invariance principle would require decomposition into separate stories linked by network.affects_constraints.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(instantiation_heterogeneity, empirical, 'Whether one aggregate metric spans structurally distinct instantiations.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quranic_gender_verses__progressive_abrogation, 1950, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qura_tr_t1950, quranic_gender_verses__progressive_abrogation, theater_ratio, 1950, 0.2).
narrative_ontology:measurement(qura_tr_t1970, quranic_gender_verses__progressive_abrogation, theater_ratio, 1970, 0.22).
narrative_ontology:measurement(qura_tr_t1980, quranic_gender_verses__progressive_abrogation, theater_ratio, 1980, 0.26).
narrative_ontology:measurement(qura_tr_t1990, quranic_gender_verses__progressive_abrogation, theater_ratio, 1990, 0.3).
narrative_ontology:measurement(qura_tr_t2000, quranic_gender_verses__progressive_abrogation, theater_ratio, 2000, 0.33).
narrative_ontology:measurement(qura_tr_t2012, quranic_gender_verses__progressive_abrogation, theater_ratio, 2012, 0.37).
narrative_ontology:measurement(qura_tr_t2025, quranic_gender_verses__progressive_abrogation, theater_ratio, 2025, 0.42).

% Extraction over time
narrative_ontology:measurement(qura_be_t1950, quranic_gender_verses__progressive_abrogation, base_extractiveness, 1950, 0.88).
narrative_ontology:measurement(qura_be_t1970, quranic_gender_verses__progressive_abrogation, base_extractiveness, 1970, 0.85).
narrative_ontology:measurement(qura_be_t1980, quranic_gender_verses__progressive_abrogation, base_extractiveness, 1980, 0.84).
narrative_ontology:measurement(qura_be_t1990, quranic_gender_verses__progressive_abrogation, base_extractiveness, 1990, 0.84).
narrative_ontology:measurement(qura_be_t2000, quranic_gender_verses__progressive_abrogation, base_extractiveness, 2000, 0.83).
narrative_ontology:measurement(qura_be_t2012, quranic_gender_verses__progressive_abrogation, base_extractiveness, 2012, 0.81).
narrative_ontology:measurement(qura_be_t2025, quranic_gender_verses__progressive_abrogation, base_extractiveness, 2025, 0.8).

% Suppression requirement over time
narrative_ontology:measurement(qura_su_t1950, quranic_gender_verses__progressive_abrogation, suppression_requirement, 1950, 0.7).
narrative_ontology:measurement(qura_su_t1970, quranic_gender_verses__progressive_abrogation, suppression_requirement, 1970, 0.6).
narrative_ontology:measurement(qura_su_t1980, quranic_gender_verses__progressive_abrogation, suppression_requirement, 1980, 0.66).
narrative_ontology:measurement(qura_su_t1990, quranic_gender_verses__progressive_abrogation, suppression_requirement, 1990, 0.74).
narrative_ontology:measurement(qura_su_t2000, quranic_gender_verses__progressive_abrogation, suppression_requirement, 2000, 0.76).
narrative_ontology:measurement(qura_su_t2012, quranic_gender_verses__progressive_abrogation, suppression_requirement, 2012, 0.72).
narrative_ontology:measurement(qura_su_t2025, quranic_gender_verses__progressive_abrogation, suppression_requirement, 2025, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quranic_gender_verses__progressive_abrogation, enforcement_mechanism).
narrative_ontology:affects_constraint(quranic_gender_verses__progressive_abrogation, quranic_gender_verses__literal_hierarchical).
narrative_ontology:affects_constraint(quranic_gender_verses__progressive_abrogation, quranic_gender_verses__contextual_egalitarian).

% DUAL FORMULATION NOTE:
% Constraint family for kernel quranic_gender_verses: one verse corpus, three readings, three constraints. This file is progressive_abrogation (epsilon high: the standing arrangement extracts from women; remedy is complete normative reversal). Siblings: literal_hierarchical (epsilon near zero on its own lights: the verses are divine ordinance and the arrangement protects rather than extracts; remedy is none) and contextual_egalitarian (epsilon high but remedy gradualist: reinterpretation under maqasid rather than abrogation). Because the readings assign different epsilons and different beneficiary/victim sets to the same referent, they are separate stories linked here, not one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
