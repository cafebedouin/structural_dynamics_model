% ============================================================================
% CONSTRAINT STORY: quranic_gender_verses__literal_hierarchical
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_quranic_gender_verses__literal_hierarchical, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: quranic_gender_verses__literal_hierarchical
 *   human_readable: Literal-Hierarchical Reading of Qur'anic Gender Verses (4:11, 2:282, 4:34)
 *   domain: religious/legal/gender
 *
 * SUMMARY:
 *   This constraint is the literal_hierarchical reading of the kernel
 *   quranic_gender_verses: the reading that Qur'an 4:11 (inheritance shares),
 *   2:282 (two female witnesses standing in for one male), and 4:34 (male
 *   qiwama with its disciplinary clause) are direct, timeless legal
 *   constraints rather than historically situated guidance. The referent
 *   assessed is the standing arrangement the reading underwrites as
 *   institutionalized in classical fiqh and modern personal-status law: male
 *   guardianship, differentiated inheritance and testimony weight, marital
 *   obedience and maintenance structures, and courts empowered to enforce
 *   them. The reading presents the arrangement as divine ordinance, a
 *   natural-law framing; the authored metrics describe its operation. The two
 *   are authored independently: the claim is tangled_rope because the
 *   arrangement genuinely coordinates family formation, paternity,
 *   maintenance, and estate settlement while distributing authority and
 *   shares asymmetrically, and the metrics describe high extraction and
 *   suppression.
 *
 * KEY AGENTS:
 *   - male_guardians: primary beneficiary (powerful/mobile) - hold qiwama authority, divorce initiative, and the doubled inheritance share
 *   - religious_courts: agenda setter and secondary beneficiary (institutional/constrained) - adjudicate and enforce personal-status rules, legitimized by the kernel's irrevocability
 *   - women_under_guardianship: primary target (powerless/constrained) - bear marital authority, custody asymmetry, and restricted exit
 *   - female_heirs: target (powerless/constrained) - receive the textually fixed differentiated shares
 *   - reformist_jurists: excluded voice (moderate/constrained) - hold rival readings without access to authoritative institutions
 *   - human_rights_monitors: analytical observer (organized/analytical) - assess the arrangement against international standards
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quranic_gender_verses__literal_hierarchical, 0.72).
domain_priors:suppression_score(quranic_gender_verses__literal_hierarchical, 0.78).
domain_priors:theater_ratio(quranic_gender_verses__literal_hierarchical, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quranic_gender_verses__literal_hierarchical, extractiveness, 0.72).
narrative_ontology:constraint_metric(quranic_gender_verses__literal_hierarchical, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(quranic_gender_verses__literal_hierarchical, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quranic_gender_verses__literal_hierarchical, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(quranic_gender_verses__literal_hierarchical, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quranic_gender_verses__literal_hierarchical, tangled_rope).
narrative_ontology:human_readable(quranic_gender_verses__literal_hierarchical, "Literal-Hierarchical Reading of Qur'anic Gender Verses (4:11, 2:282, 4:34)").
narrative_ontology:topic_domain(quranic_gender_verses__literal_hierarchical, "religious/legal/gender").

domain_priors:requires_active_enforcement(quranic_gender_verses__literal_hierarchical).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quranic_gender_verses__literal_hierarchical, 'f3240558-4fa3-48ff-b264-632c739e8634').
narrative_ontology:cs_kernel_codification('f3240558-4fa3-48ff-b264-632c739e8634', fixed_text).
narrative_ontology:cs_authority_grounding('f3240558-4fa3-48ff-b264-632c739e8634', lineage).
narrative_ontology:cs_interpretation_layer_present('f3240558-4fa3-48ff-b264-632c739e8634').
narrative_ontology:cs_reading_relation('f3240558-4fa3-48ff-b264-632c739e8634', quranic_gender_verses__contextual_egalitarian, forecloses).
narrative_ontology:cs_reading_relation('f3240558-4fa3-48ff-b264-632c739e8634', quranic_gender_verses__progressive_abrogation, coexists_with).
narrative_ontology:cs_axiom('f3240558-4fa3-48ff-b264-632c739e8634', foundational, revealed_verses_bind_as_direct_timeless_law).
narrative_ontology:cs_axiom_status(revealed_verses_bind_as_direct_timeless_law, holdable).
narrative_ontology:cs_axiom_grounding('f3240558-4fa3-48ff-b264-632c739e8634', revealed_verses_bind_as_direct_timeless_law, theological).
narrative_ontology:cs_axiom('f3240558-4fa3-48ff-b264-632c739e8634', foundational, differentiated_shares_are_ordinance_not_context).
narrative_ontology:cs_axiom_status(differentiated_shares_are_ordinance_not_context, holdable).
narrative_ontology:cs_axiom_grounding('f3240558-4fa3-48ff-b264-632c739e8634', differentiated_shares_are_ordinance_not_context, theological).
narrative_ontology:cs_axiom('f3240558-4fa3-48ff-b264-632c739e8634', secondary, plain_sense_priority_over_maqasid_rebalancing).
narrative_ontology:cs_axiom_status(plain_sense_priority_over_maqasid_rebalancing, holdable).
narrative_ontology:cs_axiom_grounding('f3240558-4fa3-48ff-b264-632c739e8634', plain_sense_priority_over_maqasid_rebalancing, conventional).
narrative_ontology:cs_reference_frame('f3240558-4fa3-48ff-b264-632c739e8634', guardianship_hierarchy_as_ordained_norm).
narrative_ontology:cs_drift_state('f3240558-4fa3-48ff-b264-632c739e8634', contemporary_reform_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('f3240558-4fa3-48ff-b264-632c739e8634', '').
narrative_ontology:cs_kernel_id(quranic_gender_verses__literal_hierarchical, quranic_gender_verses).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quranic_gender_verses__literal_hierarchical, male_guardians).
narrative_ontology:constraint_beneficiary(quranic_gender_verses__literal_hierarchical, religious_courts).
narrative_ontology:constraint_victim(quranic_gender_verses__literal_hierarchical, women_under_guardianship).
narrative_ontology:constraint_victim(quranic_gender_verses__literal_hierarchical, female_heirs).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Exercise qiwama over wife and minor children: they hold unilateral divorce initiative, control of dower and maintenance payments, guardianship of children, and a double inheritance share against sisters. Courts enforce their authority with judgments and community norms back it. Leaving a marriage is cheap for them; they can divorce and remarry without losing standing.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__literal_hierarchical, male_guardians, beneficiary,
    powerful, biographical, mobile, national).

% Judges and muftis derive the detailed shares, evidentiary rules, and marital procedures from the verses and enforce them through personal-status jurisdiction. Their legitimacy depends on treating the text as irrevocable, which makes revision costly for them. They collect fees, endowed income, employment, and interpretive authority from the arrangement.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__literal_hierarchical, religious_courts, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(quranic_gender_verses__literal_hierarchical, religious_courts, beneficiary).

% Live under marital authority: guardian consent for marriage in many jurisdictions, limited unilateral divorce (khul' typically requiring return of the dower), custody rules favoring the father after early childhood, and half the inheritance share in many configurations. Exit through divorce, migration, or apostasy brings family rupture, possible loss of children, and community sanction; many also carry the norms internally.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__literal_hierarchical, women_under_guardianship, payer,
    powerless, biographical, constrained, national).

% Receive a textually fixed share that is half a male co-heir's in the same class (4:11), and can be further reduced or excluded by agnatic preference, by a killer's incapacity, or by bequest adjustments. They cannot opt out of the succession scheme, and their share determines their bargaining position inside the family.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__literal_hierarchical, female_heirs, payer,
    powerless, biographical, constrained, national).

% Read the same verses as historically situated or as superseded, arguing from maqasid or naskh, and publish through universities and civil society. They are rarely seated in the institutions that settle official personal-status law, and some face prosecution or employment loss. Their exclusion is what keeps the authoritative interpretation single.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__literal_hierarchical, reformist_jurists, excluded,
    moderate, biographical, constrained, global).

% Treaty bodies, women's-rights organizations, and academics measure the arrangement against CEDAW and other standards, submit shadow reports, and recommend reform. They neither collect from nor bear the arrangement directly, though their funding and legitimacy depend on the critique they produce.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__literal_hierarchical, human_rights_monitors, observer,
    organized, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(quranic_gender_verses__literal_hierarchical, male_guardians).
narrative_ontology:fixing_cost_class(quranic_gender_verses__literal_hierarchical, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a common, enforceable set of rules for marriage formation, maintenance, paternity attribution, custody, and the transfer of property at death, in a legal order that grounds their authority in a shared revealed text rather than in a legislature.
% TRANSFER_FUNCTION: Moves authority and material shares: marital obedience and divorce initiative to male guardians; control of children's custody to the male line; double inheritance shares to male agnates; and interpretive authority plus court fees to the juristic establishment. It also moves maintenance payments from husbands to wives, which is the coordination half of the same structure.
% ABSENT_VOICES: The women whose lives are governed are absent from the authoritative interpretive institutions that settle official law; their objections travel through civil society, scholarship, and litigation, or go unvoiced because family rupture, custody loss, and apostasy law are the price. Women who have exited by migration or apostasy are out of the conversation entirely. Reformist jurists speak in the wider discourse but are not seated where personal-status law is decided.
% DISAPPEARANCE_RATIONALE: If the reading's legal force vanished overnight, personal-status law would have to be re-founded on another authority: inheritance shares would fall back to contract or civil succession, maintenance and paternity rules would be renegotiated, qadi courts would lose jurisdiction and much of their income, and male guardians would lose enforceable authority over marriage and mobility. A large legal and institutional layer would reorganize; the society would not stay roughly the same.
% FOUNDING_PROBLEM: How to allocate marital authority, maintenance, paternity, custody, and inheritance in a 7th-century Arabian community without a modern state, in a way accepted as binding because it came from revelation.
% FOUNDING_PROBLEM_CORROBORATION: The reading's own institutions attest that the problem is permanently live, since divine guidance is by definition always needed. Historians of early Islamic law and comparative family-law scholars outside the benefiting parties attest the 7th-century context and the specific functions those rules served. Reformist jurists corroborate that the underlying ethical problem persists while attesting that the specific legal solutions are obsolete. No party outside the beneficiaries attests that the exact legal forms remain necessary.
narrative_ontology:disappearance_verdict(quranic_gender_verses__literal_hierarchical, world_rearranges).
narrative_ontology:founding_problem_status(quranic_gender_verses__literal_hierarchical, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quranic_gender_verses__literal_hierarchical, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quranic_gender_verses__literal_hierarchical, 'none', 1).
narrative_ontology:epsilon_provenance(quranic_gender_verses__literal_hierarchical, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quranic_gender_verses__literal_hierarchical_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(quranic_gender_verses__literal_hierarchical, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(quranic_gender_verses__literal_hierarchical_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Scores are authored at the end of the interval (t=100). Extractiveness 0.72: substantial and durable but not total, because the arrangement also delivers maintenance, kinship standing, and inheritance to women in dependent roles, and because partial reforms in some jurisdictions have lowered extraction. Suppression 0.78 is a raw structural property - enforcement runs through qadi judgments, state police, community sanction, and apostasy or honor norms - and the engine does not scale it by power or scope. Theater 0.34: the courts still do functional work, but a rising share of activity reproduces the norm's form after its social conditions have shifted. Accessibility collapse 0.62: exits exist (other schools, civil courts, migration, apostasy) but are costly. Resistance 0.45: substantial, from women's movements, reformist scholars, and some states, but far from overwhelming. The temporal series share one six-point grid (0, 20, 40, 60, 80, 100; 1924 to 2024), so every tracked metric is authored at every examined point. Receipt surface: the extraction demonstrably accrues to male guardians in marital, custodial, and inheritance authority, so gain_flow names that seat; fixing is prohibitive because revision attacks the authority structure's own grounding.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the male-guardian and court seats the arrangement is experienced as coordination and protection: a stable family order, enforceable obligations, and a moral community. From the seat of women under guardianship the same structure is experienced as enforced extraction: restricted marriage consent, limited unilateral divorce, custody asymmetry, halved testimony weight, and reduced inheritance. The engine derives this divergence from power and exit data; the authored whole-constraint claim (tangled_rope) summarizes the structure and does not adjudicate the seats.
 *
 * DIRECTIONALITY LOGIC:
 *   Directionality is declared structurally, never computed by the author. male_guardians and religious_courts are beneficiaries: they collect authority, shares, and fees without bearing the arrangement's principal costs, so their d should derive near the beneficiary end. women_under_guardianship and female_heirs are targets: they bear the costs with constrained or costly exit, so their d should derive near the target end. reformist_jurists sit nearer symmetry, bearing marginalization without household extraction. human_rights_monitors are analytical and collect nothing. No overrides are authored because the beneficiary/victim declarations plus exit options already capture these relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading's own structure rules out mandatrophy by construction: if the verses are timeless law, the mandate cannot expire, so 'has the mandate outlived its function?' cannot arise from within. From outside, the founding coordination problems (paternity certainty, estate settlement, maintenance in a stateless tribal economy) are largely solved by modern institutions while the authority structure persists on legitimacy grounds. Classifying as tangled_rope rather than snare preserves the genuine coordination residue that a pure-extraction label would hide; classifying as rope rather than tangled_rope would sanitize the asymmetric allocation of authority and shares.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the kernel quranic_gender_verses is authoritative: literal-hierarchical text, contextual maqasid reinterpretation, or progressive abrogation?',
    'Comparative juristic analysis plus observation of which reading communities reproduce institutionally; no empirical test settles it because it turns on the theory of revelation''s legal force.',
    'Adopting a sibling reading would relocate interpretive authority and lower base extractiveness substantially, since the contextual and abrogation readings deny the standing arrangement''s timeless legal force.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Which reading of the contested kernel governs.').

omega_variable(
    qiwama_economic_basis,
    'Is 4:34''s qiwama conditional on the husband''s economic maintenance (''because of what they spend''), so that changed household economics changes the ruling?',
    'Exegetical comparison of the verse''s causal clause across classical and modern commentaries, plus household-contribution data.',
    'If conditional, women''s economic contribution weakens the legal basis for guardianship without any reinterpretation of the text; if unconditional, only a different reading of revelation''s legal force can change it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(qiwama_economic_basis, empirical, 'Whether guardianship is tied to maintenance.').

omega_variable(
    testimony_verse_scope,
    'Is 2:282''s two-female-witness provision a general evidentiary rule for all testimony or a transactional rule confined to recording debts?',
    'Comparison of classical evidentiary manuals on where the rule was applied, plus case records from Ottoman courts.',
    'If transactional-specific, much of the evidentiary victimization attributed to the kernel is a fiqh extension rather than a textual requirement, lowering the extractiveness attributed to the kernel itself.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(testimony_verse_scope, empirical, 'Scope of the two-witness rule.').

omega_variable(
    coercion_internalization_split,
    'How much of women''s compliance under the arrangement is produced by external coercion versus internalized norms that would survive removal of legal enforcement?',
    'Post-reform trajectory in jurisdictions that removed guardianship or divorce restrictions: divorce rates, preference surveys, and family-reaction data indicating persistent internalized constraint.',
    'If largely internalized, the measured suppression underestimates the constraint after legal reform and the payer seat''s effective extraction stays high even as formal enforcement declines.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coercion_internalization_split, empirical, 'Structural vs internalized suppression.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quranic_gender_verses__literal_hierarchical, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qura_tr_t0, quranic_gender_verses__literal_hierarchical, theater_ratio, 0, 0.14).
narrative_ontology:measurement(qura_tr_t20, quranic_gender_verses__literal_hierarchical, theater_ratio, 20, 0.18).
narrative_ontology:measurement(qura_tr_t40, quranic_gender_verses__literal_hierarchical, theater_ratio, 40, 0.23).
narrative_ontology:measurement(qura_tr_t60, quranic_gender_verses__literal_hierarchical, theater_ratio, 60, 0.27).
narrative_ontology:measurement(qura_tr_t80, quranic_gender_verses__literal_hierarchical, theater_ratio, 80, 0.31).
narrative_ontology:measurement(qura_tr_t100, quranic_gender_verses__literal_hierarchical, theater_ratio, 100, 0.34).

% Extraction over time
narrative_ontology:measurement(qura_be_t0, quranic_gender_verses__literal_hierarchical, base_extractiveness, 0, 0.82).
narrative_ontology:measurement(qura_be_t20, quranic_gender_verses__literal_hierarchical, base_extractiveness, 20, 0.8).
narrative_ontology:measurement(qura_be_t40, quranic_gender_verses__literal_hierarchical, base_extractiveness, 40, 0.78).
narrative_ontology:measurement(qura_be_t60, quranic_gender_verses__literal_hierarchical, base_extractiveness, 60, 0.76).
narrative_ontology:measurement(qura_be_t80, quranic_gender_verses__literal_hierarchical, base_extractiveness, 80, 0.74).
narrative_ontology:measurement(qura_be_t100, quranic_gender_verses__literal_hierarchical, base_extractiveness, 100, 0.72).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(quranic_gender_verses__literal_hierarchical, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quranic_gender_verses__literal_hierarchical, identity_coordination).
narrative_ontology:affects_constraint(quranic_gender_verses__literal_hierarchical, quranic_gender_verses__contextual_egalitarian).
narrative_ontology:affects_constraint(quranic_gender_verses__literal_hierarchical, quranic_gender_verses__progressive_abrogation).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the kernel quranic_gender_verses: literal_hierarchical (this story), contextual_egalitarian, progressive_abrogation. Each reading emits a different epsilon over the same referent; they are linked so contamination analysis sees them as one family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
