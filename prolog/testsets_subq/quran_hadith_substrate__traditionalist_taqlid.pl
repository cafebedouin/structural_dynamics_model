% ============================================================================
% CONSTRAINT STORY: quran_hadith_substrate__traditionalist_taqlid
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_quran_hadith_substrate__traditionalist_taqlid, []).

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
 *   constraint_id: quran_hadith_substrate__traditionalist_taqlid
 *   human_readable: Madhhab Taqlid Authority over Islamic Legal Interpretation
 *   domain: religious/legal
 *
 * SUMMARY:
 *   This is the traditionalist reading of the Quran-hadith authority kernel:
 *   the classical fiqh schools are treated as authoritative consensus (ijma),
 *   and ordinary Muslims are obligated to follow established madhhab rulings
 *   through taqlid. The arrangement is presented as the preservation of a
 *   chain of learning and legal order. Structurally it is a hybrid of genuine
 *   coordination (predictable law, transmitted expertise, communal
 *   continuity) and asymmetric extraction (women, minorities, and dissenters
 *   bear the costs of rulings they cannot revise, while madhhab institutions
 *   collect the authority and material support). Only this reading is
 *   generated here: reformist_ijtihad and state_hybrid are separate
 *   constraints, not part of this story.
 *
 * KEY AGENTS:
 *   - madhhab_ulama: agenda setter and secondary beneficiary (institutional/constrained) â administers rulings and collects authority
 *   - madhhab_institutions: primary beneficiary (institutional/constrained) â holds endowments, courts, and seminaries
 *   - mosque_hierarchies: beneficiary (organized/constrained) â controls local platforms and recognition
 *   - women_seeking_equal_legal_status: primary target (powerless/constrained) â bears family-law rulings
 *   - progressive_muslims: target (moderate/constrained) â bears social sanction for egalitarian readings
 *   - non_muslim_minorities: target (moderate/constrained) â bears dhimmi-derived legal status
 *   - reform_minded_scholars: excluded target (moderate/constrained) â shut out of the interpretive body
 *   - human_rights_observers: analytical observer (analytical/analytical) â documents effects without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quran_hadith_substrate__traditionalist_taqlid, 0.66).
domain_priors:suppression_score(quran_hadith_substrate__traditionalist_taqlid, 0.72).
domain_priors:theater_ratio(quran_hadith_substrate__traditionalist_taqlid, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quran_hadith_substrate__traditionalist_taqlid, extractiveness, 0.66).
narrative_ontology:constraint_metric(quran_hadith_substrate__traditionalist_taqlid, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(quran_hadith_substrate__traditionalist_taqlid, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quran_hadith_substrate__traditionalist_taqlid, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(quran_hadith_substrate__traditionalist_taqlid, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quran_hadith_substrate__traditionalist_taqlid, tangled_rope).
narrative_ontology:human_readable(quran_hadith_substrate__traditionalist_taqlid, "Madhhab Taqlid Authority over Islamic Legal Interpretation").
narrative_ontology:topic_domain(quran_hadith_substrate__traditionalist_taqlid, "religious/legal").

domain_priors:requires_active_enforcement(quran_hadith_substrate__traditionalist_taqlid).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quran_hadith_substrate__traditionalist_taqlid, '911f6ea4-7697-4b86-9265-3536b3573f42').
narrative_ontology:cs_kernel_codification('911f6ea4-7697-4b86-9265-3536b3573f42', fixed_text).
narrative_ontology:cs_authority_grounding('911f6ea4-7697-4b86-9265-3536b3573f42', lineage).
narrative_ontology:cs_interpretation_layer_present('911f6ea4-7697-4b86-9265-3536b3573f42').
narrative_ontology:cs_reading_relation('911f6ea4-7697-4b86-9265-3536b3573f42', quran_hadith_substrate__reformist_ijtihad, forecloses).
narrative_ontology:cs_reading_relation('911f6ea4-7697-4b86-9265-3536b3573f42', quran_hadith_substrate__state_hybrid, influences).
narrative_ontology:cs_axiom('911f6ea4-7697-4b86-9265-3536b3573f42', foundational, madhhab_consensus_binds_the_non_mujtahid).
narrative_ontology:cs_axiom_status(madhhab_consensus_binds_the_non_mujtahid, holdable).
narrative_ontology:cs_axiom_grounding('911f6ea4-7697-4b86-9265-3536b3573f42', madhhab_consensus_binds_the_non_mujtahid, conventional).
narrative_ontology:cs_axiom('911f6ea4-7697-4b86-9265-3536b3573f42', secondary, absolute_ijtihad_gate_is_closed).
narrative_ontology:cs_axiom_status(absolute_ijtihad_gate_is_closed, overridden).
narrative_ontology:cs_axiom_grounding('911f6ea4-7697-4b86-9265-3536b3573f42', absolute_ijtihad_gate_is_closed, conventional).
narrative_ontology:cs_reference_frame('911f6ea4-7697-4b86-9265-3536b3573f42', classical_madhhab_consensus).
narrative_ontology:cs_drift_state('911f6ea4-7697-4b86-9265-3536b3573f42', contemporary_pluralist_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('911f6ea4-7697-4b86-9265-3536b3573f42', '').
narrative_ontology:cs_kernel_id(quran_hadith_substrate__traditionalist_taqlid, quran_hadith_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quran_hadith_substrate__traditionalist_taqlid, madhhab_ulama).
narrative_ontology:constraint_beneficiary(quran_hadith_substrate__traditionalist_taqlid, madhhab_institutions).
narrative_ontology:constraint_beneficiary(quran_hadith_substrate__traditionalist_taqlid, mosque_hierarchies).
narrative_ontology:constraint_victim(quran_hadith_substrate__traditionalist_taqlid, women_seeking_equal_legal_status).
narrative_ontology:constraint_victim(quran_hadith_substrate__traditionalist_taqlid, progressive_muslims).
narrative_ontology:constraint_victim(quran_hadith_substrate__traditionalist_taqlid, non_muslim_minorities).
narrative_ontology:constraint_victim(quran_hadith_substrate__traditionalist_taqlid, reform_minded_scholars).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Muftis, qadis, and seminary professors of the recognized schools who issue fatwas, staff sharia courts, and certify who may interpret. They decide which questions are settled and which are open, and the school system supplies their offices, endowments, and students. Their own exit is constrained: a scholar who publicly leaves his school loses standing and livelihood, so dissent usually migrates into intra-school commentary rather than open rejection.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__traditionalist_taqlid, madhhab_ulama, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(quran_hadith_substrate__traditionalist_taqlid, madhhab_ulama, beneficiary).

% Endowed seminaries, waqf properties, fatwa councils, and madhhab courts that hold material assets and legal jurisdiction on the warrant of custodianship of transmitted rulings. Endowments, fees, and state recognition flow to them. Their exit would mean dissolving the purpose of the endowment, so they are bound to continuity.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__traditionalist_taqlid, madhhab_institutions, beneficiary,
    institutional, generational, constrained, global).

% Local imams and mosque boards that run worship according to the dominant school and grant or refuse platforms. They gain attendance, donations, and social standing by being the recognized orthodox voice. Switching to an unaffiliated or reformist stance risks the congregation's support and, in some states, licensing.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__traditionalist_taqlid, mosque_hierarchies, beneficiary,
    organized, generational, constrained, national).

% Women whose marriage, divorce, custody, and inheritance are governed by personal-status rules derived from madhhab rulings rather than general civil law. They carry the practical costs of the rulings but have no seat in the body that sets them. Exit is constrained: leaving the community or the legal forum can mean losing family, status, or material protection.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__traditionalist_taqlid, women_seeking_equal_legal_status, payer,
    powerless, biographical, constrained, national).

% Muslims who argue for egalitarian or contextual readings and are treated as deviant or unqualified by the dominant authorities. They bear social sanction, exclusion from mosques, and in some places legal risk. They can move between communities, which limits but does not remove the cost.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__traditionalist_taqlid, progressive_muslims, payer,
    moderate, biographical, constrained, national).

% Religious minorities whose legal and civic status is shaped by classical dhimmi concepts where the traditionalist framework is enforced: differential citizenship, restrictions on testimony or family law, a protected but subordinate place. They are not represented in the interpretive body and cannot cheaply exit the political order.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__traditionalist_taqlid, non_muslim_minorities, payer,
    moderate, biographical, constrained, national).

% Academically trained Muslims who practice ijtihad outside madhhab discipline and are excluded from fatwa councils, seminary posts, and court appointments. They pay in lost positions and platforms. Their exclusion is part of what makes the school consensus look unanimous.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__traditionalist_taqlid, reform_minded_scholars, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(quran_hadith_substrate__traditionalist_taqlid, reform_minded_scholars, excluded).

% Researchers and treaty bodies documenting how madhhab-based family law and minority status affect women and non-Muslims. They neither collect nor pay in the ordinary sense; they produce analysis that the other seats cite or reject.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__traditionalist_taqlid, human_rights_observers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(quran_hadith_substrate__traditionalist_taqlid, madhhab_ulama).
narrative_ontology:fixing_cost_class(quran_hadith_substrate__traditionalist_taqlid, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves legal and interpretive continuity across generations: a lay Muslim can practice without reconstructing law from primary texts, courts can apply predictable rules, and a trained class maintains the chain of transmission. It also coordinates communal identity around shared ritual and legal forms.
% TRANSFER_FUNCTION: Moves interpretive authority and material support (waqf endowments, state salaries, donations, court fees) from lay Muslims and political authorities to madhhab institutions and ulama; and moves legal status and life-chances from women, non-Muslim minorities, and dissenting scholars to the custodians of the schools.
% ABSENT_VOICES: Women subject to family-law rulings, non-Muslim minorities, progressive and reform-minded Muslims, and unaffiliated believers are not seated in the interpretive assembly that binds them. Some are physically present but excluded from fatwa councils and seminaries; others are pushed out of the community. Their objection would be that the rulings govern them without their consent.
% DISAPPEARANCE_RATIONALE: If madhhab authority and the taqlid obligation vanished overnight, personal-status law, inheritance, ritual practice, seminary funding, and communal identity would all reorganize. Courts and families would have to seek new sources of authority, and the ulama's material base would dissolve. The world would not stay the same.
% FOUNDING_PROBLEM: After the early centuries of Islam, how to make legal interpretation consistent and authoritative when every qualified scholar could reason independently, producing conflicting opinions and unstable practice for ordinary Muslims.
% FOUNDING_PROBLEM_CORROBORATION: The madhhab institutions and ulama attest that the problem is still live, arguing that unqualified interpretation leads to error and fragmentation. Historians of Islamic law outside the beneficiary set document the formation and consolidation of the schools. Reformist scholars and many lay Muslims attest that the problem is now dead or transformed, since the schools are historical constructions and the texts are widely accessible. No source outside the benefiting parties attests that the current arrangement is the only solution to the founding problem.
narrative_ontology:disappearance_verdict(quran_hadith_substrate__traditionalist_taqlid, world_rearranges).
narrative_ontology:founding_problem_status(quran_hadith_substrate__traditionalist_taqlid, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quran_hadith_substrate__traditionalist_taqlid, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quran_hadith_substrate__traditionalist_taqlid, 'none', 1).
narrative_ontology:epsilon_provenance(quran_hadith_substrate__traditionalist_taqlid, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quran_hadith_substrate__traditionalist_taqlid_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(quran_hadith_substrate__traditionalist_taqlid, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(quran_hadith_substrate__traditionalist_taqlid_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.66 because the arrangement transfers interpretive authority, material support, and legal status toward the madhhab custodians while the costs of the rulings fall on women, minorities, and dissenters who have no seat at the interpretive table. Suppression is higher at 0.72 because the arrangement does not merely persuade: it licenses interpreters, controls mosques and courts, and marks dissent as deviance, so taqlid's persistence depends on closing the option of independent reasoning for most believers. Theater is moderate at 0.28: textual transmission and pastoral care are real, but a growing share of institutional activity is boundary maintenance against reformist readings rather than the coordination the system claims. Claim and metrics are authored independently: the reading's own participants would describe a rope, while the structural analysis supports tangled_rope. The measurement series runs on one shared time grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat, taqlid is a rope: it prevents legal chaos and preserves a chain of learning across generations. From the payer seats, the same arrangement is an enforced hierarchy that determines marriage, inheritance, testimony, and standing without their voice. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   madhhab_ulama and madhhab_institutions are structural beneficiaries: rulings, endowments, and offices flow to them and they administer the rules. Mosque hierarchies collect recognition and donations. Women, progressive Muslims, non-Muslim minorities, and reformist scholars are targets: they carry the costs while their exits are constrained by family, legal, and community ties. The observer seat is analytical and neither collects nor pays.
 *
 * MANDATROPHY ANALYSIS:
 *   The framework must not let a genuine coordination function launder the extraction. The madhhab system really did stabilize law and teaching; that is why it is tangled_rope rather than snare. But the coordination story cannot explain why the interpretive body is closed to women, minorities, and unaffiliated scholars, or why dissent is sanctioned rather than argued. If coordination were the whole story, opening interpretation would be a reform, not an existential threat. The threat response is evidence of extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment_quran_hadith_substrate,
    'This constraint is one reading (traditionalist_taqlid) of the quran_hadith_substrate kernel; what changes structurally if the sibling readings reformist_ijtihad or state_hybrid are the operative reading?',
    'Cross-reading comparison: generate the sibling constraints from the same kernel and compare their extractiveness, beneficiary sets, and authority structures against this reading.',
    'The reading determines where interpretive authority sits; the victim set, suppression level, and claimed type shift substantially across readings of the same textual substrate.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment_quran_hadith_substrate, conceptual, 'Kernel-reading under-determination: the authority locus differs across readings of one textual commitment.').

omega_variable(
    ijma_epistemic_vs_institutional,
    'Is ijma a genuine epistemic convergence of qualified scholars, or the institutional authority of schools that have already excluded dissent?',
    'Historical analysis of how minority opinions are treated: if dissenting scholars were excluded from the interpretive body rather than refuted in argument, consensus is institutional rather than epistemic.',
    'If institutional, the coordination function is weaker and extraction higher; if epistemic, the taqlid arrangement sits closer to rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ijma_epistemic_vs_institutional, empirical, 'Whether madhhab consensus is epistemic convergence or institutional closure.').

omega_variable(
    suppression_mechanism,
    'Is the measured suppression (0.72) structural or internalized?',
    'Post-exit trajectory: observe whether Muslims who leave the community still experience guilt, fear, or self-censorship; if suppression persists after the external mechanism is removed, it is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure and the identity-locked character of exit is understated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression in taqlid authority.').

omega_variable(
    victim_inclusion_women_and_minorities,
    'Should women subject to madhhab family law and non-Muslim minorities under dhimmi-derived frameworks count as victims of this constraint, or of separate state-enforcement constraints?',
    'Comparison with the state_hybrid reading: if the same costs persist across different state arrangements, they belong to the taqlid constraint; if they vary with state enforcement, they belong to the state constraint.',
    'If separate, this constraint''s victim set narrows to dissenters and its extraction falls; if shared, the high extraction is confirmed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_inclusion_women_and_minorities, conceptual, 'Attribution of family-law and minority costs between doctrinal and state constraints.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quran_hadith_substrate__traditionalist_taqlid, 1900, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qura_tr_t1900, quran_hadith_substrate__traditionalist_taqlid, theater_ratio, 1900, 0.12).
narrative_ontology:measurement(qura_tr_t1925, quran_hadith_substrate__traditionalist_taqlid, theater_ratio, 1925, 0.14).
narrative_ontology:measurement(qura_tr_t1950, quran_hadith_substrate__traditionalist_taqlid, theater_ratio, 1950, 0.17).
narrative_ontology:measurement(qura_tr_t1975, quran_hadith_substrate__traditionalist_taqlid, theater_ratio, 1975, 0.2).
narrative_ontology:measurement(qura_tr_t2000, quran_hadith_substrate__traditionalist_taqlid, theater_ratio, 2000, 0.24).
narrative_ontology:measurement(qura_tr_t2025, quran_hadith_substrate__traditionalist_taqlid, theater_ratio, 2025, 0.28).

% Extraction over time
narrative_ontology:measurement(qura_be_t1900, quran_hadith_substrate__traditionalist_taqlid, base_extractiveness, 1900, 0.52).
narrative_ontology:measurement(qura_be_t1925, quran_hadith_substrate__traditionalist_taqlid, base_extractiveness, 1925, 0.55).
narrative_ontology:measurement(qura_be_t1950, quran_hadith_substrate__traditionalist_taqlid, base_extractiveness, 1950, 0.58).
narrative_ontology:measurement(qura_be_t1975, quran_hadith_substrate__traditionalist_taqlid, base_extractiveness, 1975, 0.6).
narrative_ontology:measurement(qura_be_t2000, quran_hadith_substrate__traditionalist_taqlid, base_extractiveness, 2000, 0.63).
narrative_ontology:measurement(qura_be_t2025, quran_hadith_substrate__traditionalist_taqlid, base_extractiveness, 2025, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(qura_su_t1900, quran_hadith_substrate__traditionalist_taqlid, suppression_requirement, 1900, 0.55).
narrative_ontology:measurement(qura_su_t1925, quran_hadith_substrate__traditionalist_taqlid, suppression_requirement, 1925, 0.58).
narrative_ontology:measurement(qura_su_t1950, quran_hadith_substrate__traditionalist_taqlid, suppression_requirement, 1950, 0.62).
narrative_ontology:measurement(qura_su_t1975, quran_hadith_substrate__traditionalist_taqlid, suppression_requirement, 1975, 0.65).
narrative_ontology:measurement(qura_su_t2000, quran_hadith_substrate__traditionalist_taqlid, suppression_requirement, 2000, 0.69).
narrative_ontology:measurement(qura_su_t2025, quran_hadith_substrate__traditionalist_taqlid, suppression_requirement, 2025, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quran_hadith_substrate__traditionalist_taqlid, identity_coordination).
narrative_ontology:affects_constraint(quran_hadith_substrate__traditionalist_taqlid, quran_hadith_substrate__reformist_ijtihad).
narrative_ontology:affects_constraint(quran_hadith_substrate__traditionalist_taqlid, quran_hadith_substrate__state_hybrid).

% DUAL FORMULATION NOTE:
% Kernel family quran_hadith_substrate. This reading (traditionalist_taqlid) locates authority in transmitted madhhab consensus; reformist_ijtihad locates it in contextual re-reasoning; state_hybrid locates it in political sovereignty selectively applying classical rules. The readings share the textual substrate but differ in authority locus, extractiveness, and victim sets. The sibling reading identifiers used in cs_structure.reading_relations are the reading IDs reformist_ijtihad and state_hybrid; the network edges use their constraint IDs.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
