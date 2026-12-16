% ============================================================================
% CONSTRAINT STORY: dharmasastra_corpus__reformist_contextual
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dharmasastra_corpus__reformist_contextual, []).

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
 *   constraint_id: dharmasastra_corpus__reformist_contextual
 *   human_readable: Dharmasastra Corpus as Normative Authority (Reformist-Contextual Reading)
 *   domain: religious_law/textual_interpretation/normative_authority
 *
 * SUMMARY:
 *   The Dharmasastra corpus is a multi-century body of Sanskrit normative
 *   literature (dharmasutras, the Manu and Yajnavalkya texts, and the
 *   medieval digests) prescribing duties by caste, life stage, gender, and
 *   ritual status, and forming the backbone of Hindu personal law and social
 *   ordering. This reading holds that its prescriptions encode the social
 *   conditions of the periods that produced them and that the enduring
 *   content is dharma as righteous conduct, separable from time-bound caste
 *   rules. Under that reading the corpus coordinates a real normative order
 *   (expiation, life-cycle rites, succession, dispute resolution) while
 *   asymmetrically transferring labor, status, and material goods from lower
 *   castes and women to Brahmin interpreters and twice-born householders. The
 *   claimed type is tangled_rope: neither pure coordination nor pure
 *   extraction, and dependent on active enforcement. The claim is authored
 *   independently of the metrics, which describe medium extraction with
 *   substantial but now partly symbolic suppression.
 *
 * KEY AGENTS:
 *   - brahmin_interpretive_elite: primary beneficiary and agenda setter (organized/arbitrage) â administers the corpus's meaning and collects the hierarchy's transfers
 *   - twice_born_householders: secondary beneficiary (moderate/mobile) â ranked above others, subject to ritual obligation
 *   - avarna_dalit_outcastes: primary target (powerless/trapped) â bears untouchability and exclusion
 *   - shudra_service_castes: target (powerless/constrained) â bears hereditary service obligations
 *   - women_under_guardianship: target (powerless/constrained) â bears dependent status across caste lines
 *   - post_colonial_state_courts: institutional enforcer and reformer (institutional/constrained) â administers codified personal law
 *   - reformist_dharma_interpreters: agenda setter and this reading's own seat (moderate/constrained) â retains textual authority while rejecting hierarchy
 *   - anti_caste_movements: excluded voice (organized/mobile) â argues the authority itself sustains hierarchy
 *   - historico_critical_scholarship: analytical observer (analytical/analytical) â supplies the evidence for historical conditioning and for enforcement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dharmasastra_corpus__reformist_contextual, 0.58).
domain_priors:suppression_score(dharmasastra_corpus__reformist_contextual, 0.62).
domain_priors:theater_ratio(dharmasastra_corpus__reformist_contextual, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dharmasastra_corpus__reformist_contextual, extractiveness, 0.58).
narrative_ontology:constraint_metric(dharmasastra_corpus__reformist_contextual, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(dharmasastra_corpus__reformist_contextual, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dharmasastra_corpus__reformist_contextual, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(dharmasastra_corpus__reformist_contextual, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dharmasastra_corpus__reformist_contextual, tangled_rope).
narrative_ontology:human_readable(dharmasastra_corpus__reformist_contextual, "Dharmasastra Corpus as Normative Authority (Reformist-Contextual Reading)").
narrative_ontology:topic_domain(dharmasastra_corpus__reformist_contextual, "religious_law/textual_interpretation/normative_authority").

domain_priors:requires_active_enforcement(dharmasastra_corpus__reformist_contextual).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dharmasastra_corpus__reformist_contextual, '805b7085-ee07-42ab-8a66-b23d63de4a1e').
narrative_ontology:cs_kernel_codification('805b7085-ee07-42ab-8a66-b23d63de4a1e', fixed_text).
narrative_ontology:cs_authority_grounding('805b7085-ee07-42ab-8a66-b23d63de4a1e', lineage).
narrative_ontology:cs_interpretation_layer_present('805b7085-ee07-42ab-8a66-b23d63de4a1e').
narrative_ontology:cs_reading_relation('805b7085-ee07-42ab-8a66-b23d63de4a1e', dharmasastra_corpus__orthodox_literalist, coexists_with).
narrative_ontology:cs_reading_relation('805b7085-ee07-42ab-8a66-b23d63de4a1e', dharmasastra_corpus__abolitionist_rejection, influences).
narrative_ontology:cs_axiom('805b7085-ee07-42ab-8a66-b23d63de4a1e', foundational, textual_prescriptions_are_historically_conditioned).
narrative_ontology:cs_axiom_status(textual_prescriptions_are_historically_conditioned, holdable).
narrative_ontology:cs_axiom_grounding('805b7085-ee07-42ab-8a66-b23d63de4a1e', textual_prescriptions_are_historically_conditioned, empirically_contingent).
narrative_ontology:cs_axiom('805b7085-ee07-42ab-8a66-b23d63de4a1e', foundational, righteous_conduct_core_retains_authority).
narrative_ontology:cs_axiom_status(righteous_conduct_core_retains_authority, holdable).
narrative_ontology:cs_axiom_grounding('805b7085-ee07-42ab-8a66-b23d63de4a1e', righteous_conduct_core_retains_authority, deontological).
narrative_ontology:cs_axiom('805b7085-ee07-42ab-8a66-b23d63de4a1e', secondary, birth_status_alone_confers_interpretive_authority).
narrative_ontology:cs_axiom_status(birth_status_alone_confers_interpretive_authority, overridden).
narrative_ontology:cs_axiom_grounding('805b7085-ee07-42ab-8a66-b23d63de4a1e', birth_status_alone_confers_interpretive_authority, conventional).
narrative_ontology:cs_reference_frame('805b7085-ee07-42ab-8a66-b23d63de4a1e', historically_situated_moral_instruction).
narrative_ontology:cs_drift_state('805b7085-ee07-42ab-8a66-b23d63de4a1e', contemporary_constitutional_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('805b7085-ee07-42ab-8a66-b23d63de4a1e', '').
narrative_ontology:cs_kernel_id(dharmasastra_corpus__reformist_contextual, dharmasastra_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dharmasastra_corpus__reformist_contextual, brahmin_interpretive_elite).
narrative_ontology:constraint_beneficiary(dharmasastra_corpus__reformist_contextual, twice_born_householders).
narrative_ontology:constraint_victim(dharmasastra_corpus__reformist_contextual, avarna_dalit_outcastes).
narrative_ontology:constraint_victim(dharmasastra_corpus__reformist_contextual, shudra_service_castes).
narrative_ontology:constraint_victim(dharmasastra_corpus__reformist_contextual, women_under_guardianship).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the transmitted authority to say what the corpus means: commentarial lineages, temple and matha institutions, seminaries, and modern teachers. Their standing depends on the corpus staying authoritative. They can move between textual scholarship, ritual office, and public advocacy, and between institutions, without losing status. Ritual service, gifts, and deference flow to them from householders across the caste order.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__reformist_contextual, brahmin_interpretive_elite, agenda_setter,
    organized, civilizational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(dharmasastra_corpus__reformist_contextual, brahmin_interpretive_elite, beneficiary).

% Upper-caste householders whose marriage, inheritance, purity rules, and life-cycle rites are governed by dharmic norms that rank them above others. They carry real ritual obligations and purity restrictions, but the ranking brings them deference and service from below. They can move between orthodox and reform observance, or into secular practice, as circumstances favor.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__reformist_contextual, twice_born_householders, beneficiary,
    moderate, biographical, mobile, national).

% Bear the heaviest burdens of the order: untouchability, segregated housing and water access, restricted occupations, and liability for impurity. They have no voice in the commentarial conversation that fixes the corpus's meaning. Village-level dependence on land, patronage, and social sanction blocks exit, even where constitutional protections exist on paper.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__reformist_contextual, avarna_dalit_outcastes, payer,
    powerless, biographical, trapped, local).

% Work as laborers and artisans bound to hereditary occupations and to service obligations owed upward. They are ranked inside the system rather than outside it, with more standing than avarna groups and less than twice-born ones. Education and migration offer partial exits, limited by family and village ties to the ritual order.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__reformist_contextual, shudra_service_castes, payer,
    powerless, biographical, constrained, local).

% Their marriage, inheritance share, ritual duties, purity obligations, and in some eras access to learning are fixed by dharmic rules assigning dependent status across caste lines. High-caste women carry severe seclusion while low-caste women carry different burdens of labor and vulnerability. Exit is limited by personal law, economic dependence, and social sanction.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__reformist_contextual, women_under_guardianship, payer,
    powerless, biographical, constrained, national).

% Administer codified personal law descending from the corpus and adjudicate disputes over marriage, succession, maintenance, and temple administration. They enforce constitutional equality in public law while still recognizing dharmic-derived rules in family matters. Their authority rests on the statutes they interpret; they cannot step outside them, only read them.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__reformist_contextual, post_colonial_state_courts, agenda_setter,
    institutional, generational, constrained, national).

% Teachers, scholars, and activists arguing that the corpus's ethical core survives while its caste prescriptions are historically bound. They want to keep textual authority while discarding the hierarchy, so they need the corpus to remain legitimate. Leaving the tradition forfeits their audience; staying in it limits what they can claim.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__reformist_contextual, reformist_dharma_interpreters, agenda_setter,
    moderate, biographical, constrained, national).

% Dalit and anti-caste organizers, intellectuals, and political movements arguing that the corpus's authority itself sustains hierarchy and that reform preserves the structure it claims to remove. They sit mostly outside the interpretive institutions that decide the corpus's meaning, occasionally invited in as critics. Their exits are ideological and institutional rather than physical.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__reformist_contextual, anti_caste_movements, excluded,
    organized, biographical, mobile, national).

% Philologists, historians, and legal scholars who date the texts, trace their layers, and compare them against inscriptions, court records, and other contemporary evidence. They neither collect from the corpus's authority nor bear its sanctions. Their work supplies both the evidence for historical conditioning and the evidence for how far the hierarchy was actually enforced.
narrative_ontology:constraint_stakeholder(dharmasastra_corpus__reformist_contextual, historico_critical_scholarship, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dharmasastra_corpus__reformist_contextual, brahmin_interpretive_elite).
narrative_ontology:fixing_cost_class(dharmasastra_corpus__reformist_contextual, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared normative grammar for duty, expiation, ritual purity, life-cycle rites, kingship obligations, and dispute resolution across a vast, plural, stateless society where no single ruler's code governed everything: it lets marriage, inheritance, penance, and status be settled by a common technical vocabulary.
% TRANSFER_FUNCTION: Moves labor, ritual service, purity status, marriage rights, and material gifts (dakshina, land, temple income) from shudra and avarna householders and from women to Brahmin interpretive specialists and twice-born householders, while assigning impurity liability, restricted occupation, and guardianship downward.
% ABSENT_VOICES: Avarna and shudra householders, women, and anti-caste critics were historically excluded from the commentarial conversation that produced the corpus's authoritative meaning, and remain largely outside it. Their objection: the 'ethical core' has repeatedly been defined by those who benefit from the hierarchy, so separability is asserted from the beneficiary seat.
% DISAPPEARANCE_RATIONALE: If the corpus's authority vanished overnight, Hindu personal law would lose its textual referent, life-cycle rites and temple administration would lose their procedural grammar, and the commentarial and seminary economy would have to be rebuilt on other foundations. Much customary practice would persist, but the legal and ritual arrangements that cite the corpus would reorganize quickly.
% FOUNDING_PROBLEM: How to order obligations in a plural society without a central enforcement apparatus: to give expiation, marriage, inheritance, purity, and kingly duty a shared, transmissible normative basis that could be applied by local assemblies and adjudicated by specialists.
% FOUNDING_PROBLEM_CORROBORATION: The Brahmin interpretive elite attests that the normative problem remains live. Historico-critical scholarship attests that the corpus systematizes historically contingent social arrangements, and anti-caste movements attest that the caste-ordering function has outlived its legitimacy. The two external attestations support a dead hierarchical mandate alongside a possibly live moral one, which is why this reading states contested rather than live.
narrative_ontology:disappearance_verdict(dharmasastra_corpus__reformist_contextual, world_rearranges).
narrative_ontology:founding_problem_status(dharmasastra_corpus__reformist_contextual, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dharmasastra_corpus__reformist_contextual, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dharmasastra_corpus__reformist_contextual, 'none', 1).
narrative_ontology:epsilon_provenance(dharmasastra_corpus__reformist_contextual, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dharmasastra_corpus__reformist_contextual_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dharmasastra_corpus__reformist_contextual, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dharmasastra_corpus__reformist_contextual_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.58: this reading insists the corpus's ethical content is genuine coordination, but the hierarchy it carried was material, not merely rhetorical, and remains embedded in marriage, inheritance, and ritual access. Suppression is 0.62 because the enforcement history is documented (royal penalties, purity sanctions, village exclusion, colonial codification into personal law) and continues through statutory family law. Theater is 0.35: a substantial share of contemporary activity is ritual and commentarial maintenance of a hierarchy whose material function has partly atrophied while symbolic deference continues. Accessibility collapse is 0.40 because real alternatives existed and were taken (bhakti, Buddhist and Jain orders, anti-caste movements, constitutional secular order). Resistance is 0.60, mounted by anti-caste and women's movements and, in a different register, by reformist interpreters against orthodox custodians. The measurement series share one time grid (0 to 100, eight points) so each metric is authored at every examined point: extraction peaks with medieval and colonial codification and declines only partially after constitutional repudiation, while the suppression requirement tracks enforcement capacity rather than extraction.
 *
 * PERSPECTIVAL GAP:
 *   The Brahmin interpreter seat experiences the corpus as a knowledge tradition and moral discipline, and the twice-born householder experiences it as obligation and identity. The payer seats experience the same texts as enforceable constraints on bodies, marriages, occupations, and water access. The courts experience it as a plural legal system requiring accommodation, and the critical scholarship experiences it as a historical archive. Per-seat classification is computed by the engine from the declared power and exit data; this reading does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Brahmin interpretive elite and twice-born householders sit near the beneficiary end: the corpus's authority subsidizes their status. The avarna, shudra, and women seats sit near the full-target end, with avarna householders nearest it because the local scope and trapped exit remove any practical alternative. The courts sit near symmetric: they reproduce dharmic-derived rules and also reform them under constitutional mandate. Anti-caste movements sit target-side despite being personally mobile, since the hierarchy organizes their exclusion. Reformist interpreters sit just target-side of symmetric: they bear the authority they seek to keep.
 *
 * MANDATROPHY ANALYSIS:
 *   The hierarchical mandate is dead in public law and alive in ritual and family law, which is exactly why the R5 status is contested rather than dead: this reading holds the ethical mandate live while conceding the caste mandate is dead, and the two cannot be assigned a single status honestly. If the status were declared dead alongside a world_rearranges verdict, the engine would correctly flag a zombie arrangement. Because the reading genuinely disputes which mandate survives, contested is the honest value, and the capture question is left to the omega on symbolic persistence versus enforcement rather than resolved by assertion.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the readings of the dharmasastra_corpus kernel located: in the corpus''s essential content, or in the authority that grounds it?',
    'Compare the declared axioms of the three readings on the same kernel. If orthodox_literalist and abolitionist_rejection both treat the caste prescriptions as the corpus''s essential content (one affirming them, one rejecting them) while reformist_contextual treats the ethical core as essential, the disagreement sits at the identification of essential content, not at the text''s authority.',
    'If the essential content is the prescriptions, this reading is a revisionist reinterpretation with reduced authority. If the essential content is the ethical core, the literalist reading is an ossification of what began as ethical formation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel disagreement: essential content of the corpus versus the authority grounding it.').

omega_variable(
    spiritual_reinterpretation_vs_material_extraction,
    'Does reinterpreting varna as spiritual stages reduce the extraction borne by the victim seats, or only relabel it while hierarchy persists in marriage, land, and ritual access?',
    'Compare caste-linked outcomes (intermarriage, occupational inheritance, landholding, temple access, violence) in communities adopting the spiritual-stage reading against communities holding the literalist reading.',
    'If material extraction is unchanged, this reading''s reduced victim set is symbolic only and extractiveness should be revised upward toward the abolitionist reading''s estimate.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(spiritual_reinterpretation_vs_material_extraction, empirical, 'Whether symbolic reinterpretation changes the extraction actually borne.').

omega_variable(
    ethical_core_separability,
    'Is dharma-as-righteous-conduct genuinely separable from the hierarchical prescriptions, or is the ethical core itself formulated within hierarchical premises (duty tied to birth status, purity, and stage of life)?',
    'Analysis of whether the core ethical claims stand without varna and purity premises, compared against non-hierarchical ethical systems sharing the same virtues (non-harm, truthfulness, generosity) without the status frame.',
    'If inseparable, this reading''s foundational axiom fails and the constraint moves toward the abolitionist reading''s estimate: high extraction with no legitimate remainder.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ethical_core_separability, conceptual, 'Whether the ethical core is independent of the hierarchy it is said to precede.').

omega_variable(
    symbolic_persistence_vs_enforcement,
    'Is the contemporary extraction primarily symbolic (status, marriage preference, ritual deference) or still backed by enforceable personal-law rules and social sanction?',
    'Audit of personal-law provisions derived from the corpus, plus enforcement data on caste-based violence, discrimination, and temple entry.',
    'If enforceable rules remain, suppression should be revised upward. If extraction is mostly symbolic, theater_ratio rises and the constraint drifts toward a piton with an atrophied function maintained performatively.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(symbolic_persistence_vs_enforcement, empirical, 'Whether hierarchy persists symbolically or in strict enforcement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dharmasastra_corpus__reformist_contextual, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dhar_tr_t0, dharmasastra_corpus__reformist_contextual, theater_ratio, 0, 0.15).
narrative_ontology:measurement(dhar_tr_t10, dharmasastra_corpus__reformist_contextual, theater_ratio, 10, 0.18).
narrative_ontology:measurement(dhar_tr_t25, dharmasastra_corpus__reformist_contextual, theater_ratio, 25, 0.22).
narrative_ontology:measurement(dhar_tr_t40, dharmasastra_corpus__reformist_contextual, theater_ratio, 40, 0.3).
narrative_ontology:measurement(dhar_tr_t55, dharmasastra_corpus__reformist_contextual, theater_ratio, 55, 0.34).
narrative_ontology:measurement(dhar_tr_t70, dharmasastra_corpus__reformist_contextual, theater_ratio, 70, 0.32).
narrative_ontology:measurement(dhar_tr_t85, dharmasastra_corpus__reformist_contextual, theater_ratio, 85, 0.34).
narrative_ontology:measurement(dhar_tr_t100, dharmasastra_corpus__reformist_contextual, theater_ratio, 100, 0.35).

% Extraction over time
narrative_ontology:measurement(dhar_be_t0, dharmasastra_corpus__reformist_contextual, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(dhar_be_t10, dharmasastra_corpus__reformist_contextual, base_extractiveness, 10, 0.52).
narrative_ontology:measurement(dhar_be_t25, dharmasastra_corpus__reformist_contextual, base_extractiveness, 25, 0.6).
narrative_ontology:measurement(dhar_be_t40, dharmasastra_corpus__reformist_contextual, base_extractiveness, 40, 0.66).
narrative_ontology:measurement(dhar_be_t55, dharmasastra_corpus__reformist_contextual, base_extractiveness, 55, 0.64).
narrative_ontology:measurement(dhar_be_t70, dharmasastra_corpus__reformist_contextual, base_extractiveness, 70, 0.61).
narrative_ontology:measurement(dhar_be_t85, dharmasastra_corpus__reformist_contextual, base_extractiveness, 85, 0.59).
narrative_ontology:measurement(dhar_be_t100, dharmasastra_corpus__reformist_contextual, base_extractiveness, 100, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(dhar_su_t0, dharmasastra_corpus__reformist_contextual, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(dhar_su_t10, dharmasastra_corpus__reformist_contextual, suppression_requirement, 10, 0.48).
narrative_ontology:measurement(dhar_su_t25, dharmasastra_corpus__reformist_contextual, suppression_requirement, 25, 0.58).
narrative_ontology:measurement(dhar_su_t40, dharmasastra_corpus__reformist_contextual, suppression_requirement, 40, 0.68).
narrative_ontology:measurement(dhar_su_t55, dharmasastra_corpus__reformist_contextual, suppression_requirement, 55, 0.62).
narrative_ontology:measurement(dhar_su_t70, dharmasastra_corpus__reformist_contextual, suppression_requirement, 70, 0.55).
narrative_ontology:measurement(dhar_su_t85, dharmasastra_corpus__reformist_contextual, suppression_requirement, 85, 0.58).
narrative_ontology:measurement(dhar_su_t100, dharmasastra_corpus__reformist_contextual, suppression_requirement, 100, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dharmasastra_corpus__reformist_contextual, identity_coordination).
narrative_ontology:affects_constraint(dharmasastra_corpus__reformist_contextual, dharmasastra_corpus__orthodox_literalist).
narrative_ontology:affects_constraint(dharmasastra_corpus__reformist_contextual, dharmasastra_corpus__abolitionist_rejection).

% DUAL FORMULATION NOTE:
% The dharmasastra_corpus kernel decomposes into three readings with distinct extractiveness: the reformist-contextual reading (medium extraction, reduced victim set), the orthodox-literalist reading (high suppression, full hierarchy), and the abolitionist-rejection reading (high extraction, no legitimate remainder). They are separate constraints linked as a family, not one constraint viewed from three angles; each carries its own stakeholders and metrics.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
