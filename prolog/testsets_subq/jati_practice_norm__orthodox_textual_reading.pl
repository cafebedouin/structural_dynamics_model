% ============================================================================
% CONSTRAINT STORY: jati_practice_norm__orthodox_textual_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jati_practice_norm__orthodox_textual_reading, []).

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
 *   constraint_id: jati_practice_norm__orthodox_textual_reading
 *   human_readable: Varna-Derived Jati Rank and Ritual Pollution Norm (Orthodox Textual Reading)
 *   domain: social_anthropology/religious_studies/political_economy
 *
 * SUMMARY:
 *   This constraint is the orthodox textual reading of the jati practice
 *   norm: the claim that hereditary group boundaries are the social
 *   expression of a fixed scriptural varna order, and that departure from
 *   one's assigned rank and duty is ritual pollution. Within this reading the
 *   dharmasastra corpus is authoritative, the interpretive lineages that
 *   transmit it adjudicate rank claims, and the purity code coordinates
 *   marriage, commensality, and hereditary service. The interval is
 *   normalized historical time: 0 marks the classical codification of the
 *   dharmasastra order, 100 the contemporary constitutional order, so
 *   measurement points are approximate period estimates rather than dated
 *   observations. The reading presents the order as dharma, a coordination of
 *   duties; the authored metrics describe substantial extraction from the
 *   lower jatis together with enforced separation. Claim and metrics are
 *   authored independently.
 *
 * KEY AGENTS:
 *   - brahminical_interpretive_authority: agenda setter and beneficiary (institutional/mobile) - authors the rank classification and collects legitimacy rents
 *   - upper_jati_landholders: beneficiary (powerful/mobile) - receives the labor and deference the rank order secures
 *   - jati_councils: local enforcement seat (organized/constrained) - adjudicates marriage and commensality breaches
 *   - shudra_service_jatis: payer with a partial beneficiary position (moderate/constrained) - provides service labor, barred from ritual office
 *   - dalit_avarna_laborers: primary target (powerless/trapped) - assigned polluting occupations, bears enforced separation
 *   - anti_caste_reformers: excluded from interpretive authority (organized/constrained) - contest the scriptural derivation of rank
 *   - state_legal_apparatus: agenda setter with a counter-agenda (institutional/mobile) - prohibits caste discrimination while administering caste-based categories
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jati_practice_norm__orthodox_textual_reading, 0.82).
domain_priors:suppression_score(jati_practice_norm__orthodox_textual_reading, 0.8).
domain_priors:theater_ratio(jati_practice_norm__orthodox_textual_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jati_practice_norm__orthodox_textual_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(jati_practice_norm__orthodox_textual_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(jati_practice_norm__orthodox_textual_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jati_practice_norm__orthodox_textual_reading, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(jati_practice_norm__orthodox_textual_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jati_practice_norm__orthodox_textual_reading, snare).
narrative_ontology:human_readable(jati_practice_norm__orthodox_textual_reading, "Varna-Derived Jati Rank and Ritual Pollution Norm (Orthodox Textual Reading)").
narrative_ontology:topic_domain(jati_practice_norm__orthodox_textual_reading, "social_anthropology/religious_studies/political_economy").

domain_priors:requires_active_enforcement(jati_practice_norm__orthodox_textual_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jati_practice_norm__orthodox_textual_reading, '6bb78613-2c59-4220-a438-14bee9b4ae48').
narrative_ontology:cs_kernel_codification('6bb78613-2c59-4220-a438-14bee9b4ae48', fixed_text).
narrative_ontology:cs_authority_grounding('6bb78613-2c59-4220-a438-14bee9b4ae48', lineage).
narrative_ontology:cs_interpretation_layer_present('6bb78613-2c59-4220-a438-14bee9b4ae48').
narrative_ontology:cs_reading_relation('6bb78613-2c59-4220-a438-14bee9b4ae48', jati_practice_norm__localized_practice_reading, coexists_with).
narrative_ontology:cs_reading_relation('6bb78613-2c59-4220-a438-14bee9b4ae48', jati_practice_norm__colonial_census_reading, influences).
narrative_ontology:cs_axiom('6bb78613-2c59-4220-a438-14bee9b4ae48', foundational, varna_rank_is_birth_inherited).
narrative_ontology:cs_axiom_status(varna_rank_is_birth_inherited, holdable).
narrative_ontology:cs_axiom_grounding('6bb78613-2c59-4220-a438-14bee9b4ae48', varna_rank_is_birth_inherited, theological).
narrative_ontology:cs_axiom('6bb78613-2c59-4220-a438-14bee9b4ae48', secondary, hereditary_pollution_requires_social_separation).
narrative_ontology:cs_axiom_status(hereditary_pollution_requires_social_separation, overridden).
narrative_ontology:cs_axiom_grounding('6bb78613-2c59-4220-a438-14bee9b4ae48', hereditary_pollution_requires_social_separation, theological).
narrative_ontology:cs_reference_frame('6bb78613-2c59-4220-a438-14bee9b4ae48', varnashrama_dharma_order).
narrative_ontology:cs_drift_state('6bb78613-2c59-4220-a438-14bee9b4ae48', contemporary_constitutional_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('6bb78613-2c59-4220-a438-14bee9b4ae48', '').
narrative_ontology:cs_kernel_id(jati_practice_norm__orthodox_textual_reading, jati_practice_norm).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jati_practice_norm__orthodox_textual_reading, brahminical_interpretive_authority).
narrative_ontology:constraint_beneficiary(jati_practice_norm__orthodox_textual_reading, upper_jati_landholders).
narrative_ontology:constraint_victim(jati_practice_norm__orthodox_textual_reading, dalit_avarna_laborers).
narrative_ontology:constraint_victim(jati_practice_norm__orthodox_textual_reading, shudra_service_jatis).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(jati_practice_norm__orthodox_textual_reading, shudra_service_jatis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Transmits the dharmasastra corpus, puranic genealogies, and the ritual services (marriage, funerary, purification) that certify rank. Its standing rests on continuity with vedic transmission, and it receives gifts, land endowments, and deference from the jatis whose rank it ratifies. Its interpretive judgments absorb local variation without conceding the framework's fixity, and it can move between textual, customary, and legal registers more freely than the jatis whose rank it fixes.
narrative_ontology:constraint_stakeholder(jati_practice_norm__orthodox_textual_reading, brahminical_interpretive_authority, agenda_setter,
    institutional, generational, mobile, national).

% Hear disputes, impose fines, and call boycotts against those who breach marriage and commensality rules, and adjudicate rank claims between neighboring groups. Their authority depends on being seen to enforce the purity code evenhandedly; they collect fines and deference, and lose standing when a dispute escapes to courts or to a rival council. They live among the people they judge, so their own exit is short.
narrative_ontology:constraint_stakeholder(jati_practice_norm__orthodox_textual_reading, jati_councils, agenda_setter,
    organized, generational, constrained, local).

% Hold the land and labor claims that the rank order secures. Hereditary service obligations bind lower jatis to their fields and households, and the purity code makes refusal a matter of community sanction rather than contract. They gain from the arrangement's stability and can leave the village for the city without losing status, because the rank travels with them.
narrative_ontology:constraint_stakeholder(jati_practice_norm__orthodox_textual_reading, upper_jati_landholders, beneficiary,
    powerful, generational, mobile, regional).

% Provide artisanal and agricultural service labor, ranked above the avarna but barred from learning and ritual office reserved above them. Occupational change is possible through rank claims and urban work, but marriage and commensality keep each group inside its boundary. They pay in labor, fees to ritual specialists, and restricted access to schools and temples, while receiving the protection of a recognized place in the order.
narrative_ontology:constraint_stakeholder(jati_practice_norm__orthodox_textual_reading, shudra_service_jatis, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(jati_practice_norm__orthodox_textual_reading, shudra_service_jatis, beneficiary).

% Assigned the occupations the purity code marks polluting (sanitation, leather work, scavenging, mortuary labor) and treated as a source of defilement by contact. Housing, wells, and temple entry are separated, and violence enforces the separations when they are crossed. Exit is blocked by land dependence, debt, and the fact that the rank follows the person to new places; the law now prohibits the discrimination, but its enforcement is local.
narrative_ontology:constraint_stakeholder(jati_practice_norm__orthodox_textual_reading, dalit_avarna_laborers, payer,
    powerless, biographical, trapped, local).

% Bhakti poets, Ambedkarite movements, conversion movements, and dalit political organizations argue that rank is socially imposed and changeable rather than scripturally fixed. They sit outside the interpretive conversation that defines rank: their claims are received as politics rather than as authoritative readings of the text. They have constitutional support but little control over the everyday enforcement of the code.
narrative_ontology:constraint_stakeholder(jati_practice_norm__orthodox_textual_reading, anti_caste_reformers, excluded,
    organized, generational, constrained, national).

% Prohibits caste discrimination and prosecutes atrocities, while also administering caste-based reservations, personal law, and temple endowments that keep jati categories administratively live. Its courts have historically adjudicated rank disputes using the very texts the interpretive authority transmits. It is neither the author of the purity code nor its captive: it enforces part of the order, forbids part of it, and depends on the categories it condemns.
narrative_ontology:constraint_stakeholder(jati_practice_norm__orthodox_textual_reading, state_legal_apparatus, agenda_setter,
    institutional, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jati_practice_norm__orthodox_textual_reading, brahminical_interpretive_authority).
narrative_ontology:fixing_cost_class(jati_practice_norm__orthodox_textual_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Regulates marriage, commensality, ritual service, and occupational succession across hereditary groups in a society without centralized labor markets or welfare: each group provides craft and ritual services and receives them, and purity rules mark which exchanges are safe.
% TRANSFER_FUNCTION: Moves labor, land rent, ritual fees, and marriage rights upward, and defilement-risk downward; interpretive authority transfers legitimacy down the hierarchy and deference and endowments up it.
% ABSENT_VOICES: Avarna laborers, women whose marriages are the object of enforcement, and anti-caste critics are outside the interpretive conversation; they appear as petitioners, converts, or protesters rather than as authoritative readers.
% DISAPPEARANCE_RATIONALE: Without the norm, hereditary occupational assignment would lose its cosmological warrant: labor would reallocate, ritual service would be reorganized or paid by contract, marriage boundaries would open, and the interpretive authority would lose its principal source of endowment and deference. Land and labor relations would reorganize quickly; marriage preferences would likely shift much more slowly.
% FOUNDING_PROBLEM: Integrating hereditary craft, service, and agrarian groups into a single moral order with a stable division of labor and rules for marriage and ritual exchange, in the absence of centralized administration or markets.
% FOUNDING_PROBLEM_CORROBORATION: The interpretive authority attests the problem is still live, on the ground that dharma requires a division of duties. Historians and sociologists outside the beneficiary set attest that the integrative function has been largely taken over by markets, schools, and the state while endogamy and occupational stigma persist; dalit testimony and atrocity statistics corroborate the persistence of the extraction after the coordination has migrated.
narrative_ontology:disappearance_verdict(jati_practice_norm__orthodox_textual_reading, world_rearranges).
narrative_ontology:founding_problem_status(jati_practice_norm__orthodox_textual_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jati_practice_norm__orthodox_textual_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jati_practice_norm__orthodox_textual_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jati_practice_norm__orthodox_textual_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jati_practice_norm__orthodox_textual_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jati_practice_norm__orthodox_textual_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jati_practice_norm__orthodox_textual_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.82) because the norm assigns occupation, marriage pool, and ritual status by birth and backs the assignment with sanctions. Suppression is high (0.80) because leaving the assigned rank costs housing, wells, temple access, credit, and physical safety. Theater is moderate (0.40) and rises across the interval: ritual services remain real, but as markets and the state absorb the integrative functions, the purity code is performed more than it coordinates. Accessibility collapse (0.70) is severe for the avarna jatis without being total: education, conversion, urban migration, and constitutional remedies are exits the norm must continually contest. Resistance (0.55) is old and real (bhakti, sant, Ambedkarite, and dalit movements) but has not dislodged the marriage boundary. All three metrics are authored on one shared grid (0, 20, 40, 60, 80, 100) so no metric is imputed at a point where another is measured.
 *
 * PERSPECTIVAL GAP:
 *   From the interpretive authority's seat the arrangement is a division of duties in which each group receives protection and a place; from the avarna seat the same arrangement is a hereditary assignment of polluting labor enforced by violence. The engine computes this gap from the seats rather than from the claim: the norm that reads as dharma at the top reads as defilement at the bottom. No directionality override is authored because the override surface keys on power atom, and the two institutional seats (interpretive authority, state apparatus) have opposed relationships that a single per-atom value would falsify.
 *
 * DIRECTIONALITY LOGIC:
 *   The interpretive authority sits near the beneficiary end: it authors the classification, collects endowments and deference, and moves between textual, customary, and legal registers without losing standing. Upper jati landholders also sit near the beneficiary end: the rank order supplies labor at low cost and legitimates their land claims. Shudra service jatis sit near the middle: they pay in labor and restricted access while also receiving rank security above the avarna. Avarna laborers sit at the target end: trapped, ascriptively classified, and bearing the defilement assigned to them. Anti-caste reformers are excluded from interpretation and pay in coercion and marginalization. The state apparatus is structurally split: it forbids the discrimination and also administers the categories, so its directionality is genuinely mixed rather than cleanly beneficiary or target.
 *
 * MANDATROPHY ANALYSIS:
 *   The integrative function of the rank order has been substantially taken over by labor markets, schools, and the constitutional state, which is why the reading is sometimes dismissed as a vestige. A piton classification would nonetheless be wrong: the purity code still organizes marriage, housing, and credit, and the extraction still has clear beneficiaries who defend it. The classification question is not whether the norm is coordination or extraction but that the coordination component is real and the extraction rides on the same structure. The reading's own account (dharma as reciprocal duty) is the coordination story; the blocked mobility of the lowest jatis is the extraction. The authored claim is snare because the extraction is not a residue of coordination but the persistent core that survives the migration of the coordination functions elsewhere.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'This constraint is the orthodox_textual_reading of the jati_practice_norm kernel; where do the sibling readings (localized_practice_reading, colonial_census_reading) locate the determination of jati boundaries, and which location does the evidence support?',
    'Comparative historical ethnography: match village-level jati origin accounts against dharmasastra varna schemes and against census tabulations of the same localities.',
    'If boundaries are mainly locally negotiated, this reading''s extractiveness is substantially lower; if mainly administrative, the extraction is attributable to the state apparatus as much as to the interpretive authority; if mainly scriptural, this reading''s snare classification stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Kernel decomposition: scriptural vs local vs administrative location of boundary determination.').

omega_variable(
    scriptural_derivation_vs_post_hoc_legitimation,
    'Is the varna framework the actual generative source of jati boundaries, or a post-hoc legitimating overlay on local kinship and occupational groups?',
    'Epigraphic and ethnographic comparison of jati origin claims with textual varna schemes, including groups whose rank changed historically without textual warrant.',
    'If overlay, the reading''s central descriptive claim fails and the constraint is better characterized as legitimation extraction; if generative, the reading describes the actual structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(scriptural_derivation_vs_post_hoc_legitimation, empirical, 'Whether scriptural varna generates jati boundaries or rationalizes them.').

omega_variable(
    coordination_extraction_boundary,
    'Is the ritual-purity coordination function (commensality, marriage regulation, hereditary service) separable from the extraction it carries?',
    'Comparison of service provision in settings where jati has weakened (urban labor markets, conversion communities) to see whether the coordination functions are met by other institutions without the rank order.',
    'If separable, the constraint is closer to pure extraction (snare); if inseparable, a genuine coordination component would place it in tangled rope territory.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, conceptual, 'Whether purity coordination is a genuine collective-action function or cover for extraction.').

omega_variable(
    suppression_structural_vs_internalized,
    'Is the suppression borne by the lowest jatis primarily structural (land dependence, violence, boycott) or internalized (belief in pollution, self-imposed restrictions)?',
    'Post-exit trajectories of converts, rural-to-urban migrants, and first-generation educated members; comparison of suppression levels where structural constraints are removed.',
    'If internalized, the constraint''s effective suppression is higher than the structural measure suggests and the effective extraction of the norm is larger; if structural, legal and economic change should reduce it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_vs_internalized, empirical, 'Structural vs internalized suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jati_practice_norm__orthodox_textual_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jati_tr_t0, jati_practice_norm__orthodox_textual_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(jati_tr_t20, jati_practice_norm__orthodox_textual_reading, theater_ratio, 20, 0.2).
narrative_ontology:measurement(jati_tr_t40, jati_practice_norm__orthodox_textual_reading, theater_ratio, 40, 0.25).
narrative_ontology:measurement(jati_tr_t60, jati_practice_norm__orthodox_textual_reading, theater_ratio, 60, 0.3).
narrative_ontology:measurement(jati_tr_t80, jati_practice_norm__orthodox_textual_reading, theater_ratio, 80, 0.35).
narrative_ontology:measurement(jati_tr_t100, jati_practice_norm__orthodox_textual_reading, theater_ratio, 100, 0.4).

% Extraction over time
narrative_ontology:measurement(jati_be_t0, jati_practice_norm__orthodox_textual_reading, base_extractiveness, 0, 0.7).
narrative_ontology:measurement(jati_be_t20, jati_practice_norm__orthodox_textual_reading, base_extractiveness, 20, 0.76).
narrative_ontology:measurement(jati_be_t40, jati_practice_norm__orthodox_textual_reading, base_extractiveness, 40, 0.82).
narrative_ontology:measurement(jati_be_t60, jati_practice_norm__orthodox_textual_reading, base_extractiveness, 60, 0.86).
narrative_ontology:measurement(jati_be_t80, jati_practice_norm__orthodox_textual_reading, base_extractiveness, 80, 0.78).
narrative_ontology:measurement(jati_be_t100, jati_practice_norm__orthodox_textual_reading, base_extractiveness, 100, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(jati_su_t0, jati_practice_norm__orthodox_textual_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(jati_su_t20, jati_practice_norm__orthodox_textual_reading, suppression_requirement, 20, 0.65).
narrative_ontology:measurement(jati_su_t40, jati_practice_norm__orthodox_textual_reading, suppression_requirement, 40, 0.75).
narrative_ontology:measurement(jati_su_t60, jati_practice_norm__orthodox_textual_reading, suppression_requirement, 60, 0.85).
narrative_ontology:measurement(jati_su_t80, jati_practice_norm__orthodox_textual_reading, suppression_requirement, 80, 0.7).
narrative_ontology:measurement(jati_su_t100, jati_practice_norm__orthodox_textual_reading, suppression_requirement, 100, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jati_practice_norm__orthodox_textual_reading, identity_coordination).
narrative_ontology:affects_constraint(jati_practice_norm__orthodox_textual_reading, jati_practice_norm__localized_practice_reading).
narrative_ontology:affects_constraint(jati_practice_norm__orthodox_textual_reading, jati_practice_norm__colonial_census_reading).

% DUAL FORMULATION NOTE:
% The jati_practice_norm kernel decomposes into three readings that share a referent (hereditary group boundaries) but differ in where they locate the boundary's determination, and therefore in their extractiveness. This reading locates it in a fixed scriptural framework: high extractiveness, because the framework legitimates blocked mobility and the interpretive authority captures the legitimacy rent. The localized_practice_reading locates it in continuous local renegotiation: lower extractiveness, because boundaries are renegotiated and the coordination function is more visible. The colonial_census_reading locates it in administrative codification: extractiveness attributed to state legibility rather than to scriptural authority. They are separate stories rather than one story with a framing parameter because the extractiveness values are not stable under a change of observable.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
