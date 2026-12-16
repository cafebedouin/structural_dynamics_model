% ============================================================================
% CONSTRAINT STORY: vedic_corpus_social_prescription__orthodox_varna_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vedic_corpus_social_prescription__orthodox_varna_reading, []).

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
 *   constraint_id: vedic_corpus_social_prescription__orthodox_varna_reading
 *   human_readable: Divinely Ordained Varna Hierarchy (Orthodox Vedic Reading)
 *   domain: religious/social/stratification
 *
 * SUMMARY:
 *   The orthodox varna reading treats the Vedic corpus as literally
 *   prescribing a hereditary four-varna hierarchy grounded in divine cosmic
 *   order: the Purusha-sukta's account of the cosmic person's mouth, arms,
 *   thighs, and feet as the origin of the four orders, together with the
 *   dharmic literature that assigns purity, occupation, marriage, and ritual
 *   access by birth. On this reading, varna is not a social convention to be
 *   negotiated but a cosmological fact whose duties are binding, and the
 *   Brahmin caste is the authoritative interpreter of that order. The
 *   constraint's operation is the institutionalization of that
 *   interpretation: hereditary claims to ritual authority, occupational
 *   assignment, endogamy, and purity boundaries that distribute labor and
 *   surplus upward while excluding Shudra and Dalit communities from
 *   learning, temple access, and social contact.
 *
 * KEY AGENTS:
 *   - brahmin_caste: Primary beneficiary and interpretive authority (institutional/arbitrage) â receives ritual prestation and defines purity
 *   - kshatriya_ruling_elites: Secondary beneficiary and enforcer (powerful/mobile) â collects taxes and legitimates the order
 *   - vaishya_merchants_landholders: Secondary beneficiary (moderate/constrained) â holds property and pays ritual fees
 *   - shudra_laboring_castes: Primary target (powerless/constrained) â bears labor extraction and ritual exclusion
 *   - dalit_outcastes: Primary target (powerless/trapped) â bears untouchability and polluting labor
 *   - anti_caste_movements: Excluded voice (organized/constrained) â objects from outside orthodox interpretive authority
 *   - textual_hermeneutics_scholars: Analytical observer (analytical/analytical) â reconstructs text-practice relations
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vedic_corpus_social_prescription__orthodox_varna_reading, 0.8).
domain_priors:suppression_score(vedic_corpus_social_prescription__orthodox_varna_reading, 0.78).
domain_priors:theater_ratio(vedic_corpus_social_prescription__orthodox_varna_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__orthodox_varna_reading, extractiveness, 0.8).
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__orthodox_varna_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__orthodox_varna_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__orthodox_varna_reading, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__orthodox_varna_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vedic_corpus_social_prescription__orthodox_varna_reading, snare).
narrative_ontology:human_readable(vedic_corpus_social_prescription__orthodox_varna_reading, "Divinely Ordained Varna Hierarchy (Orthodox Vedic Reading)").
narrative_ontology:topic_domain(vedic_corpus_social_prescription__orthodox_varna_reading, "religious/social/stratification").

domain_priors:requires_active_enforcement(vedic_corpus_social_prescription__orthodox_varna_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vedic_corpus_social_prescription__orthodox_varna_reading, '9441d939-6811-4da2-bfdc-22d6269f16b9').
narrative_ontology:cs_kernel_codification('9441d939-6811-4da2-bfdc-22d6269f16b9', fixed_text).
narrative_ontology:cs_authority_grounding('9441d939-6811-4da2-bfdc-22d6269f16b9', lineage).
narrative_ontology:cs_interpretation_layer_present('9441d939-6811-4da2-bfdc-22d6269f16b9').
narrative_ontology:cs_reading_relation('9441d939-6811-4da2-bfdc-22d6269f16b9', vedic_corpus_social_prescription__reformist_spiritual_reading, forecloses).
narrative_ontology:cs_reading_relation('9441d939-6811-4da2-bfdc-22d6269f16b9', vedic_corpus_social_prescription__colonial_orientalist_reading, influences).
narrative_ontology:cs_axiom('9441d939-6811-4da2-bfdc-22d6269f16b9', foundational, varna_hierarchy_is_divinely_ordained).
narrative_ontology:cs_axiom_status(varna_hierarchy_is_divinely_ordained, holdable).
narrative_ontology:cs_axiom_grounding('9441d939-6811-4da2-bfdc-22d6269f16b9', varna_hierarchy_is_divinely_ordained, theological).
narrative_ontology:cs_axiom('9441d939-6811-4da2-bfdc-22d6269f16b9', secondary, birth_ascribed_varna_governs_duty_and_purity).
narrative_ontology:cs_axiom_status(birth_ascribed_varna_governs_duty_and_purity, holdable).
narrative_ontology:cs_axiom_grounding('9441d939-6811-4da2-bfdc-22d6269f16b9', birth_ascribed_varna_governs_duty_and_purity, conventional).
narrative_ontology:cs_reference_frame('9441d939-6811-4da2-bfdc-22d6269f16b9', eternal_varna_dharma).
narrative_ontology:cs_drift_state('9441d939-6811-4da2-bfdc-22d6269f16b9', contemporary_constitutional_order, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('9441d939-6811-4da2-bfdc-22d6269f16b9', '').
narrative_ontology:cs_kernel_id(vedic_corpus_social_prescription__orthodox_varna_reading, vedic_corpus_social_prescription).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vedic_corpus_social_prescription__orthodox_varna_reading, brahmin_caste).
narrative_ontology:constraint_beneficiary(vedic_corpus_social_prescription__orthodox_varna_reading, kshatriya_ruling_elites).
narrative_ontology:constraint_beneficiary(vedic_corpus_social_prescription__orthodox_varna_reading, vaishya_merchants_landholders).
narrative_ontology:constraint_victim(vedic_corpus_social_prescription__orthodox_varna_reading, shudra_laboring_castes).
narrative_ontology:constraint_victim(vedic_corpus_social_prescription__orthodox_varna_reading, dalit_outcastes).
narrative_ontology:constraint_vindicates(vedic_corpus_social_prescription__orthodox_varna_reading, varna_dharma_cosmic_order).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hereditary priestly and scholarly lineages that interpret the Vedic corpus, perform rituals, and transmit dharma through family lines, temples, and mathas. They receive ritual fees, gifts, land grants, and deference from other varnas, and their authority to define purity and duty is the order's legitimating core. Individual Brahmins can dissent or reform, but the caste network confers status and livelihood, so exit is rarely chosen.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__orthodox_varna_reading, brahmin_caste, agenda_setter,
    institutional, generational, arbitrage, continental).
narrative_ontology:stakeholder_secondary_role(vedic_corpus_social_prescription__orthodox_varna_reading, brahmin_caste, beneficiary).

% Kings, warriors, and ruling lineages that enforce the varna order, collect taxes and labor, and derive legitimacy from Brahmin ritual sanction. They fund temples and priestly households and can patronize or suppress particular interpreters. Their position is powerful but dependent on the priestly order's legitimating authority.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__orthodox_varna_reading, kshatriya_ruling_elites, beneficiary,
    powerful, generational, mobile, continental).
narrative_ontology:stakeholder_secondary_role(vedic_corpus_social_prescription__orthodox_varna_reading, kshatriya_ruling_elites, agenda_setter).

% Merchants, agriculturalists, and propertied householders of the third varna who generate and hold wealth, pay taxes and ritual fees, and rank below the twice-born elite but above Shudra and Dalit labor. They benefit from property and order but cannot claim ritual supremacy; caste endogamy and community ties constrain their exit.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__orthodox_varna_reading, vaishya_merchants_landholders, beneficiary,
    moderate, biographical, constrained, regional).

% Service and laboring castes that work in upper-varna households and fields, are barred from Vedic learning and many temples, and are assigned occupations by birth. They bear labor extraction and ritual exclusion while depending on the village order for subsistence. Exit means leaving kin and patrons, often with ostracism or violence in response.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__orthodox_varna_reading, shudra_laboring_castes, payer,
    powerless, biographical, constrained, local).

% Avarna and untouchable communities outside the four-varna scheme, assigned polluting labor and segregated from wells, temples, and upper-caste spaces. Their exclusion defines the purity boundary of the order. They bear the most intense stigma and coercion; conversion or migration is available, but caste status frequently follows them into new religious communities.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__orthodox_varna_reading, dalit_outcastes, payer,
    powerless, biographical, trapped, local).

% Dalit and anti-caste organizations, reformers, and political movements that reject hereditary hierarchy and press for legal and social equality. They are structurally excluded from the orthodox interpretive authority that defines varna, though their testimony and agitation shape modern law. They face reprisals and are often dismissed as outside the tradition.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__orthodox_varna_reading, anti_caste_movements, excluded,
    organized, generational, constrained, national).

% Academic historians of religion and philologists who study the Vedic corpus, its dating, and its reception. They neither collect from nor pay the order directly; their work reconstructs how prescription, practice, and interpretation diverge. They occupy an analytical seat from which the reading's claims can be compared with historical evidence.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__orthodox_varna_reading, textual_hermeneutics_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vedic_corpus_social_prescription__orthodox_varna_reading, brahmin_caste).
narrative_ontology:fixing_cost_class(vedic_corpus_social_prescription__orthodox_varna_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a hereditary division of ritual and occupational labor, transmits Vedic recitation and ritual expertise across generations, structures marriage and kinship, and provides a shared account of purity, duty, and cosmic order.
% TRANSFER_FUNCTION: Moves labor, agricultural surplus, ritual service, and purity status: Shudra and Dalit labor and service flow to upper-varna households; Brahmins receive gifts, fees, and land; Kshatriya rulers collect taxes and labor; purity status flows downward as exclusion and untouchability.
% ABSENT_VOICES: Shudra and Dalit castes are excluded from the interpretive authority that defines the order, as are women from Vedic recitation and textual interpretation; anti-caste movements are treated as outside the tradition. Their objections survive in Buddhist, Bhakti, and modern Dalit testimony rather than in orthodox commentary.
% DISAPPEARANCE_RATIONALE: If the varna order vanished overnight, hereditary claims to priesthood, land tenure, marriage networks, temple authority, labor arrangements, and purity boundaries would reorganize. The material and ritual services that flow to upper-varna households would have to be reallocated, and the caste-based kinship and political structures that persist across religions would lose their legitimating account.
% FOUNDING_PROBLEM: How to preserve and transmit Vedic ritual knowledge and integrate heterogeneous lineages and occupations into a stable social order with a shared cosmic account of duty.
% FOUNDING_PROBLEM_CORROBORATION: Orthodox Brahmin authorities attest that varna dharma remains divinely ordained and necessary. Outside the beneficiary set, historians of religion, Dalit testimony, and anti-caste scholarship attest that the ritual-transmission problem no longer requires hereditary hierarchy and that the order persists through social coercion and inherited advantage.
narrative_ontology:disappearance_verdict(vedic_corpus_social_prescription__orthodox_varna_reading, world_rearranges).
narrative_ontology:founding_problem_status(vedic_corpus_social_prescription__orthodox_varna_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vedic_corpus_social_prescription__orthodox_varna_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vedic_corpus_social_prescription__orthodox_varna_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vedic_corpus_social_prescription__orthodox_varna_reading, 0.8, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vedic_corpus_social_prescription__orthodox_varna_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vedic_corpus_social_prescription__orthodox_varna_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vedic_corpus_social_prescription__orthodox_varna_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is snare, authored independently of the metrics: the orthodox reading presents varna as eternal cosmic order, but structurally the arrangement combines a real coordination function (ritual knowledge transmission, occupational specialization) with hereditary extraction and enforced boundary maintenance. Extractiveness is high (0.80) because labor, surplus, and ritual service flow from Shudra and Dalit households to upper-varna beneficiaries; suppression is high (0.78) because exit from caste is costly and often violent, and the purity order is enforced by ostracism, untouchability, and historical legal penalties. Theater ratio is moderate (0.50): the ritual apparatus is not merely decorative, but a growing share of purity performance maintains boundaries rather than coordinating substantive tasks. Accessibility collapse is 0.72 because caste is ascribed and identity-linked, though conversion, migration, and anti-caste movements have historically opened partial exits. Resistance is 0.60, reflecting Buddhist, Bhakti, Dalit, and modern anti-caste movements. The measurement series maps approximate historical phases onto the 0-100 interval: late Vedic and Dharmashastra formation (0), early common era (20), Gupta-medieval consolidation (40), late medieval and early modern (60), colonial legal codification (80), and the contemporary constitutional order (100). All three metrics are authored on the same grid so no row is backfilled.
 *
 * PERSPECTIVAL GAP:
 *   From the Brahmin agenda-setter seat, the order is a cosmic duty that preserves knowledge and purity, and its costs are the price of dharma; from the Shudra and Dalit payer seats, the same order is coerced service, exclusion from learning and worship, and untouchability. Kshatriya and Vaishya seats sit between: they collect material advantages while remaining subordinate in ritual rank. Upper-caste women bear gender restrictions within the order while also deriving caste privilege from it. The engine computes these seat-level classifications from power, exit, and beneficiary/victim data; the narrative does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Brahmin caste is declared beneficiary and agenda setter: d should sit near the beneficiary end because the order subsidizes its ritual authority and material prestation. Kshatriya and Vaishya are also beneficiaries, though their exit options are mobile or constrained and their ritual subordination means d should be above Brahmin's but below the payer seats. Shudra and Dalit castes are victims with constrained or trapped exits: d should sit near the full-target end, with Dalits nearer because untouchability and polluting labor are more identity-locked. Anti-caste movements are excluded rather than coordinated; their relation to the order is resistance, not beneficiary or target. Scholars are analytical observers. No directionality overrides are needed because the beneficiary/victim declarations plus exit options already differentiate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification problem is whether varna is genuine coordination, hybrid coordination and extraction, or extraction in which the coordination story is cover. The order does coordinate real things: ritual expertise, occupational roles, marriage networks, and a shared cosmology. But the coordination is hereditary, non-voluntary, and enforced through purity boundaries and coercion; the beneficiaries administer the order, and the victims cannot exit without losing kin, livelihood, and often safety. The snare classification captures that the coordination story is not separable from the extraction. If the order were reorganized as voluntary occupational and ritual associations with open exit, the same coordination functions could persist while the extraction fell; that counterfactual marks the difference between a hybrid and a pure extraction structure. The genealogy question is contested: orthodox authorities attest the founding problem is live, while outside testimony indicates the hereditary solution is obsolete.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'This story instantiates one reading of the kernel vedic_corpus_social_prescription: where is the disagreement with sibling readings located?',
    'Compare this orthodox_varna_reading against the sibling readings reformist_spiritual_reading and colonial_orientalist_reading on the same kernel, locating the disagreement in whether the corpus''s social prescriptions are literal divine ordinance, spiritual metaphor without prescriptive content, or a colonial legal construction.',
    'If the reformist reading is correct, the constraint''s extraction is attributable to later institutional interpretation rather than the Vedic corpus; if the orientalist reading is correct, the unified legal system is an administrative artifact and epsilon should shift toward colonial codification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Kernel-reading contest: this is the orthodox_varna_reading of vedic_corpus_social_prescription; siblings are reformist_spiritual_reading and colonial_orientalist_reading.').

omega_variable(
    vedic_corpus_vs_dharmashastra_attribution,
    'Is the varna order''s extraction attributable to the Vedic corpus itself or to the later Dharmashastra and colonial legal apparatus that institutionalized it?',
    'Philological dating of varna passages such as the Purusha-sukta against the smriti literature and colonial legal archives; comparison of textual prescription with regional practice.',
    'If most extraction is later institutionalization, the corpus reading''s extractiveness is lower than the lived order''s; if the corpus is the legitimating source, extractiveness remains high for this reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(vedic_corpus_vs_dharmashastra_attribution, empirical, 'Whether extraction belongs to the Vedic corpus or to later legal-institutional elaboration.').

omega_variable(
    brahmin_vs_upper_varna_incidence,
    'Does the order''s surplus accrue primarily to the Brahmin caste or to a broader upper-varna landed class?',
    'Historical analysis of land grants, temple revenue, ritual prestation, and tax collection across Brahmin, Kshatriya, and Vaishya households.',
    'If Brahmin households capture the ritual and material surplus, gain_flow remains brahmin_caste; if the surplus is broadly upper-varna, gain_flow should be diffuse or a different seat.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(brahmin_vs_upper_varna_incidence, empirical, 'Whether the receipt of extraction concentrates in the Brahmin caste or spreads across the twice-born.').

omega_variable(
    conversion_as_exit,
    'Does conversion to Buddhism, Christianity, or Islam constitute an exit from the varna order for Dalit and Shudra communities?',
    'Post-conversion ethnography and discrimination data: whether caste status and untouchability persist in the new religious community or dissolve.',
    'If caste status persists across conversion, exit options remain trapped or identity-locked and effective extraction stays high; if conversion dissolves the constraint, directionality falls for the target seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(conversion_as_exit, empirical, 'Whether religious conversion is a real exit from caste or a change of ritual community without change of social status.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vedic_corpus_social_prescription__orthodox_varna_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vedi_tr_t0, vedic_corpus_social_prescription__orthodox_varna_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(vedi_tr_t20, vedic_corpus_social_prescription__orthodox_varna_reading, theater_ratio, 20, 0.22).
narrative_ontology:measurement(vedi_tr_t40, vedic_corpus_social_prescription__orthodox_varna_reading, theater_ratio, 40, 0.3).
narrative_ontology:measurement(vedi_tr_t60, vedic_corpus_social_prescription__orthodox_varna_reading, theater_ratio, 60, 0.38).
narrative_ontology:measurement(vedi_tr_t80, vedic_corpus_social_prescription__orthodox_varna_reading, theater_ratio, 80, 0.46).
narrative_ontology:measurement(vedi_tr_t100, vedic_corpus_social_prescription__orthodox_varna_reading, theater_ratio, 100, 0.5).

% Extraction over time
narrative_ontology:measurement(vedi_be_t0, vedic_corpus_social_prescription__orthodox_varna_reading, base_extractiveness, 0, 0.72).
narrative_ontology:measurement(vedi_be_t20, vedic_corpus_social_prescription__orthodox_varna_reading, base_extractiveness, 20, 0.78).
narrative_ontology:measurement(vedi_be_t40, vedic_corpus_social_prescription__orthodox_varna_reading, base_extractiveness, 40, 0.82).
narrative_ontology:measurement(vedi_be_t60, vedic_corpus_social_prescription__orthodox_varna_reading, base_extractiveness, 60, 0.85).
narrative_ontology:measurement(vedi_be_t80, vedic_corpus_social_prescription__orthodox_varna_reading, base_extractiveness, 80, 0.87).
narrative_ontology:measurement(vedi_be_t100, vedic_corpus_social_prescription__orthodox_varna_reading, base_extractiveness, 100, 0.8).

% Suppression requirement over time
narrative_ontology:measurement(vedi_su_t0, vedic_corpus_social_prescription__orthodox_varna_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(vedi_su_t20, vedic_corpus_social_prescription__orthodox_varna_reading, suppression_requirement, 20, 0.65).
narrative_ontology:measurement(vedi_su_t40, vedic_corpus_social_prescription__orthodox_varna_reading, suppression_requirement, 40, 0.74).
narrative_ontology:measurement(vedi_su_t60, vedic_corpus_social_prescription__orthodox_varna_reading, suppression_requirement, 60, 0.82).
narrative_ontology:measurement(vedi_su_t80, vedic_corpus_social_prescription__orthodox_varna_reading, suppression_requirement, 80, 0.9).
narrative_ontology:measurement(vedi_su_t100, vedic_corpus_social_prescription__orthodox_varna_reading, suppression_requirement, 100, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vedic_corpus_social_prescription__orthodox_varna_reading, identity_coordination).
narrative_ontology:affects_constraint(vedic_corpus_social_prescription__orthodox_varna_reading, vedic_corpus_social_prescription__reformist_spiritual_reading).
narrative_ontology:affects_constraint(vedic_corpus_social_prescription__orthodox_varna_reading, vedic_corpus_social_prescription__colonial_orientalist_reading).

% DUAL FORMULATION NOTE:
% The Vedic corpus social-prescription kernel decomposes into readings that locate authority differently: literal divine ordinance, spiritual-metaphorical universalism, and colonial legal codification. This story is the orthodox varna reading; it shares the kernel with the sibling readings and differs in whether the corpus's social prescriptions are literal, metaphorical, or an administrative construction.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
