% ============================================================================
% CONSTRAINT STORY: hebrew_vitality__liturgical_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_vitality__liturgical_reading, []).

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
 *   constraint_id: hebrew_vitality__liturgical_reading
 *   human_readable: Unbroken Liturgical Use as Hebrew Vitality
 *   domain: sociolinguistics/religion/jewish_studies
 *
 * SUMMARY:
 *   For most of two millennia Hebrew had no vernacular speech community at
 *   its center: its continuous use was textual, liturgical, and scholarly,
 *   carried by a reading tradition whose vocalization, cantillation, and
 *   lectionary cycle were transmitted across dispersed communities. This
 *   constraint is the arrangement whereby that unbroken liturgical use is
 *   taken to constitute the language's vitality. The siddur and the
 *   scriptural lectionary are recited on a fixed calendar, readers are
 *   trained and authorized, prayer books are published, and authority over
 *   what counts as valid use is vested in rabbinic decisors and liturgical
 *   specialists. Under this reading the kernel of Hebrew vitality is not the
 *   number of native speakers but the continuity of the liturgical register
 *   and the community of readers it convenes. The arrangement is broadly
 *   coordinated rather than coercive: participation is voluntary, the text is
 *   shared, and returns in belonging, literacy, lifecycle structure, and
 *   continuity are widely distributed, while custody of the definition of
 *   valid use concentrates in the specialist class.
 *
 * KEY AGENTS:
 *   - rabbinic_authorities: beneficiary and kernel custodian (institutional/mobile) â adjudicate what counts as valid liturgical use
 *   - liturgical_specialists: agenda setter and beneficiary (organized/constrained) â perform and transmit the recitation
 *   - observant_lay_congregants: dual beneficiary and payer (moderate/constrained) â receive continuity, bear time and dues
 *   - diaspora_communal_institutions: beneficiary (institutional/constrained) â publish, fund, and house the liturgy
 *   - vernacular_hebrew_speakers: excluded (organized/mobile) â hold that vitality lives in the street, not the sanctuary
 *   - language_revitalization_scholars: analytical observer (analytical/analytical) â document the chain without attesting the kernel claim
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_vitality__liturgical_reading, 0.2).
domain_priors:suppression_score(hebrew_vitality__liturgical_reading, 0.28).
domain_priors:theater_ratio(hebrew_vitality__liturgical_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_vitality__liturgical_reading, extractiveness, 0.2).
narrative_ontology:constraint_metric(hebrew_vitality__liturgical_reading, suppression_requirement, 0.28).
narrative_ontology:constraint_metric(hebrew_vitality__liturgical_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_vitality__liturgical_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(hebrew_vitality__liturgical_reading, resistance, 0.22).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_vitality__liturgical_reading, rope).
narrative_ontology:human_readable(hebrew_vitality__liturgical_reading, "Unbroken Liturgical Use as Hebrew Vitality").
narrative_ontology:topic_domain(hebrew_vitality__liturgical_reading, "sociolinguistics/religion/jewish_studies").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_vitality__liturgical_reading, 'f92c6dcf-8b7a-41fb-bdcc-6ed47146a915').
narrative_ontology:cs_kernel_codification('f92c6dcf-8b7a-41fb-bdcc-6ed47146a915', fixed_text).
narrative_ontology:cs_authority_grounding('f92c6dcf-8b7a-41fb-bdcc-6ed47146a915', lineage).
narrative_ontology:cs_interpretation_layer_present('f92c6dcf-8b7a-41fb-bdcc-6ed47146a915').
narrative_ontology:cs_reading_relation('f92c6dcf-8b7a-41fb-bdcc-6ed47146a915', hebrew_vitality__native_daily_reading, coexists_with).
narrative_ontology:cs_reading_relation('f92c6dcf-8b7a-41fb-bdcc-6ed47146a915', hebrew_vitality__hybrid_continuity_reading, influences).
narrative_ontology:cs_axiom('f92c6dcf-8b7a-41fb-bdcc-6ed47146a915', foundational, unbroken_liturgical_use_constitutes_vitality).
narrative_ontology:cs_axiom_status(unbroken_liturgical_use_constitutes_vitality, holdable).
narrative_ontology:cs_axiom_grounding('f92c6dcf-8b7a-41fb-bdcc-6ed47146a915', unbroken_liturgical_use_constitutes_vitality, theological).
narrative_ontology:cs_axiom('f92c6dcf-8b7a-41fb-bdcc-6ed47146a915', secondary, preservation_imposes_no_cost_on_tradition_bearers).
narrative_ontology:cs_axiom_status(preservation_imposes_no_cost_on_tradition_bearers, holdable).
narrative_ontology:cs_axiom_grounding('f92c6dcf-8b7a-41fb-bdcc-6ed47146a915', preservation_imposes_no_cost_on_tradition_bearers, empirically_contingent).
narrative_ontology:cs_reference_frame('f92c6dcf-8b7a-41fb-bdcc-6ed47146a915', liturgical_continuity_as_linguistic_kernel).
narrative_ontology:cs_drift_state('f92c6dcf-8b7a-41fb-bdcc-6ed47146a915', contemporary_vernacular_revival, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('f92c6dcf-8b7a-41fb-bdcc-6ed47146a915', '').
narrative_ontology:cs_kernel_id(hebrew_vitality__liturgical_reading, hebrew_vitality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_vitality__liturgical_reading, rabbinic_authorities).
narrative_ontology:constraint_beneficiary(hebrew_vitality__liturgical_reading, liturgical_specialists).
narrative_ontology:constraint_beneficiary(hebrew_vitality__liturgical_reading, observant_lay_congregants).
narrative_ontology:constraint_beneficiary(hebrew_vitality__liturgical_reading, diaspora_communal_institutions).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(hebrew_vitality__liturgical_reading, observant_lay_congregants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Adjudicate what counts as valid liturgical use, authorize readers and cantors, and inherit custody of the chain of transmission. Their standing rests on the claim that unbroken use is the language's life: they receive deference and institutional authority from it, and they bear responsibility for the standard's continuity. They can move between institutions and communities without losing their standing.
narrative_ontology:constraint_stakeholder(hebrew_vitality__liturgical_reading, rabbinic_authorities, beneficiary,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(hebrew_vitality__liturgical_reading, rabbinic_authorities, agenda_setter).

% Trained in vocalization and cantillation, they perform and teach the liturgy and are the ones who keep the chain unbroken day to day. Their livelihood and status depend on continued demand for skilled recitation; if the standard changed, their expertise would lose its market. They collect fees, positions, and prestige from the arrangement while carrying its daily maintenance.
narrative_ontology:constraint_stakeholder(hebrew_vitality__liturgical_reading, liturgical_specialists, agenda_setter,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(hebrew_vitality__liturgical_reading, liturgical_specialists, beneficiary).

% Attend and recite, contribute dues and donations, and receive communal continuity, literacy in the sacred register, lifecycle structure, and belonging. They also carry costs in time and money and are held to standards many cannot parse. Exit means leaving a community bound up with family and self-concept, so their alternatives are real but expensive.
narrative_ontology:constraint_stakeholder(hebrew_vitality__liturgical_reading, observant_lay_congregants, beneficiary,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(hebrew_vitality__liturgical_reading, observant_lay_congregants, payer).

% Publish prayer books, fund seminaries and cantorial schools, and hold the buildings where the liturgy happens. They receive philanthropic support and institutional continuity from the claim that unbroken use is the language's life; their budgets and mandates depend on that claim continuing to motivate donors and members.
narrative_ontology:constraint_stakeholder(hebrew_vitality__liturgical_reading, diaspora_communal_institutions, beneficiary,
    institutional, generational, constrained, global).

% Speak Hebrew as a daily tongue and hold that the language's life now lies in the street rather than the sanctuary. They would contest the kernel claim directly if admitted to the question, but under this reading they are not parties to what the liturgy preserves. Exit from the arrangement costs them nothing because a full vernacular life exists outside it.
narrative_ontology:constraint_stakeholder(hebrew_vitality__liturgical_reading, vernacular_hebrew_speakers, excluded,
    organized, biographical, mobile, national).

% Document the transmission chain and compare it with other liturgical-only languages. They can attest that the chain is unbroken and can measure comprehension, domain range, and intergenerational transmission; they cannot attest that unbrokenness constitutes vitality, because their instruments distinguish register preservation from vernacular vitality.
narrative_ontology:constraint_stakeholder(hebrew_vitality__liturgical_reading, language_revitalization_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hebrew_vitality__liturgical_reading, rabbinic_authorities).
narrative_ontology:fixing_cost_class(hebrew_vitality__liturgical_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a fixed, transmissible sacred register and a shared calendar of recitation so that dispersed communities assemble around identical texts across continents and centuries without needing a vernacular speech community; it also coordinates legal reading (which portion when) and the training and authorization of readers.
% TRANSFER_FUNCTION: Moves ritual labor, communal dues, and interpretive deference from lay congregants toward liturgical and rabbinic specialists, while moving continuity, sacred-register literacy, lifecycle structure, and communal belonging toward the congregants.
% ABSENT_VOICES: Vernacular Hebrew speakers, the non-observant, and those excluded from liturgical roles by the standards the kernel depends on. They are outside the institutions that define the kernel, so their objection does not enter this reading's accounting; they would argue that recitation is preservation rather than life and that the standards distribute access unevenly.
% DISAPPEARANCE_RATIONALE: If the liturgical standard and its institutions vanished overnight, rabbinic custody of the kernel would lose its object, cantorial and scribal professions would end, prayer-book publishing and synagogue life would reorganize around whatever replaced them, and the chain of transmission this reading identifies as the language's life would terminate, leaving the register's continuity to be rebuilt from fragments.
% FOUNDING_PROBLEM: Hebrew lost its speech community while keeping a whole textual-liturgical corpus; the arrangement existed to keep that corpus, its pronunciation, its lectionary, and its community of readers continuous across dispersion so that the language remained in use rather than becoming a museum relic.
% FOUNDING_PROBLEM_CORROBORATION: The unbrokenness of the chain is attested outside the benefiting parties by Masoretic textual scholarship, Cairo Geniza documentary records, responsa literature, and comparative liturgical philology (Ben-Hayyim, Morag, Kutscher), which document continuous reading traditions across communities. What no one outside the beneficiary set attests is the stronger claim that this continuity constitutes the language's vitality: sociolinguistic work on liturgical registers (Fishman's typology of the 'Xish' domain) attests that liturgy preserves a register without restoring vernacular vitality. The kernel claim itself is attested only from within the rabbinate.
narrative_ontology:disappearance_verdict(hebrew_vitality__liturgical_reading, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_vitality__liturgical_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_vitality__liturgical_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hebrew_vitality__liturgical_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_vitality__liturgical_reading, 0.2, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_vitality__liturgical_reading_tests).
:- end_tests(hebrew_vitality__liturgical_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The constraint is claimed as rope and the metrics are authored to describe what the arrangement does, not to confirm the claim. Base extractiveness is low (0.20): the liturgical standard is maintained largely by voluntary participation, and the transfer is mostly time, dues, and deference rather than compelled material extraction. Suppression is low (0.28): there is no coercive machinery preventing exit, though communal and family pressure constrain departure. Theater ratio is the highest authored metric (0.38) and rises across the interval: much lay recitation is performance of a text in a register the reciter cannot parse, and once vernacular Hebrew became everyday, the liturgical register's function for most participants grew increasingly ceremonial. Accessibility collapse is low (0.30) because alternatives (secular Hebrew life, other denominations, non-participation) remain open. Resistance is low (0.22): the arrangement is little opposed, though widely ignored. The interval runs 0-70 in years (t0 the mid-1950s, t70 the mid-2020s) and every metric is authored at every point on one shared grid, so no series is sampled on a different schedule than another. The trajectory of suppression_requirement tracks divergent enforcement paths: voluntarist erosion in liberal denominations and normative hardening in Orthodox and haredi institutions.
 *
 * PERSPECTIVAL GAP:
 *   The seats should not compute alike. For rabbinic authorities and liturgical specialists the arrangement is a coordination structure they maintain and from which they receive standing; for lay congregants it is a source of identity and continuity that also costs time and money and holds them to standards they may not understand; for vernacular speakers it is a ceremonial function they can leave by simply speaking Hebrew elsewhere. The engine computes per-seat types from the declared power, exit, and role data; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Directionality is derived from the beneficiary declarations plus exit options. Rabbinic authorities sit nearest the beneficiary end: institutional power, mobility across institutions, and deference collected from custody of the kernel. Liturgical specialists are beneficiaries with constrained exit, since their livelihood is tied to demand for skilled recitation, so their d is higher. Lay congregants are dual: they receive continuity and literacy while bearing costs, and their exit is constrained because leaving means leaving family and identity, placing them near the middle. Communal institutions are beneficiaries with constrained exit because budgets depend on the arrangement. Vernacular speakers are not targets of this constraint at all: their exit is cheap because a full vernacular life exists outside the liturgy, placing them near the beneficiary end despite being excluded from the reading's accounting. Scholars are analytical and receive neither benefit nor cost.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy would be mislabeled here in either direction. Reading the arrangement as pure extraction would miss the genuine coordination: a fixed text, a shared calendar, and a trained reader corps solve a real problem of continuity across dispersion, and participants are net beneficiaries by their own accounting. Reading it as pure coordination would miss that custody of the kernel's definition concentrates in a specialist class whose authority is reproduced by the very claim under evaluation. The authored structure lands on rope with a named capturer and low extractiveness: the coordination is real, the extraction is modest but not zero, and the omega preservation_cost_distribution records exactly what would have to be true for the no-victim declaration to fail.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Is unbroken liturgical use the kernel of Hebrew vitality, or a register sustained by a vernacular whose life lies elsewhere? This constraint is one reading (liturgical_reading) of the kernel hebrew_vitality.',
    'Structural comparison across communities that share liturgical continuity but differ in vernacular access, together with the sibling readings authored from the same kernel (native_daily_reading, hybrid_continuity_reading).',
    'If the native reading holds, the kernel is misplaced here and extractiveness rises because valorizing preservation as life captures authority for the specialist class; if the hybrid holds, this reading''s contribution is real but insufficient and its claimed sufficiency collapses.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Which reading of the hebrew_vitality kernel is structurally correct.').

omega_variable(
    kernel_disagreement_locus,
    'Where is the disagreement located: on what occupies the kernel, or on whether the substrate is sufficient?',
    'Compare authored extractiveness and beneficiary sets across the three readings; the native reading denies that recitation is life at all, while the hybrid accepts the substrate but denies sufficiency.',
    'Locates the contest precisely: this reading and the native reading disagree about the constitutive element, while this reading and the hybrid disagree about sufficiency rather than about the substrate''s value.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_disagreement_locus, conceptual, 'The structural element on which the kernel readings diverge.').

omega_variable(
    register_preservation_counterfactual,
    'Would a liturgical-only language remain vital by any measure other than this reading''s, and what do such cases show?',
    'Compare Hebrew''s pre-revival trajectory with liturgical-only registers such as Ge''ez, Coptic, Church Slavonic, and Aramaic, measuring comprehension, intergenerational transmission, and domain range.',
    'If liturgical-only languages show stable register preservation and no vernacular vitality, this reading''s claim is register-restricted: extractiveness stays low but the claimed scope of vitality shrinks to the ritual domain.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(register_preservation_counterfactual, empirical, 'Whether liturgical continuity alone preserves vitality.').

omega_variable(
    recitation_without_comprehension,
    'Does recitation without comprehension count as liturgical use for the purposes of the kernel?',
    'Measure participant comprehension across the interval and distinguish skilled cantorial and rabbinic use from lay recitation.',
    'If a large share of lay recitation is non-comprehending, theater_ratio rises and the arrangement drifts toward theatrical maintenance rather than life.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(recitation_without_comprehension, empirical, 'Whether uncomprehending recitation is use or performance.').

omega_variable(
    preservation_cost_distribution,
    'Does preservation really impose no cost, or are costs concentrated on lay congregants and on those excluded from liturgical roles?',
    'Account for time, dues, and access to leading prayer and being counted in a quorum across seats.',
    'If costs are concentrated on excluded seats, the no-victim declaration fails and the reading computes as tangled_rope rather than rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(preservation_cost_distribution, empirical, 'Whether the no-cost claim survives a distributional accounting.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_vitality__liturgical_reading, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t0, hebrew_vitality__liturgical_reading, theater_ratio, 0, 0.28).
narrative_ontology:measurement(hebr_tr_t10, hebrew_vitality__liturgical_reading, theater_ratio, 10, 0.3).
narrative_ontology:measurement(hebr_tr_t20, hebrew_vitality__liturgical_reading, theater_ratio, 20, 0.32).
narrative_ontology:measurement(hebr_tr_t30, hebrew_vitality__liturgical_reading, theater_ratio, 30, 0.34).
narrative_ontology:measurement(hebr_tr_t40, hebrew_vitality__liturgical_reading, theater_ratio, 40, 0.35).
narrative_ontology:measurement(hebr_tr_t50, hebrew_vitality__liturgical_reading, theater_ratio, 50, 0.36).
narrative_ontology:measurement(hebr_tr_t60, hebrew_vitality__liturgical_reading, theater_ratio, 60, 0.37).
narrative_ontology:measurement(hebr_tr_t70, hebrew_vitality__liturgical_reading, theater_ratio, 70, 0.38).

% Extraction over time
narrative_ontology:measurement(hebr_be_t0, hebrew_vitality__liturgical_reading, base_extractiveness, 0, 0.14).
narrative_ontology:measurement(hebr_be_t10, hebrew_vitality__liturgical_reading, base_extractiveness, 10, 0.15).
narrative_ontology:measurement(hebr_be_t20, hebrew_vitality__liturgical_reading, base_extractiveness, 20, 0.17).
narrative_ontology:measurement(hebr_be_t30, hebrew_vitality__liturgical_reading, base_extractiveness, 30, 0.18).
narrative_ontology:measurement(hebr_be_t40, hebrew_vitality__liturgical_reading, base_extractiveness, 40, 0.19).
narrative_ontology:measurement(hebr_be_t50, hebrew_vitality__liturgical_reading, base_extractiveness, 50, 0.2).
narrative_ontology:measurement(hebr_be_t60, hebrew_vitality__liturgical_reading, base_extractiveness, 60, 0.2).
narrative_ontology:measurement(hebr_be_t70, hebrew_vitality__liturgical_reading, base_extractiveness, 70, 0.2).

% Suppression requirement over time
narrative_ontology:measurement(hebr_su_t0, hebrew_vitality__liturgical_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(hebr_su_t10, hebrew_vitality__liturgical_reading, suppression_requirement, 10, 0.21).
narrative_ontology:measurement(hebr_su_t20, hebrew_vitality__liturgical_reading, suppression_requirement, 20, 0.22).
narrative_ontology:measurement(hebr_su_t30, hebrew_vitality__liturgical_reading, suppression_requirement, 30, 0.23).
narrative_ontology:measurement(hebr_su_t40, hebrew_vitality__liturgical_reading, suppression_requirement, 40, 0.24).
narrative_ontology:measurement(hebr_su_t50, hebrew_vitality__liturgical_reading, suppression_requirement, 50, 0.26).
narrative_ontology:measurement(hebr_su_t60, hebrew_vitality__liturgical_reading, suppression_requirement, 60, 0.27).
narrative_ontology:measurement(hebr_su_t70, hebrew_vitality__liturgical_reading, suppression_requirement, 70, 0.28).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hebrew_vitality__liturgical_reading, identity_coordination).
narrative_ontology:affects_constraint(hebrew_vitality__liturgical_reading, hebrew_vitality__native_daily_reading).
narrative_ontology:affects_constraint(hebrew_vitality__liturgical_reading, hebrew_vitality__hybrid_continuity_reading).

% DUAL FORMULATION NOTE:
% hebrew_vitality is decomposed into three readings of one kernel: the liturgical reading (this story) treats unbroken ritual use as constitutive of vitality; the native daily reading treats only native generation as life; the hybrid continuity reading treats the liturgical substrate as necessary but insufficient without vernacular reconstruction. They are linked as a constraint family because each cites the same transmission record as evidence for a different conclusion, and extractiveness is authored separately per reading over the same referent.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
