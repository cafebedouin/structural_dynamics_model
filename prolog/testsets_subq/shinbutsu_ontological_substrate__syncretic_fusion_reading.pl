% ============================================================================
% CONSTRAINT STORY: shinbutsu_ontological_substrate__syncretic_fusion_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_shinbutsu_ontological_substrate__syncretic_fusion_reading, []).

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
 *   constraint_id: shinbutsu_ontological_substrate__syncretic_fusion_reading
 *   human_readable: Kami-Buddha Ontological Substrate: the Syncretic Fusion Reading of Honji Suijaku
 *   domain: religious/historical
 *
 * SUMMARY:
 *   This story models the kami-buddha combinatory settlement as the
 *   syncretic_fusion reading of the shinbutsu_ontological_substrate kernel,
 *   over the interval 1600-2020 (years CE). The settlement is the arrangement
 *   in which Japanese shrines and Buddhist temples shared sites, clergy, and
 *   worshippers, and in which honji suijaku doctrine held that kami are the
 *   trace-manifestations (suijaku) of buddhas and bodhisattvas (honji). The
 *   kernel is contested by three readings: domain partition (kami and buddhas
 *   govern separate domains; coexistence is functional, not ontological),
 *   incoherent bundle (no coherent kernel; syncretism is accumulated
 *   institutional drift under state enforcement), and this one, syncretic
 *   fusion (kami and buddhas are ontologically unified; honji suijaku
 *   describes metaphysical truth, not institutional arrangement). The story
 *   traces the Tokugawa consolidation, the Meiji separation of 1868 and its
 *   iconoclastic campaigns, the postwar disestablishment, and the
 *   contemporary two-sector religious-corporation order. Base properties
 *   describe the end-of-interval state; the measurement series traces the
 *   Meiji rupture and its aftermath on one shared time grid. The claimed type
 *   and the metrics are authored independently: the claim records what this
 *   reading holds structurally true, the metrics record what the
 *   arrangement's operation looks like to the author.
 *
 * KEY AGENTS:
 *   - meiji_restoration_state: agenda-setter (institutional/mobile) - decreed the separation and organized the property transfer
 *   - separated_shinto_establishment: primary beneficiary (institutional/identity_locked) - administers the separated shrine sector
 *   - buddhist_clerical_establishment: beneficiary and secondary payer (institutional/constrained) - carried honji suijaku doctrine, lost property, gained independence
 *   - shrine_priest_lineages: payer (moderate/constrained) - forced to choose between laicization and office
 *   - mountain_ascetic_practitioners: payer (moderate/trapped) - banned and reallocated to Shinto or Buddhist schools
 *   - lay_worshipping_communities: payer (powerless/trapped) - the combinatory base, dispossessed of ritual sites
 *   - women_ritual_specialists: excluded (powerless/trapped) - barred from the separated shrine priesthood
 *   - historians_of_japanese_religion: analytical observer (analytical/analytical) - classify the kernel's readings
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(shinbutsu_ontological_substrate__syncretic_fusion_reading, 0.62).
domain_priors:suppression_score(shinbutsu_ontological_substrate__syncretic_fusion_reading, 0.6).
domain_priors:theater_ratio(shinbutsu_ontological_substrate__syncretic_fusion_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__syncretic_fusion_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__syncretic_fusion_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__syncretic_fusion_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__syncretic_fusion_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(shinbutsu_ontological_substrate__syncretic_fusion_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(shinbutsu_ontological_substrate__syncretic_fusion_reading, tangled_rope).
narrative_ontology:human_readable(shinbutsu_ontological_substrate__syncretic_fusion_reading, "Kami-Buddha Ontological Substrate: the Syncretic Fusion Reading of Honji Suijaku").
narrative_ontology:topic_domain(shinbutsu_ontological_substrate__syncretic_fusion_reading, "religious/historical").

domain_priors:requires_active_enforcement(shinbutsu_ontological_substrate__syncretic_fusion_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(shinbutsu_ontological_substrate__syncretic_fusion_reading, '9c33eb30-b531-4152-93ee-205ca4e37b04').
narrative_ontology:cs_kernel_codification('9c33eb30-b531-4152-93ee-205ca4e37b04', distributed).
narrative_ontology:cs_authority_grounding('9c33eb30-b531-4152-93ee-205ca4e37b04', lineage).
narrative_ontology:cs_interpretation_layer_present('9c33eb30-b531-4152-93ee-205ca4e37b04').
narrative_ontology:cs_reading_relation('9c33eb30-b531-4152-93ee-205ca4e37b04', shinbutsu_ontological_substrate__domain_partition_reading, forecloses).
narrative_ontology:cs_reading_relation('9c33eb30-b531-4152-93ee-205ca4e37b04', shinbutsu_ontological_substrate__incoherent_bundle_reading, coexists_with).
narrative_ontology:cs_axiom('9c33eb30-b531-4152-93ee-205ca4e37b04', foundational, kami_buddha_ontological_identity).
narrative_ontology:cs_axiom_status(kami_buddha_ontological_identity, holdable).
narrative_ontology:cs_axiom_grounding('9c33eb30-b531-4152-93ee-205ca4e37b04', kami_buddha_ontological_identity, theological).
narrative_ontology:cs_axiom('9c33eb30-b531-4152-93ee-205ca4e37b04', foundational, honji_suijaku_metaphysical_not_institutional).
narrative_ontology:cs_axiom_status(honji_suijaku_metaphysical_not_institutional, holdable).
narrative_ontology:cs_axiom_grounding('9c33eb30-b531-4152-93ee-205ca4e37b04', honji_suijaku_metaphysical_not_institutional, theological).
narrative_ontology:cs_axiom('9c33eb30-b531-4152-93ee-205ca4e37b04', secondary, kami_deluded_beings_require_buddhist_salvation).
narrative_ontology:cs_axiom_status(kami_deluded_beings_require_buddhist_salvation, overridden).
narrative_ontology:cs_axiom_grounding('9c33eb30-b531-4152-93ee-205ca4e37b04', kami_deluded_beings_require_buddhist_salvation, theological).
narrative_ontology:cs_reference_frame('9c33eb30-b531-4152-93ee-205ca4e37b04', honji_suijaku_ontological_complementarity).
narrative_ontology:cs_drift_state('9c33eb30-b531-4152-93ee-205ca4e37b04', post_meiji_separation, gap(repudiation_pressure, severe, true)).
narrative_ontology:cs_created_at('9c33eb30-b531-4152-93ee-205ca4e37b04', '').
narrative_ontology:cs_kernel_id(shinbutsu_ontological_substrate__syncretic_fusion_reading, shinbutsu_ontological_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_substrate__syncretic_fusion_reading, separated_shinto_establishment).
narrative_ontology:constraint_beneficiary(shinbutsu_ontological_substrate__syncretic_fusion_reading, buddhist_clerical_establishment).
narrative_ontology:constraint_victim(shinbutsu_ontological_substrate__syncretic_fusion_reading, shrine_priest_lineages).
narrative_ontology:constraint_victim(shinbutsu_ontological_substrate__syncretic_fusion_reading, mountain_ascetic_practitioners).
narrative_ontology:constraint_victim(shinbutsu_ontological_substrate__syncretic_fusion_reading, lay_worshipping_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(shinbutsu_ontological_substrate__syncretic_fusion_reading, buddhist_clerical_establishment).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issued the 1868 shrine-temple separation decrees and founded the Jingi-kan to administer imperial shrine rites. It supervised the transfer of shrine-temples, images, and lands between the shrine and temple sectors, and used the reconstructed imperial rites to legitimate the new government. It set the terms of the settlement without bearing its costs; postwar constitutional law later disestablished its religious authority.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__syncretic_fusion_reading, meiji_restoration_state, agenda_setter,
    institutional, generational, mobile, national).

% Holds shrines, ritual offices, and priestly authority acquired when the shrine and temple sectors were separated, and administers them through ordination and shrine corporations. Its identity as a distinct non-Buddhist sector depends on the partition: rejoining the Buddhist institutions would dissolve the entity that administers the shrines. It presents Shinto as an ancient independent tradition, though many local shrines still keep combinatory practices.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__syncretic_fusion_reading, separated_shinto_establishment, beneficiary,
    institutional, generational, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_ontological_substrate__syncretic_fusion_reading, separated_shinto_establishment, agenda_setter).

% Administered shrine-temples and honji suijaku doctrine before 1868. After the separation it lost buildings and lands to iconoclastic campaigns and shrine takeovers, while gaining independence from shrine administration and a clear denominational identity. Its modern standing rests on the separation it initially opposed: it bears real losses and collects real gains from the same settlement.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__syncretic_fusion_reading, buddhist_clerical_establishment, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_ontological_substrate__syncretic_fusion_reading, buddhist_clerical_establishment, payer).

% Hereditary shrine priests who often held Buddhist monastic rank or served temple administrators. After 1868 they had to choose between laicizing as Shinto priests and losing office; families divided and many lost ritual roles held for generations. They now administer shrines inside the separated system and carry its local costs.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__syncretic_fusion_reading, shrine_priest_lineages, payer,
    moderate, biographical, constrained, regional).

% Shugendo ascetics and yamabushi whose practices joined kami and buddhas on sacred mountains. Early 1870s orders required them to align with Shinto or a Buddhist school, and many were defrocked or forced to abandon rituals. They hold no institutional seat in the settlement.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__syncretic_fusion_reading, mountain_ascetic_practitioners, payer,
    moderate, biographical, trapped, regional).

% Local worshippers who venerated kami and buddhas at the same sites; festivals, funerals, and healing rites ran through the combinatory order. After the separation, images were removed or destroyed, festivals were reorganized under one sector, and households were registered through one institution. They had no voice in the disposition, and their practice continues informally where permitted.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__syncretic_fusion_reading, lay_worshipping_communities, payer,
    powerless, biographical, trapped, local).

% Miko, shrine attendants, and female ritual specialists in combinatory settings. The Meiji reorganization of shrine rites progressively barred women from state-recognized shrine office, and the separated institutions allocated ritual roles to men. They would have objected to the partition's recasting of their roles but were not seated in the deliberations.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__syncretic_fusion_reading, women_ritual_specialists, excluded,
    powerless, biographical, trapped, local).

% Scholars who study the separation as a modern category formation, for example in the Kuroda Toshio line and the Teeuwen-Scheid history of 'Shinto'. They collect no rents from the settlement; their classifications of the kernel diverge, and their work can raise or lower the legitimacy of the separated categories.
narrative_ontology:constraint_stakeholder(shinbutsu_ontological_substrate__syncretic_fusion_reading, historians_of_japanese_religion, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(shinbutsu_ontological_substrate__syncretic_fusion_reading, separated_shinto_establishment).
narrative_ontology:fixing_cost_class(shinbutsu_ontological_substrate__syncretic_fusion_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates a shared ritual and soteriological order across kami cults and Buddhist institutions at the same sites: funerals, purifications, healing, festivals, and pilgrimage run under one doctrinal frame, and ritual offices and sacred property are allocated between the two sectors without competing jurisdictions.
% TRANSFER_FUNCTION: Moves ritual authority, revenue from shrine lands and offerings, and control over sacred sites upward to clerical hierarchies; after 1868 it also moves property and office from combinatory clergy and local communities to the separated shrine and temple establishments and to the state.
% ABSENT_VOICES: Local worshipping communities, women ritual specialists, and mountain ascetics would object that a lived fusion was partitioned by administrative decision, and they had no institution through which to speak in the deliberations. The kami are non-agents in the proceedings; the excluded voices are their human practitioners.
% DISAPPEARANCE_RATIONALE: Shrine and temple property, priestly office, and legal religious-corporation status are organized around the shrine-temple distinction; if the settlement vanished, the two establishments would have to reallocate sites and identities, and local practice, which often re-fuses at the margins (combined festivals, Buddhist rites at shrines, Shinto elements in funeral halls), would likely expand.
% FOUNDING_PROBLEM: How to reconcile an imported Buddhist soteriology with local territorial and ancestral kami so that ritual, pilgrimage, funerals, and clerical careers could operate at the same sites without contradiction.
% FOUNDING_PROBLEM_CORROBORATION: Outside the benefiting institutions, postwar historians of Japanese religion (the Kuroda Toshio line; Teeuwen and Scheid on the modern formation of 'Shinto') attest that the combinatory problem was real and that its modern partition is an administrative formation. The shrine establishment attests the problem was solved by distinction; Buddhist and combinatory lineages attest it was solved by identity. No outside seat attests the question is settled.
narrative_ontology:disappearance_verdict(shinbutsu_ontological_substrate__syncretic_fusion_reading, world_rearranges).
narrative_ontology:founding_problem_status(shinbutsu_ontological_substrate__syncretic_fusion_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(shinbutsu_ontological_substrate__syncretic_fusion_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(shinbutsu_ontological_substrate__syncretic_fusion_reading, 'none', 1).
narrative_ontology:epsilon_provenance(shinbutsu_ontological_substrate__syncretic_fusion_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(shinbutsu_ontological_substrate__syncretic_fusion_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(shinbutsu_ontological_substrate__syncretic_fusion_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(shinbutsu_ontological_substrate__syncretic_fusion_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Scores are descriptive judgments of the arrangement's operation, independent of the claimed type. Extractiveness (0.62 at the end of the interval, peaking at 0.72 around 1900) reflects substantial transfers: shrine-temple revenues to clerical hierarchies before 1868, then property and ritual office to the separated sectors and the state after it. Suppression (0.60; peak 0.88 in 1868) reflects legal compulsion: the separation edicts, the shugendo bans, and the postwar institutional entrenchment that keeps combinatory practice informal. Theater (0.42) reflects performative maintenance: the two sectors present themselves as eternally distinct while continuing combinatory practices at the margins. Accessibility collapse (0.55) is moderate because the combinatory option remains historically visible and locally practiced even where institutionally unavailable. Resistance (0.62) covers hidden icons, delayed compliance, shugendo reorganization, and the persistence of the fusion reading itself. The measurement grid is shared across all tracked metrics (1600, 1700, 1800, 1868, 1900, 1945, 2020), so no metric is silently backfilled at a time point where it was not authored.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural. From the shrine establishment's seat the separation is emancipation from Buddhist tutelage; from the Buddhist establishment's seat it is both expropriation and independence; from local communities it is dispossession without gain; from ascetics and women specialists it is exclusion from the new order. Because the establishment seats are institutional with identity-locked or constrained exits, while lay seats are powerless and trapped, the engine should compute different effective extraction for each even though all sit inside one settlement. The reading's own seat, the historian-observer, sits at analytical symmetry.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the separated shrine establishment and the Buddhist clerical establishment: they collect institutional goods (authority, property, legal status) and are modulated by their exits (identity_locked for the shrine establishment, constrained for the Buddhist establishment). Victims are shrine-priest lineages, mountain ascetics, and lay communities: they bear the costs and their exits (constrained, trapped, trapped) push them toward the target end. The Meiji state acts as agenda-setter with mobile exit and is not listed as beneficiary or victim; its position is enforcer, near the beneficiary end with respect to the settlement it designed. No directionality overrides are authored because exit modulation already distinguishes seats that share a power atom (the shrine and Buddhist establishments are both institutional but differ in identity-lock).
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - reconciling kami and buddhas at shared sites - is contested, not plainly dead. The Meiji separation treated it as an administrative problem and solved it by partition; the ideological mandate for that partition (state Shinto) was disestablished after 1945, yet the institutional partition persists through religious-corporation law and the two sectors' identities. The R5 mismatch check reads contested x world_rearranges, which raises no capture flag; but the persistence of the partition after its ideological mandate died is exactly the residual mandatrophy the omega on postwar combinatory practice tracks. If the founding problem were judged dead, the same persistence would read as captured or zombie maintenance, which is why the status is contested rather than settled.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Which reading of the shinbutsu_ontological_substrate kernel is structurally adequate: syncretic fusion, domain partition, or incoherent bundle?',
    'Comparative study of the same documentary corpus under each reading, checking which reading survives without ad hoc repair of the honji suijaku texts, ritual records, and separation-era archives.',
    'If the bundle reading wins, this constraint''s ontological coordination is institutional drift and its extraction is the whole story; if partition wins, the fusion is a doctrinal overlay on a functional division; if fusion wins, the Meiji separation is the extractive artifact rather than the ontology.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'This story is one reading (syncretic_fusion_reading) of the kernel shinbutsu_ontological_substrate; siblings are domain_partition_reading and incoherent_bundle_reading. The disagreement is located in what honji suijaku asserts.').

omega_variable(
    honji_suijaku_doctrine_vs_institutional_ideology,
    'Was honji suijaku held by practitioners as metaphysical truth or administered mainly as institutional ideology ordering shrine-temple status?',
    'Read medieval exegetical texts against local ritual manuals, lay prayer texts, and records of shrine-temple status disputes.',
    'If primarily institutional, the theater ratio rises and the bundle reading gains; if metaphysical, the doctrinal core''s low extraction supports the fusion reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(honji_suijaku_doctrine_vs_institutional_ideology, empirical, 'Whether the honji suijaku commitment was metaphysical or institutional.').

omega_variable(
    separation_enforcement_locus,
    'How much of the Meiji separation was centrally decreed versus locally driven (haibutsu kishaku violence, shrine-community petitions)?',
    'Prefectural archives of 1868-1875 decrees, petitions, and property transfers, compared across regions with different shrine-temple densities.',
    'If mostly local, the state seat''s agenda-setting is overstated and the extraction is more communal; if central, the state''s directionality toward targets rises and the settlement is an imposed transfer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(separation_enforcement_locus, empirical, 'Whether the separation was state-imposed or locally driven.').

omega_variable(
    postwar_combinatory_practice_survival,
    'To what extent does lay practice remain combinatory despite institutional separation?',
    'Ethnographic survey of household practice, pilgrimage, and festival organization across regions, checked against shrine and temple records.',
    'If high, the separation''s theater ratio rises and institutional extraction is maintained by identity rather than function; if low, the separation has reorganized practice as well as property.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(postwar_combinatory_practice_survival, empirical, 'Whether separation holds in practice or only in institutions.').

omega_variable(
    kami_buddha_identity_scope,
    'Does the claimed ontological unity apply to every kami or only to specific identified pairs (for example Amaterasu with Vairocana)?',
    'Systematic comparison of honji suijaku mappings across shrine lineages and periods to test whether identity is universal or selective.',
    'If selective, the fusion reading''s universal claim weakens toward case-by-case identification; if universal, the reading''s ontological claim covers the whole combinatory system.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kami_buddha_identity_scope, conceptual, 'Scope of the claimed ontological identity.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(shinbutsu_ontological_substrate__syncretic_fusion_reading, 1600, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(shin_tr_t1600, shinbutsu_ontological_substrate__syncretic_fusion_reading, theater_ratio, 1600, 0.22).
narrative_ontology:measurement(shin_tr_t1700, shinbutsu_ontological_substrate__syncretic_fusion_reading, theater_ratio, 1700, 0.28).
narrative_ontology:measurement(shin_tr_t1800, shinbutsu_ontological_substrate__syncretic_fusion_reading, theater_ratio, 1800, 0.34).
narrative_ontology:measurement(shin_tr_t1868, shinbutsu_ontological_substrate__syncretic_fusion_reading, theater_ratio, 1868, 0.4).
narrative_ontology:measurement(shin_tr_t1900, shinbutsu_ontological_substrate__syncretic_fusion_reading, theater_ratio, 1900, 0.52).
narrative_ontology:measurement(shin_tr_t1945, shinbutsu_ontological_substrate__syncretic_fusion_reading, theater_ratio, 1945, 0.46).
narrative_ontology:measurement(shin_tr_t2020, shinbutsu_ontological_substrate__syncretic_fusion_reading, theater_ratio, 2020, 0.42).

% Extraction over time
narrative_ontology:measurement(shin_be_t1600, shinbutsu_ontological_substrate__syncretic_fusion_reading, base_extractiveness, 1600, 0.45).
narrative_ontology:measurement(shin_be_t1700, shinbutsu_ontological_substrate__syncretic_fusion_reading, base_extractiveness, 1700, 0.5).
narrative_ontology:measurement(shin_be_t1800, shinbutsu_ontological_substrate__syncretic_fusion_reading, base_extractiveness, 1800, 0.54).
narrative_ontology:measurement(shin_be_t1868, shinbutsu_ontological_substrate__syncretic_fusion_reading, base_extractiveness, 1868, 0.66).
narrative_ontology:measurement(shin_be_t1900, shinbutsu_ontological_substrate__syncretic_fusion_reading, base_extractiveness, 1900, 0.72).
narrative_ontology:measurement(shin_be_t1945, shinbutsu_ontological_substrate__syncretic_fusion_reading, base_extractiveness, 1945, 0.66).
narrative_ontology:measurement(shin_be_t2020, shinbutsu_ontological_substrate__syncretic_fusion_reading, base_extractiveness, 2020, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(shin_su_t1600, shinbutsu_ontological_substrate__syncretic_fusion_reading, suppression_requirement, 1600, 0.4).
narrative_ontology:measurement(shin_su_t1700, shinbutsu_ontological_substrate__syncretic_fusion_reading, suppression_requirement, 1700, 0.46).
narrative_ontology:measurement(shin_su_t1800, shinbutsu_ontological_substrate__syncretic_fusion_reading, suppression_requirement, 1800, 0.52).
narrative_ontology:measurement(shin_su_t1868, shinbutsu_ontological_substrate__syncretic_fusion_reading, suppression_requirement, 1868, 0.88).
narrative_ontology:measurement(shin_su_t1900, shinbutsu_ontological_substrate__syncretic_fusion_reading, suppression_requirement, 1900, 0.82).
narrative_ontology:measurement(shin_su_t1945, shinbutsu_ontological_substrate__syncretic_fusion_reading, suppression_requirement, 1945, 0.55).
narrative_ontology:measurement(shin_su_t2020, shinbutsu_ontological_substrate__syncretic_fusion_reading, suppression_requirement, 2020, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(shinbutsu_ontological_substrate__syncretic_fusion_reading, identity_coordination).
narrative_ontology:affects_constraint(shinbutsu_ontological_substrate__syncretic_fusion_reading, shinbutsu_ontological_substrate__domain_partition_reading).
narrative_ontology:affects_constraint(shinbutsu_ontological_substrate__syncretic_fusion_reading, shinbutsu_ontological_substrate__incoherent_bundle_reading).

% DUAL FORMULATION NOTE:
% One kernel (shinbutsu_ontological_substrate), three readings: domain_partition_reading, incoherent_bundle_reading, syncretic_fusion_reading. Each reading reads the same documentary corpus (honji suijaku exegesis, shrine-temple records, Meiji separation archives) with a different structural commitment, and epsilon differs across readings because each assesses the arrangement's extraction profile differently. The fusion reading treats the separation as the extractive rupture and the identity as the substrate; the partition reading treats the separation as the articulation of a real distinction; the bundle reading treats both as institutional drift.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
