% ============================================================================
% CONSTRAINT STORY: kami_buddha_ontology__domain_partition
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-20
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kami_buddha_ontology__domain_partition, []).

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
 *   constraint_id: kami_buddha_ontology__domain_partition
 *   human_readable: Domain Partition of Kami and Buddhas (Shinto Life / Buddhist Death)
 *   domain: religious/philosophical/cultural
 *
 * SUMMARY:
 *   In Japan the cult of the kami and the cult of the buddhas were
 *   administered for centuries by distinct institutions with distinct purity
 *   codes: shrine authority governs birth, coming-of-age, marriage, harvest,
 *   and purification, while Buddhist clergy handle funerals, memorial
 *   anniversaries, and ancestor veneration. This story treats that partition
 *   as an arrangement in its own right: two parallel ontologies, each
 *   complete within its domain, coordinating practically (a household needs a
 *   way to mark the life it lives and a way to dispose of and memorialize its
 *   dead) without theoretical unification and without ontological rank
 *   between the two. The coordination is genuine: someone must handle the
 *   corpse, and the institution that handles it needs a doctrine for
 *   impurity, while the institution that maintains purity cannot touch it.
 *   The extraction is also genuine: for most of the interval households were
 *   legally attached to a temple and paid for the ritual handling of death,
 *   the shrine side collected for the rites of life, the funeral and grave
 *   trades priced the transition, and the state used both institutions for
 *   registration and legitimation. The arrangement is claimed as a tangled
 *   rope: real coordinated specialization fused to an institutional economy
 *   that prices a non-negotiable transition, with the no-hierarchy claim
 *   being about the deities' ontological rank rather than about the
 *   institutional economy built around them.
 *
 * KEY AGENTS:
 *   - - danka_households: Primary target (moderate/constrained) - pay parish dues, funeral, memorial, and grave costs to the death domain and offerings to the life domain
 *   - - parish_temple_institutions: Agenda setter and beneficiary (institutional/mobile) - hold the death monopoly, set fees, control grave access
 *   - - shrine_priesthood: Agenda setter and beneficiary (organized/constrained) - administer the life domain, historically subordinate to temple networks, later bound by state ritual protocol
 *   - - funeral_rites_industry: Beneficiary (organized/mobile) - prices and stages the death transition, format-agnostic
 *   - - death_adjacent_communities: Primary target (powerless/trapped) - absorbed the pollution stigma the purity ontology required someone to bear
 *   - - state_ritual_apparatus: Agenda setter (institutional/constrained) - used temple registration for census and shrine ritual for imperial legitimation, constitutionally constrained after 1945
 *   - - women_ritual_maintainers: Target (moderate/constrained) - carry unpaid altar and grave labor, historically excluded from ritual sites
 *   - - funeral_reform_movements: Excluded voice (moderate/constrained) - secular-funeral, ash-scattering, and reform-clergy critics outside fee setting
 *   - - religious_studies_scholars: Analytical observer (analytical/analytical) - investigate whether the partition is premodern practice or modern construction
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kami_buddha_ontology__domain_partition, 0.58).
domain_priors:suppression_score(kami_buddha_ontology__domain_partition, 0.4).
domain_priors:theater_ratio(kami_buddha_ontology__domain_partition, 0.62).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kami_buddha_ontology__domain_partition, extractiveness, 0.58).
narrative_ontology:constraint_metric(kami_buddha_ontology__domain_partition, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(kami_buddha_ontology__domain_partition, theater_ratio, 0.62).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kami_buddha_ontology__domain_partition, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(kami_buddha_ontology__domain_partition, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kami_buddha_ontology__domain_partition, tangled_rope).
narrative_ontology:human_readable(kami_buddha_ontology__domain_partition, "Domain Partition of Kami and Buddhas (Shinto Life / Buddhist Death)").
narrative_ontology:topic_domain(kami_buddha_ontology__domain_partition, "religious/philosophical/cultural").

domain_priors:requires_active_enforcement(kami_buddha_ontology__domain_partition).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kami_buddha_ontology__domain_partition, 'd9acbd08-0dd8-4bcd-8c43-6b8974baa9e7').
narrative_ontology:cs_kernel_codification('d9acbd08-0dd8-4bcd-8c43-6b8974baa9e7', distributed).
narrative_ontology:cs_authority_grounding('d9acbd08-0dd8-4bcd-8c43-6b8974baa9e7', practice).
narrative_ontology:cs_interpretation_layer_present('d9acbd08-0dd8-4bcd-8c43-6b8974baa9e7').
narrative_ontology:cs_reading_relation('d9acbd08-0dd8-4bcd-8c43-6b8974baa9e7', kami_buddha_ontology__honji_suijaku_monism, forecloses).
narrative_ontology:cs_reading_relation('d9acbd08-0dd8-4bcd-8c43-6b8974baa9e7', kami_buddha_ontology__incoherent_bundle, coexists_with).
narrative_ontology:cs_axiom('d9acbd08-0dd8-4bcd-8c43-6b8974baa9e7', foundational, parallel_ontologies_no_manifestation_hierarchy).
narrative_ontology:cs_axiom_status(parallel_ontologies_no_manifestation_hierarchy, holdable).
narrative_ontology:cs_axiom_grounding('d9acbd08-0dd8-4bcd-8c43-6b8974baa9e7', parallel_ontologies_no_manifestation_hierarchy, theological).
narrative_ontology:cs_axiom('d9acbd08-0dd8-4bcd-8c43-6b8974baa9e7', foundational, functional_complementarity_without_theoretical_unity).
narrative_ontology:cs_axiom_status(functional_complementarity_without_theoretical_unity, holdable).
narrative_ontology:cs_axiom_grounding('d9acbd08-0dd8-4bcd-8c43-6b8974baa9e7', functional_complementarity_without_theoretical_unity, conventional).
narrative_ontology:cs_axiom('d9acbd08-0dd8-4bcd-8c43-6b8974baa9e7', secondary, domain_competence_tracked_by_purity_boundary).
narrative_ontology:cs_axiom_status(domain_competence_tracked_by_purity_boundary, holdable).
narrative_ontology:cs_axiom_grounding('d9acbd08-0dd8-4bcd-8c43-6b8974baa9e7', domain_competence_tracked_by_purity_boundary, conventional).
narrative_ontology:cs_reference_frame('d9acbd08-0dd8-4bcd-8c43-6b8974baa9e7', functional_domain_partition_without_hierarchy).
narrative_ontology:cs_drift_state('d9acbd08-0dd8-4bcd-8c43-6b8974baa9e7', contemporary_post_secularization, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('d9acbd08-0dd8-4bcd-8c43-6b8974baa9e7', '').
narrative_ontology:cs_kernel_id(kami_buddha_ontology__domain_partition, kami_buddha_ontology).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kami_buddha_ontology__domain_partition, parish_temple_institutions).
narrative_ontology:constraint_beneficiary(kami_buddha_ontology__domain_partition, shrine_priesthood).
narrative_ontology:constraint_beneficiary(kami_buddha_ontology__domain_partition, funeral_rites_industry).
narrative_ontology:constraint_beneficiary(kami_buddha_ontology__domain_partition, state_ritual_apparatus).
narrative_ontology:constraint_victim(kami_buddha_ontology__domain_partition, danka_households).
narrative_ontology:constraint_victim(kami_buddha_ontology__domain_partition, death_adjacent_communities).
narrative_ontology:constraint_victim(kami_buddha_ontology__domain_partition, women_ritual_maintainers).
narrative_ontology:constraint_vindicates(kami_buddha_ontology__domain_partition, functional_complementarity_of_kami_and_buddha_cults).
narrative_ontology:constraint_vindicates(kami_buddha_ontology__domain_partition, purity_codes_require_mortuary_specialists).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Registered at a parish temple, often for generations through the family grave. They pay annual dues, funeral and memorial fees, and grave upkeep, and they call on shrine priests for birth, coming-of-age, and purification rites. Leaving means transferring a grave (a real service with real costs), accepting social friction, or abandoning the ancestors' memorial site; most households keep paying both institutions rather than choose between them.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__domain_partition, danka_households, payer,
    moderate, biographical, constrained, national).

% Hold the death domain. They administer funerals, memorial anniversaries, and the parishioner rolls inherited from the temple-registration system, set dues and fee schedules, and control access to family graves. Their revenue comes from the same households they serve, and sectarian head temples, parish temples, and grave-park operators compete for the same memorial market.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__domain_partition, parish_temple_institutions, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(kami_buddha_ontology__domain_partition, parish_temple_institutions, beneficiary).

% Administer the life domain: birth blessings, coming-of-age, weddings, harvest and purification festivals. Historically administered by Buddhist temple networks, they were elevated by the Meiji separation and then bound by state ritual protocol; today their revenue depends on the same households that pay the temples, and the lifecycle rites they offer are largely optional and portable to secular alternatives.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__domain_partition, shrine_priesthood, agenda_setter,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(kami_buddha_ontology__domain_partition, shrine_priesthood, beneficiary).

% Funeral homes, coffin and grave-stone vendors, and priest-dispatch services price and stage the death domain alongside the temples. They take a large share of funeral spending, adapt easily to secular or religious formats, and have no stake in the ontology being true, only in the transition being expensive.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__domain_partition, funeral_rites_industry, beneficiary,
    organized, biographical, mobile, national).

% Historically the people who handled corpses, leather, and burials, stigmatized as polluted by the same purity code that assigns death to Buddhism. The partition's cleanliness depends on someone else absorbing the impurity; these communities bore it with no exit, and descendants still meet marriage and employment discrimination in some regions.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__domain_partition, death_adjacent_communities, payer,
    powerless, generational, trapped, regional).

% Used the partition for administration and legitimation. The Tokugawa state made temple registration the census and anti-Christian machinery; the Meiji state separated the domains by decree and made shrine ritual an imperial institution. Since 1945 constitutional separation has constrained it, though imperial household ritual continues in a private register.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__domain_partition, state_ritual_apparatus, agenda_setter,
    institutional, generational, constrained, national).

% Disproportionately carry the daily labor of the Buddhist altar, grave tending, and memorial-anniversary coordination while predominantly male, inherited priesthoods perform the public rites; historically excluded from many sacred sites by ritual sex prohibitions. Their labor is unpaid and hard to transfer within the household economy.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__domain_partition, women_ritual_maintainers, payer,
    moderate, biographical, constrained, national).

% Secular-funeral advocates, ash-scattering and tree-burial promoters, critics of funeral Buddhism, and reform clergy argue that the death monopoly prices grief. They sit structurally outside the fee-setting conversation even as households adopt their alternatives; their objection surfaces in consumer law, media, and scholarship rather than in temple policy.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__domain_partition, funeral_reform_movements, excluded,
    moderate, biographical, constrained, national).

% Analyze the partition as a historical formation: whether 'Shinto' as a separate religion is a modern construction, whether fusion or separation better describes premodern practice, and whether the purity code or the registration economy explains institutional behavior. They neither collect from nor pay to the arrangement, but their framing feeds the kernel contest.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__domain_partition, religious_studies_scholars, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kami_buddha_ontology__domain_partition, parish_temple_institutions).
narrative_ontology:fixing_cost_class(kami_buddha_ontology__domain_partition, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates ritual competence between two institutions so that a household can mark the life it lives (birth, coming-of-age, marriage, harvest, purification) under shrine authority and the transition it cannot survive (death, mourning, memorialization) under Buddhist authority, without either institution violating its own purity code by handling the other's domain; it also provides continuity of memorialization for the dead and a registered identity for households.
% TRANSFER_FUNCTION: Moves money (parish dues, funeral and memorial fees, grave and stone costs, shrine offerings), labor (priestly ritual, women's altar and grave maintenance, death work), status (ancestral merit, posthumous names, purity standing), and stigma (pollution assigned to death workers) from households and death-adjacent communities to temple and shrine institutions, the funeral trade, and the state.
% ABSENT_VOICES: The dead themselves, and the death-adjacent communities the purity code stigmatized while depending on them; non-affiliated and Christian households registered at temples against their will under the registration system; women excluded from many ritual sites while carrying the domestic memorial labor; reform advocates outside the fee-setting conversation. Their objections survive in courts, folklore archives, reform movements, and scholarship rather than in institutional records.
% DISAPPEARANCE_RATIONALE: If the partition vanished overnight, every family grave in Japan, the parish affiliation system, funeral licensing and pricing, the shrine lifecycle calendar, and the constitutional settlement over state ritual would reorganize within a generation. Individual households already practice both without doctrinal commitment, so their habits would barely change; the institutions that collect from those habits would change entirely.
% FOUNDING_PROBLEM: How to keep a purity code that forbids contact with death while still burying the dead and maintaining ancestor memory. The partition answers by assigning death to one institution and life to another; the Tokugawa state then layered registration and anti-Christian surveillance onto the temple side, and the Meiji state layered imperial ritual onto the shrine side.
% FOUNDING_PROBLEM_CORROBORATION: Independent historians of Japanese religion, outside both priesthoods, attest the state-administrative framing of temple registration and the modern construction of 'Shinto' as a separate religion; household behavior (dual practice, rising secular funerals, grave abandonment, temple closures) corroborates that the purity constraint no longer governs most households. No party inside the temple or shrine complex attests that the founding problem is dead, since the death domain remains their revenue.
narrative_ontology:disappearance_verdict(kami_buddha_ontology__domain_partition, world_rearranges).
narrative_ontology:founding_problem_status(kami_buddha_ontology__domain_partition, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kami_buddha_ontology__domain_partition, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kami_buddha_ontology__domain_partition, 'none', 1).
narrative_ontology:epsilon_provenance(kami_buddha_ontology__domain_partition, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kami_buddha_ontology__domain_partition_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(kami_buddha_ontology__domain_partition, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(kami_buddha_ontology__domain_partition_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58 at interval end) is high because the death domain is captive: every body must be handled, so temple dues, funeral fees, and grave costs are not optional in the way shrine lifecycle rites are. Suppression (0.40) has fallen from its Tokugawa-Meiji peak: legal compulsion (temple registration, shinbutsu bunri confiscation, wartime state Shinto) ended with the 1945 Shinto Directive and the constitutional separation, leaving property lock-in (family graves held by temples), social expectation, and the administrative structure of religious juridical persons. Theater ratio (0.62) is high because by the late interval most participation is customary performance without doctrinal engagement, and temple revenue depends increasingly on ceremony rather than on the cosmology it encodes. Accessibility collapse (0.55) is moderate: secular funerals, non-affiliation, grave transfer services, and ash-scattering are real alternatives, but the grave system keeps the default path sticky. Resistance (0.45) is real but dispersed: consumer movements, reform clergy, anti-funeral-Buddhism polemic, and scholarly critique. The coordination type is identity_coordination, which is exactly the kind of framing that can cover extraction, so the extractive metrics are authored independently of it. All three metrics are measured on one shared time grid (1868, 1889, 1912, 1945, 1970, 1990, 2020) so that no metric's end-state is silently imputed to earlier points.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently. From the temple seat the partition is a sacred duty plus a service relationship; from the household seat it is two recurring bills, one of which cannot be avoided; from the death-adjacent community seat it is a stigma that the purity system requires someone to absorb; from the shrine seat it is the surviving authentic tradition, structurally junior in extraction because lifecycle rites are optional; from the reform seat it is a rent chain dressed as custom; from the scholar's seat it is a modern formation in need of historical dismantling. These divergences follow from authored structure (role, power, exit), not from the reading's own claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary/victim declarations map to real structural positions. Parish temple institutions, shrine priesthood, the funeral trade, and the state ritual apparatus collect from the arrangement; the shrine and the state are constrained by their own institutional settings, so their position is beneficiary-but-bound rather than pure. Households, death-adjacent communities, and women memorial maintainers bear the costs. The death domain is where directionality is most extreme: a household facing a death cannot exit the transaction, and the death-adjacent communities had no exit from the pollution they were assigned, so their d sits near the full-target end. The funeral trade is a beneficiary with easy exit (low d) because it can switch formats, secular or religious, without losing revenue. The shrine seat is more target-like than a pure beneficiary because its rites are optional and its authority was historically subordinated: first to temple administration, then to state ritual protocol. No directionality overrides are needed: the declared beneficiary/victim data plus exit options already separate the seats, and the power atoms that repeat across seats (organized for both the shrine priesthood and the funeral trade) are distinguished by exit options rather than by override.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy is the live question here. The purity mandate that founded the partition is largely dead for households: few now regulate contact with the dead along Shinto lines, and the registration problem is gone. Yet the institutions persist and still collect. That combination usually reads as a piton, and the rising theater ratio supports the diagnosis in part. But a piton characteristically has no concentrated beneficiary, and here there are several: the temple economy, the funeral trade, and the shrine establishment all draw revenue from the partition's maintenance. So the arrangement is authored as a tangled rope rather than a piton or a snare. It is not a snare because the mortuary and memorial services are real and their coordination function is not mere cover. It is not a rope because the costs exceed any plausible coordination cost and exit is suppressed by grave property rather than by preference. If household exit accelerates and the beneficiaries shrink to a ceremonial remnant, the same structure would compute toward piton; the omega on atrophy-versus-entrenchment names that fork.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Which reading of the kami_buddha_ontology kernel is this constraint, and what would the sibling readings change structurally?',
    'Cross-kernel comparison: generate honji_suijaku_monism and incoherent_bundle from the same source material as separate constraints and compare their extractiveness, beneficiary/victim structure, and per-seat classifications against this one.',
    'If the monist reading is adopted, the temple and shrine institutions become one hierarchical ontology with a single beneficiary structure and the no-hierarchy claim collapses; if the incoherent-bundle reading is adopted, the coordination function drops and the arrangement moves toward snare on the extraction side.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Which reading of kami_buddha_ontology this is, and what siblings would change.').

omega_variable(
    premodern_partition_or_modern_construction,
    'Was the functional domain partition a real premodern institutional arrangement, or a post-1868 Shinto construction retrojected onto a fused shinbutsu-shugo practice?',
    'Institutional and archival history of pre-Meiji shrine-temple complexes (shaso administration, jinguji, betto) and household ritual records, comparing Tokugawa-period ledgers against Meiji normative texts.',
    'If the partition is modern, the constraint shifts toward piton (an ideological artifact maintained by modern institutions) and its founding problem is dead at origin; if premodern, the tangled-rope coordination reading holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(premodern_partition_or_modern_construction, empirical, 'Whether the partition is premodern practice or modern invention.').

omega_variable(
    purity_code_vs_registration_economy,
    'Is the arrangement organized by the purity/impurity ontology (kegare), or by the registration economy and state administration that used temples as their apparatus?',
    'Compare periods when the purity code was enforced with periods when the registration function was abolished but purity practice continued; examine household compliance with kegare rules independently of temple affiliation.',
    'If the purity code does not do the causal work, the coordination function is thinner than claimed, the extraction share rises, and the constraint moves toward snare; if it does, the partition genuinely solves a coordination problem.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(purity_code_vs_registration_economy, empirical, 'What organizes the partition: purity ontology or administrative economy.').

omega_variable(
    suppression_structural_or_internalized,
    'Is continued household dual affiliation held by structural lock-in (grave property, legal corporation, social pressure) or by internalized obligation (ancestral duty, identity)?',
    'Post-exit trajectories: households that transfer graves or choose secular funerals, tracked for whether guilt or ancestral obligation persists as a constraint after the structural tie is cut.',
    'If internalized, effective suppression is higher than the structural measure suggests and the household seat is more target-like than derived; if structural, deregulation and grave-market reform would dissolve the constraint quickly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_or_internalized, empirical, 'Structural vs internalized suppression at the household seat.').

omega_variable(
    atrophy_or_entrenchment,
    'Is the contemporary arrangement atrophied (ritual performance without function, kept by inertia) or entrenched (extracting more efficiently through marketized death services)?',
    'Temple revenue composition over time (dues vs funerals vs tourism vs grave sales) and household participation rates; test whether theater ratio rises while extractiveness stays flat or rises.',
    'If atrophied, the claimed tangled rope should compute toward piton; if entrenched, extraction is deepening and the snare side of the hybrid dominates. The receipt surface (a named gain seat with prohibitive fixing cost) is the diagnostic.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(atrophy_or_entrenchment, empirical, 'Whether the partition''s institutions are vestigial or intensifying.').

omega_variable(
    kernel_as_practice_or_doctrine,
    'Is the kernel best framed as a doctrinal ontology (what kami and buddhas ARE) or as an institutional practice (what priests and households DO)?',
    'Author both framings as separate cs_structure declarations and check whether classification changes: the doctrine framing yields distributed authority, the practice framing yields formalized legal separation.',
    'If the practice framing is adopted, kernel_codification shifts toward formalized and authority_grounding toward practice; if the doctrine framing, the reading stays distributed across sectarian doctrines with no single interpreter.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_as_practice_or_doctrine, conceptual, 'Whether the kernel is doctrine or practice for codification purposes.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kami_buddha_ontology__domain_partition, 1868, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(kami_tr_t1868, kami_buddha_ontology__domain_partition, theater_ratio, 1868, 0.28).
narrative_ontology:measurement(kami_tr_t1889, kami_buddha_ontology__domain_partition, theater_ratio, 1889, 0.33).
narrative_ontology:measurement(kami_tr_t1912, kami_buddha_ontology__domain_partition, theater_ratio, 1912, 0.4).
narrative_ontology:measurement(kami_tr_t1945, kami_buddha_ontology__domain_partition, theater_ratio, 1945, 0.48).
narrative_ontology:measurement(kami_tr_t1970, kami_buddha_ontology__domain_partition, theater_ratio, 1970, 0.44).
narrative_ontology:measurement(kami_tr_t1990, kami_buddha_ontology__domain_partition, theater_ratio, 1990, 0.53).
narrative_ontology:measurement(kami_tr_t2020, kami_buddha_ontology__domain_partition, theater_ratio, 2020, 0.62).

% Extraction over time
narrative_ontology:measurement(kami_be_t1868, kami_buddha_ontology__domain_partition, base_extractiveness, 1868, 0.66).
narrative_ontology:measurement(kami_be_t1889, kami_buddha_ontology__domain_partition, base_extractiveness, 1889, 0.62).
narrative_ontology:measurement(kami_be_t1912, kami_buddha_ontology__domain_partition, base_extractiveness, 1912, 0.6).
narrative_ontology:measurement(kami_be_t1945, kami_buddha_ontology__domain_partition, base_extractiveness, 1945, 0.64).
narrative_ontology:measurement(kami_be_t1970, kami_buddha_ontology__domain_partition, base_extractiveness, 1970, 0.48).
narrative_ontology:measurement(kami_be_t1990, kami_buddha_ontology__domain_partition, base_extractiveness, 1990, 0.54).
narrative_ontology:measurement(kami_be_t2020, kami_buddha_ontology__domain_partition, base_extractiveness, 2020, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(kami_su_t1868, kami_buddha_ontology__domain_partition, suppression_requirement, 1868, 0.82).
narrative_ontology:measurement(kami_su_t1889, kami_buddha_ontology__domain_partition, suppression_requirement, 1889, 0.62).
narrative_ontology:measurement(kami_su_t1912, kami_buddha_ontology__domain_partition, suppression_requirement, 1912, 0.58).
narrative_ontology:measurement(kami_su_t1945, kami_buddha_ontology__domain_partition, suppression_requirement, 1945, 0.74).
narrative_ontology:measurement(kami_su_t1970, kami_buddha_ontology__domain_partition, suppression_requirement, 1970, 0.45).
narrative_ontology:measurement(kami_su_t1990, kami_buddha_ontology__domain_partition, suppression_requirement, 1990, 0.4).
narrative_ontology:measurement(kami_su_t2020, kami_buddha_ontology__domain_partition, suppression_requirement, 2020, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kami_buddha_ontology__domain_partition, identity_coordination).
narrative_ontology:affects_constraint(kami_buddha_ontology__domain_partition, kami_buddha_ontology__honji_suijaku_monism).
narrative_ontology:affects_constraint(kami_buddha_ontology__domain_partition, kami_buddha_ontology__incoherent_bundle).

% DUAL FORMULATION NOTE:
% The kami_buddha_ontology kernel decomposes into structurally distinct readings: domain_partition (parallel ontologies, functional complementarity, no hierarchy), honji_suijaku_monism (hierarchical ontological identity), and incoherent_bundle (institutionally sustained contradiction). They share a referent but differ in structure, beneficiary sets, and classification, so each is authored as its own constraint and linked here rather than averaged into one epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
