% ============================================================================
% CONSTRAINT STORY: shinbutsu_coexistence_commitment__domain_partition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_shinbutsu_coexistence_commitment__domain_partition_reading, []).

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
 *   constraint_id: shinbutsu_coexistence_commitment__domain_partition_reading
 *   human_readable: Kami-Buddha Domain Partition: Functional Coexistence without Ontological Unification
 *   domain: religious/philosophical/historical
 *
 * SUMMARY:
 *   A pre-modern Japanese ritual order in which the kami and the buddhas are
 *   maintained as two parallel systems with distinct jurisdictions: kami for
 *   life, purity, fertility, harvest, and this-worldly petition; buddhas for
 *   death, mourning, ancestors, karma, and salvation. The arrangement is not
 *   a theological synthesis but a working partition with boundary
 *   maintenance: households move between the two systems as the occasion
 *   changes, specialists administer each domain, and the state licenses both.
 *   The reading's claim is that coexistence is achieved functionally rather
 *   than ontologically: the two systems need not share a metaphysics in order
 *   to share a society. The interval traces the mature Tokugawa phase of the
 *   arrangement (0 approximately 1600) through the Meiji disestablishment
 *   (268 approximately 1868), when the official partition was terminated
 *   while much of the popular division of labor persisted.
 *
 * KEY AGENTS:
 *   - tokugawa_bakufu: institutional agenda setter (institutional/arbitrage) - licenses both domains and enforces household registration
 *   - buddhist_temple_clergy: primary beneficiary and secondary agenda setter (institutional/mobile) - administers funerals, memorials, and parish certification
 *   - shrine_priesthood: beneficiary (organized/constrained) - administers purification, harvest, and this-worldly kami rites
 *   - parish_households: primary payer and secondary beneficiary (moderate/constrained) - funds both domains and receives life-cycle coverage
 *   - village_ritual_confraternities: organized beneficiary and practical agenda setter (organized/mobile) - assigns specific occasions to kami or buddha
 *   - kokugaku_nativist_scholars: excluded voice (organized/constrained) - contests the Buddhist framing of kami
 *   - hidden_christian_communities: trapped payer (powerless/trapped) - bears certification, surveillance, and forced ritual participation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(shinbutsu_coexistence_commitment__domain_partition_reading, 0.45).
domain_priors:suppression_score(shinbutsu_coexistence_commitment__domain_partition_reading, 0.4).
domain_priors:theater_ratio(shinbutsu_coexistence_commitment__domain_partition_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__domain_partition_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__domain_partition_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__domain_partition_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__domain_partition_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(shinbutsu_coexistence_commitment__domain_partition_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(shinbutsu_coexistence_commitment__domain_partition_reading, tangled_rope).
narrative_ontology:human_readable(shinbutsu_coexistence_commitment__domain_partition_reading, "Kami-Buddha Domain Partition: Functional Coexistence without Ontological Unification").
narrative_ontology:topic_domain(shinbutsu_coexistence_commitment__domain_partition_reading, "religious/philosophical/historical").

domain_priors:requires_active_enforcement(shinbutsu_coexistence_commitment__domain_partition_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(shinbutsu_coexistence_commitment__domain_partition_reading, '2b8d8e4d-795b-413d-bfb8-aea5ea482e7b').
narrative_ontology:cs_kernel_codification('2b8d8e4d-795b-413d-bfb8-aea5ea482e7b', distributed).
narrative_ontology:cs_authority_grounding('2b8d8e4d-795b-413d-bfb8-aea5ea482e7b', practice).
narrative_ontology:cs_interpretation_layer_present('2b8d8e4d-795b-413d-bfb8-aea5ea482e7b').
narrative_ontology:cs_reading_relation('2b8d8e4d-795b-413d-bfb8-aea5ea482e7b', shinbutsu_coexistence_commitment__syncretic_fusion_reading, coexists_with).
narrative_ontology:cs_reading_relation('2b8d8e4d-795b-413d-bfb8-aea5ea482e7b', shinbutsu_coexistence_commitment__incoherent_bundle_reading, influences).
narrative_ontology:cs_axiom('2b8d8e4d-795b-413d-bfb8-aea5ea482e7b', foundational, functional_domain_separation_without_ontological_unification).
narrative_ontology:cs_axiom_status(functional_domain_separation_without_ontological_unification, holdable).
narrative_ontology:cs_axiom_grounding('2b8d8e4d-795b-413d-bfb8-aea5ea482e7b', functional_domain_separation_without_ontological_unification, conventional).
narrative_ontology:cs_axiom('2b8d8e4d-795b-413d-bfb8-aea5ea482e7b', foundational, popular_practice_authorizes_domain_assignment).
narrative_ontology:cs_axiom_status(popular_practice_authorizes_domain_assignment, holdable).
narrative_ontology:cs_axiom_grounding('2b8d8e4d-795b-413d-bfb8-aea5ea482e7b', popular_practice_authorizes_domain_assignment, conventional).
narrative_ontology:cs_reference_frame('2b8d8e4d-795b-413d-bfb8-aea5ea482e7b', functional_domain_partition).
narrative_ontology:cs_drift_state('2b8d8e4d-795b-413d-bfb8-aea5ea482e7b', contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('2b8d8e4d-795b-413d-bfb8-aea5ea482e7b', '').
narrative_ontology:cs_kernel_id(shinbutsu_coexistence_commitment__domain_partition_reading, shinbutsu_coexistence_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(shinbutsu_coexistence_commitment__domain_partition_reading, buddhist_temple_clergy).
narrative_ontology:constraint_beneficiary(shinbutsu_coexistence_commitment__domain_partition_reading, shrine_priesthood).
narrative_ontology:constraint_beneficiary(shinbutsu_coexistence_commitment__domain_partition_reading, village_ritual_confraternities).
narrative_ontology:constraint_victim(shinbutsu_coexistence_commitment__domain_partition_reading, parish_households).
narrative_ontology:constraint_victim(shinbutsu_coexistence_commitment__domain_partition_reading, hidden_christian_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(shinbutsu_coexistence_commitment__domain_partition_reading, parish_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Licenses shrine and temple institutions, requires every household to register at a Buddhist temple, and uses the dual ritual apparatus for census, anti-Christianity certification, and social order. It performs no rites itself; it sets the boundary conditions under which both domains operate and can reallocate privileges when it chooses.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__domain_partition_reading, tokugawa_bakufu, agenda_setter,
    institutional, generational, arbitrage, national).

% Administers funerals, memorial services, and postmortem rites through the parish temple system; collects dues, funeral fees, and donations; and certifies households' orthodoxy. Its institutional position depends on the death domain being reserved to it. Individual clerics can move among temples, but the institution's stake is in maintaining the boundary itself.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__domain_partition_reading, buddhist_temple_clergy, beneficiary,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(shinbutsu_coexistence_commitment__domain_partition_reading, buddhist_temple_clergy, agenda_setter).

% Performs purification, harvest, enshrinement, and this-worldly petitionary rites at shrines. It holds the life, purity, and harvest domain, usually with lower institutional rank and revenue than the major temple networks, and depends on bakufu licensing and lay patronage. Its ritual authority is tied to shrine lineage and state recognition, which constrains exit.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__domain_partition_reading, shrine_priesthood, beneficiary,
    organized, biographical, constrained, regional).

% Registered at a temple and attached to a shrine; they pay dues and fees for funerals, memorial anniversaries, purification, and harvest rites, and receive ritual coverage of the life cycle in return. They cannot choose which domain handles death without exiting the registration system, which is a legal and social impossibility for most.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__domain_partition_reading, parish_households, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(shinbutsu_coexistence_commitment__domain_partition_reading, parish_households, beneficiary).

% Lay associations organize pilgrimage, communal festivals, and reciprocal ritual labor across both domains. Their practice is the de facto authority that assigns specific needs to kami or buddha: a harvest crisis goes to the shrine, a death to the temple. They are not bound by a single doctrinal account and shift between the two vocabularies as the occasion requires.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__domain_partition_reading, village_ritual_confraternities, beneficiary,
    organized, biographical, mobile, local).
narrative_ontology:stakeholder_secondary_role(shinbutsu_coexistence_commitment__domain_partition_reading, village_ritual_confraternities, agenda_setter).

% Philologists and ritualists who argue that Buddhist categories have colonized the meaning of kami and that the domain partition concedes legitimacy to a foreign soteriology. They have scholarly networks but no authority to reallocate ritual functions under the bakufu's licensing regime; their program gains institutional power only at the interval's end.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__domain_partition_reading, kokugaku_nativist_scholars, excluded,
    organized, generational, constrained, national).

% Households whose inherited Christian practice is criminalized. They are registered at Buddhist temples, required to participate in Buddhist funerals and kami rites, and surveilled through the same certification system that assigns domains to everyone else. Their own account of death and salvation is the thing the boundary maintenance exists to exclude.
narrative_ontology:constraint_stakeholder(shinbutsu_coexistence_commitment__domain_partition_reading, hidden_christian_communities, payer,
    powerless, biographical, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(shinbutsu_coexistence_commitment__domain_partition_reading, buddhist_temple_clergy).
narrative_ontology:fixing_cost_class(shinbutsu_coexistence_commitment__domain_partition_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides complete ritual coverage for a society that needs both this-worldly regulation (purity, harvest, fertility, political legitimacy) and postmortem soteriology (funerals, memorials, karma, ancestors) when the two ritual vocabularies rest on incompatible cosmologies. It also coordinates a division of labor among ritual specialists and a shared calendar of communal observance.
% TRANSFER_FUNCTION: Moves labor, money, and ritual attention from lay households and villages to shrine and temple institutions (dues, funeral fees, donations, pilgrimage), and moves legitimacy from local practice to the institutions that certify it; in return it distributes ritual services, calendrical order, and a socially recognized assignment of each life event to a domain.
% ABSENT_VOICES: Nativist critics who say the kami have been absorbed into Buddhist semantics, and hidden Christians and other unregistered people whose own soteriology is criminalized rather than negotiated. Both are absent from the licensing conversation while remaining present in the practice it governs.
% DISAPPEARANCE_RATIONALE: If the domain partition vanished overnight, households would lose the recognized assignment of death to one institution and life or purity to another; temples and shrines would lose their respective monopolies, and the ritual labor of funerals, memorials, harvest rites, and purification would be reorganized among competing institutions or absorbed into secular administration. The Meiji separation of shrines and temples shows the shape of this: the official partition ended while the popular division of labor persisted, so arrangements rearranged rather than the world staying unchanged.
% FOUNDING_PROBLEM: How can one polity maintain both a this-worldly ritual apparatus for purity, harvest, and political legitimacy and a postmortem soteriological apparatus for death, ancestors, and salvation when the two systems offer incompatible accounts of the cosmos and of the human person? The founding problem is not to reconcile the doctrines but to keep both systems operating without a shared ontology.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting institutions by the post-1868 persistence of the division of labor: Meiji reformers legally separated shrines from temples and tried to make Shinto the national ritual, yet most households continued to use Buddhist temples for funerals and shrines for life-cycle blessings. Ethnographic and historical scholarship, and the practice of ordinary households, corroborate that the problem the partition addressed remains live. The temple and shrine institutions also attest it, but their attestation is not the corroboration.
narrative_ontology:disappearance_verdict(shinbutsu_coexistence_commitment__domain_partition_reading, world_rearranges).
narrative_ontology:founding_problem_status(shinbutsu_coexistence_commitment__domain_partition_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(shinbutsu_coexistence_commitment__domain_partition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(shinbutsu_coexistence_commitment__domain_partition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(shinbutsu_coexistence_commitment__domain_partition_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(shinbutsu_coexistence_commitment__domain_partition_reading_tests).
:- end_tests(shinbutsu_coexistence_commitment__domain_partition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.45: the arrangement delivers real ritual services (funerals, memorials, harvest and purification rites, calendrical coordination) while also supporting monopoly pricing and mandatory dues. Suppression is 0.40: registration and anti-Christian certification are coercive, but doctrinal pluralism within the kami-buddha frame is largely tolerated, and popular practice retains substantial discretion. Theater ratio is 0.35: most ritual labor is functional, but a rising share of temple and shrine activity is boundary maintenance and formal observance. Accessibility collapse is 0.52 because Christian, exclusivist-Shinto, and no-ritual alternatives exist but carry high social and legal cost; resistance is 0.30 because nativist and Christian opposition is real but not mass. The claimed type is tangled rope: genuine coordination and asymmetric extraction are both present. The measurement grid is shared across all three tracked metrics (time points 0, 54, 108, 162, 216, 268, with 0 approximately 1600 and 268 approximately 1868); extractiveness and theater rise as the parish system hardens, suppression rises with anti-Christian enforcement and then plateaus.
 *
 * PERSPECTIVAL GAP:
 *   From the bakufu's seat the arrangement is administrative order: two licensed ritual systems that together cover the population and certify orthodoxy. From the temple clergy's seat it is a soteriological monopoly whose boundary must be defended. From the shrine priesthood's seat it is a recognized but subordinate jurisdiction. From a parish household's seat it is obligatory coverage: one goes to the shrine for purification and harvest, to the temple for funerals and ancestors, and pays both. From a hidden Christian's seat it is coercive assignment: the domains are not a division of labor but a system of surveillance. The engine computes these divergent seat classifications from the declared power, exit, and beneficiary/victim structure; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The temple clergy, shrine priesthood, and confraternities are declared beneficiaries: the arrangement reserves ritual domains to them or secures their ritual world, so their d sits toward the beneficiary end (low d). Parish households and hidden Christians are declared victims: they bear dues, mandatory rites, and surveillance, so their d sits toward the target end (high d), with hidden Christians nearer full target because they are trapped and hold an unregistered conscience. The bakufu is an agenda setter with arbitrage exit: it licenses and can reallocate domains, so its d is near the beneficiary end even though it collects no ritual fees. Kokugaku scholars are excluded critics, not extraction targets; their d is driven by constrained exit rather than by payments. No override is authored: the beneficiary/victim declarations and exit options already encode the differences the story can defend.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (covering both this-worldly and postmortem needs without a shared ontology) remains live, so the arrangement is not classified as mandatrophic on the R5 test: founding_problem_status is live and disappearance_verdict is world_rearranges, which is not the dead-plus-rearranges capture pattern. The theater ratio nonetheless rises across the interval as boundary maintenance becomes more formal, and the Meiji disestablishment shows how much of the official partition depended on state licensing. Calling this tangled rope avoids two errors: calling it pure rope would ignore the temple monopoly and registration coercion, while calling it pure snare would ignore the real ritual services and the popular authority that keeps both systems in use.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_domain_partition,
    'Does the shinbutsu coexistence commitment resolve into functional domain separation rather than ontological unification?',
    'Compare the reading''s structural consequences with sibling readings: examine whether practitioners'' assignment of life-cycle events to domains requires any shared ontology, or whether separate soteriologies can operate under boundary maintenance.',
    'If a shared ontology is required, the fusion reading''s beneficiary/victim structure and extractiveness would apply; if not, the partition reading''s lower doctrinal constraint stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_domain_partition, conceptual, 'Committer-frame uncertainty: which reading of the coexistence kernel this story instantiates.').

omega_variable(
    popular_practice_vs_elite_cosmology,
    'Is the domain partition the operative structure of popular practice, or an etic description imposed by scholars while practitioners actually hold a fused cosmology?',
    'Ethnographic study of household ritual choices, sermon content, and local festival scripts; compare what priests teach with what laypeople do at specific occasions.',
    'If popular practice is actually fusion, the partition reading''s practice-based authority collapses and the fusion reading''s ontology gains support; if households consistently distinguish domains, partition is vindicated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(popular_practice_vs_elite_cosmology, empirical, 'Whether the partition is lived practice or scholarly abstraction.').

omega_variable(
    extraction_vs_service,
    'How much of temple and shrine revenue is payment for real ritual services versus monopoly rent from the registration system?',
    'Compare fees across regions with different levels of state enforcement, or compare temple income before and after the Meiji disestablishment when households could legally choose burial arrangements.',
    'High monopoly rent would push the arrangement toward snare; near-cost service fees would support rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_vs_service, empirical, 'Whether the extraction is monopoly rent or service cost.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression experienced by parish households structural (legal registration) or internalized (Buddhist funeral norms experienced as ancestral duty)?',
    'Track behavior after the legal requirement is lifted: if households still choose temple funerals, the suppression is partly internalized or the service is genuinely preferred.',
    'If internalized, the effective suppression is higher than the base scalar indicates and persists after exit; if structural only, Meiji disestablishment should have dismantled the practice, which it did not.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression in the parish system.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(shinbutsu_coexistence_commitment__domain_partition_reading, 0, 268).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(shin_tr_t0, shinbutsu_coexistence_commitment__domain_partition_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(shin_tr_t54, shinbutsu_coexistence_commitment__domain_partition_reading, theater_ratio, 54, 0.23).
narrative_ontology:measurement(shin_tr_t108, shinbutsu_coexistence_commitment__domain_partition_reading, theater_ratio, 108, 0.26).
narrative_ontology:measurement(shin_tr_t162, shinbutsu_coexistence_commitment__domain_partition_reading, theater_ratio, 162, 0.29).
narrative_ontology:measurement(shin_tr_t216, shinbutsu_coexistence_commitment__domain_partition_reading, theater_ratio, 216, 0.32).
narrative_ontology:measurement(shin_tr_t268, shinbutsu_coexistence_commitment__domain_partition_reading, theater_ratio, 268, 0.35).

% Extraction over time
narrative_ontology:measurement(shin_be_t0, shinbutsu_coexistence_commitment__domain_partition_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(shin_be_t54, shinbutsu_coexistence_commitment__domain_partition_reading, base_extractiveness, 54, 0.38).
narrative_ontology:measurement(shin_be_t108, shinbutsu_coexistence_commitment__domain_partition_reading, base_extractiveness, 108, 0.42).
narrative_ontology:measurement(shin_be_t162, shinbutsu_coexistence_commitment__domain_partition_reading, base_extractiveness, 162, 0.45).
narrative_ontology:measurement(shin_be_t216, shinbutsu_coexistence_commitment__domain_partition_reading, base_extractiveness, 216, 0.47).
narrative_ontology:measurement(shin_be_t268, shinbutsu_coexistence_commitment__domain_partition_reading, base_extractiveness, 268, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(shin_su_t0, shinbutsu_coexistence_commitment__domain_partition_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(shin_su_t54, shinbutsu_coexistence_commitment__domain_partition_reading, suppression_requirement, 54, 0.31).
narrative_ontology:measurement(shin_su_t108, shinbutsu_coexistence_commitment__domain_partition_reading, suppression_requirement, 108, 0.36).
narrative_ontology:measurement(shin_su_t162, shinbutsu_coexistence_commitment__domain_partition_reading, suppression_requirement, 162, 0.4).
narrative_ontology:measurement(shin_su_t216, shinbutsu_coexistence_commitment__domain_partition_reading, suppression_requirement, 216, 0.42).
narrative_ontology:measurement(shin_su_t268, shinbutsu_coexistence_commitment__domain_partition_reading, suppression_requirement, 268, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(shinbutsu_coexistence_commitment__domain_partition_reading, identity_coordination).
narrative_ontology:affects_constraint(shinbutsu_coexistence_commitment__domain_partition_reading, shinbutsu_coexistence_commitment__syncretic_fusion_reading).
narrative_ontology:affects_constraint(shinbutsu_coexistence_commitment__domain_partition_reading, shinbutsu_coexistence_commitment__incoherent_bundle_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the shinbutsu_coexistence_commitment kernel; this story instantiates the domain_partition reading and the edges point to the sibling readings of the same kernel.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
