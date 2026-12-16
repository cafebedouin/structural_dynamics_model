% ============================================================================
% CONSTRAINT STORY: simultaneous_veneration__ontological_fusion_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_simultaneous_veneration__ontological_fusion_reading, []).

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
    constraint_indexing:directionality_override/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: simultaneous_veneration__ontological_fusion_reading
 *   human_readable: Honji-Suijaku Ontological Fusion of Kami and Buddhas
 *   domain: religious/historical/japanese
 *
 * SUMMARY:
 *   From the Heian through the Tokugawa periods the cult of the kami and the
 *   Buddhist institutions that housed, staffed, and administered them were
 *   fused under honji-suijaku (original ground / trace manifestation): the
 *   buddhas and bodhisattvas are the honji, the kami their suijaku. This
 *   constraint is one reading of the simultaneous-veneration kernel: the
 *   ontological-fusion reading, which holds that kami and buddhas are
 *   ontologically identical beings seen through different cultural lenses and
 *   that honji-suijaku states a metaphysical truth. Structurally that
 *   identity claim is hierarchical: identity is asserted in one direction
 *   only (kami = trace of buddha), and the interpretive right to assert it
 *   belongs to the temple-shrine complexes. The measure is not whether the
 *   metaphysics is true but what the arrangement did: it united two ritual
 *   systems into one economy while concentrating land, ordination, and
 *   definitional authority in the Buddhist hierarchy, against hereditary
 *   shrine lineages whose gods were redefined without their consent.
 *
 * KEY AGENTS:
 *   - buddhist_institutional_hierarchy: primary beneficiary and agenda-setter (institutional/mobile) â authors honji-suijaku doctrine, administers jingÅ«ji, collects estates and offerings
 *   - kami_shrine_lineages: primary target (moderate/identity_locked) â bear the demotion of their deities and the loss of jurisdictional authority
 *   - local_kami_cult_communities: secondary target and incidental beneficiary (powerless/constrained) â receive ritual services, surrender offerings and cultic meaning
 *   - court_aristocracy: beneficiary (powerful/mobile) â receives imperial legitimation, grants estates
 *   - warrior_administrations: agenda-setter (institutional/mobile) â adjudicates estates, enforces the Edo jisha system
 *   - kami_deities: non-agent entry (powerless/trapped) â the deities whose cultic status is redefined; cannot testify
 *   - shinto_revival_lineages: excluded (moderate/constrained) â argue the priority runs the other way; kept outside jingÅ«ji administration
 *   - historians_of_religion: analytical observer (analytical/analytical) â see the full structure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(simultaneous_veneration__ontological_fusion_reading, 0.72).
domain_priors:suppression_score(simultaneous_veneration__ontological_fusion_reading, 0.5).
domain_priors:theater_ratio(simultaneous_veneration__ontological_fusion_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(simultaneous_veneration__ontological_fusion_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(simultaneous_veneration__ontological_fusion_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(simultaneous_veneration__ontological_fusion_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(simultaneous_veneration__ontological_fusion_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(simultaneous_veneration__ontological_fusion_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(simultaneous_veneration__ontological_fusion_reading, tangled_rope).
narrative_ontology:human_readable(simultaneous_veneration__ontological_fusion_reading, "Honji-Suijaku Ontological Fusion of Kami and Buddhas").
narrative_ontology:topic_domain(simultaneous_veneration__ontological_fusion_reading, "religious/historical/japanese").

domain_priors:requires_active_enforcement(simultaneous_veneration__ontological_fusion_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(simultaneous_veneration__ontological_fusion_reading, 'a6ada438-d50e-46b1-9a4f-16650b4cd2ec').
narrative_ontology:cs_kernel_codification('a6ada438-d50e-46b1-9a4f-16650b4cd2ec', fixed_text).
narrative_ontology:cs_authority_grounding('a6ada438-d50e-46b1-9a4f-16650b4cd2ec', lineage).
narrative_ontology:cs_interpretation_layer_present('a6ada438-d50e-46b1-9a4f-16650b4cd2ec').
narrative_ontology:cs_reading_relation('a6ada438-d50e-46b1-9a4f-16650b4cd2ec', simultaneous_veneration__domain_partition_reading, coexists_with).
narrative_ontology:cs_reading_relation('a6ada438-d50e-46b1-9a4f-16650b4cd2ec', simultaneous_veneration__pragmatic_incoherence_reading, influences).
narrative_ontology:cs_axiom('a6ada438-d50e-46b1-9a4f-16650b4cd2ec', foundational, honji_suijaku_single_ontological_ground).
narrative_ontology:cs_axiom_status(honji_suijaku_single_ontological_ground, holdable).
narrative_ontology:cs_axiom_grounding('a6ada438-d50e-46b1-9a4f-16650b4cd2ec', honji_suijaku_single_ontological_ground, theological).
narrative_ontology:cs_axiom('a6ada438-d50e-46b1-9a4f-16650b4cd2ec', secondary, suijaku_derivative_dependence_on_honji).
narrative_ontology:cs_axiom_status(suijaku_derivative_dependence_on_honji, holdable).
narrative_ontology:cs_axiom_grounding('a6ada438-d50e-46b1-9a4f-16650b4cd2ec', suijaku_derivative_dependence_on_honji, conventional).
narrative_ontology:cs_reference_frame('a6ada438-d50e-46b1-9a4f-16650b4cd2ec', honji_suijaku_identity_framework).
narrative_ontology:cs_drift_state('a6ada438-d50e-46b1-9a4f-16650b4cd2ec', post_meiji_separation, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('a6ada438-d50e-46b1-9a4f-16650b4cd2ec', '').
narrative_ontology:cs_kernel_id(simultaneous_veneration__ontological_fusion_reading, simultaneous_veneration).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(simultaneous_veneration__ontological_fusion_reading, buddhist_institutional_hierarchy).
narrative_ontology:constraint_beneficiary(simultaneous_veneration__ontological_fusion_reading, court_aristocracy).
narrative_ontology:constraint_beneficiary(simultaneous_veneration__ontological_fusion_reading, warrior_administrations).
narrative_ontology:constraint_victim(simultaneous_veneration__ontological_fusion_reading, kami_shrine_lineages).
narrative_ontology:constraint_victim(simultaneous_veneration__ontological_fusion_reading, local_kami_cult_communities).
narrative_ontology:constraint_victim(simultaneous_veneration__ontological_fusion_reading, kami_deities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(simultaneous_veneration__ontological_fusion_reading, local_kami_cult_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The temple complexes and clerical ranks (KÅfukuji, Enryakuji, TÅdaiji, the Ise Buddhist companion temples, and the jingÅ«ji administration) that author honji-suijaku doctrine, staff the fused shrines, control ordination, and receive shrine estates, offerings, and labor. Individual clerics move between institutions, but the hierarchy holds the interpretive monopoly: it decides which kami is the trace of which buddha.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__ontological_fusion_reading, buddhist_institutional_hierarchy, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(simultaneous_veneration__ontological_fusion_reading, buddhist_institutional_hierarchy, beneficiary).

% The imperial court and noble houses that patronize both cults, grant estates, commission mandalas and shrine origin narratives, and receive ritual legitimation (kami as protectors of the realm, regalia as Buddhist-Shinto objects). They collect prestige and ritual security without administering the fusion, and they cannot supply their own ritual expertise.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__ontological_fusion_reading, court_aristocracy, beneficiary,
    powerful, generational, mobile, national).

% The Kamakura, Muromachi, and Edo military governments that confirm and adjudicate shrine and temple estates, license personnel, and from the seventeenth century enforce the jingÅ«ji and parish system through the jisha bugyÅ. They draw revenue and legitimacy from the arrangement and bear the cost of adjudicating shrine-temple disputes.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__ontological_fusion_reading, warrior_administrations, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(simultaneous_veneration__ontological_fusion_reading, warrior_administrations, beneficiary).

% Hereditary shrine priest houses whose ritual duties continue while their deity is defined as a manifestation of a buddha, whose advancement runs through Buddhist ordination, and whose shrine lands are administered inside temple networks. Leaving means losing the shrine, the office income, and the lineage's standing; kami-first worship is available mainly in secret, in exile, or after 1868.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__ontological_fusion_reading, kami_shrine_lineages, payer,
    moderate, generational, identity_locked, regional).

% Villagers and parishioners who receive faster, more literate ritual service (funerals, healing, rain-making, festivals) from the fused institution while surrendering offerings, labor, and the cultic meanings their community had maintained. Refusing the fused institution means refusing the only available funerary and therapeutic services.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__ontological_fusion_reading, local_kami_cult_communities, payer,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(simultaneous_veneration__ontological_fusion_reading, local_kami_cult_communities, beneficiary).

% Non-agent entry: the kami are the objects of veneration whose status is redefined by the reading as trace manifestations of the buddhas. They cannot negotiate, testify, or exit the definition imposed on them. Listed for narrative completeness and excluded from directionality, because a deity is not an agent that collects or pays in the framework's sense.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__ontological_fusion_reading, kami_deities, payer,
    powerless, civilizational, trapped, regional).
narrative_ontology:stakeholder_non_agent(simultaneous_veneration__ontological_fusion_reading, kami_deities).

% Theologians and philologists, from Ise ShintÅ and Yoshida Kanetomo's reverse honji-suijaku through Motoori and Hirata, who argue that priority runs from kami to buddhas or that the fusion is a foreign imposition. They are literately equipped to contest the doctrine but hold no administrative authority over the shrines until the Meiji restoration readmits them.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__ontological_fusion_reading, shinto_revival_lineages, excluded,
    moderate, biographical, constrained, national).

% Scholars of Japanese and comparative religion who reconstruct the fusion from doctrinal texts, shrine narratives, estate records, and Meiji separation documents. They neither collect from nor pay into the arrangement; they hold the whole structure in view and dispute whether it was ontology, functional division, or incoherence.
narrative_ontology:constraint_stakeholder(simultaneous_veneration__ontological_fusion_reading, historians_of_religion, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(simultaneous_veneration__ontological_fusion_reading, buddhist_institutional_hierarchy).
narrative_ontology:fixing_cost_class(simultaneous_veneration__ontological_fusion_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates two ritual systems addressing different needs: kami cults supply territorial and agricultural protection, healing, and this-worldly benefit, while Buddhist institutions supply funerary, karmic, and soteriological services. Honji-suijaku lets one combined institution staff both without duplicating buildings, festivals, or personnel, and gives the state a single integrated ritual apparatus for protecting the realm (chingo kokka).
% TRANSFER_FUNCTION: Moves landed revenue, offerings, labor, and ritually licensed authority from shrine lineages and local cult communities upward into the temple-shrine complexes and clerical hierarchies in exchange for ritual services; the right to define what the kami is moves with it.
% ABSENT_VOICES: The kami's own lineages in their pre-fusion role, and communities that venerated them without Buddhist mediation, are present only as payers inside the fused structure. The excluded critical voice is the Shinto revival lineages (Ise ShintÅ, Yoshida, Kokugaku), who argue the ontological priority runs the other way and who are kept outside the jingÅ«ji administration until 1868. The kami itself is a non-agent and cannot testify.
% DISAPPEARANCE_RATIONALE: If honji-suijaku vanished overnight, the jingÅ«ji system, estate conduits, shrine-priest ordination ladders, fusion festivals, and the mandala economy would have to reorganize: shrine lineages would reclaim independent ritual authority and the Buddhist hierarchy would lose revenue and interpretive monopoly. The Meiji separation is a partial natural experiment: it required edicts, produced violence and economic dislocation, and was never complete at the level of household practice.
% FOUNDING_PROBLEM: How to integrate an imported, scripturally literate, landholding Buddhist clergy with locally grounded kami cults whose legitimacy no ruler could ignore, without civil conflict: the clergy needed the kami's territorial and ancestral legitimacy, and the cults needed Buddhist funerary, therapeutic, and literacy services.
% FOUNDING_PROBLEM_CORROBORATION: The Buddhist hierarchy attests the problem is permanently live, since the identity is a metaphysical truth it continues to teach. Shrine lineages, Ise and Yoshida ShintÅ theologians, and Kokugaku scholars attest the problem was solved on Buddhist terms and then persisted as administrative rent; Meiji separation records and post-1868 shrine histories corroborate from outside the beneficiary set that the arrangement could be dissolved by political action, which suggests the founding problem was no longer doing the sustaining work.
narrative_ontology:disappearance_verdict(simultaneous_veneration__ontological_fusion_reading, world_rearranges).
narrative_ontology:founding_problem_status(simultaneous_veneration__ontological_fusion_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(simultaneous_veneration__ontological_fusion_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(simultaneous_veneration__ontological_fusion_reading, 'none', 1).
narrative_ontology:epsilon_provenance(simultaneous_veneration__ontological_fusion_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(simultaneous_veneration__ontological_fusion_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(simultaneous_veneration__ontological_fusion_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(simultaneous_veneration__ontological_fusion_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   base_properties scalars are the interval-end values; the measurement series carry the trajectory, and all three series share one grid (794, 1000, 1200, 1350, 1500, 1650, 1868) so no metric is sampled where another was not authored. Extractiveness is high at the end (0.72) because the arrangement continuously transfers estate revenue, offerings, labor, and definitional authority, and because the identity it asserts is asymmetric: the kami is the trace, never the reverse; that asymmetric assertion is the extraction even where devotional practice is sincere. Suppression peaks at 0.72 in 1350 with the consolidated kenmitsu order and declines to 0.50 as Yoshida ShintÅ licensing, Ise ShintÅ, and Kokugaku built rival literate frameworks the bakufu eventually recognized; the coercion maintaining this constraint is thus distinct from general Tokugawa religious control, which rose while this constraint's specific coercion fell. Theater rises to 0.55: by the late Tokugawa, mandalic elaboration and ritual display were increasingly sustained as office and performance while estate and personnel administration carried the actual function. The alternation between doctrinal reform and administrative accommodation repeats three times (Kamakura consolidation, Yoshida reversal, Kokugaku critique) and is recorded as a pattern rather than as an extraction mechanism: intermittent reinforcement is not the driver here, since the extraction is continuous.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter seat and the payer seats should compute differently. From the Buddhist hierarchy's position the arrangement is genuine coordination: it unified worship, supplied funerary and therapeutic services, preserved the kami inside a comprehensive soteriology, and produced the intellectual achievement of honji-suijaku. From the shrine lineages' position it is an enforced redefinition: the deity is named a manifestation of another, promotion runs through the rival's ordination, shrine lands are administered by the temple, and the only exits are absorption, clandestine practice, or the post-1868 rupture. Local communities sit closest to symmetric: they received more efficient ritual services and lost the cult they had maintained. The engine computes per-seat types from the declared roles, power, and exits; this commentary describes the asymmetry and does not adjudicate the claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the Buddhist hierarchy (collects estates, offerings, and interpretive monopoly; d near the beneficiary end), the court aristocracy (collects legitimation and ritual prestige), and the warrior administrations (collect institutional legitimation and revenue adjudication). Targets: the shrine lineages (pay the transfer, and their exit is identity-locked because priestly identity is fused with the shrine and its redefined deity), and local communities (pay offerings and labor while receiving services; powerless and constrained pulls them toward the target end). The kami is a non-agent entry: a deity cannot bear Ï, so the entry is marked agent:false and excluded from derivation, and the human seats carry the measurable cost. The Shinto revival lineages are excluded rather than coordinated; their exclusion is part of what the enforcement machinery maintained. Override: the powerful atom is set to d=0.30 because the court is a beneficiary that also cannot exit the arrangement (its regalia and state ritual are constituted through the fusion), so a pure-beneficiary derivation around 0.15 would overstate its freedom.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification separates coordination from extraction instead of deciding between them. A naive reading gives either a rope (the fusion worked and everyone received ritual services) or a snare (the kami were colonized). The tangled-rope claim records both: a real integration problem was solved, and the same structure carried asymmetric transfer and required active enforcement to keep the identity claim asymmetric. The mandatrophy question is whether the coordination function is now dead while the arrangement persists: theater rising toward 0.55 while extractiveness holds at 0.72 is the signature of an arrangement surviving on administration after its doctrinal warrant stopped persuading. The piton test is applied and fails: a piton has no concentrated beneficiary, while here the hierarchy demonstrably captures the extraction, so the story stays on the tangled-rope side despite the theatrical drift. The 1868 separation is the further test: a structure whose founding problem were still live would not have been dismantled by edict at the official level within a generation, yet household-level dual practice survived, which argues the practical coordination problem remained live even as its ontological formulation died.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_selection,
    'Is simultaneous veneration best modeled as ontological fusion, domain partition, or pragmatic incoherence?',
    'Compare each reading''s predictions against the documentary record: honji-suijaku doctrinal texts, shrine origin narratives, ritual manuals, and the reception of the 1868 separation.',
    'If the domain-partition reading is better supported, Îµ falls sharply (functional specialization rather than ontological enforcement), the beneficiary set widens to include shrine lineages, and the claimed type shifts toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_selection, conceptual, 'Which reading of the simultaneous-veneration kernel is structurally correct.').

omega_variable(
    priority_direction_of_the_identity,
    'Is the honji-suijaku identity symmetric (one being, two cultural lenses) or asymmetric (buddha as original ground, kami as derivative trace)?',
    'Read the Shingon, Tendai, Kegon, and HossÅ doctrinal corpora alongside shrine-temple estate records: symmetric theories predict shared jurisdiction, asymmetric theories predict one-way administrative subordination.',
    'If symmetric, the interpretive-monopoly extraction attributed here is largely an artifact and Îµ drops; if asymmetric, the hierarchy is structural and the high Îµ is warranted.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(priority_direction_of_the_identity, conceptual, 'Whether the fusion is a symmetric identity or a hierarchical one.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the suppression of shrine lineages structural (legal, economic, administrative) or internalized (clergy and lineages believing Buddhist superiority)?',
    'Post-1868 trajectory: if suppression persisted in the habits of shrine priests after the jingÅ«ji system was abolished, it was partly internalized.',
    'If internalized, effective suppression is higher than the scalar suggests and the constraint carries itself after exit options open.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Whether the measured suppression is structural or internalized.').

omega_variable(
    fixing_cost_reference_seat,
    'Is the cost of fixing prohibitive for those subject to the constraint, or cheap for the state that ultimately removed it?',
    'Meiji-era records: the administrative and political cost of the 1868 separation edicts relative to the revenue shifted.',
    'If cheap for a determined state, the constraint is a capture that persists through the payers'' incapacity rather than any party''s real interest in maintaining it; if prohibitive for everyone, it is a genuine institutional lock.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fixing_cost_reference_seat, empirical, 'Whose cost calculus the fixing_cost field measures.').

omega_variable(
    kernel_framing_text_or_practice,
    'Is the stabilized kernel the doctrinal text (kami as traces of buddhas) or the ritual practice (joint veneration at a combined site)?',
    'Cases where doctrine and practice diverged: shrines that continued kami-first rites while professing honji-suijaku.',
    'A text-centered framing yields a different cs pattern than a practice-centered one: text-centered assigns weight to lineage authority, practice-centered to local continuity.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_framing_text_or_practice, conceptual, 'Which framing of the kernel the cs_structure fields describe.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(simultaneous_veneration__ontological_fusion_reading, 794, 1868).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(simu_tr_t794, simultaneous_veneration__ontological_fusion_reading, theater_ratio, 794, 0.1).
narrative_ontology:measurement(simu_tr_t1000, simultaneous_veneration__ontological_fusion_reading, theater_ratio, 1000, 0.15).
narrative_ontology:measurement(simu_tr_t1200, simultaneous_veneration__ontological_fusion_reading, theater_ratio, 1200, 0.22).
narrative_ontology:measurement(simu_tr_t1350, simultaneous_veneration__ontological_fusion_reading, theater_ratio, 1350, 0.3).
narrative_ontology:measurement(simu_tr_t1500, simultaneous_veneration__ontological_fusion_reading, theater_ratio, 1500, 0.38).
narrative_ontology:measurement(simu_tr_t1650, simultaneous_veneration__ontological_fusion_reading, theater_ratio, 1650, 0.48).
narrative_ontology:measurement(simu_tr_t1868, simultaneous_veneration__ontological_fusion_reading, theater_ratio, 1868, 0.55).

% Extraction over time
narrative_ontology:measurement(simu_be_t794, simultaneous_veneration__ontological_fusion_reading, base_extractiveness, 794, 0.3).
narrative_ontology:measurement(simu_be_t1000, simultaneous_veneration__ontological_fusion_reading, base_extractiveness, 1000, 0.42).
narrative_ontology:measurement(simu_be_t1200, simultaneous_veneration__ontological_fusion_reading, base_extractiveness, 1200, 0.55).
narrative_ontology:measurement(simu_be_t1350, simultaneous_veneration__ontological_fusion_reading, base_extractiveness, 1350, 0.65).
narrative_ontology:measurement(simu_be_t1500, simultaneous_veneration__ontological_fusion_reading, base_extractiveness, 1500, 0.68).
narrative_ontology:measurement(simu_be_t1650, simultaneous_veneration__ontological_fusion_reading, base_extractiveness, 1650, 0.7).
narrative_ontology:measurement(simu_be_t1868, simultaneous_veneration__ontological_fusion_reading, base_extractiveness, 1868, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(simu_su_t794, simultaneous_veneration__ontological_fusion_reading, suppression_requirement, 794, 0.2).
narrative_ontology:measurement(simu_su_t1000, simultaneous_veneration__ontological_fusion_reading, suppression_requirement, 1000, 0.35).
narrative_ontology:measurement(simu_su_t1200, simultaneous_veneration__ontological_fusion_reading, suppression_requirement, 1200, 0.55).
narrative_ontology:measurement(simu_su_t1350, simultaneous_veneration__ontological_fusion_reading, suppression_requirement, 1350, 0.72).
narrative_ontology:measurement(simu_su_t1500, simultaneous_veneration__ontological_fusion_reading, suppression_requirement, 1500, 0.68).
narrative_ontology:measurement(simu_su_t1650, simultaneous_veneration__ontological_fusion_reading, suppression_requirement, 1650, 0.58).
narrative_ontology:measurement(simu_su_t1868, simultaneous_veneration__ontological_fusion_reading, suppression_requirement, 1868, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(simultaneous_veneration__ontological_fusion_reading, identity_coordination).
narrative_ontology:affects_constraint(simultaneous_veneration__ontological_fusion_reading, simultaneous_veneration__domain_partition_reading).
narrative_ontology:affects_constraint(simultaneous_veneration__ontological_fusion_reading, simultaneous_veneration__pragmatic_incoherence_reading).

% DUAL FORMULATION NOTE:
% The simultaneous_veneration kernel decomposes into three readings sharing one referent (the same ritual complex) and differing in what they say it was. Per Îµ-invariance they are separate constraints linked here, not one constraint with a measurement parameter. Each reading assesses the standing arrangement by its own lights and would author its own Îµ; this reading's is high because it treats the ontological identity as real and enforced, which concentrates definitional authority in the seat that asserts it.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(simultaneous_veneration__ontological_fusion_reading, powerful, 0.3).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
