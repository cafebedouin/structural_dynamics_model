% ============================================================================
% CONSTRAINT STORY: kami_buddha_ontology__honji_suijaku_monism
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kami_buddha_ontology__honji_suijaku_monism, []).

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
 *   constraint_id: kami_buddha_ontology__honji_suijaku_monism
 *   human_readable: Honji-Suijaku Monism: Kami as Phenomenal Traces of the Buddhist Ground
 *   domain: religious/doctrinal/institutional
 *
 * SUMMARY:
 *   Medieval Japanese scholasticism systematized the relation between the
 *   kami of the shrines and the buddhas and bodhisattvas of the temples as
 *   one ontological hierarchy: each kami is the suijaku, the phenomenal trace
 *   or provisional manifestation, of a honji, an original ground that is a
 *   Buddhist figure. Under this reading there is a single ultimate reality.
 *   The Buddhist figure is prior; the kami is its appearance, and a kami
 *   therefore cannot exist independently of its ground. The systematization
 *   was not only a doctrine. Temple complexes administered shrine-temple
 *   sites (jingÅ«-ji) through monk-wardens (shasÅ), held the estates
 *   attached to them, and controlled the scholastic centers where a kami's
 *   identity was decided. Shrine lineages supplied ritual labor and local
 *   standing, lay congregations supplied offerings and devotion, and the
 *   imperial court patronized the whole order for its legitimacy. The
 *   arrangement was dismantled by the 1868 separation orders, although
 *   syncretic practice persisted.
 *
 * KEY AGENTS:
 *   - buddhist_temple_complexes: primary beneficiary and agenda setter (institutional/constrained) - produces the systematization, administers shrine-temple sites, receives the transfer
 *   - shrine_temple_administrators: local agenda setter and intermediate payer (moderate/identity_locked) - monk-wardens staffing shrine-temple sites
 *   - imperial_court_patronage: beneficiary patron (institutional/arbitrage) - endows and legitimates the integrated order
 *   - shrine_priest_lineages: primary target (moderate/constrained) - hereditary ritual specialists subordinated to temple authority
 *   - local_kami_congregations: primary target (organized/constrained) - lay communities whose deity is reinterpreted and whose offerings flow upward
 *   - ise_watarai_priesthood: excluded voice (organized/constrained) - the imperial shrine's theological tradition, not admitted to the settlement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kami_buddha_ontology__honji_suijaku_monism, 0.56).
domain_priors:suppression_score(kami_buddha_ontology__honji_suijaku_monism, 0.48).
domain_priors:theater_ratio(kami_buddha_ontology__honji_suijaku_monism, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kami_buddha_ontology__honji_suijaku_monism, extractiveness, 0.56).
narrative_ontology:constraint_metric(kami_buddha_ontology__honji_suijaku_monism, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(kami_buddha_ontology__honji_suijaku_monism, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kami_buddha_ontology__honji_suijaku_monism, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(kami_buddha_ontology__honji_suijaku_monism, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kami_buddha_ontology__honji_suijaku_monism, tangled_rope).
narrative_ontology:human_readable(kami_buddha_ontology__honji_suijaku_monism, "Honji-Suijaku Monism: Kami as Phenomenal Traces of the Buddhist Ground").
narrative_ontology:topic_domain(kami_buddha_ontology__honji_suijaku_monism, "religious/doctrinal/institutional").

domain_priors:requires_active_enforcement(kami_buddha_ontology__honji_suijaku_monism).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kami_buddha_ontology__honji_suijaku_monism, 'ef61ac83-2150-497b-97c2-72b6266dd907').
narrative_ontology:cs_kernel_codification('ef61ac83-2150-497b-97c2-72b6266dd907', distributed).
narrative_ontology:cs_authority_grounding('ef61ac83-2150-497b-97c2-72b6266dd907', lineage).
narrative_ontology:cs_interpretation_layer_present('ef61ac83-2150-497b-97c2-72b6266dd907').
narrative_ontology:cs_reading_relation('ef61ac83-2150-497b-97c2-72b6266dd907', kami_buddha_ontology__domain_partition, forecloses).
narrative_ontology:cs_reading_relation('ef61ac83-2150-497b-97c2-72b6266dd907', kami_buddha_ontology__incoherent_bundle, coexists_with).
narrative_ontology:cs_axiom('ef61ac83-2150-497b-97c2-72b6266dd907', foundational, single_ultimate_ground_with_buddhist_priority).
narrative_ontology:cs_axiom_status(single_ultimate_ground_with_buddhist_priority, holdable).
narrative_ontology:cs_axiom_grounding('ef61ac83-2150-497b-97c2-72b6266dd907', single_ultimate_ground_with_buddhist_priority, theological).
narrative_ontology:cs_axiom('ef61ac83-2150-497b-97c2-72b6266dd907', secondary, systematic_subordination_required_for_coherence).
narrative_ontology:cs_axiom_status(systematic_subordination_required_for_coherence, holdable).
narrative_ontology:cs_axiom_grounding('ef61ac83-2150-497b-97c2-72b6266dd907', systematic_subordination_required_for_coherence, conventional).
narrative_ontology:cs_reference_frame('ef61ac83-2150-497b-97c2-72b6266dd907', single_ground_with_buddhist_priority).
narrative_ontology:cs_drift_state('ef61ac83-2150-497b-97c2-72b6266dd907', post_meiji_separation, gap(repudiation_pressure, severe, true)).
narrative_ontology:cs_created_at('ef61ac83-2150-497b-97c2-72b6266dd907', '').
narrative_ontology:cs_kernel_id(kami_buddha_ontology__honji_suijaku_monism, kami_buddha_ontology).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kami_buddha_ontology__honji_suijaku_monism, buddhist_temple_complexes).
narrative_ontology:constraint_beneficiary(kami_buddha_ontology__honji_suijaku_monism, imperial_court_patronage).
narrative_ontology:constraint_victim(kami_buddha_ontology__honji_suijaku_monism, shrine_priest_lineages).
narrative_ontology:constraint_victim(kami_buddha_ontology__honji_suijaku_monism, local_kami_congregations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(kami_buddha_ontology__honji_suijaku_monism, shrine_temple_administrators).
narrative_ontology:constraint_vindicates(kami_buddha_ontology__honji_suijaku_monism, hongaku_original_enlightenment_doctrine).
narrative_ontology:constraint_vindicates(kami_buddha_ontology__honji_suijaku_monism, two_truths_provisional_manifestation_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The great scholastic centers that produce the honji-suijaku exegesis and administer shrine-temple sites. They appoint the monk-wardens who run the shrines, hold the estates attached to the merged institution, and control the training that authorizes anyone to say what a kami is. Their standing is bound up with the network they maintain: letting the shrine sites go would cost revenue, authority, and prestige.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__honji_suijaku_monism, buddhist_temple_complexes, agenda_setter,
    institutional, generational, constrained, national).

% Monk-wardens who live at shrine sites, perform the daily rites before the kami, manage the estate, and answer both to the head temple and to the local community. They hold real local authority, but their training, career, and ritual standing are fused with the merged institution: leaving it would cost them the post, the lineage, and the function at once.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__honji_suijaku_monism, shrine_temple_administrators, agenda_setter,
    moderate, biographical, identity_locked, local).
narrative_ontology:stakeholder_secondary_role(kami_buddha_ontology__honji_suijaku_monism, shrine_temple_administrators, payer).

% The court endows temples and shrines, distributes ranks and offices, and draws legitimacy from an integrated ritual order in which imperial regalia and ancestral rites are read through both traditions. It is not tied to any single site and can shift patronage among institutions, which puts it on the receiving side of the arrangement.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__honji_suijaku_monism, imperial_court_patronage, beneficiary,
    institutional, generational, arbitrage, national).

% Hereditary shrine families who hold ritual knowledge and local standing. Under the arrangement their deity is formally described as a trace of a Buddhist figure, their liturgical prerogatives rank below the temple's, and part of the site's produce supports the temple hierarchy. They can absorb this, seek Buddhist ordination to recover standing inside the system, or campaign against it; withdrawing from the merged institution means giving up the shrine itself.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__honji_suijaku_monism, shrine_priest_lineages, payer,
    moderate, biographical, constrained, regional).

% Lay villagers and urban parishioners who support the shrine with offerings and labor and receive the merged institution's pastoral services: festivals, funerals, healing rites. Their devotion is addressed to the kami, while the learned account they are taught describes that kami as a manifestation of another figure. From where they stand there is little visible alternative; the merged institution is simply the local form of religion.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__honji_suijaku_monism, local_kami_congregations, payer,
    organized, biographical, constrained, local).

% The priesthood of the imperial shrine at Ise, which was not administered as a temple's shrine and developed its own theology asserting the primacy of Ise's deities while borrowing Buddhist cosmology. Its voice was not admitted to the settlement that ordered the other shrines, and its own texts contest the proposition that kami are traces of buddhas.
narrative_ontology:constraint_stakeholder(kami_buddha_ontology__honji_suijaku_monism, ise_watarai_priesthood, excluded,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kami_buddha_ontology__honji_suijaku_monism, buddhist_temple_complexes).
narrative_ontology:fixing_cost_class(kami_buddha_ontology__honji_suijaku_monism, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one cosmological grammar and one institutional fabric for two ritual systems, so that a shrine and a temple can share a site, a calendar, a clergy, and a lay following without either abandoning its practices; pilgrimage, festivals, funerals, and healing rites are delivered through a single network.
% TRANSFER_FUNCTION: Moves interpretive authority and a share of shrine-site revenue from shrine lineages and local congregations up to temple complexes and the court; moves pastoral services, merit, and festival provision back down to lay devotees; recasts the identity of the kami as derivative in the process.
% ABSENT_VOICES: Shrine lineages that held their kami as sovereign deities, the Ise priesthood with its own primacy theology, and lay congregations who were never asked whether their kami was really a buddha. They are absent from the scholastic settlement, not from the practice; their objection survives in shrine-side texts and in later nativist scholarship.
% DISAPPEARANCE_RATIONALE: If the ontology vanished overnight, shrine sites would be reassigned, estate income would be reverted or contested, ritual calendars would split, and clergy with dual affiliation would have to choose. Lay practice would re-form around separated institutions. This happened in compressed form after 1868, with documented institutional reshuffling and confiscation.
% FOUNDING_PROBLEM: How to place the indigenous kami within the imported Buddhist cosmos: whether the kami were to be converted, subordinated, identified with buddhas, or left outside, and how shrine sites, their ritual specialists, and their estates were to be administered inside a Buddhist-dominated institutional order.
% FOUNDING_PROBLEM_CORROBORATION: Temple-side sources attest that the problem was doctrinal integration and that it was solved. Shrine-side sources and post-1868 Shinto institutional records attest that the problem was institutional subordination and that it was imposed rather than solved. Historians of Japanese religion, outside both, attest that each description fits a different aspect. No single outside party attests a settled answer.
narrative_ontology:disappearance_verdict(kami_buddha_ontology__honji_suijaku_monism, world_rearranges).
narrative_ontology:founding_problem_status(kami_buddha_ontology__honji_suijaku_monism, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kami_buddha_ontology__honji_suijaku_monism, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kami_buddha_ontology__honji_suijaku_monism, 'none', 1).
narrative_ontology:epsilon_provenance(kami_buddha_ontology__honji_suijaku_monism, 0.56, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kami_buddha_ontology__honji_suijaku_monism_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(kami_buddha_ontology__honji_suijaku_monism, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(kami_buddha_ontology__honji_suijaku_monism_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.56) is high because interpretive authority and a share of shrine-site revenue moved upward to the temple hierarchy while shrine lineages worked inside an ontology that made their deities derivative; it is not near 1.0 because the framework also delivered real services and because the transfer was mediated by institutions rather than imposed by force. Suppression (0.48) is moderate: kami worship was not outlawed, but appointment power, estate control, and doctrinal authority limited what a shrine lineage could assert about its own deity; the series peaks in the medieval consolidation and erodes slightly in the early-modern period as licensing pressures shifted. Theater ratio (0.38) rises across the interval: early exegesis organized practice, while later administration became increasingly routine. Accessibility collapse (0.45) and resistance (0.50) are mid-range because independent Shinto theologies remained thinkable and were actively produced. Claimed type tangled_rope: the same structure carried genuine integration and asymmetric transfer, and it required active institutional enforcement.
 *
 * PERSPECTIVAL GAP:
 *   The seats should diverge. From the temple complex the arrangement is a maintained integration that costs real administrative labor and protects a cosmological truth. From the shrine lineage the same structure is an inherited duty to serve one's own deity under another tradition's description, with the terms set elsewhere. From the lay congregation it is simply the local shape of religion, with no comparison available. The shasÅ sits between: locally authoritative, structurally bound. The engine computes these divergences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries get low d: temple complexes collect revenue and interpretive authority, and the court collects legitimation while retaining arbitrage-grade freedom to shift patronage. Targets get high d: shrine lineages and local congregations bear the reinterpretation and the upward transfer, with constrained exit because their standing is tied to the merged institution. The shasÅ is dual-positioned: agenda-setting locally, paying upward, with identity-locked exit that binds its career to the arrangement. Ise's priesthood is outside the transfer rather than inside it, which is why it is seated as excluded rather than as a payer.
 *
 * MANDATROPHY ANALYSIS:
 *   The tangled-rope claim matters because denying either component would misclassify in opposite directions. Read as pure coordination, the arrangement looks like benign syncretism and its transfer of authority disappears. Read as pure extraction, the genuine work of integrating two ritual systems disappears, and the shrine lineages look like passive captives rather than participants who negotiated, sought ordination, and occasionally won. Mandatrophy is the R5 question: if the founding integration problem is dead while the merged institution persists, what remains is capture. That is why the genealogy is recorded as contested rather than settled: temple-side sources say the problem was doctrinal and solved; shrine-side and post-1868 sources say it was institutional and imposed.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_position,
    'The kami-buddha relation is a contested kernel. This story instantiates the honji_suijaku_monism reading (one ultimate reality, Buddhist priority, kami as traces). The domain_partition and incoherent_bundle readings treat the same material as separate functional domains or as an institutionally sustained bundle of contradictory commitments. Which reading the material structurally supports is not settled here.',
    'Comparative re-reading of the same primary corpus under each reading: whether the tradition''s own systematizations (mandara, shrine-temple documents, exegetical treatises) are best explained as hierarchical monism, functional partition, or incoherence.',
    'If monism is correct, the constraint is a coherent hierarchical ontology with identifiable beneficiaries. If the bundle reading is correct, the apparent ontology is a retrospective systematization and the extraction analysis attaches to institutional practice rather than to a unified doctrine.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_position, conceptual, 'Which reading of the kami-buddha kernel the material supports.').

omega_variable(
    ontological_identity_vs_hierarchical_priority,
    'The reading asserts ontological identity between kami and buddhas, yet the structure it licenses ranks the Buddhist ground as prior and the kami as derivative. Is a strict hierarchy compatible with genuine monism, or does identity do rhetorical work that the hierarchy contradicts?',
    'Analysis of how the tradition uses identity claims in ritual and exegesis: whether kami are addressed as the buddha itself in liturgy, or only as its manifestation, and whether priority is ontological or merely pedagogical.',
    'If priority is pedagogical rather than ontological, the extraction attributed to subordination is weaker and the reading is closer to a genuine coordination. If priority is ontological, the hierarchy is constitutive and the extraction is structural.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ontological_identity_vs_hierarchical_priority, conceptual, 'Whether hierarchical priority is compatible with monist identity.').

omega_variable(
    shrine_revenue_capture_magnitude,
    'How much of the wealth flowing through shrine-temple sites was captured by the head temple complexes rather than remaining with shrine lineages and local congregations?',
    'Estate and jingÅ«-ji accounting records, compared across documented shrine-temple cases.',
    'High capture supports a substantially extractive classification. Low capture supports a coordination-dominant classification in which the transfer is doctrinal and status-based rather than economic.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(shrine_revenue_capture_magnitude, empirical, 'The economic share of the transfer relative to doctrinal subordination.').

omega_variable(
    systematization_depth,
    'Was honji-suijaku a coherent systematic doctrine, as the monist reading asserts, or a retrospective scholarly category imposed on heterogeneous local practices?',
    'Textual comparison of the medieval treatises against local shrine records: do local practices exhibit the hierarchy the treatises describe?',
    'If the systematization is largely retrospective, the monist reading''s coherence claim weakens. If local records match the treatises, the reading is corroborated and the bundle reading loses support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(systematization_depth, empirical, 'Whether the systematization is doctrinal or retrospective.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kami_buddha_ontology__honji_suijaku_monism, 794, 1868).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(kami_tr_t794, kami_buddha_ontology__honji_suijaku_monism, theater_ratio, 794, 0.12).
narrative_ontology:measurement(kami_tr_t950, kami_buddha_ontology__honji_suijaku_monism, theater_ratio, 950, 0.16).
narrative_ontology:measurement(kami_tr_t1100, kami_buddha_ontology__honji_suijaku_monism, theater_ratio, 1100, 0.2).
narrative_ontology:measurement(kami_tr_t1250, kami_buddha_ontology__honji_suijaku_monism, theater_ratio, 1250, 0.26).
narrative_ontology:measurement(kami_tr_t1400, kami_buddha_ontology__honji_suijaku_monism, theater_ratio, 1400, 0.31).
narrative_ontology:measurement(kami_tr_t1550, kami_buddha_ontology__honji_suijaku_monism, theater_ratio, 1550, 0.35).
narrative_ontology:measurement(kami_tr_t1700, kami_buddha_ontology__honji_suijaku_monism, theater_ratio, 1700, 0.37).
narrative_ontology:measurement(kami_tr_t1868, kami_buddha_ontology__honji_suijaku_monism, theater_ratio, 1868, 0.38).

% Extraction over time
narrative_ontology:measurement(kami_be_t794, kami_buddha_ontology__honji_suijaku_monism, base_extractiveness, 794, 0.28).
narrative_ontology:measurement(kami_be_t950, kami_buddha_ontology__honji_suijaku_monism, base_extractiveness, 950, 0.35).
narrative_ontology:measurement(kami_be_t1100, kami_buddha_ontology__honji_suijaku_monism, base_extractiveness, 1100, 0.41).
narrative_ontology:measurement(kami_be_t1250, kami_buddha_ontology__honji_suijaku_monism, base_extractiveness, 1250, 0.47).
narrative_ontology:measurement(kami_be_t1400, kami_buddha_ontology__honji_suijaku_monism, base_extractiveness, 1400, 0.52).
narrative_ontology:measurement(kami_be_t1550, kami_buddha_ontology__honji_suijaku_monism, base_extractiveness, 1550, 0.54).
narrative_ontology:measurement(kami_be_t1700, kami_buddha_ontology__honji_suijaku_monism, base_extractiveness, 1700, 0.55).
narrative_ontology:measurement(kami_be_t1868, kami_buddha_ontology__honji_suijaku_monism, base_extractiveness, 1868, 0.56).

% Suppression requirement over time
narrative_ontology:measurement(kami_su_t794, kami_buddha_ontology__honji_suijaku_monism, suppression_requirement, 794, 0.3).
narrative_ontology:measurement(kami_su_t950, kami_buddha_ontology__honji_suijaku_monism, suppression_requirement, 950, 0.36).
narrative_ontology:measurement(kami_su_t1100, kami_buddha_ontology__honji_suijaku_monism, suppression_requirement, 1100, 0.42).
narrative_ontology:measurement(kami_su_t1250, kami_buddha_ontology__honji_suijaku_monism, suppression_requirement, 1250, 0.48).
narrative_ontology:measurement(kami_su_t1400, kami_buddha_ontology__honji_suijaku_monism, suppression_requirement, 1400, 0.52).
narrative_ontology:measurement(kami_su_t1550, kami_buddha_ontology__honji_suijaku_monism, suppression_requirement, 1550, 0.51).
narrative_ontology:measurement(kami_su_t1700, kami_buddha_ontology__honji_suijaku_monism, suppression_requirement, 1700, 0.49).
narrative_ontology:measurement(kami_su_t1868, kami_buddha_ontology__honji_suijaku_monism, suppression_requirement, 1868, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kami_buddha_ontology__honji_suijaku_monism, identity_coordination).
narrative_ontology:affects_constraint(kami_buddha_ontology__honji_suijaku_monism, kami_buddha_ontology__domain_partition).
narrative_ontology:affects_constraint(kami_buddha_ontology__honji_suijaku_monism, kami_buddha_ontology__incoherent_bundle).

% DUAL FORMULATION NOTE:
% Honji-suijaku monism is one of three linked readings of the kami-buddha kernel. This reading models the material as a single ontological hierarchy with Buddhist priority; the domain-partition reading models it as separate functional jurisdictions, and the incoherent-bundle reading as an institutionally sustained contradiction. The three share a referent but author different extractiveness and different beneficiary structures, so network edges let contamination analysis propagate across them without merging their epsilon values.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
