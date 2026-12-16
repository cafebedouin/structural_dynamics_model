% ============================================================================
% CONSTRAINT STORY: naskh_principle__progressive_restriction
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_naskh_principle__progressive_restriction, []).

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
 *   constraint_id: naskh_principle__progressive_restriction
 *   human_readable: Progressive-Restriction Reading of Quranic Naskh
 *   domain: religious/legal/hermeneutic
 *
 * SUMMARY:
 *   The naskh principle governs what happens when two revealed rulings appear
 *   to conflict. This story is the progressive-restriction reading of that
 *   kernel: the earlier, more permissive verses are understood as
 *   accommodations calibrated to the capacity of the first community, and the
 *   later, more restrictive verses as the mature statement of divine intent.
 *   On this reading nothing in the text is invalidated; the canon is a
 *   curriculum, and the direction of travel is the message. The structural
 *   consequence is asymmetric rather than benign: communities and jurists
 *   whose practice rests on the earlier permissions keep the text but lose
 *   the standing to argue from it, while the seats that fix chronology and
 *   adjudicate what counts as final keep the decisive authority. The reading
 *   is claimed as a hybrid rather than as pure coordination because the same
 *   structure that makes a contradictory-seeming canon usable also
 *   redistributes normative availability away from identifiable parties.
 *
 * KEY AGENTS:
 *   - usul_al_fiqh_theorists: Primary administrator and gain-capturer (institutional/constrained) â adjudicates what counts as final versus voided
 *   - mufassirun_chronology_authorities: Upstream supplier of sequence (institutional/constrained) â fixes which verse is earlier
 *   - maqasid_oriented_jurists: Chief beneficiary and user (organized/mobile) â converts sequence into reform argument
 *   - permissive_text_jurists: Target of reclassification (moderate/constrained) â their verse-base is demoted, not refuted
 *   - lay_practitioners_of_earlier_permissions: Diffuse target (powerless/constrained) â bear the reclassification in daily practice
 *   - women_jurists: Excluded seat (moderate/constrained) â outside the bodies that settle finality
 *   - academic_quranic_studies: Analytical observer (analytical/analytical) â reconstructs chronology without normative commitment
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(naskh_principle__progressive_restriction, 0.58).
domain_priors:suppression_score(naskh_principle__progressive_restriction, 0.52).
domain_priors:theater_ratio(naskh_principle__progressive_restriction, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(naskh_principle__progressive_restriction, extractiveness, 0.58).
narrative_ontology:constraint_metric(naskh_principle__progressive_restriction, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(naskh_principle__progressive_restriction, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(naskh_principle__progressive_restriction, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(naskh_principle__progressive_restriction, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(naskh_principle__progressive_restriction, tangled_rope).
narrative_ontology:human_readable(naskh_principle__progressive_restriction, "Progressive-Restriction Reading of Quranic Naskh").
narrative_ontology:topic_domain(naskh_principle__progressive_restriction, "religious/legal/hermeneutic").

domain_priors:requires_active_enforcement(naskh_principle__progressive_restriction).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(naskh_principle__progressive_restriction, '51737ffa-0b42-47ea-b43b-0a18e9d3d3a2').
narrative_ontology:cs_kernel_codification('51737ffa-0b42-47ea-b43b-0a18e9d3d3a2', fixed_text).
narrative_ontology:cs_authority_grounding('51737ffa-0b42-47ea-b43b-0a18e9d3d3a2', lineage).
narrative_ontology:cs_interpretation_layer_present('51737ffa-0b42-47ea-b43b-0a18e9d3d3a2').
narrative_ontology:cs_reading_relation('51737ffa-0b42-47ea-b43b-0a18e9d3d3a2', naskh_principle__classical_abrogation, coexists_with).
narrative_ontology:cs_reading_relation('51737ffa-0b42-47ea-b43b-0a18e9d3d3a2', naskh_principle__contextual_harmonization, influences).
narrative_ontology:cs_axiom('51737ffa-0b42-47ea-b43b-0a18e9d3d3a2', foundational, chronological_sequence_carries_normative_weight).
narrative_ontology:cs_axiom_status(chronological_sequence_carries_normative_weight, holdable).
narrative_ontology:cs_axiom_grounding('51737ffa-0b42-47ea-b43b-0a18e9d3d3a2', chronological_sequence_carries_normative_weight, theological).
narrative_ontology:cs_axiom('51737ffa-0b42-47ea-b43b-0a18e9d3d3a2', foundational, gradual_restriction_is_formative_pedagogy).
narrative_ontology:cs_axiom_status(gradual_restriction_is_formative_pedagogy, holdable).
narrative_ontology:cs_axiom_grounding('51737ffa-0b42-47ea-b43b-0a18e9d3d3a2', gradual_restriction_is_formative_pedagogy, instrumental).
narrative_ontology:cs_reference_frame('51737ffa-0b42-47ea-b43b-0a18e9d3d3a2', developmental_revelation_framework).
narrative_ontology:cs_drift_state('51737ffa-0b42-47ea-b43b-0a18e9d3d3a2', contemporary_consolidated_jurisprudence, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('51737ffa-0b42-47ea-b43b-0a18e9d3d3a2', '').
narrative_ontology:cs_kernel_id(naskh_principle__progressive_restriction, naskh_principle).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(naskh_principle__progressive_restriction, usul_al_fiqh_theorists).
narrative_ontology:constraint_beneficiary(naskh_principle__progressive_restriction, maqasid_oriented_jurists).
narrative_ontology:constraint_victim(naskh_principle__progressive_restriction, permissive_text_jurists).
narrative_ontology:constraint_victim(naskh_principle__progressive_restriction, lay_practitioners_of_earlier_permissions).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the doctrine that decides which revealed ruling governs: they define what counts as abrogation, as specification, or as a pedagogical stage, and they adjudicate between competing verse-pairs. The authority the apparatus delivers accrues to this seat, since its whole output is the boundary between what is voided and what is final. They are themselves bound by the tradition they administer and cannot easily declare it incoherent without losing the ground they stand on.
narrative_ontology:constraint_stakeholder(naskh_principle__progressive_restriction, usul_al_fiqh_theorists, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(naskh_principle__progressive_restriction, usul_al_fiqh_theorists, beneficiary).

% Compile and transmit the occasions of revelation and the ordering of verses. A progressive reading has no direction without their sequence: 'earlier' and 'later' are their product before they are anyone's argument. They supply the ordering but do not set doctrine; their work is the upstream input the theorists consume, which gives them standing without giving them the decisive seat.
narrative_ontology:constraint_stakeholder(naskh_principle__progressive_restriction, mufassirun_chronology_authorities, agenda_setter,
    institutional, generational, constrained, global).

% Read the sequence as a teleological formation and use the mature stage to argue for the settled intent of the law. They gain because the reading converts a static corpus into a directional argument that supports further reform. They do not administer the apparatus, but they are its most articulate users, and they move between universities, seminaries, publishing, and advisory bodies.
narrative_ontology:constraint_stakeholder(naskh_principle__progressive_restriction, maqasid_oriented_jurists, beneficiary,
    organized, biographical, mobile, global).

% Argue contemporary rulings from the earlier permissive verses. Under the progressive reading those verses are reclassified as transitional accommodations: their argumentative base is not refuted but demoted, so they keep the text and lose the standing to use it as a premise. They must now argue about the direction of the trajectory rather than from within it, which shifts who judges their case.
narrative_ontology:constraint_stakeholder(naskh_principle__progressive_restriction, permissive_text_jurists, payer,
    moderate, biographical, constrained, global).

% Live according to practices that draw on the earlier permissions, in diet, marriage, devotion, and economic conduct, and find the textual basis of their practice reclassified as a stage that has passed. They do not litigate chronology and usually do not choose the doctrine; they carry its consequences in daily life and in the moral judgment of their neighbors, and leaving the tradition is not a live option for most of them.
narrative_ontology:constraint_stakeholder(naskh_principle__progressive_restriction, lay_practitioners_of_earlier_permissions, payer,
    powerless, biographical, constrained, global).

% Trained in the same sciences but largely absent from the institutions that fix chronology and final rulings. They would speak to which restrictions count as the settled intent and to whether the trajectory's direction is read from the texts or from the preferences of the bodies that settle them; they participate through teaching and publication far more than through the seats that decide.
narrative_ontology:constraint_stakeholder(naskh_principle__progressive_restriction, women_jurists, excluded,
    moderate, biographical, constrained, global).

% Reconstruct chronology from manuscript, stylistic, and source-critical evidence without being bound by the normative claim. They can test whether the restriction trajectory holds for particular verse-pairs and compare the readings of the kernel as rivals. Their findings enter the juristic debate but do not settle it, because whether a stage is final is not an empirical question.
narrative_ontology:constraint_stakeholder(naskh_principle__progressive_restriction, academic_quranic_studies, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(naskh_principle__progressive_restriction, usul_al_fiqh_theorists).
narrative_ontology:fixing_cost_class(naskh_principle__progressive_restriction, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a principled way to hold a canon containing apparently inconsistent rulings: the sequence of revelation becomes a single pedagogical progression, so neither text must be discarded and a community gets a stable, defensible legal order out of a fixed corpus.
% TRANSFER_FUNCTION: Moves interpretive authority, and the normative availability of particular verses, from those who read the earlier permissive text to those who control the chronology and the determination of which stage is final.
% ABSENT_VOICES: The original addressees of the permissive rulings, whose capacity the accommodation was calibrated to, cannot speak: their reasoning survives only through reports compiled by later chronology authorities. Also absent are jurists outside the male-dominated institutions that settle doctrine, who would contest how 'final intent' is identified.
% DISAPPEARANCE_RATIONALE: If the principle vanished overnight, settled rulings in the schools on intoxicants, penal law, inheritance, and warfare would have to be re-derived from a canon that appears to contradict itself, and the institutions whose authority rests on adjudicating that appearance would lose their function. Practices grounded on either side of the trajectory would reorganize around a different account of which texts bind.
% FOUNDING_PROBLEM: How to reconcile apparently contradictory rulings within a single revealed canon without discarding part of the canon or denying its coherence.
% FOUNDING_PROBLEM_CORROBORATION: The problem is attested from outside the beneficiary set by the classical usul literature that catalogues abrogations, by academic Quranic studies reconstructing chronology independently, and by practitioners on both sides who contest particular applications. The specifically pedagogical characterization, as opposed to mere supersession, is attested mainly by modern reformist jurists who are beneficiaries of the reading; the classical tradition attests the problem without treating pedagogy as its governing account.
narrative_ontology:disappearance_verdict(naskh_principle__progressive_restriction, world_rearranges).
narrative_ontology:founding_problem_status(naskh_principle__progressive_restriction, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(naskh_principle__progressive_restriction, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(naskh_principle__progressive_restriction, 'none', 1).
narrative_ontology:epsilon_provenance(naskh_principle__progressive_restriction, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(naskh_principle__progressive_restriction_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(naskh_principle__progressive_restriction, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(naskh_principle__progressive_restriction_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58 rather than near zero because the arrangement transfers something real: the normative availability of a set of revealed permissions, together with the interpretive authority to declare a stage closed. Suppression is 0.52: the apparatus is not physically coercive, but dissenting readings are socially marginalized and the institutions that decide doctrine are gatekept. Theater is 0.38: a substantial share of classical naskh activity is the cataloguing of abrogated verses, and a large fraction of the classical counts, running to hundreds, is now regarded even by sympathetic jurists as specification or repetition rather than abrogation. Accessibility collapse is 0.55: alternatives persist, in contextual harmonization, permissive readings, and source-critical reconstruction, so the collapse is partial. Resistance is 0.50: the reading meets active resistance from permissive-text communities and from contextualists who reject any teleological privileging of the later verse. The measurement series runs on a single shared grid at hijri years 1, 100, 400, 700, 1100, and 1446, with extractiveness peaking at classical consolidation and declining modestly under modern critique; suppression is tracked because the doctrine's enforcement capacity is exactly what rose and fell over that span.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge by their relationship to the trajectory. From the maqasid jurist's seat the same arrangement is coordination: it turns a static corpus into a directional argument and licenses reform. From the lay practitioner's seat it is extraction: the textual basis of their practice is reclassified without their participation, by institutions they do not enter. From the usuli theorist's seat it is both at once, since the apparatus is the object they administer and the source of their standing. The chronology authorities sit nearer symmetric: they supply the sequence and receive scholarly standing, but they do not decide what it means. The engine computes this divergence from the declared roles and exits; the story does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The usuli theorists are beneficiaries with constrained exit: they capture the authority the apparatus delivers and are themselves bound by the tradition they administer. The maqasid jurists are beneficiaries with mobile exit: they profit from the reading and can move between institutions and publics. The permissive-text jurists and lay practitioners are targets: they bear the loss of normative standing, and their exit is constrained because leaving the tradition is not a live option for most of them. Women jurists are excluded rather than coordinated or extracted, since they are outside the deciding bodies, and exclusion never feeds the directionality derivation. Academic Quranic studies sit at the analytical end, participating in the evidence without participating in the normative settlement.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the naskh apparatus still does the work it was built for. Its founding problem, an apparently inconsistent canon, is live, and the doctrine still structures actual rulings, so a pure piton reading would be false: something functions. But the functional core has narrowed toward a smaller set of genuine conflicts while the catalogue of abrogations was inflated, and the pedagogical characterization is a modern re-description of an apparatus that historically operated as supersession. The tangled-rope classification holds both facts: there is real coordination, since the canon is made usable, and real asymmetric extraction, since normative resources are removed from specific parties while authority accrues to specific seats. A rope classification would hide the asymmetry; a snare classification would hide the coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'This constraint is one reading of the naskh_principle kernel: does the sequence of revelation function as a pedagogical trajectory (progressive_restriction), as chronological supersession (classical_abrogation), or as contextual specification (contextual_harmonization)?',
    'Compare the compiled seat classifications of the three readings once all are authored: if the permissive-text seats classify differently under each reading''s structural data, the disagreement is doing real work at the seat level rather than only in prose.',
    'If the readings'' structural data were merged, the extractive asymmetry between the chronology authorities and the permissive-text communities would disappear from the model and the constraint would read as symmetric coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Committer structure: which reading of the naskh kernel this story instantiates, and where the disagreement is located.').

omega_variable(
    chronology_reconstruction_reliability,
    'How reliable is the chronological ordering of the relevant verses? The progressive reading has no direction without it.',
    'Cross-check traditional occasions-of-revelation reports against academic chronology reconstruction based on style, theme, and manuscript evidence; where they agree the trajectory is well founded, and where they disagree mark the verse-pair unresolved.',
    'If the ordering of a given verse-pair is wrong, the direction of the restriction reverses and what this reading calls the final intent could be the earlier accommodation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(chronology_reconstruction_reliability, empirical, 'Whether the reveal-order evidence supports the direction attributed to the trajectory.').

omega_variable(
    pedagogy_versus_state_consolidation,
    'Is the movement from permissive to restrictive rulings best explained by divine pedagogy, or by the Medinan community''s consolidation into a polity with enforcement capacity?',
    'Independent historical analysis of the Medinan period''s institutional development, compared with other revelatory-legal corpora that show similar permissive-to-restrictive movement under state-formation conditions.',
    'If consolidation explains the trajectory, the final intent is a historically situated settlement rather than a teleological endpoint, which weakens the reading''s normative claim while leaving its descriptive one intact.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(pedagogy_versus_state_consolidation, empirical, 'Whether the restriction trajectory is pedagogical or political-institutional in origin.').

omega_variable(
    capture_of_the_trajectory,
    'Who captures the gains of a normative trajectory: the legal-theoretical establishment that fixes what counts as final, or the reformist jurists who use the trajectory as a reform argument?',
    'Trace which seat''s authority actually grew in the institutions that decide cases, issue opinions, and appoint faculty after the reading gained currency.',
    'If the theorists capture the gains, gain_flow stays with them and the reformists are only articulate beneficiaries; if the reformists capture them, gain_flow moves and the seat structure of the constraint changes.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(capture_of_the_trajectory, empirical, 'Whether the extraction accrues to the establishment or to the reformist users of the reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(naskh_principle__progressive_restriction, 1, 1446).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nask_tr_t1, naskh_principle__progressive_restriction, theater_ratio, 1, 0.1).
narrative_ontology:measurement(nask_tr_t100, naskh_principle__progressive_restriction, theater_ratio, 100, 0.18).
narrative_ontology:measurement(nask_tr_t400, naskh_principle__progressive_restriction, theater_ratio, 400, 0.3).
narrative_ontology:measurement(nask_tr_t700, naskh_principle__progressive_restriction, theater_ratio, 700, 0.4).
narrative_ontology:measurement(nask_tr_t1100, naskh_principle__progressive_restriction, theater_ratio, 1100, 0.42).
narrative_ontology:measurement(nask_tr_t1446, naskh_principle__progressive_restriction, theater_ratio, 1446, 0.38).

% Extraction over time
narrative_ontology:measurement(nask_be_t1, naskh_principle__progressive_restriction, base_extractiveness, 1, 0.35).
narrative_ontology:measurement(nask_be_t100, naskh_principle__progressive_restriction, base_extractiveness, 100, 0.43).
narrative_ontology:measurement(nask_be_t400, naskh_principle__progressive_restriction, base_extractiveness, 400, 0.58).
narrative_ontology:measurement(nask_be_t700, naskh_principle__progressive_restriction, base_extractiveness, 700, 0.66).
narrative_ontology:measurement(nask_be_t1100, naskh_principle__progressive_restriction, base_extractiveness, 1100, 0.63).
narrative_ontology:measurement(nask_be_t1446, naskh_principle__progressive_restriction, base_extractiveness, 1446, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(nask_su_t1, naskh_principle__progressive_restriction, suppression_requirement, 1, 0.25).
narrative_ontology:measurement(nask_su_t100, naskh_principle__progressive_restriction, suppression_requirement, 100, 0.35).
narrative_ontology:measurement(nask_su_t400, naskh_principle__progressive_restriction, suppression_requirement, 400, 0.5).
narrative_ontology:measurement(nask_su_t700, naskh_principle__progressive_restriction, suppression_requirement, 700, 0.6).
narrative_ontology:measurement(nask_su_t1100, naskh_principle__progressive_restriction, suppression_requirement, 1100, 0.58).
narrative_ontology:measurement(nask_su_t1446, naskh_principle__progressive_restriction, suppression_requirement, 1446, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(naskh_principle__progressive_restriction, enforcement_mechanism).
narrative_ontology:affects_constraint(naskh_principle__progressive_restriction, naskh_principle__classical_abrogation).
narrative_ontology:affects_constraint(naskh_principle__progressive_restriction, naskh_principle__contextual_harmonization).

% DUAL FORMULATION NOTE:
% Constraint family: naskh_principle. The colloquial label 'abrogation' conflates three structurally distinct claims about a conflicting canon, and their extractiveness differs sharply. classical_abrogation treats the earlier text as voided and locates authority in the transmitted chronology; contextual_harmonization treats every text as permanently valid within its context and locates authority in the reconstruction of circumstance; progressive_restriction treats the earlier text as a superseded stage and locates authority in the direction of the sequence. They share a referent, the canon's apparent inconsistency, but not an extractiveness profile, a beneficiary set, or a failure mode, so they are authored as three linked stories rather than one story with a framing parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
