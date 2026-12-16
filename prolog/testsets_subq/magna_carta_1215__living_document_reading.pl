% ============================================================================
% CONSTRAINT STORY: magna_carta_1215__living_document_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-05-24
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_magna_carta_1215__living_document_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: magna_carta_1215__living_document_reading
 *   human_readable: Magna Carta Living-Document Interpretive Authority
 *   domain: legal/constitutional/historical
 *
 * SUMMARY:
 *   The living-document reading treats Magna Carta as an adaptive
 *   constitutional substrate: its clauses are authoritative not because their
 *   1215 meaning is fixed, but because successive interpreters have used them
 *   to articulate due process, rule of law, and rights against arbitrary
 *   power. Precedential accumulation is itself constitutional development;
 *   original meaning is a starting point that interpretive tradition may
 *   legitimately supersede. The constraint is the authority structure that
 *   stabilizes this practice across courts, legislatures, and claimants.
 *
 * KEY AGENTS:
 *   - appellate_judiciary: agenda setter and institutional beneficiary (institutional/constrained) - administers interpretive authority and accrues institutional capital
 *   - rights_claimants: beneficiary (moderate/constrained) - receive expanded protections but depend on judicial access
 *   - original_meaning_litigants: payer (moderate/constrained) - bear reliance and defeat costs when precedent supersedes text
 *   - democratic_legislatures: payer (organized/constrained) - lose policy authority to judicial interpretation
 *   - legal_historians: analytical observer (analytical/analytical) - document and assess the charter's changing uses
 *   - non_litigant_public: excluded (powerless/constrained) - lives under the regime without direct interpretive voice
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(magna_carta_1215__living_document_reading, 0.48).
domain_priors:suppression_score(magna_carta_1215__living_document_reading, 0.35).
domain_priors:theater_ratio(magna_carta_1215__living_document_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(magna_carta_1215__living_document_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(magna_carta_1215__living_document_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(magna_carta_1215__living_document_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(magna_carta_1215__living_document_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(magna_carta_1215__living_document_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(magna_carta_1215__living_document_reading, tangled_rope).
narrative_ontology:human_readable(magna_carta_1215__living_document_reading, "Magna Carta Living-Document Interpretive Authority").
narrative_ontology:topic_domain(magna_carta_1215__living_document_reading, "legal/constitutional/historical").

domain_priors:requires_active_enforcement(magna_carta_1215__living_document_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(magna_carta_1215__living_document_reading, 'f87f76ca-957f-4217-9968-4db96c59e97d').
narrative_ontology:cs_kernel_codification('f87f76ca-957f-4217-9968-4db96c59e97d', fixed_text).
narrative_ontology:cs_authority_grounding('f87f76ca-957f-4217-9968-4db96c59e97d', lineage).
narrative_ontology:cs_interpretation_layer_present('f87f76ca-957f-4217-9968-4db96c59e97d').
narrative_ontology:cs_reading_relation('f87f76ca-957f-4217-9968-4db96c59e97d', magna_carta_1215__baronial_privilege_reading, coexists_with).
narrative_ontology:cs_reading_relation('f87f76ca-957f-4217-9968-4db96c59e97d', magna_carta_1215__universal_rights_reading, coexists_with).
narrative_ontology:cs_axiom('f87f76ca-957f-4217-9968-4db96c59e97d', foundational, interpretive_tradition_supersedes_original_meaning).
narrative_ontology:cs_axiom_status(interpretive_tradition_supersedes_original_meaning, holdable).
narrative_ontology:cs_axiom_grounding('f87f76ca-957f-4217-9968-4db96c59e97d', interpretive_tradition_supersedes_original_meaning, conventional).
narrative_ontology:cs_axiom('f87f76ca-957f-4217-9968-4db96c59e97d', secondary, precedential_accumulation_is_constitutional_development).
narrative_ontology:cs_axiom_status(precedential_accumulation_is_constitutional_development, holdable).
narrative_ontology:cs_axiom_grounding('f87f76ca-957f-4217-9968-4db96c59e97d', precedential_accumulation_is_constitutional_development, conventional).
narrative_ontology:cs_created_at('f87f76ca-957f-4217-9968-4db96c59e97d', '').
narrative_ontology:cs_kernel_id(magna_carta_1215__living_document_reading, magna_carta_1215).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(magna_carta_1215__living_document_reading, appellate_judiciary).
narrative_ontology:constraint_beneficiary(magna_carta_1215__living_document_reading, rights_claimants).
narrative_ontology:constraint_victim(magna_carta_1215__living_document_reading, original_meaning_litigants).
narrative_ontology:constraint_victim(magna_carta_1215__living_document_reading, democratic_legislatures).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets Magna Carta as an adaptive constitutional substrate and develops doctrine through precedent. It sets the terms of constitutional meaning, accumulates institutional authority, and can update the charter's operative content without formal amendment. Exit from the role means leaving the bench, but the institution persists and continues to exercise the interpretive authority.
narrative_ontology:constraint_stakeholder(magna_carta_1215__living_document_reading, appellate_judiciary, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(magna_carta_1215__living_document_reading, appellate_judiciary, beneficiary).

% Seek protection under evolving interpretations of due process, rule of law, and rights against arbitrary power. They benefit when courts expand the charter's modern reach, but they depend on judicial access, standing, and legal representation; they cannot directly enact the interpretation they seek.
narrative_ontology:constraint_stakeholder(magna_carta_1215__living_document_reading, rights_claimants, beneficiary,
    moderate, biographical, constrained, national).

% Argue that Magna Carta's authority rests on its original meaning and that later interpretation cannot legitimately displace the text's historical settlement. They bear reliance costs when precedent supersedes original meaning, and their correction path runs through difficult amendment or legislative override.
narrative_ontology:constraint_stakeholder(magna_carta_1215__living_document_reading, original_meaning_litigants, payer,
    moderate, biographical, constrained, national).

% Enact policies that may be displaced or reframed by living-document interpretation. They lose policy authority when courts update constitutional meaning, and their available responses include constitutional amendment, court-curbing measures, or adjusting legislation to anticipated judicial doctrine, all of which are costly.
narrative_ontology:constraint_stakeholder(magna_carta_1215__living_document_reading, democratic_legislatures, payer,
    organized, generational, constrained, national).

% Document how Magna Carta's clauses have been invoked, reinterpreted, and repurposed across centuries. They assess whether modern readings are continuous with historical usage or constructive departures, but they do not directly collect from or bear the costs of the interpretive arrangement.
narrative_ontology:constraint_stakeholder(magna_carta_1215__living_document_reading, legal_historians, observer,
    analytical, generational, analytical, global).

% Lives under the constitutional order shaped by Magna Carta interpretation but rarely has the legal resources, standing, or expertise to participate in interpretive contestation. Its interests are mediated by courts and legislatures, and its objections are seldom heard directly in the forum that updates the charter's meaning.
narrative_ontology:constraint_stakeholder(magna_carta_1215__living_document_reading, non_litigant_public, excluded,
    powerless, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(magna_carta_1215__living_document_reading, appellate_judiciary).
narrative_ontology:fixing_cost_class(magna_carta_1215__living_document_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, authoritative text and an institutional process for adapting inherited legal commitments to new conditions without requiring formal amendment at every step; it coordinates courts, legislators, and claimants around a common constitutional vocabulary.
% TRANSFER_FUNCTION: Moves interpretive authority and policy discretion from the enacted text and legislative majority to appellate courts and legal interpreters; in return, rights claimants receive access to updated protections, while payers bear reliance and democratic-authority costs.
% ABSENT_VOICES: The excluded seat is the non-litigant public: it lives under the rights regime but lacks the legal resources and standing to participate in interpretive contestation. Original-meaning claimants and democratic legislatures are present as payers, but the baronial and popular-sovereignty objections to judge-mediated updating are not directly represented at the interpretive table.
% DISAPPEARANCE_RATIONALE: If living-document authority over Magna Carta vanished, a significant stream of due-process and rule-of-law precedent would lose its symbolic anchor; courts would either retreat to original meaning or shift to other constitutional texts, and rights claimants, legislatures, and the judiciary would all have to reorganize their strategies.
% FOUNDING_PROBLEM: How can a thirteenth-century feudal charter furnish durable constitutional authority for a modern order whose social conditions, rights vocabulary, and institutions the drafters could not have anticipated?
% FOUNDING_PROBLEM_CORROBORATION: Legal historians and comparative constitutional scholars outside the judicial beneficiary set attest that Magna Carta's modern force is largely constructive and adaptive; no baronial or originalist authority accepts the living-document premise, which is itself part of the contest.
narrative_ontology:disappearance_verdict(magna_carta_1215__living_document_reading, world_rearranges).
narrative_ontology:founding_problem_status(magna_carta_1215__living_document_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(magna_carta_1215__living_document_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(magna_carta_1215__living_document_reading, 'none', 1).
narrative_ontology:epsilon_provenance(magna_carta_1215__living_document_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(magna_carta_1215__living_document_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(magna_carta_1215__living_document_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(magna_carta_1215__living_document_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.48 because interpretive authority transfers policy discretion to courts while also producing genuine rights coordination. Suppression is 0.35 because alternatives such as originalism, amendment, and legislative response remain available but are costly. Theater is 0.30 because Magna Carta's symbolic invocation often exceeds its operative doctrinal work. Accessibility collapse is 0.45 and resistance is 0.55, reflecting a dominant but contested reading. The measurement grid is shared across all tracked metrics at 1215, 1300, 1628, 1776, 1868, 1948, and 2026.
 *
 * PERSPECTIVAL GAP:
 *   From the appellate judiciary seat, the practice is coordination: it resolves hard cases, maintains continuity, and protects rights. From the payer seats, the same practice is extraction: authority moves away from the enacted text, reliance interests, and legislative majority. Rights claimants sit between: they receive protection but only through judicial mediation.
 *
 * DIRECTIONALITY LOGIC:
 *   The appellate judiciary is agenda setter and beneficiary, positioned near the beneficiary end because it administers and gains authority from the arrangement. Rights claimants are beneficiaries but constrained by access and standing, so they sit below the midpoint. Original-meaning litigants and democratic legislatures are payers near the target end: they bear the costs of superseded text and displaced policy. The excluded public is outside the direct transfer, and legal historians occupy an analytical seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents mistaking the living-document reading for pure coordination or pure extraction. It has a real coordination function: a shared text, stable expectations, and rights articulation. It also has asymmetric extraction: interpretive authority and policy discretion concentrate in courts, while losers bear reliance and democratic costs. Tangled rope captures both. If the coordination function atrophied and only judicial authority remained, theater and extraction would rise toward piton or snare; if extraction were absent, it would be rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the declared readings of the Magna Carta kernel located?',
    'Compare each reading''s referent for ''free men'', its account of the charter''s authority, and its rule for who may update meaning, against the same 1215 text and subsequent precedents.',
    'If the disagreement is only about historical meaning, the readings can coexist as layers; if it is about interpretive authority, the living-document reading structurally displaces originalist control.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure for the living-document reading of kernel magna_carta_1215; sibling readings are baronial_privilege_reading and universal_rights_reading.').

omega_variable(
    interpretive_authority_capture,
    'Does living-document interpretation primarily coordinate rights protection or transfer policy authority to the judiciary?',
    'Compare rights outcomes and invalidation rates across judicial and legislative pathways; examine whether judicial updates track or displace majoritarian preferences.',
    'If capture dominates, the constraint''s extraction rises toward snare; if coordination dominates, it sits closer to rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(interpretive_authority_capture, empirical, 'Whether precedential accumulation is public coordination or judicial authority capture.').

omega_variable(
    reliance_cost_on_original_meaning,
    'How much reliance cost falls on agents who ordered their affairs around the charter''s original meaning?',
    'Review cases where expanded interpretation defeated settled expectations; measure the magnitude and distribution of those losses.',
    'Higher reliance cost strengthens the payer seats and raises effective extraction; lower cost weakens the victim structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reliance_cost_on_original_meaning, empirical, 'Magnitude of reliance losses imposed by superseding original meaning.').

omega_variable(
    democratic_correction_path,
    'Are legislative or amendment responses to judicial interpretation practically available?',
    'Assess amendment difficulty, court-curbing proposals, and legislative override mechanisms.',
    'If correction is practically foreclosed, suppression and extraction rise; if available, the constraint remains more coordinative.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(democratic_correction_path, empirical, 'Availability of democratic correction to living-document interpretation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(magna_carta_1215__living_document_reading, 1215, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(magn_tr_t1215, magna_carta_1215__living_document_reading, theater_ratio, 1215, 0.05).
narrative_ontology:measurement(magn_tr_t1300, magna_carta_1215__living_document_reading, theater_ratio, 1300, 0.1).
narrative_ontology:measurement(magn_tr_t1628, magna_carta_1215__living_document_reading, theater_ratio, 1628, 0.18).
narrative_ontology:measurement(magn_tr_t1776, magna_carta_1215__living_document_reading, theater_ratio, 1776, 0.22).
narrative_ontology:measurement(magn_tr_t1868, magna_carta_1215__living_document_reading, theater_ratio, 1868, 0.26).
narrative_ontology:measurement(magn_tr_t1948, magna_carta_1215__living_document_reading, theater_ratio, 1948, 0.28).
narrative_ontology:measurement(magn_tr_t2026, magna_carta_1215__living_document_reading, theater_ratio, 2026, 0.3).

% Extraction over time
narrative_ontology:measurement(magn_be_t1215, magna_carta_1215__living_document_reading, base_extractiveness, 1215, 0.18).
narrative_ontology:measurement(magn_be_t1300, magna_carta_1215__living_document_reading, base_extractiveness, 1300, 0.24).
narrative_ontology:measurement(magn_be_t1628, magna_carta_1215__living_document_reading, base_extractiveness, 1628, 0.31).
narrative_ontology:measurement(magn_be_t1776, magna_carta_1215__living_document_reading, base_extractiveness, 1776, 0.36).
narrative_ontology:measurement(magn_be_t1868, magna_carta_1215__living_document_reading, base_extractiveness, 1868, 0.41).
narrative_ontology:measurement(magn_be_t1948, magna_carta_1215__living_document_reading, base_extractiveness, 1948, 0.45).
narrative_ontology:measurement(magn_be_t2026, magna_carta_1215__living_document_reading, base_extractiveness, 2026, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(magn_su_t1215, magna_carta_1215__living_document_reading, suppression_requirement, 1215, 0.3).
narrative_ontology:measurement(magn_su_t1300, magna_carta_1215__living_document_reading, suppression_requirement, 1300, 0.32).
narrative_ontology:measurement(magn_su_t1628, magna_carta_1215__living_document_reading, suppression_requirement, 1628, 0.38).
narrative_ontology:measurement(magn_su_t1776, magna_carta_1215__living_document_reading, suppression_requirement, 1776, 0.4).
narrative_ontology:measurement(magn_su_t1868, magna_carta_1215__living_document_reading, suppression_requirement, 1868, 0.42).
narrative_ontology:measurement(magn_su_t1948, magna_carta_1215__living_document_reading, suppression_requirement, 1948, 0.38).
narrative_ontology:measurement(magn_su_t2026, magna_carta_1215__living_document_reading, suppression_requirement, 2026, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(magna_carta_1215__living_document_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(magna_carta_1215__living_document_reading, baronial_privilege_reading).
narrative_ontology:affects_constraint(magna_carta_1215__living_document_reading, universal_rights_reading).

% DUAL FORMULATION NOTE:
% The Magna Carta kernel decomposes into readings that share one text but differ in interpretive authority and in the referent of 'free men'. The living-document reading treats the text as an adaptive constitutional substrate; sibling readings fix original meaning or extend universal rights. The readings are linked because each cites the same clauses while disputing what those clauses authorize.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
