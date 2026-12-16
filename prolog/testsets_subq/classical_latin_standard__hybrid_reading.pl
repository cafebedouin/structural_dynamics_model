% ============================================================================
% CONSTRAINT STORY: classical_latin_standard__hybrid_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_classical_latin_standard__hybrid_reading, []).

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
 *   constraint_id: classical_latin_standard__hybrid_reading
 *   human_readable: Hybrid Latin Standard: Classical Norm with Legitimate Domain Exceptions
 *   domain: historical linguistics / philology / commitment systems
 *
 * SUMMARY:
 *   The hybrid Latin standard holds that correct Latin requires both fidelity
 *   to the Classical morphosyntactic norm and recognition that post-Classical
 *   Latin is legitimate in technical and ecclesiastical registers. It is the
 *   working standard of the institutions that still compose Latin: the
 *   Church's Latin offices, the technical nomenclature communities in botany,
 *   law, medicine, and astronomy, and the classical academy that certifies
 *   correctness. The interval spans five centuries from the humanist reform
 *   (t=0, 1520) through confessional consolidation and the gymnasium peak
 *   (t=300, 1820) to the present (t=500, 2020), by which point the Classical
 *   gate survives mainly as a credential while the domain exceptions carry
 *   almost all living use.
 *
 * KEY AGENTS:
 *   - technical_nomenclature_communities: institutional users and primary beneficiary (organized/mobile) â keep domain vocabulary while adopting Classical inflection
 *   - pontifical_latin_authority: agenda-setter and beneficiary (institutional/constrained) â certifies the standard and depends on it
 *   - academic_classical_philologists: agenda-setter and beneficiary (organized/constrained) â holds the correctness boundary
 *   - medieval_latin_corpus_scholars: beneficiary with payer exposure (moderate/constrained) â corpus legitimized, composition not
 *   - latin_learners_in_schools: primary target (powerless/constrained) â bear the credentialing labor
 *   - vernacular_influenced_latin_writers: target (moderate/constrained) â forms classified as barbarisms
 *   - living_latin_speakers: excluded (moderate/constrained) â fluent use not consulted
 *   - historical_linguists: analytical observer (analytical/analytical) â describes without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(classical_latin_standard__hybrid_reading, 0.45).
domain_priors:suppression_score(classical_latin_standard__hybrid_reading, 0.5).
domain_priors:theater_ratio(classical_latin_standard__hybrid_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(classical_latin_standard__hybrid_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(classical_latin_standard__hybrid_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(classical_latin_standard__hybrid_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(classical_latin_standard__hybrid_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(classical_latin_standard__hybrid_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(classical_latin_standard__hybrid_reading, tangled_rope).
narrative_ontology:human_readable(classical_latin_standard__hybrid_reading, "Hybrid Latin Standard: Classical Norm with Legitimate Domain Exceptions").
narrative_ontology:topic_domain(classical_latin_standard__hybrid_reading, "historical linguistics / philology / commitment systems").

domain_priors:requires_active_enforcement(classical_latin_standard__hybrid_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(classical_latin_standard__hybrid_reading, '73853cfa-7095-45fa-b7e4-c3ab5e27e8d2').
narrative_ontology:cs_kernel_codification('73853cfa-7095-45fa-b7e4-c3ab5e27e8d2', fixed_text).
narrative_ontology:cs_authority_grounding('73853cfa-7095-45fa-b7e4-c3ab5e27e8d2', lineage).
narrative_ontology:cs_interpretation_layer_present('73853cfa-7095-45fa-b7e4-c3ab5e27e8d2').
narrative_ontology:cs_reading_relation('73853cfa-7095-45fa-b7e4-c3ab5e27e8d2', classical_latin_standard__continuity_reading, coexists_with).
narrative_ontology:cs_reading_relation('73853cfa-7095-45fa-b7e4-c3ab5e27e8d2', classical_latin_standard__reconstruction_reading, influences).
narrative_ontology:cs_axiom('73853cfa-7095-45fa-b7e4-c3ab5e27e8d2', foundational, post_classical_domain_forms_are_legitimate_latin).
narrative_ontology:cs_axiom_status(post_classical_domain_forms_are_legitimate_latin, holdable).
narrative_ontology:cs_axiom_grounding('73853cfa-7095-45fa-b7e4-c3ab5e27e8d2', post_classical_domain_forms_are_legitimate_latin, instrumental).
narrative_ontology:cs_axiom('73853cfa-7095-45fa-b7e4-c3ab5e27e8d2', foundational, classical_morphosyntax_binds_all_registers).
narrative_ontology:cs_axiom_status(classical_morphosyntax_binds_all_registers, holdable).
narrative_ontology:cs_axiom_grounding('73853cfa-7095-45fa-b7e4-c3ab5e27e8d2', classical_morphosyntax_binds_all_registers, conventional).
narrative_ontology:cs_axiom('73853cfa-7095-45fa-b7e4-c3ab5e27e8d2', secondary, medieval_latin_wholly_illegitimate).
narrative_ontology:cs_axiom_status(medieval_latin_wholly_illegitimate, overridden).
narrative_ontology:cs_axiom_grounding('73853cfa-7095-45fa-b7e4-c3ab5e27e8d2', medieval_latin_wholly_illegitimate, conventional).
narrative_ontology:cs_reference_frame('73853cfa-7095-45fa-b7e4-c3ab5e27e8d2', classical_norm_with_domain_exceptions).
narrative_ontology:cs_drift_state('73853cfa-7095-45fa-b7e4-c3ab5e27e8d2', contemporary_post_vernacular_shift, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('73853cfa-7095-45fa-b7e4-c3ab5e27e8d2', '').
narrative_ontology:cs_kernel_id(classical_latin_standard__hybrid_reading, classical_latin_standard).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(classical_latin_standard__hybrid_reading, academic_classical_philologists).
narrative_ontology:constraint_beneficiary(classical_latin_standard__hybrid_reading, technical_nomenclature_communities).
narrative_ontology:constraint_beneficiary(classical_latin_standard__hybrid_reading, pontifical_latin_authority).
narrative_ontology:constraint_beneficiary(classical_latin_standard__hybrid_reading, medieval_latin_corpus_scholars).
narrative_ontology:constraint_victim(classical_latin_standard__hybrid_reading, latin_learners_in_schools).
narrative_ontology:constraint_victim(classical_latin_standard__hybrid_reading, vernacular_influenced_latin_writers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(classical_latin_standard__hybrid_reading, medieval_latin_corpus_scholars).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Publishes dictionaries, journals, and new Latin terms for modern objects, coining them from Classical roots and inflections while drawing on ecclesiastical usage. Its standing depends on Latin remaining a usable language of the Church, so it both certifies correctness and needs the standard to stay alive. It cannot walk away from Latin without giving up liturgy and institutional continuity.
narrative_ontology:constraint_stakeholder(classical_latin_standard__hybrid_reading, pontifical_latin_authority, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(classical_latin_standard__hybrid_reading, pontifical_latin_authority, beneficiary).

% Edit critical texts, set examination standards, review journals, and decide which post-Classical usages count as legitimate in which genres. They hold the boundary between a technical term and a barbarism. Their employment and authority rest on Latin remaining a credentialable discipline; leaving it means leaving their professional identity.
narrative_ontology:constraint_stakeholder(classical_latin_standard__hybrid_reading, academic_classical_philologists, agenda_setter,
    organized, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(classical_latin_standard__hybrid_reading, academic_classical_philologists, beneficiary).

% Botanists, jurists, physicians, and astronomers use Latin terms that must remain stable across centuries of literature. They follow Classical inflection for new names while keeping vocabulary inherited from post-Classical coinages. They can and increasingly do shift to English, so the standard has to remain useful to keep them.
narrative_ontology:constraint_stakeholder(classical_latin_standard__hybrid_reading, technical_nomenclature_communities, beneficiary,
    organized, generational, mobile, global).

% Study and edit the Latin of the medieval centuries. The standard admits their corpus as legitimate evidence in ecclesiastical and technical registers, but does not admit it as a model for composition. They gain scholarly standing from the admission while still working under the Classical gate whenever they write Latin themselves.
narrative_ontology:constraint_stakeholder(classical_latin_standard__hybrid_reading, medieval_latin_corpus_scholars, beneficiary,
    moderate, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(classical_latin_standard__hybrid_reading, medieval_latin_corpus_scholars, payer).

% Memorize paradigms, read Classical authors, and are graded against a standard that rewards Classical syntax while penalizing forms their religious or technical environments actually use. Their horizon is the degree or the ordination examination. They can leave Latin, but not without losing credentials other institutions require.
narrative_ontology:constraint_stakeholder(classical_latin_standard__hybrid_reading, latin_learners_in_schools, payer,
    powerless, biographical, constrained, national).

% Write Latin with syntax and spelling absorbed from their spoken languages. Their texts are catalogued as barbarous rather than heard as positions. They have no seat at the standard-setting table; their options are conforming, writing anonymously, or writing in the vernacular instead.
narrative_ontology:constraint_stakeholder(classical_latin_standard__hybrid_reading, vernacular_influenced_latin_writers, payer,
    moderate, biographical, constrained, regional).

% Converse and write in Latin today, in clubs and online circles. They would argue that a correctness standard should be answerable to fluent use, but they are not consulted: standard-setting runs through written institutions. Their usage is neither Classical nor ecclesiastical-technical, so it falls outside both canons.
narrative_ontology:constraint_stakeholder(classical_latin_standard__hybrid_reading, living_latin_speakers, excluded,
    moderate, biographical, constrained, regional).

% Reconstruct the actual history of the language and can show that the boundary between Classical and post-Classical is a continuum. They neither collect from nor pay the standard; they describe it. Their analyses are available to every seat but bind none.
narrative_ontology:constraint_stakeholder(classical_latin_standard__hybrid_reading, historical_linguists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(classical_latin_standard__hybrid_reading, academic_classical_philologists).
narrative_ontology:fixing_cost_class(classical_latin_standard__hybrid_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single written Latin code so that texts, technical names, and liturgical formulas remain mutually intelligible across two millennia and across disciplines that no longer share a spoken language.
% TRANSFER_FUNCTION: Moves legitimacy and credentialing authority from the broad community of Latin users to the institutions that certify correctness, and moves learners' labor into reproducing the standard; in return it delivers stable terminology to technical communities and continuity to the liturgy.
% ABSENT_VOICES: Living Latin speakers, who would argue that a correctness standard should answer to fluent use, and vernacular-influenced writers, who would contest the barbarism label. Both are outside the standard-setting conversation; they appear here as the excluded seat and the payer seat.
% DISAPPEARANCE_RATIONALE: If the standard vanished overnight, botanical and legal nomenclature would need a new anchor, liturgical texts would lose their reference grammar, university Latin credentials would become meaningless, and two millennia of texts would lose a common reading norm. The vocabulary might survive, but the norm that makes it inflectable and comparable would have to be rebuilt on vernacular or English foundations.
% FOUNDING_PROBLEM: After Latin ceased to be anyone's native language, a Republic of Letters spanning Europe and its colonies needed a stable written code that could carry technical reference and liturgical authority across centuries and regions.
% FOUNDING_PROBLEM_CORROBORATION: Technical nomenclature communities (botanical and legal codes) and the Church's liturgical offices attest the problem is still live from outside the philological academy; historians of science and living-Latin communities attest that the Classical gate has become a credentialing layer rather than the communication solution. No single benefiting institution's testimony is sufficient on its own.
narrative_ontology:disappearance_verdict(classical_latin_standard__hybrid_reading, world_rearranges).
narrative_ontology:founding_problem_status(classical_latin_standard__hybrid_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(classical_latin_standard__hybrid_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(classical_latin_standard__hybrid_reading, 'none', 1).
narrative_ontology:epsilon_provenance(classical_latin_standard__hybrid_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(classical_latin_standard__hybrid_reading_tests).
:- end_tests(classical_latin_standard__hybrid_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The authored claim is tangled_rope: the standard has a genuine coordination function (a shared code across two millennia) plus asymmetric delegitimation, and it requires active enforcement through examinations and editorial norms. The metrics are authored independently of that claim. Extractiveness is moderate (0.45) because the hybrid reading accommodates a large share of post-Classical use (liturgical, technical, legal vocabulary) while still excluding forms outside both canons. Suppression (0.50) is moderate because enforcement runs through examinations, editorial rejection, and liturgical regulation rather than coercion. Accessibility collapse (0.55) is moderate-high: within Latinity the Classical norm is hard to escape once accepted, but vernacular and living-Latin alternatives remain available outside it. Resistance (0.40) comes from living Latin communities and from writers whose forms are classified as barbarisms. Theater ratio (0.45) rises across the interval: terminology coinage and stylistic pedantry increasingly perform correctness for a shrinking community of fluent users. The temporal series run on one shared grid (0, 100, 200, 300, 400, 500) so every metric is authored at every point: extractiveness peaks with nineteenth-century credentialing and declines afterward, theater rises monotonically, and enforcement capacity rises to the gymnasium peak then decays.
 *
 * PERSPECTIVAL GAP:
 *   From the pontifical seat the standard is a service: it keeps a two-millennia corpus readable and gives the Church a language. From the learners' seat the same standard is a gate that prices their labor and penalizes forms their own communities use. From the living speakers' seat it is a written authority that will not answer to fluent use. From the philologists' seat it is the object and the source of their professional authority at once. The engine computes these seats separately from power, exit, and the beneficiary/victim declarations; this commentary does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The pontifical authority and the classical philologists sit near the beneficiary end: they set the standard, collect institutional authority from it, and face constrained exit because their standing is fused with Latin's survival. Technical nomenclature communities are beneficiaries with genuine exit (English), so the derivation should place them farther from the full-beneficiary end than the certifiers. Medieval corpus scholars sit near symmetric: their corpus gains legitimacy in the admitted registers while their own composition remains under the Classical gate. Learners and vernacular-influenced writers sit near the target end: they bear the labor and the delegitimation with constrained exit. Living Latin speakers are an excluded seat rather than a target of the standard's transfers, so their directionality is not a beneficiary/victim derivation at all.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (a shared written code after native speakers disappear) is still live for technical nomenclature and liturgy, but the Classical gate's function has shifted from communication toward certification. The hybrid reading is exactly the accommodation that keeps the constraint from being classified as pure extraction: it delivers real coordination (stable technical reference, liturgical continuity) while the delegitimation rides on the same structure. Remove the domain exceptions and the constraint becomes pure extraction for the ecclesiastical and technical users; remove the Classical gate and it becomes pure coordination for learners. The authored metrics describe the actual hybrid as substantially tangled rather than at either pole. The fixing cost is prohibitive for the certifying institutions because the corpus dependency runs both ways: they cannot abandon the code without losing the texts it makes readable.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_position_hybrid,
    'This constraint is one reading (hybrid_reading) of the classical_latin_standard kernel: how does its legitimacy boundary differ from the continuity and reconstruction readings?',
    'Compare with sibling constraints classical_latin_standard__continuity_reading and classical_latin_standard__reconstruction_reading once all three are compiled; the disagreement is located at the normative status of post-Classical forms, not at the Classical morphosyntactic core.',
    'If the continuity reading is correct, this reading''s suppression is over-measured because nothing is excluded that practice would not exclude; if the reconstruction reading is correct, it is under-measured because the domain exceptions are themselves illegitimate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_position_hybrid, conceptual, 'Committer-axis position: hybrid reading of the classical Latin standard kernel.').

omega_variable(
    barbarism_boundary_location,
    'Where exactly does the hybrid boundary fall between legitimate post-Classical development and barbarism, and is it stable across genres?',
    'Corpus comparison of what ecclesiastical and technical Latinists actually write against what Classical grammars and ecclesiastical style guides approve; check whether the same form is legitimate in liturgy and a barbarism in Cicero imitation.',
    'A boundary that shifts with genre would mean the constraint is really several standards; a stable boundary would support the single hybrid standard.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(barbarism_boundary_location, empirical, 'Location and stability of the legitimate-development versus barbarism boundary.').

omega_variable(
    suppression_internalization,
    'Is the moderate suppression structural (examinations, editorial norms, liturgical regulation) or internalized (learners policing their own Latin)?',
    'Post-reform trajectory: if learners continue self-censoring after credential requirements relax, the suppression is internalized.',
    'If internalized, the effective suppression is higher than the structural measure and the constraint persists after the institutions change.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_internalization, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    beneficiary_genuineness,
    'Do the technical and ecclesiastical users genuinely coordinate on a shared code, or do they primarily collect institutional prestige from a norm that no longer serves communication?',
    'Measure actual cross-domain citation and comprehension: can a botanist read a canon law text, can a liturgist read a taxonomic description?',
    'If comprehension is low, the coordination function is mostly a legitimacy claim and the arrangement is extraction wearing a code.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_genuineness, empirical, 'Whether the standard''s coordination function is genuine or a legitimacy shell.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(classical_latin_standard__hybrid_reading, 0, 500).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clas_tr_t0, classical_latin_standard__hybrid_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(clas_tr_t100, classical_latin_standard__hybrid_reading, theater_ratio, 100, 0.16).
narrative_ontology:measurement(clas_tr_t200, classical_latin_standard__hybrid_reading, theater_ratio, 200, 0.24).
narrative_ontology:measurement(clas_tr_t300, classical_latin_standard__hybrid_reading, theater_ratio, 300, 0.34).
narrative_ontology:measurement(clas_tr_t400, classical_latin_standard__hybrid_reading, theater_ratio, 400, 0.41).
narrative_ontology:measurement(clas_tr_t500, classical_latin_standard__hybrid_reading, theater_ratio, 500, 0.45).

% Extraction over time
narrative_ontology:measurement(clas_be_t0, classical_latin_standard__hybrid_reading, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(clas_be_t100, classical_latin_standard__hybrid_reading, base_extractiveness, 100, 0.38).
narrative_ontology:measurement(clas_be_t200, classical_latin_standard__hybrid_reading, base_extractiveness, 200, 0.44).
narrative_ontology:measurement(clas_be_t300, classical_latin_standard__hybrid_reading, base_extractiveness, 300, 0.52).
narrative_ontology:measurement(clas_be_t400, classical_latin_standard__hybrid_reading, base_extractiveness, 400, 0.49).
narrative_ontology:measurement(clas_be_t500, classical_latin_standard__hybrid_reading, base_extractiveness, 500, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(clas_su_t0, classical_latin_standard__hybrid_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(clas_su_t100, classical_latin_standard__hybrid_reading, suppression_requirement, 100, 0.4).
narrative_ontology:measurement(clas_su_t200, classical_latin_standard__hybrid_reading, suppression_requirement, 200, 0.52).
narrative_ontology:measurement(clas_su_t300, classical_latin_standard__hybrid_reading, suppression_requirement, 300, 0.62).
narrative_ontology:measurement(clas_su_t400, classical_latin_standard__hybrid_reading, suppression_requirement, 400, 0.56).
narrative_ontology:measurement(clas_su_t500, classical_latin_standard__hybrid_reading, suppression_requirement, 500, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(classical_latin_standard__hybrid_reading, identity_coordination).
narrative_ontology:affects_constraint(classical_latin_standard__hybrid_reading, classical_latin_standard__continuity_reading).
narrative_ontology:affects_constraint(classical_latin_standard__hybrid_reading, classical_latin_standard__reconstruction_reading).

% DUAL FORMULATION NOTE:
% This constraint is one of three readings of the classical_latin_standard kernel: classical_latin_standard__continuity_reading, classical_latin_standard__hybrid_reading (this file), and classical_latin_standard__reconstruction_reading. The readings share the Classical corpus as referent but differ in the normative status they assign to post-Classical forms, so their extractiveness values are authored independently and the family edges record mutual influence rather than identity.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
