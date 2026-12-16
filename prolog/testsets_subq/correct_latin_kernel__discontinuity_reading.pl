% ============================================================================
% CONSTRAINT STORY: correct_latin_kernel__discontinuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_correct_latin_kernel__discontinuity_reading, []).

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
 *   constraint_id: correct_latin_kernel__discontinuity_reading
 *   human_readable: Correct Latin as Two Systems: Classical and Medieval Latin
 *   domain: historical_linguistics/philology/intellectual_history
 *
 * SUMMARY:
 *   This story concerns the normative arrangement that defines correct Latin
 *   and administers it: the grammar-school and university apparatus, the
 *   curial and liturgical offices, the editorial conventions of textual
 *   criticism, and the classical-philological profession that evaluates
 *   Latinity. The interval runs from the Carolingian reform (time 0 = 800 CE)
 *   to the present (time 1200 = 2000 CE), one unit per year. This constraint
 *   instantiates the discontinuity reading of the correct_latin_kernel:
 *   Classical Latin and Medieval Latin are distinct systems, not one system
 *   in decline, and because only texts survive, reconstructing the earlier
 *   system from the later record is a matter of reoccupying the symbols with
 *   a reconstructed grammar rather than reading continuity off the surface.
 *   The reading does not deny transmission; it denies that transmission of
 *   texts is transmission of one grammatical system, and it treats the
 *   corruption narrative as a norm imposed by the institutions that
 *   administer the Classical standard. Only this reading is authored here:
 *   the continuity and hybrid readings are other constraints in the same
 *   family, linked through network.affects_constraints, and the location of
 *   the disagreement is recorded in the kernel_disagreement_location omega
 *   rather than folded into these metrics.
 *
 * KEY AGENTS:
 *   - humanist_grammarians: administrators of the standard, mobile, collect standing from it
 *   - modern_textual_editors: reconstruct the texts, constrained by the apparatus they inherited
 *   - ecclesiastical_latin_authorities: institutional beneficiary and itself bound by the standard
 *   - classicist_philologists: beneficiaries holding the evaluative authority
 *   - medieval_latinists: payers of the hierarchy who also collect from the split they contest
 *   - medieval_latin_scribes_and_authors: trapped payers, known only through corrected texts
 *   - grammar_school_students: powerless payers under the credentialing gate
 *   - women_religious_latin_authors: excluded from the conversation that fixed usage
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(correct_latin_kernel__discontinuity_reading, 0.71).
domain_priors:suppression_score(correct_latin_kernel__discontinuity_reading, 0.5).
domain_priors:theater_ratio(correct_latin_kernel__discontinuity_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(correct_latin_kernel__discontinuity_reading, extractiveness, 0.71).
narrative_ontology:constraint_metric(correct_latin_kernel__discontinuity_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(correct_latin_kernel__discontinuity_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(correct_latin_kernel__discontinuity_reading, accessibility_collapse, 0.66).
narrative_ontology:constraint_metric(correct_latin_kernel__discontinuity_reading, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(correct_latin_kernel__discontinuity_reading, tangled_rope).
narrative_ontology:human_readable(correct_latin_kernel__discontinuity_reading, "Correct Latin as Two Systems: Classical and Medieval Latin").
narrative_ontology:topic_domain(correct_latin_kernel__discontinuity_reading, "historical_linguistics/philology/intellectual_history").

domain_priors:requires_active_enforcement(correct_latin_kernel__discontinuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(correct_latin_kernel__discontinuity_reading, '8cceeb8d-c88f-41f9-b692-1ef53b339e1a').
narrative_ontology:cs_kernel_codification('8cceeb8d-c88f-41f9-b692-1ef53b339e1a', fixed_text).
narrative_ontology:cs_authority_grounding('8cceeb8d-c88f-41f9-b692-1ef53b339e1a', lineage).
narrative_ontology:cs_interpretation_layer_present('8cceeb8d-c88f-41f9-b692-1ef53b339e1a').
narrative_ontology:cs_reading_relation('8cceeb8d-c88f-41f9-b692-1ef53b339e1a', correct_latin_kernel__continuity_reading, forecloses).
narrative_ontology:cs_reading_relation('8cceeb8d-c88f-41f9-b692-1ef53b339e1a', correct_latin_kernel__hybrid_reading, influences).
narrative_ontology:cs_axiom('8cceeb8d-c88f-41f9-b692-1ef53b339e1a', foundational, shared_morphology_does_not_imply_system_identity).
narrative_ontology:cs_axiom_status(shared_morphology_does_not_imply_system_identity, holdable).
narrative_ontology:cs_axiom_grounding('8cceeb8d-c88f-41f9-b692-1ef53b339e1a', shared_morphology_does_not_imply_system_identity, empirically_contingent).
narrative_ontology:cs_axiom('8cceeb8d-c88f-41f9-b692-1ef53b339e1a', foundational, reconstruction_from_texts_is_symbolic_reoccupation).
narrative_ontology:cs_axiom_status(reconstruction_from_texts_is_symbolic_reoccupation, holdable).
narrative_ontology:cs_axiom_grounding('8cceeb8d-c88f-41f9-b692-1ef53b339e1a', reconstruction_from_texts_is_symbolic_reoccupation, conventional).
narrative_ontology:cs_axiom('8cceeb8d-c88f-41f9-b692-1ef53b339e1a', secondary, medieval_deviation_is_error).
narrative_ontology:cs_axiom_status(medieval_deviation_is_error, overridden).
narrative_ontology:cs_axiom_grounding('8cceeb8d-c88f-41f9-b692-1ef53b339e1a', medieval_deviation_is_error, empirically_contingent).
narrative_ontology:cs_reference_frame('8cceeb8d-c88f-41f9-b692-1ef53b339e1a', classical_register_as_discrete_system).
narrative_ontology:cs_drift_state('8cceeb8d-c88f-41f9-b692-1ef53b339e1a', contemporary_digital_philology, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('8cceeb8d-c88f-41f9-b692-1ef53b339e1a', '').
narrative_ontology:cs_kernel_id(correct_latin_kernel__discontinuity_reading, correct_latin_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(correct_latin_kernel__discontinuity_reading, classicist_philologists).
narrative_ontology:constraint_beneficiary(correct_latin_kernel__discontinuity_reading, ecclesiastical_latin_authorities).
narrative_ontology:constraint_beneficiary(correct_latin_kernel__discontinuity_reading, humanist_grammarians).
narrative_ontology:constraint_victim(correct_latin_kernel__discontinuity_reading, medieval_latin_scribes_and_authors).
narrative_ontology:constraint_victim(correct_latin_kernel__discontinuity_reading, medieval_latinists).
narrative_ontology:constraint_victim(correct_latin_kernel__discontinuity_reading, grammar_school_students).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(correct_latin_kernel__discontinuity_reading, medieval_latinists).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Codified the Classical norm in grammars, lexicons, and style manuals from the fifteenth century onward and installed it in the school curriculum. They decide which forms count as Latin and which as barbarisms, and they collect students, patronage, and professional standing from that authority. The standard travels with them between courts, universities, and printing houses, so their own position is not tied to any one institution.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__discontinuity_reading, humanist_grammarians, agenda_setter,
    organized, generational, mobile, continental).

% Reconstruct medieval texts from manuscripts, deciding at each variant whether the transmitted form is an error to be emended or the author's usage. Their apparatus conventions, referees, and citation economy all presume a Classical reference grammar, so they administer the standard even while recovering what it does not describe. Their productions become the base from which later readers see the medieval text.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__discontinuity_reading, modern_textual_editors, agenda_setter,
    organized, generational, constrained, global).

% The curial and liturgical offices that administer normative Latin in the Church, with authority over liturgy, canon law, and doctrinal formulation. They inherited the Classical standard as their own legitimacy language and were its most consequential patron. They are also bound by it: the rite's identity is fused with the language, so the seat collects authority and cannot set the standard down without ceasing to be what it is, and it now maintains a form few of the faithful can read.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__discontinuity_reading, ecclesiastical_latin_authorities, beneficiary,
    institutional, civilizational, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(correct_latin_kernel__discontinuity_reading, ecclesiastical_latin_authorities, agenda_setter).

% Study the Classical corpus and train the teachers who transmit it. They hold the chairs, the journals, and the evaluative authority that decides what counts as a Latin text worth editing. They mostly meet the medieval material as a source of variants to be judged, and they can move between institutions because the prestige of the standard travels with their subject.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__discontinuity_reading, classicist_philologists, beneficiary,
    organized, generational, mobile, continental).

% Work on the medieval corpus and have built their own dictionaries, journals, and commissions because the Classical apparatus does not describe their material. They pay: the field is small, the texts are judged derivative, and hiring is measured against a standard they do not accept. They also collect from the split, since the distinctness of the corpus is what justifies their discipline. Leaving means changing subject, not changing employer.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__discontinuity_reading, medieval_latinists, payer,
    moderate, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(correct_latin_kernel__discontinuity_reading, medieval_latinists, beneficiary).

% The notaries, monks, nuns, schoolmasters, chroniclers, and poets who actually wrote the Latin of the medieval centuries, with its own spelling conventions, constructions, and lexical innovations. They had no seat in the later conversation that judged them, and they are known only through manuscripts the standard has already corrected. They bear the extraction as devaluation: their competence is described as decline and their work survives as material to be emended, and they cannot leave the judgment or answer it.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__discontinuity_reading, medieval_latin_scribes_and_authors, payer,
    powerless, biographical, trapped, regional).

% Taught to compose in a grammar they do not speak and tested on their distance from a norm fixed centuries earlier. They bear the daily cost of the standard in drill and correction, and they fail when they reproduce the forms they actually read in the texts they are given. The school's credentialing function bounds their exit: the examination is the gate to the professions that the standard underwrites.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__discontinuity_reading, grammar_school_students, payer,
    powerless, immediate, constrained, national).

% Women who wrote Latin in monastic settings and whose texts were transmitted through the same filter with less institutional protection: judged enthusiastic or ungrammatical, frequently anonymous, and rarely admitted to the canon of authors whose usage defines the standard. They would have argued for a wider tolerance of variation, but they were never in the conversation, and their exclusion was not argued for; it was a consequence of who was permitted to define usage.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__discontinuity_reading, women_religious_latin_authors, excluded,
    powerless, biographical, trapped, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(correct_latin_kernel__discontinuity_reading, classicist_philologists).
narrative_ontology:fixing_cost_class(correct_latin_kernel__discontinuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared reference code that makes a millennium of European texts mutually transmissible: a common orthography, morphology, and lexicon for liturgy, law, diplomacy, and scholarship, so that what was written in one century can be copied, read, and argued over in another.
% TRANSFER_FUNCTION: Moves authority, teaching posts, prestige, and patronage from the broad community of Latin users toward the institutions that administer the canonical standard, while recoding the labor of medieval writers as error rather than production.
% ABSENT_VOICES: The medieval writers themselves cannot answer: they are in the record only as the standard has already filtered and corrected them. Women religious authors are absent from the canonical list of usage-setting authors, and speakers of the vernaculars who used Latin as a second register are outside the scholarly conversation entirely.
% DISAPPEARANCE_RATIONALE: If the Classical reference standard vanished overnight, the editorial apparatus would have to be rebuilt: emendation conventions, school curricula, the curia's liturgical authority, and the prestige economy of classics departments all rest on it. Medieval texts would be read without the presumption of corruption and the profession that administers the standard would lose its evaluative monopoly. What would not change is the material fact that only texts survive; reconstruction from symbols would continue under whatever norm replaced it.
% FOUNDING_PROBLEM: From the Carolingian reform onward, Latin letters needed a single intelligible standard: regional usages and the drift of spoken Romance left the inherited texts unstable, the liturgy variable, and the schools without a common grammar. The arrangement was built to restore one Latin that could be taught, copied, and read across Europe.
% FOUNDING_PROBLEM_CORROBORATION: The curia attests the problem as live, since it still maintains Latin as a normative language. Medieval Latinists and linguistic historians attest from outside the beneficiary set that the communicative problem was solved long ago and that the standard now serves curatorial and professional functions. No medieval witness can corroborate anything here: the record one would consult is the arrangement's own output.
narrative_ontology:disappearance_verdict(correct_latin_kernel__discontinuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(correct_latin_kernel__discontinuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(correct_latin_kernel__discontinuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(correct_latin_kernel__discontinuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(correct_latin_kernel__discontinuity_reading, 0.71, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(correct_latin_kernel__discontinuity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(correct_latin_kernel__discontinuity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(correct_latin_kernel__discontinuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high and rises across the interval because the standard's authority is decoupled from its descriptive adequacy for the medieval corpus, and the institutional apparatus that administers it grew with printing, schooling, and ecclesiastical centralization. Suppression is moderate and falls at the end because enforcement capacity declined as scholarship and education vernacularized; its earlier rise tracks the humanist curriculum and the confessional use of Latin. Theater rises through the early modern period not because the standard became false but because a growing share of Latin activity became the performance of purity, in composition drill and Ciceronian imitation, after Latin ceased to be the language of daily scholarship; it falls somewhat in the last two centuries as philology reoriented toward description. The base_properties scalars are the values at the interval's end. All three series share one time grid, so no metric is sampled at a point where it was not authored.
 *
 * PERSPECTIVAL GAP:
 *   From the curial seat the standard is a gift of continuity: the same language carries the liturgy from Rome to the present, and reconstruction is a service to transmission. From the medievalist seat the same structure is a hierarchy: the corpus is read through a grammar that defines its own forms as departures, and the field's standing is measured by a standard it was formed to contest. From the scribe's seat there is no perspective in the record at all, only what the standard chose to keep. These are different positions over one constraint, not disagreements about facts, and the engine computes them from the declared roles, exit options, and power atoms.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary seats sit toward the low-d end: classicist philologists collect prestige and evaluative authority, humanist grammarians administer the norm, and the curia collects liturgical authority. The curia is a beneficiary that is itself bound, with identity-locked exit, so the derivation should not place it as far toward the beneficiary end as a mobile beneficiary. The payer seats sit toward the high end: the medieval scribes and authors are trapped and cannot answer, the students are constrained by credentials, and the medieval Latinists are constrained because their subject exists only under the standard that measures them, while their secondary collection from the split modulates them away from the full-target end. The derivation from declared beneficiary and victim data plus exit options should capture these differences; no directionality override is declared because none is needed.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement is not pure extraction: a shared written code really did make a millennium of texts transmissible, and the discontinuity reading depends on that transmission even while contesting the norm imposed on it. That is why the claim is hybrid coordination-and-extraction rather than extraction alone: the coordination story is not merely cover. The mandatrophic element is narrower. The Classical reference grammar's authority over medieval material has outlived its descriptive function, and the institutions administering it have not revised the kernel in response. Classifying the arrangement as pure coordination would hide the extraction; classifying it as pure extraction would hide that the medievalists' own objects are legible only through the code they criticize.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_disagreement_location,
    'Is the Classical and Medieval boundary a system boundary or a register continuum within one system?',
    'Quantitative comparison of annotated corpora across the boundary: the same morphological, syntactic, and lexical features measured in late Classical, late antique, and early medieval texts. A cline supports the continuity reading; clustering into two regimes supports this one.',
    'If a continuum, the distinctness premise fails and the measured extraction is closer to the inherent cost of one evolving standard; if two regimes, the extraction is the maintenance of a norm imposed across a system boundary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_disagreement_location, empirical, 'Where this reading and its siblings actually disagree: whether shared morphology implies shared system.').

omega_variable(
    symbolic_reoccupation_projection,
    'When a system is reconstructed from texts, how much of the recovered structure is constrained by the symbols and how much is projected by the reconstructor''s own Classical competence?',
    'Blind reconstruction trials: give editors unedited medieval manuscripts and compare their normalizations against the scribes'' attested practice, and compare reconstructions produced by readers trained in Classical versus medieval norms.',
    'High projection means the reconstruction partly produces the continuity evidence it claims to find, which raises the measured extraction and turns the circularity into an empirical question rather than a rhetorical one.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(symbolic_reoccupation_projection, conceptual, 'How much reconstructed Latin is read off the text and how much is supplied by the reconstructor.').

omega_variable(
    classical_filter_of_the_record,
    'How much of the surviving medieval corpus was normalized toward Classical norms by scribes, correctors, and editors before modern scholars saw it?',
    'Codicological comparison of variants across manuscript families, study of unedited manuscripts, and stemmatic analysis of correction layers.',
    'If the filter is heavy, the evidentiary base for continuity is itself a product of the arrangement and the suppression measure is understated: what is being measured is the norm''s output, mistaken for the language.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(classical_filter_of_the_record, empirical, 'Whether the surviving record has already been reshaped by the standard it is used to attest.').

omega_variable(
    discontinuity_as_description_or_devaluation,
    'Is describing Medieval Latin as a distinct system a descriptive claim, or does it carry an implicit demotion even when the describer rejects the corruption thesis?',
    'Compare how self-described discontinuity scholarship handles medieval texts in practice: whether medieval usages are treated as rule-governed or as deviations requiring comment.',
    'If distinctness is inseparable from demotion in practice, the reading reproduces the extraction it diagnoses, and the medievalist seat should compute as a target rather than a partial beneficiary.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(discontinuity_as_description_or_devaluation, preference, 'Whether the two-systems description can be held without evaluative ranking.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(correct_latin_kernel__discontinuity_reading, 0, 1200).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(corr_tr_t0, correct_latin_kernel__discontinuity_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(corr_tr_t200, correct_latin_kernel__discontinuity_reading, theater_ratio, 200, 0.24).
narrative_ontology:measurement(corr_tr_t400, correct_latin_kernel__discontinuity_reading, theater_ratio, 400, 0.32).
narrative_ontology:measurement(corr_tr_t600, correct_latin_kernel__discontinuity_reading, theater_ratio, 600, 0.4).
narrative_ontology:measurement(corr_tr_t800, correct_latin_kernel__discontinuity_reading, theater_ratio, 800, 0.5).
narrative_ontology:measurement(corr_tr_t1000, correct_latin_kernel__discontinuity_reading, theater_ratio, 1000, 0.55).
narrative_ontology:measurement(corr_tr_t1200, correct_latin_kernel__discontinuity_reading, theater_ratio, 1200, 0.45).

% Extraction over time
narrative_ontology:measurement(corr_be_t0, correct_latin_kernel__discontinuity_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(corr_be_t200, correct_latin_kernel__discontinuity_reading, base_extractiveness, 200, 0.52).
narrative_ontology:measurement(corr_be_t400, correct_latin_kernel__discontinuity_reading, base_extractiveness, 400, 0.57).
narrative_ontology:measurement(corr_be_t600, correct_latin_kernel__discontinuity_reading, base_extractiveness, 600, 0.63).
narrative_ontology:measurement(corr_be_t800, correct_latin_kernel__discontinuity_reading, base_extractiveness, 800, 0.72).
narrative_ontology:measurement(corr_be_t1000, correct_latin_kernel__discontinuity_reading, base_extractiveness, 1000, 0.75).
narrative_ontology:measurement(corr_be_t1200, correct_latin_kernel__discontinuity_reading, base_extractiveness, 1200, 0.71).

% Suppression requirement over time
narrative_ontology:measurement(corr_su_t0, correct_latin_kernel__discontinuity_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(corr_su_t200, correct_latin_kernel__discontinuity_reading, suppression_requirement, 200, 0.5).
narrative_ontology:measurement(corr_su_t400, correct_latin_kernel__discontinuity_reading, suppression_requirement, 400, 0.6).
narrative_ontology:measurement(corr_su_t600, correct_latin_kernel__discontinuity_reading, suppression_requirement, 600, 0.58).
narrative_ontology:measurement(corr_su_t800, correct_latin_kernel__discontinuity_reading, suppression_requirement, 800, 0.7).
narrative_ontology:measurement(corr_su_t1000, correct_latin_kernel__discontinuity_reading, suppression_requirement, 1000, 0.66).
narrative_ontology:measurement(corr_su_t1200, correct_latin_kernel__discontinuity_reading, suppression_requirement, 1200, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(correct_latin_kernel__discontinuity_reading, information_standard).
narrative_ontology:affects_constraint(correct_latin_kernel__discontinuity_reading, correct_latin_kernel__continuity_reading).
narrative_ontology:affects_constraint(correct_latin_kernel__discontinuity_reading, correct_latin_kernel__hybrid_reading).

% DUAL FORMULATION NOTE:
% The correct_latin_kernel family decomposes the colloquial claim that there is a correct Latin into structurally distinct readings, because the claim's epsilon varies with how system identity is assessed: under continuity the arrangement is largely coordination (a living standard evolving), under discontinuity it is coordination plus asymmetric extraction (a norm imposed across a system boundary), under hybrid it is layered by subsystem. By the epsilon-invariance principle these are separate constraints, not one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
