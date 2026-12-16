% ============================================================================
% CONSTRAINT STORY: classical_latin_standard__reconstruction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_classical_latin_standard__reconstruction_reading, []).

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
 *   constraint_id: classical_latin_standard__reconstruction_reading
 *   human_readable: Humanist Classical Latin Standard (Philological Reconstruction Reading)
 *   domain: linguistic/cultural/institutional
 *
 * SUMMARY:
 *   Kernel classical_latin_standard - what makes Latin correct? This file
 *   instantiates the reconstruction reading: correct Latin is the Classical
 *   form, recoverable only by philological archaeology, requiring a
 *   discontinuous return to the textual sources and the rejection of medieval
 *   drift. It is a commitment system: the kernel is a fixed corpus, the
 *   authority claims lineage to antiquity, and an interpretive class
 *   (collators, editors, grammarians, schoolmasters) mediates it. The
 *   measured interval 1350-1650 spans the reading's consolidation, from
 *   Petrarch's program through Valla and Poliziano to print-driven
 *   standardization and the post-Tridentine liturgical reforms. The reading
 *   does genuine coordination work - a single supra-vernacular learned code
 *   and a method that really does recover corrupted passages - and it
 *   redistributes: practice-based competence becomes a text-based credential
 *   and a new gatekeeping class is installed. Its siblings
 *   (continuity_reading, hybrid_reading) are separate constraints with
 *   different beneficiary and victim sets; this file authors only the
 *   reconstruction reading, and its epsilon is not an average over the three.
 *
 * KEY AGENTS:
 *   - humanist_philological_elite: primary agenda-setter and beneficiary (organized / mobile) - administers the norm through editions, grammars, chairs, and curricula
 *   - medieval_latin_institutional_users: primary target (organized / constrained) - their competence is re-described as corruption
 *   - scholastic_university_faculty: secondary target (organized / constrained) - curriculum authority and technical vocabulary depreciated
 *   - roman_curia: dual-positioned institutional seat (institutional / constrained) - bears the textual critique, later adopts the standard
 *   - classical_edition_printers: beneficiary (moderate / mobile) - profits from authorized editions and schoolbooks
 *   - grammar_school_students: target with incidental benefit (powerless / constrained) - discipline now, credential later
 *   - women_humanists: excluded (powerless / constrained) - celebrated Latinity without a seat in the institutions that set the standard
 *   - modern_latin_philologists: analytical observer (analytical / analytical) - treats the whole tradition as historical variety
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(classical_latin_standard__reconstruction_reading, 0.72).
domain_priors:suppression_score(classical_latin_standard__reconstruction_reading, 0.78).
domain_priors:theater_ratio(classical_latin_standard__reconstruction_reading, 0.36).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(classical_latin_standard__reconstruction_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(classical_latin_standard__reconstruction_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(classical_latin_standard__reconstruction_reading, theater_ratio, 0.36).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(classical_latin_standard__reconstruction_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(classical_latin_standard__reconstruction_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(classical_latin_standard__reconstruction_reading, tangled_rope).
narrative_ontology:human_readable(classical_latin_standard__reconstruction_reading, "Humanist Classical Latin Standard (Philological Reconstruction Reading)").
narrative_ontology:topic_domain(classical_latin_standard__reconstruction_reading, "linguistic/cultural/institutional").

domain_priors:requires_active_enforcement(classical_latin_standard__reconstruction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(classical_latin_standard__reconstruction_reading, '9bc8ade4-704a-495e-b761-5154a38430f0').
narrative_ontology:cs_kernel_codification('9bc8ade4-704a-495e-b761-5154a38430f0', fixed_text).
narrative_ontology:cs_authority_grounding('9bc8ade4-704a-495e-b761-5154a38430f0', lineage).
narrative_ontology:cs_interpretation_layer_present('9bc8ade4-704a-495e-b761-5154a38430f0').
narrative_ontology:cs_reading_relation('9bc8ade4-704a-495e-b761-5154a38430f0', classical_latin_standard__continuity_reading, forecloses).
narrative_ontology:cs_reading_relation('9bc8ade4-704a-495e-b761-5154a38430f0', classical_latin_standard__hybrid_reading, influences).
narrative_ontology:cs_axiom('9bc8ade4-704a-495e-b761-5154a38430f0', foundational, classical_form_recovered_by_philology_is_normative).
narrative_ontology:cs_axiom_status(classical_form_recovered_by_philology_is_normative, holdable).
narrative_ontology:cs_axiom_grounding('9bc8ade4-704a-495e-b761-5154a38430f0', classical_form_recovered_by_philology_is_normative, conventional).
narrative_ontology:cs_axiom('9bc8ade4-704a-495e-b761-5154a38430f0', foundational, medieval_transmission_is_corruption).
narrative_ontology:cs_axiom_status(medieval_transmission_is_corruption, holdable).
narrative_ontology:cs_axiom_grounding('9bc8ade4-704a-495e-b761-5154a38430f0', medieval_transmission_is_corruption, empirically_contingent).
narrative_ontology:cs_reference_frame('9bc8ade4-704a-495e-b761-5154a38430f0', classical_corpus_normative_authority).
narrative_ontology:cs_drift_state('9bc8ade4-704a-495e-b761-5154a38430f0', contemporary_post_humanist_philology, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('9bc8ade4-704a-495e-b761-5154a38430f0', '').
narrative_ontology:cs_kernel_id(classical_latin_standard__reconstruction_reading, classical_latin_standard).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(classical_latin_standard__reconstruction_reading, humanist_philological_elite).
narrative_ontology:constraint_beneficiary(classical_latin_standard__reconstruction_reading, classical_edition_printers).
narrative_ontology:constraint_victim(classical_latin_standard__reconstruction_reading, medieval_latin_institutional_users).
narrative_ontology:constraint_victim(classical_latin_standard__reconstruction_reading, scholastic_university_faculty).
narrative_ontology:constraint_victim(classical_latin_standard__reconstruction_reading, roman_curia).
narrative_ontology:constraint_victim(classical_latin_standard__reconstruction_reading, grammar_school_students).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(classical_latin_standard__reconstruction_reading, grammar_school_students).
narrative_ontology:constraint_vindicates(classical_latin_standard__reconstruction_reading, philological_recovery_of_classical_texts).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Collates manuscripts, emends texts, compiles grammars and lexica, and holds the chairs and printing partnerships through which the Classical norm is taught. Its standing rests on demonstrated mastery of the recovered corpus, and its judgments become the criteria by which other people's Latin is measured. It can move between courts, universities, and presses, and it can always write in the approved style.
narrative_ontology:constraint_stakeholder(classical_latin_standard__reconstruction_reading, humanist_philological_elite, agenda_setter,
    organized, generational, mobile, continental).
narrative_ontology:stakeholder_secondary_role(classical_latin_standard__reconstruction_reading, humanist_philological_elite, beneficiary).

% Invests in editions, grammars, dictionaries, and schoolbooks keyed to the Classical norm. Earns as schools and institutions order authorized texts and as authors seek print to be legible to the learned public. Can print in whatever register sells - several also print medieval authors - so its exposure to the norm is commercial rather than constitutive.
narrative_ontology:constraint_stakeholder(classical_latin_standard__reconstruction_reading, classical_edition_printers, beneficiary,
    moderate, biographical, mobile, continental).

% Chancery clerks, notaries, preachers, chroniclers, and monastic teachers who compose in the received Latin of their institutions, a competence acquired by apprenticeship and use. After the humanist program their Latin is called barbarism: their works become less quotable, their credentials worth less, and they must retrain or be quietly set aside. They are constrained - the institutions that employ them are adopting the new standard.
narrative_ontology:constraint_stakeholder(classical_latin_standard__reconstruction_reading, medieval_latin_institutional_users, payer,
    organized, generational, constrained, continental).

% Teach and dispute in the technical Latin of the schools. Their curriculum authority, vocabulary, and texts are depreciated as humanist chairs are endowed beside them and their disputations are mocked. They can adopt the new style, retreat into theology, law, and medicine, or watch their students leave.
narrative_ontology:constraint_stakeholder(classical_latin_standard__reconstruction_reading, scholastic_university_faculty, payer,
    organized, biographical, constrained, regional).

% Administers liturgy, canon law, and the Vulgate in the received Latin, so it takes the humanist critique directly when Valla annotates the Donation of Constantine and Erasmus re-edits the New Testament. It is initially defensive - some humanists are censured - and later employs philologists to reform breviary, missal, and biblical text, adopting the standard it had paid to resist.
narrative_ontology:constraint_stakeholder(classical_latin_standard__reconstruction_reading, roman_curia, payer,
    institutional, civilizational, constrained, global).
narrative_ontology:stakeholder_secondary_role(classical_latin_standard__reconstruction_reading, roman_curia, agenda_setter).

% Acquire the norm by drill, memorization, and the rod in Latin schools. Access to further study, office, and the professions runs through mastery of the reconstructed standard, though most will never write like Cicero, so the standard defines their failure as much as their success.
narrative_ontology:constraint_stakeholder(classical_latin_standard__reconstruction_reading, grammar_school_students, payer,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(classical_latin_standard__reconstruction_reading, grammar_school_students, beneficiary).

% Some achieve celebrated Latinity in courts and convents and are praised as prodigies. They are barred from the universities, the chancery, and the chairs where the standard is administered and taught; their competence is admissible as ornament, not as authority. They have a stake in the definition of correctness but no seat in the conversation that sets it.
narrative_ontology:constraint_stakeholder(classical_latin_standard__reconstruction_reading, women_humanists, excluded,
    powerless, biographical, constrained, regional).

% Study the whole Latin tradition, classical and medieval, as historical varieties. From this seat the Classical standard is one stage of a continuous written tradition, and the humanist corruption narrative is an event to be explained rather than a fact to be assumed.
narrative_ontology:constraint_stakeholder(classical_latin_standard__reconstruction_reading, modern_latin_philologists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(classical_latin_standard__reconstruction_reading, humanist_philological_elite).
narrative_ontology:fixing_cost_class(classical_latin_standard__reconstruction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single supra-vernacular written code and a shared canon for scholarship, law, liturgy, and diplomacy across Latin Europe, together with a method (collation, emendation, grammatical description) for recovering texts corrupted in transmission and for teaching the code to new cohorts.
% TRANSFER_FUNCTION: Moves cultural authority and material patronage - teaching chairs, printing privileges, chancery and ecclesiastical posts - from the institutional users of the living Latin to the philologically credentialed elite, and moves the definition of competence itself: a practice-based skill becomes a text-based credential.
% ABSENT_VOICES: The medieval Latin authors and users themselves, whose works and competence are declared corrupt, have no seat in the debate that defines them; women are admitted as prodigies but barred from the chairs where the standard is administered; the vernacular descendants of Latin are not consulted at all.
% DISAPPEARANCE_RATIONALE: If the Classical norm and its enforcement vanished, the learned language would reorganize around the received register: liturgy, canon law, and the schools would keep their forms, printing would shift to them, the humanist chairs would lose their rationale, and the recovered classical corpus would become an antiquarian object rather than a normative one.
% FOUNDING_PROBLEM: By the fourteenth century written Latin had fragmented into many regional usages, the classical texts survived only in late copies with accumulated error, and there was no agreed norm for what counted as correct usage or as an authoritative text.
% FOUNDING_PROBLEM_CORROBORATION: The textual half is corroborated from outside the humanist circle by the manuscript tradition itself and by modern textual criticism, which confirms that late copies carry errors. The normative half is disputed by modern medieval Latinists and by Romance historical linguists, who attest that medieval Latin was a coherent, productive variety and that the corruption narrative served its proponents' interests. For the claim that the living form is illegitimate, the humanists are the only witnesses.
narrative_ontology:disappearance_verdict(classical_latin_standard__reconstruction_reading, world_rearranges).
narrative_ontology:founding_problem_status(classical_latin_standard__reconstruction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(classical_latin_standard__reconstruction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(classical_latin_standard__reconstruction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(classical_latin_standard__reconstruction_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(classical_latin_standard__reconstruction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(classical_latin_standard__reconstruction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(classical_latin_standard__reconstruction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. claimed_type is tangled_rope because the structure has both a real coordination function (a shared learned code; a method that genuinely recovers corrupted passages) and an asymmetric extraction that requires active enforcement (curriculum, printing privileges, appointments, censorship of 'barbarous' texts and of humanists' critics). The metrics describe the operation rather than the claim: extractiveness rises from 0.48 to 0.72 as the standard moves from a scholarly program to a licensing system; suppression rises from 0.52 to 0.78 as the delegitimization of received Latin is institutionalized in schools and presses; theater_ratio rises from 0.10 to 0.36 as Ciceronian performance becomes a status marker partly decoupled from the recovery work it began as. All three series share one time grid (1350, 1400, 1450, 1500, 1550, 1600, 1650) so no row substitutes an end-state scalar for an earlier value. accessibility_collapse (0.62) and resistance (0.55) are descriptive: the living register and the vernaculars remained available but were progressively excluded from the schools, and the scholastics and the Curia did resist. Base values equal the final grid values.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural, not evaluative. The humanist philologist experiences the arrangement as recovery: an objective corpus, a method, a service to letters. The chancery clerk or the scholastic experiences the same arrangement as dispossession: a competence built over a career is re-described as corruption, with no seat where the description is made. The printer experiences it as a market and can hedge. The Curia experiences it first as an indictment - its foundational texts annotated as forgery and mistranslation - and later as an instrument. The schoolboy experiences it as discipline and as the only route to office. The engine computes these differences from power, exit options, and role; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit low on the directionality scale: the philological elite collects authority, posts, and patronage from administering the standard, and the printers collect a market. Victims sit high: medieval institutional users, scholastic faculty, the Curia, and students bear the costs of having their competence redefined, their texts depreciated, or their years spent acquiring a norm most cannot fully attain. Students carry a secondary beneficiary role because the credential also opens offices for them, which is why their exit is 'constrained' rather than 'trapped'. The excluded seat is not a party to the derivation - an authored absence must not drive classification. The observer seat is analytical and neither collects nor pays.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem had two halves. The textual half is live and the method solved much of it; the normative half - that the living register is illegitimate - is contested and, on modern evidence, substantially dead as a justification, since medieval Latin is a coherent variety and the corruption narrative was partly polemic. The arrangement survives because the credentialing apparatus built on it is self-sustaining. This is why the story is authored as tangled_rope rather than snare or piton: the coordination function is real and not mere cover (a pure snare reading would mislabel genuine recovery work), while the extraction is real and enforced (a pure rope reading would mislabel a gatekeeping class as a service). It is not a piton because the arrangement is not merely theatrical - schools, presses, and liturgical reform still operate - and because a concentrated beneficiary exists, which is the piton test's exclusion criterion.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    classical_norm_mountain_or_artifact,
    'Is the Classical standard a Mountain of textual fact - the corpus and its grammar are what they are, recoverable and fixed - or a constructed standard maintained by an interested elite?',
    'Separate the descriptive claim (the classical corpus has a determinate grammar, recoverable by collation and comparative method) from the normative claim (that this form is ''correct Latin''). The descriptive claim is testable against manuscript evidence; the normative claim cannot be settled by philology alone.',
    'If Mountain, the measured extraction is the cost of a genuine standard and the constraint sits rope-side; if artifact, the standard is a gatekeeping device and the constraint sits snare-side. The authored metrics measure the operation, not the naturalness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(classical_norm_mountain_or_artifact, conceptual, 'Natural-law vs. constructed-standard ambiguity for the Classical norm.').

omega_variable(
    medieval_latin_legitimacy,
    'Was medieval Latin a coherent, productive variety of a continuous tradition, or a degraded corruption of classical norms?',
    'Descriptive linguistics of medieval corpora (chancery, scholastic, liturgical) judged on independent criteria rather than against classical authority, plus collation studies of how faithful medieval transmission was in specific traditions.',
    'If medieval Latin is a legitimate variety, the corruption premise is false and the victim set is real - the constraint extracts from competent users by redefining their competence. If it is corruption, the constraint is closer to a repair operation and the extraction is the cost of remediation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(medieval_latin_legitimacy, empirical, 'Legitimacy of medieval Latin as development vs. corruption.').

omega_variable(
    gain_capture_seat,
    'Do the gains of the standard accrue to the philological elite, to the printers, or to the institutions that license them?',
    'Trace patronage, printing privileges, and appointments across the interval; compare the commercial position of the great presses with the salaries and benefices of the scholars they published.',
    'If printers capture more than the scholars, gain_flow shifts and the constraint reads as a market arrangement riding on a scholarly coordination claim; if the scholars capture, it reads as a credential cartel.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_capture_seat, empirical, 'Which seat captures the extraction.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the suppression of received Latin structural (institutional gatekeeping) or internalized (practitioners come to experience their own usage as shameful)?',
    'Read prefaces, letters, and self-corrections of sixteenth-century authors; check whether ''barbarism'' anxiety persists after the penalties are relaxed.',
    'If internalized, the effective suppression outlives the enforcement machinery and the constraint is more extractive than the structural measure suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural vs. internalized suppression mechanism.').

omega_variable(
    kernel_reading_location,
    'Where does the disagreement between the readings of classical_latin_standard sit, and what changes structurally if another reading is adopted?',
    'Compare this reading against continuity_reading and hybrid_reading: they disagree on the referent of ''correct Latin'' (recovered classical corpus vs. transmitted practice-continuum vs. a domain-split of both), which changes the beneficiary and victim sets, not just the evaluation.',
    'Under continuity_reading the victim set inverts (the humanist elite becomes the extractor and the medieval users become the practitioners of a legitimate tradition); under hybrid_reading the extraction is confined to the domains where classical fidelity is claimed. This story is only the reconstruction reading.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis location: this constraint is one reading of the classical_latin_standard kernel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(classical_latin_standard__reconstruction_reading, 1350, 1650).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clas_tr_t1350, classical_latin_standard__reconstruction_reading, theater_ratio, 1350, 0.1).
narrative_ontology:measurement(clas_tr_t1400, classical_latin_standard__reconstruction_reading, theater_ratio, 1400, 0.14).
narrative_ontology:measurement(clas_tr_t1450, classical_latin_standard__reconstruction_reading, theater_ratio, 1450, 0.18).
narrative_ontology:measurement(clas_tr_t1500, classical_latin_standard__reconstruction_reading, theater_ratio, 1500, 0.22).
narrative_ontology:measurement(clas_tr_t1550, classical_latin_standard__reconstruction_reading, theater_ratio, 1550, 0.28).
narrative_ontology:measurement(clas_tr_t1600, classical_latin_standard__reconstruction_reading, theater_ratio, 1600, 0.33).
narrative_ontology:measurement(clas_tr_t1650, classical_latin_standard__reconstruction_reading, theater_ratio, 1650, 0.36).

% Extraction over time
narrative_ontology:measurement(clas_be_t1350, classical_latin_standard__reconstruction_reading, base_extractiveness, 1350, 0.48).
narrative_ontology:measurement(clas_be_t1400, classical_latin_standard__reconstruction_reading, base_extractiveness, 1400, 0.53).
narrative_ontology:measurement(clas_be_t1450, classical_latin_standard__reconstruction_reading, base_extractiveness, 1450, 0.58).
narrative_ontology:measurement(clas_be_t1500, classical_latin_standard__reconstruction_reading, base_extractiveness, 1500, 0.63).
narrative_ontology:measurement(clas_be_t1550, classical_latin_standard__reconstruction_reading, base_extractiveness, 1550, 0.67).
narrative_ontology:measurement(clas_be_t1600, classical_latin_standard__reconstruction_reading, base_extractiveness, 1600, 0.7).
narrative_ontology:measurement(clas_be_t1650, classical_latin_standard__reconstruction_reading, base_extractiveness, 1650, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(clas_su_t1350, classical_latin_standard__reconstruction_reading, suppression_requirement, 1350, 0.52).
narrative_ontology:measurement(clas_su_t1400, classical_latin_standard__reconstruction_reading, suppression_requirement, 1400, 0.58).
narrative_ontology:measurement(clas_su_t1450, classical_latin_standard__reconstruction_reading, suppression_requirement, 1450, 0.64).
narrative_ontology:measurement(clas_su_t1500, classical_latin_standard__reconstruction_reading, suppression_requirement, 1500, 0.7).
narrative_ontology:measurement(clas_su_t1550, classical_latin_standard__reconstruction_reading, suppression_requirement, 1550, 0.74).
narrative_ontology:measurement(clas_su_t1600, classical_latin_standard__reconstruction_reading, suppression_requirement, 1600, 0.77).
narrative_ontology:measurement(clas_su_t1650, classical_latin_standard__reconstruction_reading, suppression_requirement, 1650, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(classical_latin_standard__reconstruction_reading, information_standard).
narrative_ontology:affects_constraint(classical_latin_standard__reconstruction_reading, classical_latin_standard__continuity_reading).
narrative_ontology:affects_constraint(classical_latin_standard__reconstruction_reading, classical_latin_standard__hybrid_reading).

% DUAL FORMULATION NOTE:
% The label 'classical_latin_standard' covers three structurally distinct constraints, not one constraint seen from three angles. They share the referent (what makes Latin correct) but differ in what that referent picks out, so they have different epsilon values, different beneficiary sets, and different victim sets. This file is the reconstruction reading; its siblings are continuity_reading (drift as legitimate development) and hybrid_reading (classical fidelity plus recognized post-classical domains). Family links are declared here rather than merged into a single story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
