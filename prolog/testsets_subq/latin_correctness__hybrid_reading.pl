% ============================================================================
% CONSTRAINT STORY: latin_correctness__hybrid_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_latin_correctness__hybrid_reading, []).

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
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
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
 *   constraint_id: latin_correctness__hybrid_reading
 *   human_readable: Humanist Latin Correctness Settlement (classical for literary, medieval for technical registers)
 *   domain: historical linguistics/intellectual history/philology
 *
 * SUMMARY:
 *   The Renaissance settlement over Latin correctness is usually told either
 *   as a victory of humanist purity over scholastic barbarism or as the
 *   interruption of an organic development. The hybrid reading describes what
 *   actually consolidated: a domain-differentiated regime in which classical
 *   imitation governs the literary and rhetorical registers (oratory,
 *   history, poetry, diplomacy, high chancery style) while the inherited
 *   medieval idiom remains the working language of theology, law, medicine,
 *   and the faculties. The arrangement coordinates a genuinely shared learned
 *   language across Europe while installing a status order in which literary
 *   accomplishment outranks technical competence. Technical writers keep
 *   their terminology but lose the prestige that would otherwise attach to
 *   it, and the ambitious among them must acquire classical polish to be
 *   promoted. This story is one reading of the latin_correctness kernel; the
 *   continuity and rupture readings are separate constraints, linked here
 *   through the network section and recorded in the omegas, not folded into
 *   this constraint's epsilon.
 *
 * KEY AGENTS:
 *   - humanist_grammarians: agenda setters (organized/mobile) â define the classical norm, teach it, and correct texts
 *   - ciceronian_literary_elite: primary beneficiaries (powerful/mobile) â convert the classical register into offices and benefices
 *   - classical_press_publishers: beneficiaries (organized/arbitrage) â profit from the classical curriculum and from technical books alike
 *   - papal_curia: agenda setters (institutional/arbitrage) â patronize both registers and adjudicate doctrine
 *   - scholastic_theologians: payers (organized/constrained) â their Latin is functional but publicly stigmatized
 *   - university_medical_and_legal_faculty: payers (moderate/constrained) â protected in practice, ranked below the literary faculties
 *   - grammar_school_students: payers (powerless/trapped) â bear the labor and the rod of classical imitation
 *   - vernacular_authors: excluded (moderate/mobile) â outside the Latin settlement, would contest its premises
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(latin_correctness__hybrid_reading, 0.44).
domain_priors:suppression_score(latin_correctness__hybrid_reading, 0.5).
domain_priors:theater_ratio(latin_correctness__hybrid_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(latin_correctness__hybrid_reading, extractiveness, 0.44).
narrative_ontology:constraint_metric(latin_correctness__hybrid_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(latin_correctness__hybrid_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(latin_correctness__hybrid_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(latin_correctness__hybrid_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(latin_correctness__hybrid_reading, tangled_rope).
narrative_ontology:human_readable(latin_correctness__hybrid_reading, "Humanist Latin Correctness Settlement (classical for literary, medieval for technical registers)").
narrative_ontology:topic_domain(latin_correctness__hybrid_reading, "historical linguistics/intellectual history/philology").

domain_priors:requires_active_enforcement(latin_correctness__hybrid_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(latin_correctness__hybrid_reading, '585a27d4-a56d-4beb-95b5-753b09688d22').
narrative_ontology:cs_kernel_codification('585a27d4-a56d-4beb-95b5-753b09688d22', fixed_text).
narrative_ontology:cs_authority_grounding('585a27d4-a56d-4beb-95b5-753b09688d22', distributed).
narrative_ontology:cs_reading_relation('585a27d4-a56d-4beb-95b5-753b09688d22', latin_correctness__continuity_reading, coexists_with).
narrative_ontology:cs_reading_relation('585a27d4-a56d-4beb-95b5-753b09688d22', latin_correctness__rupture_reading, influences).
narrative_ontology:cs_axiom('585a27d4-a56d-4beb-95b5-753b09688d22', foundational, domain_relative_latin_standard).
narrative_ontology:cs_axiom_status(domain_relative_latin_standard, holdable).
narrative_ontology:cs_axiom_grounding('585a27d4-a56d-4beb-95b5-753b09688d22', domain_relative_latin_standard, instrumental).
narrative_ontology:cs_axiom('585a27d4-a56d-4beb-95b5-753b09688d22', secondary, technical_register_functional_legitimacy).
narrative_ontology:cs_axiom_status(technical_register_functional_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('585a27d4-a56d-4beb-95b5-753b09688d22', technical_register_functional_legitimacy, empirically_contingent).
narrative_ontology:cs_reference_frame('585a27d4-a56d-4beb-95b5-753b09688d22', domain_differentiated_legitimacy).
narrative_ontology:cs_drift_state('585a27d4-a56d-4beb-95b5-753b09688d22', contemporary_philology, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('585a27d4-a56d-4beb-95b5-753b09688d22', '').
narrative_ontology:cs_kernel_id(latin_correctness__hybrid_reading, latin_correctness).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(latin_correctness__hybrid_reading, humanist_grammarians).
narrative_ontology:constraint_beneficiary(latin_correctness__hybrid_reading, ciceronian_literary_elite).
narrative_ontology:constraint_beneficiary(latin_correctness__hybrid_reading, classical_press_publishers).
narrative_ontology:constraint_victim(latin_correctness__hybrid_reading, scholastic_theologians).
narrative_ontology:constraint_victim(latin_correctness__hybrid_reading, university_medical_and_legal_faculty).
narrative_ontology:constraint_victim(latin_correctness__hybrid_reading, grammar_school_students).
narrative_ontology:constraint_vindicates(latin_correctness__hybrid_reading, technical_register_autonomy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Recover, collate, and emend ancient texts; write grammars and lexica; teach in schools and academies; and serve as correctors in print shops. They set what counts as good Latin for the prestige registers and administer it through the curriculum and the press. They move between courts, universities, and the papal curia, and their authority is cultural rather than coercive, though it is backed by princes and bishops who want the prestige of good Latin.
narrative_ontology:constraint_stakeholder(latin_correctness__hybrid_reading, humanist_grammarians, agenda_setter,
    organized, biographical, mobile, continental).

% Cultivate a style modeled narrowly on Cicero, display it in orations, letters, and dialogues, and convert it into offices, benefices, and academy memberships. The classical register is their credential, and the medieval register is what the credential defines itself against. Their standing rises as the school system produces more of them.
narrative_ontology:constraint_stakeholder(latin_correctness__hybrid_reading, ciceronian_literary_elite, beneficiary,
    powerful, biographical, mobile, continental).

% Print classical editions, grammars, and commentaries, and hire humanists as correctors. Their market expands with the humanist curriculum, and they also print the legal and medical books whose Latin they affect to despise. They can shift between registers as demand requires, and they carry the capital risk of the whole enterprise.
narrative_ontology:constraint_stakeholder(latin_correctness__hybrid_reading, classical_press_publishers, beneficiary,
    organized, generational, arbitrage, continental).

% Employs humanist secretaries and scholastic theologians in the same administration. Its chancery style becomes classical while its doctrinal tribunals keep the inherited idiom. It grants and withholds patronage to both camps, and it has no interest in letting either dominate completely, since it needs both elegance and technical competence.
narrative_ontology:constraint_stakeholder(latin_correctness__hybrid_reading, papal_curia, agenda_setter,
    institutional, generational, arbitrage, continental).

% Teach and write in the universities and religious orders using a technical Latin inherited from the medieval schools: distinctions, disputed questions, and a fixed Aristotelian vocabulary. Their competence is real, but their style is the object of public ridicule, and preaching, correspondence, and promotion increasingly reward classical polish. They cannot leave Latin, since the vernacular is not a vehicle for theology, and their institutional posts protect them in the short run while the prestige economy turns against them.
narrative_ontology:constraint_stakeholder(latin_correctness__hybrid_reading, scholastic_theologians, payer,
    organized, generational, constrained, continental).

% Lecture on Galen, Avicenna, Justinian, and the canonists in a professional Latin full of Arabic and medieval coinages. They need stable terminology more than elegance. Their register is legitimate in practice and ranked below the literary faculties in status, so ambitious physicians and jurists invest in classical style to reach patronage, while plainer practitioners keep the inherited terms.
narrative_ontology:constraint_stakeholder(latin_correctness__hybrid_reading, university_medical_and_legal_faculty, payer,
    moderate, biographical, constrained, national).

% Boys, mostly, drilled for years in imitation of Cicero and Terence, corrected for barbarisms, and examined on their ability to write a classical period. They bear the labor of the settlement, and most of them will never need the literary register, yet those headed for medicine, law, or the church must still pass through the classical gate. Attendance is decided by family and institution, not by them.
narrative_ontology:constraint_stakeholder(latin_correctness__hybrid_reading, grammar_school_students, payer,
    powerless, biographical, trapped, regional).

% Write in Italian, French, or English and stand outside the Latin settlement. They would contest the premise that letters should be conducted in a learned language at all, and some of them, from Dante onward, argue exactly that. They are not barred by law but are absent from the conversation that sets the standard, and their success in the vernacular is what the settlement does not count.
narrative_ontology:constraint_stakeholder(latin_correctness__hybrid_reading, vernacular_authors, excluded,
    moderate, biographical, mobile, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(latin_correctness__hybrid_reading, humanist_grammarians).
narrative_ontology:fixing_cost_class(latin_correctness__hybrid_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single learned language across Europe's universities, courts, church, and professions, letting the prestige registers share a classical model while each discipline keeps a precise and continuous technical vocabulary.
% TRANSFER_FUNCTION: Moves prestige, patronage, teaching posts, and printing revenue toward the humanist literary specialists, and moves students' years of labor into imitation drills. The technical disciplines keep their terminology but lose the status that would otherwise attach to it.
% ABSENT_VOICES: Vernacular authors, women excluded from the schools, the non-Latinate majority, and the medieval authors themselves, who cannot answer the humanist verdict on their language. Students leave exercise books rather than testimony. The excluded seats would object to the premise of a learned-language monopoly more than to the classical/medieval split itself.
% DISAPPEARANCE_RATIONALE: If the settlement vanished overnight, the universities would lose their common language across regions, the church its administrative idiom, and the professions their inherited terminology; the humanist curriculum, the print market in classics, and the prestige ladder built on literary Latin would all have to be rebuilt around vernacular or technical alternatives. That vernaculars eventually displaced Latin from most of these functions shows the rearrangement is possible, not that the arrangement was idle.
% FOUNDING_PROBLEM: By the fourteenth century the learned Latin of the schools had diverged so far across law, medicine, theology, and chancery that a text written in one register was hard for readers trained in another, while the ancient literary texts had accumulated scribal corruption. Humanists sought a standard that would restore intelligibility and recover the ancient corpus.
% FOUNDING_PROBLEM_CORROBORATION: Humanists attest the corruption and the opacity, and their emendations and editions are the evidence. Medievalists and historians of science outside the humanist tradition attest that technical Latin was systematic and intelligible within its fields, so the opacity was partly a diagnosis of convenience. No one outside the humanist camp attests that the classical standard was needed for technical communication; the faculties maintained their continuity without it.
narrative_ontology:disappearance_verdict(latin_correctness__hybrid_reading, world_rearranges).
narrative_ontology:founding_problem_status(latin_correctness__hybrid_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(latin_correctness__hybrid_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(latin_correctness__hybrid_reading, 'none', 1).
narrative_ontology:epsilon_provenance(latin_correctness__hybrid_reading, 0.44, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(latin_correctness__hybrid_reading_tests).
:- end_tests(latin_correctness__hybrid_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.44): the settlement performs real coordination (a shared learned language, stable technical terminology) while transferring status and labor from the technical to the literary register, so the extraction is neither negligible nor total. Suppression is 0.50: the technical domain is a legitimate valve that keeps coercion moderate inside the disciplines, but the schoolroom is frankly coercive and print correction polices texts. Theater is 0.40: humanist rhetoric about purity is heavily performative, while the recovery and collation of texts is real work, so a substantial share of what the settlement displays maps onto function but by no means all of it. Accessibility collapse is 0.45 because vernaculars and the medieval register remained available alternatives; resistance is 0.50 because the scholastics, the moderni, and the vernacular programs pushed back continuously. The measurement series runs on one shared century grid from t=0 (c. 1350) to t=600 (c. 1950), so every tracked metric is authored at every observed point; the values trace the humanist rise, the early-modern entrenchment, the loss of technical functions to vernaculars, and the re-embedding of the norm in classical education and professional philology.
 *
 * PERSPECTIVAL GAP:
 *   From the humanist seat the settlement is a rescue of learning: it recovers texts, supplies a common model, and disciplines slovenly prose. From the scholastic seat the same structure is a status coup dressed as philology: the vocabulary that carries the disputation is mocked while the elegant period wins the benefice. From the student's seat it is simply the rod and the exercise book. The engine computes these per-seat verdicts from the structural data; the authored claim is the middle of that spread, not one of its ends.
 *
 * DIRECTIONALITY LOGIC:
 *   The humanist grammarians, the Ciceronian elite, and the classical press are beneficiaries of the settlement: its norm is their credential and its market is their income, so they sit near the beneficiary end. The scholastic theologians, the professional faculties, and the schoolboys bear its costs: their competence is discounted, their promotion depends on a register they were not trained in, and their labor fills the curriculum, so they sit toward the target end. The papal curia sits near the middle, administering the norm while using either register as convenience dictates. Vernacular authors stand outside the relationship and are declared excluded rather than targeted.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (opacity across registers plus textual corruption) was substantially solved on the philological side by collation, printing, and lexicography, and it was overstated on the linguistic side, since the technical registers were mutually intelligible within their fields. The arrangement nevertheless persists after the technical need was met elsewhere, because vernaculars took over medicine, law, and natural philosophy while the settlement continued to distribute credentials rather than communication. The hybrid reading keeps this visible: calling it plain coordination would credit the coordination story and hide the status transfer; calling it pure extraction would deny the real coordination a shared learned language performed. The per-seat verdicts are where that resolution shows up.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_bifurcation_status,
    'Is the classical/medieval bifurcation a functional division of labor or a status hierarchy that uses function as its justification?',
    'Compare domains where the inherited register was retained because it was technically superior (logic, medicine, canon law) against domains where classical norms were enforced with no functional gain (oratory, historiography, diplomacy). If the classical demand tracks functional need, the bifurcation is coordination; if it tracks prestige, it is a status order wearing coordination''s clothes.',
    'If hierarchy, extractiveness rises and this reading''s structure moves toward the rupture reading''s; if function, extractiveness falls and the reading is closer to a plain coordination standard.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_bifurcation_status, conceptual, 'Whether the domain split is functional or status-driven â the point where this reading differs from its siblings.').

omega_variable(
    medieval_latin_systematicity,
    'Is medieval technical Latin a coherent variety with its own grammar, or a degenerate accumulation of errors?',
    'Descriptive grammar of scholastic and professional Latin from the medieval corpus, compared against humanist polemic; the test is whether the technical register is internally consistent and learnable without classical models.',
    'If coherent, the humanist verdict is a status judgment rather than a linguistic finding and the extractiveness attributed to the settlement rises; if degenerate, the classical standard solved a real problem and extractiveness falls.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(medieval_latin_systematicity, empirical, 'The linguistic status of the register the settlement demotes.').

omega_variable(
    technical_writer_experience,
    'Did technical writers experience the classical demand as coercion or as indifference?',
    'Prefaces, correspondence, university statutes, and the survival of scholastic forms in printed technical works; the measure is whether technical authors invested in classical polish only when seeking patronage or across their ordinary writing.',
    'If generally coerced, the victim set is large and the technical faculties sit nearer the full-target end; if only the ambitious were pressed, the victim set is partial and the extraction concentrates on the mobile and the young.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(technical_writer_experience, empirical, 'How the classical demand was actually borne by technical writers.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(latin_correctness__hybrid_reading, 0, 600).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lati_tr_t0, latin_correctness__hybrid_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(lati_tr_t100, latin_correctness__hybrid_reading, theater_ratio, 100, 0.22).
narrative_ontology:measurement(lati_tr_t200, latin_correctness__hybrid_reading, theater_ratio, 200, 0.38).
narrative_ontology:measurement(lati_tr_t300, latin_correctness__hybrid_reading, theater_ratio, 300, 0.42).
narrative_ontology:measurement(lati_tr_t400, latin_correctness__hybrid_reading, theater_ratio, 400, 0.36).
narrative_ontology:measurement(lati_tr_t500, latin_correctness__hybrid_reading, theater_ratio, 500, 0.44).
narrative_ontology:measurement(lati_tr_t600, latin_correctness__hybrid_reading, theater_ratio, 600, 0.4).

% Extraction over time
narrative_ontology:measurement(lati_be_t0, latin_correctness__hybrid_reading, base_extractiveness, 0, 0.15).
narrative_ontology:measurement(lati_be_t100, latin_correctness__hybrid_reading, base_extractiveness, 100, 0.3).
narrative_ontology:measurement(lati_be_t200, latin_correctness__hybrid_reading, base_extractiveness, 200, 0.5).
narrative_ontology:measurement(lati_be_t300, latin_correctness__hybrid_reading, base_extractiveness, 300, 0.42).
narrative_ontology:measurement(lati_be_t400, latin_correctness__hybrid_reading, base_extractiveness, 400, 0.33).
narrative_ontology:measurement(lati_be_t500, latin_correctness__hybrid_reading, base_extractiveness, 500, 0.43).
narrative_ontology:measurement(lati_be_t600, latin_correctness__hybrid_reading, base_extractiveness, 600, 0.44).

% Suppression requirement over time
narrative_ontology:measurement(lati_su_t0, latin_correctness__hybrid_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(lati_su_t100, latin_correctness__hybrid_reading, suppression_requirement, 100, 0.35).
narrative_ontology:measurement(lati_su_t200, latin_correctness__hybrid_reading, suppression_requirement, 200, 0.58).
narrative_ontology:measurement(lati_su_t300, latin_correctness__hybrid_reading, suppression_requirement, 300, 0.5).
narrative_ontology:measurement(lati_su_t400, latin_correctness__hybrid_reading, suppression_requirement, 400, 0.36).
narrative_ontology:measurement(lati_su_t500, latin_correctness__hybrid_reading, suppression_requirement, 500, 0.5).
narrative_ontology:measurement(lati_su_t600, latin_correctness__hybrid_reading, suppression_requirement, 600, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(latin_correctness__hybrid_reading, information_standard).
narrative_ontology:affects_constraint(latin_correctness__hybrid_reading, latin_correctness__continuity_reading).
narrative_ontology:affects_constraint(latin_correctness__hybrid_reading, latin_correctness__rupture_reading).

% DUAL FORMULATION NOTE:
% The latin_correctness kernel is decomposed into three readings sharing one referent (the standing arrangement of Latin correctness) but authoring different epsilons. This is the hybrid reading: legitimacy is domain-relative. The continuity reading assigns legitimacy to organic development; the rupture reading assigns it only to reconstructed classical usage. The hybrid reading sits between them, granting the medieval register legitimacy in technical domains while keeping the classical norm for the prestige register, and its victim set is correspondingly bifurcated rather than total.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
