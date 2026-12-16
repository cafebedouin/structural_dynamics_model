% ============================================================================
% CONSTRAINT STORY: correct_latin__discontinuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_correct_latin__discontinuity_reading, []).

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
 *   constraint_id: correct_latin__discontinuity_reading
 *   human_readable: Humanist Classical Norm Imposed over Medieval Latin
 *   domain: historical_linguistics/philology/intellectual_history
 *
 * SUMMARY:
 *   The humanist settlement that fixed the Classical authors as the sole norm
 *   of correct Latin and treated the Latin of the medieval schools as
 *   deviation to be reconstructed out of existence. Its authority rests on
 *   three supports: a corpus of ancient texts recovered from manuscripts, a
 *   grammar that prescribes imitation of that corpus, and a school system
 *   that examines and certifies on it. This reading holds that the medieval
 *   forms leave the legitimate usage set at a declared rupture, and that
 *   reconstruction is the reoccupation of an extinct form from textual
 *   symbols: the pure language is recovered from the text, not from the
 *   practice that carried it. The scores below describe how that standard
 *   actually operated rather than how it presented itself: a genuine
 *   coordination service (a shared, teachable, comparable code for a
 *   millennium of texts) borne by a structure that concentrated authority and
 *   revenue in the restoring bloc while reclassifying the inherited users of
 *   Latin as defective.
 *
 * KEY AGENTS:
 *   - humanist_philologists: primary agenda-setters and normative beneficiaries (organized/constrained) â they define correctness and gain authority from the canon.
 *   - latin_school_establishment: institutional enforcers (institutional/constrained) â they make the standard compulsory and examinable.
 *   - classical_text_printers: commercial beneficiaries (organized/mobile) â they sell corrected texts.
 *   - scholastic_latin_users: primary payers (moderate/identity_locked) â their professional Latin is reclassified as a defect.
 *   - monastic_copyists: diffuse payers (powerless/trapped) â blamed for corruption while being the sole source of the texts.
 *   - latin_students: pedagogical payers (powerless/constrained) â they bear the drill and the stigma.
 *   - medieval_latinists: excluded counter-voice (moderate/mobile) â they describe medieval Latin as an autonomous variety.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(correct_latin__discontinuity_reading, 0.62).
domain_priors:suppression_score(correct_latin__discontinuity_reading, 0.72).
domain_priors:theater_ratio(correct_latin__discontinuity_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(correct_latin__discontinuity_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(correct_latin__discontinuity_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(correct_latin__discontinuity_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(correct_latin__discontinuity_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(correct_latin__discontinuity_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(correct_latin__discontinuity_reading, tangled_rope).
narrative_ontology:human_readable(correct_latin__discontinuity_reading, "Humanist Classical Norm Imposed over Medieval Latin").
narrative_ontology:topic_domain(correct_latin__discontinuity_reading, "historical_linguistics/philology/intellectual_history").

domain_priors:requires_active_enforcement(correct_latin__discontinuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(correct_latin__discontinuity_reading, '47fcf66e-92fc-44b4-91b1-9df006f6f1d5').
narrative_ontology:cs_kernel_codification('47fcf66e-92fc-44b4-91b1-9df006f6f1d5', fixed_text).
narrative_ontology:cs_authority_grounding('47fcf66e-92fc-44b4-91b1-9df006f6f1d5', lineage).
narrative_ontology:cs_interpretation_layer_present('47fcf66e-92fc-44b4-91b1-9df006f6f1d5').
narrative_ontology:cs_reading_relation('47fcf66e-92fc-44b4-91b1-9df006f6f1d5', correct_latin__continuity_reading, forecloses).
narrative_ontology:cs_reading_relation('47fcf66e-92fc-44b4-91b1-9df006f6f1d5', correct_latin__hybrid_reading, influences).
narrative_ontology:cs_axiom('47fcf66e-92fc-44b4-91b1-9df006f6f1d5', foundational, classical_attested_form_is_the_norm).
narrative_ontology:cs_axiom_status(classical_attested_form_is_the_norm, holdable).
narrative_ontology:cs_axiom_grounding('47fcf66e-92fc-44b4-91b1-9df006f6f1d5', classical_attested_form_is_the_norm, conventional).
narrative_ontology:cs_axiom('47fcf66e-92fc-44b4-91b1-9df006f6f1d5', foundational, rupture_between_classical_and_medieval_usage).
narrative_ontology:cs_axiom_status(rupture_between_classical_and_medieval_usage, holdable).
narrative_ontology:cs_axiom_grounding('47fcf66e-92fc-44b4-91b1-9df006f6f1d5', rupture_between_classical_and_medieval_usage, empirically_contingent).
narrative_ontology:cs_axiom('47fcf66e-92fc-44b4-91b1-9df006f6f1d5', secondary, reconstruction_from_text_is_independent_of_transmission).
narrative_ontology:cs_axiom_status(reconstruction_from_text_is_independent_of_transmission, overridden).
narrative_ontology:cs_axiom_grounding('47fcf66e-92fc-44b4-91b1-9df006f6f1d5', reconstruction_from_text_is_independent_of_transmission, instrumental).
narrative_ontology:cs_reference_frame('47fcf66e-92fc-44b4-91b1-9df006f6f1d5', classical_attested_norm).
narrative_ontology:cs_drift_state('47fcf66e-92fc-44b4-91b1-9df006f6f1d5', contemporary_descriptive_linguistics, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('47fcf66e-92fc-44b4-91b1-9df006f6f1d5', '').
narrative_ontology:cs_kernel_id(correct_latin__discontinuity_reading, correct_latin).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(correct_latin__discontinuity_reading, humanist_philologists).
narrative_ontology:constraint_beneficiary(correct_latin__discontinuity_reading, classical_text_printers).
narrative_ontology:constraint_beneficiary(correct_latin__discontinuity_reading, latin_school_establishment).
narrative_ontology:constraint_victim(correct_latin__discontinuity_reading, scholastic_latin_users).
narrative_ontology:constraint_victim(correct_latin__discontinuity_reading, monastic_copyists).
narrative_ontology:constraint_victim(correct_latin__discontinuity_reading, latin_students).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Collate and emend ancient manuscripts, publish corrected editions, and write the grammars that fix the Classical authors as the model of Latin prose. Their standing and patronage depend on the authority of the recovered canon: the more decisively the inherited medieval Latin is shown to be defective, the more necessary their labor appears. Exit is constrained; leaving the canon would mean leaving the profession the canon defines.
narrative_ontology:constraint_stakeholder(correct_latin__discontinuity_reading, humanist_philologists, agenda_setter,
    organized, biographical, constrained, continental).

% Builds the grammar syllabus, examines students, and licenses teachers on the Classical standard. The syllabus, the examination, and schoolroom discipline are the machinery by which inherited Latin is made shameful and the canon is made compulsory. Its institutional existence depends on the standard being both teachable and enforceable at scale.
narrative_ontology:constraint_stakeholder(correct_latin__discontinuity_reading, latin_school_establishment, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(correct_latin__discontinuity_reading, latin_school_establishment, beneficiary).

% Produce the editions, grammars, and lexica that the standard makes valuable: a text certified as corrected sells, and a text certified as defective does not. They carry the commercial risk and collect the commercial return of the canon, and can move to another city or another learned market if one closes.
narrative_ontology:constraint_stakeholder(correct_latin__discontinuity_reading, classical_text_printers, beneficiary,
    organized, biographical, mobile, continental).

% Theologians, jurists, and university masters who work in the Latin inherited from the medieval schools. Once the standard is imposed, the same Latin that carried their professional authority is reclassified as a defect; they are expected to relearn their prose, and their inheritance becomes evidence against them. Their professional identity is fused with the language they use, so exit is hard to imagine even where the new standard is conceded to be correct.
narrative_ontology:constraint_stakeholder(correct_latin__discontinuity_reading, scholastic_latin_users, payer,
    moderate, biographical, identity_locked, continental).

% The scribes and monks who copied, preserved, and glossed the very manuscripts the philologists recover. They are named as the source of the corruption, while the surviving texts they produced are the only means by which the ancient authors exist at all. They have little voice in the new settlement and few alternatives to the scriptorium and its script.
narrative_ontology:constraint_stakeholder(correct_latin__discontinuity_reading, monastic_copyists, payer,
    powerless, generational, trapped, regional).

% Boys in the grammar schools who drill in imitation of Cicero in order to enter the professions. They bear the years of exercise, the beating, and the stigma of barbarism, and the prize is admission to a class they were not born into. Forgoing Latin means forgoing the learned careers.
narrative_ontology:constraint_stakeholder(correct_latin__discontinuity_reading, latin_students, payer,
    powerless, biographical, constrained, national).

% Modern scholars who read medieval Latin as a coherent learned variety with its own syntax, vocabulary, and registers, and who hold that the rupture narrative is a humanist periodization rather than a linguistic event. They have no seat in the schoolroom's definition of correctness, though they catalogue and edit the manuscripts on which the Classical editions depend.
narrative_ontology:constraint_stakeholder(correct_latin__discontinuity_reading, medieval_latinists, excluded,
    moderate, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(correct_latin__discontinuity_reading, humanist_philologists).
narrative_ontology:fixing_cost_class(correct_latin__discontinuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single stable reference norm for a language used across a millennium and a continent: the Classical corpus fixes spelling, syntax, and vocabulary so that texts copied at different times and places can be compared, emended, and understood by a community holding a shared standard, and it organizes a teachable curriculum in which competence can be certified.
% TRANSFER_FUNCTION: Moves cultural authority, institutional position, and print revenue from late-medieval scholastic and monastic Latin users to humanist scholars, editors, printers, and grammar schools; it also moves labor, converting student years and scribal work into the corrected canon.
% ABSENT_VOICES: The medieval authors and scribes whose Latin was redefined as barbarous. They are dead and enter the record only through the manuscripts the philologists used and, later, through medievalist scholars. Also absent: Latin users outside the schools, such as women religious and chancery clerks, whose usage never entered the debate over correctness.
% DISAPPEARANCE_RATIONALE: If the Classical standard vanished overnight, the school Latin curriculum, the canon of set authors, the emendation industry, the prestige economy of the learned classes, and the boundary between Latin and barbarous would all reorganize. Medieval Latin would simply be Latin, and the manuscripts would be read without a purity axis. A shared code would be re-established on some other basis, but these specific institutions would not survive.
% FOUNDING_PROBLEM: The Latin of the learned world had drifted far from the Latin of its inherited texts, and those texts survived only in copies whose errors accumulated. A standard was needed to compare witnesses, distinguish error from usage, and teach a common medium.
% FOUNDING_PROBLEM_CORROBORATION: Humanist philologists attest that the corruption was real and ongoing, citing the state of the manuscripts they collated. Medievalist and historical-linguistic scholarship attests that medieval Latin was a coherent variety and that the rupture is a humanist periodization rather than a linguistic break. The manuscripts themselves attest that the Classical authors survive only through the copying the humanists condemned. No source outside the benefiting parties corroborates the strong claim that the medieval tradition was mere corruption.
narrative_ontology:disappearance_verdict(correct_latin__discontinuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(correct_latin__discontinuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(correct_latin__discontinuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(correct_latin__discontinuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(correct_latin__discontinuity_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(correct_latin__discontinuity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(correct_latin__discontinuity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(correct_latin__discontinuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.62: the beneficiaries are not charged for the authority they hold, while the condemned seats pay in professional standing, text loss, and years of drill. The transfer is real but does not exhaust the arrangement, so it sits well above zero and below the pure-extraction range. Suppression 0.72: the norm was made compulsory through teacher licensing, examination, press privilege, and the indexing of medieval authorities. This is raw structural suppression and is not scaled by any context dimension. Theater 0.42: textual recovery was real work, but a large share of activity maintained the purity narrative (emending away barbarisms, ritual citation of canonical authors, display of corrected texts) rather than solving the coordination problem. Accessibility collapse 0.55 and resistance 0.50 are moderate because medieval Latin never stopped being used in church, chancery, law, and medicine, and because scholastics and later medievalists mounted a real counter-claim. The measurement series share one time grid (1400-1700, seven points per metric), so no metric's absence injects an end-state value at an earlier time. Claim and metrics are authored independently: the tangled-rope claim records that both a coordination function and asymmetric extraction are present, and the metrics record how much of each I believe is actually there. The commitment-system drift is marked unacknowledged: medieval Latin has been granted a separate academic field, but the normative structure that defines correctness has not conceded that its rupture premise was overridden.
 *
 * PERSPECTIVAL GAP:
 *   From the humanist seat the arrangement is a disinterested restoration, and the medieval users are the authors of their own obsolescence. From the scholastic seat the same structure is a displacement dressed as correction: the criterion of correctness changed under them while their competence did not. From the copyist seat it is blame for a service. From the student seat it is a costly gate with a real prize behind it. The engine computes these divergences from power, exit, and role data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiaries are humanist philologists, printers, and the school establishment: the standard subsidizes their authority and revenue, so their directionality sits near the beneficiary end and their effective extraction is damped. The targets are scholastic Latin users (identity-locked, professional Latin fused with standing), monastic copyists (trapped, no alternative script), and students (constrained, costly alternative), whose directionality sits near the target end and whose extraction is amplified. Medieval Latinists are neither: they are excluded from the normative conversation and analytically mobile within their own field, so no beneficiary or victim declaration carries them and their directionality falls to the engine's fallback. No overrides are declared, because beneficiary/victim plus exit already distinguishes the seats: what separates scholastic users from students is identity lock, not power.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification keeps the coordination component visible. Read as pure extraction, the real function of a shared textual standard would be lost; read as pure coordination, the asymmetric gains of the humanist-print-school bloc over the condemned tradition would be lost. The tangled-rope claim records both. The R5 mismatch check is the relevant test: the founding problem (unstable norm, accumulating error) is contested rather than dead, while the world would plainly rearrange if the constraint vanished. Contested with world_rearranges does not raise the capture flag; a dead founding problem with world_rearranges would.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Of the declared readings of the correct_latin kernel (continuity, discontinuity, hybrid), which correctly describes the relation between Classical and medieval Latin?',
    'Comparative description of medieval Latin syntax and lexicon against late-antique registers, together with the codicological record of what was actually transmitted and how.',
    'If continuity holds, this arrangement is low-extraction coordination and the medieval users are not a displaced class at all; if discontinuity holds as authored here, the rupture makes them payers of a standard they never chose. Every seat''s classification moves with the reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Which reading of the correct_latin kernel is structurally correct.').

omega_variable(
    recovery_paradox,
    'How is the Classical form recovered from textual sources when every surviving source is a product of the medieval transmission declared corrupt?',
    'Stemmatic and codicological analysis of the surviving witnesses. The humanist answer is that error is separable from the archetype; the medievalist answer is that recovery is itself a medieval achievement.',
    'If recovery depends wholly on the condemned transmission, the causal story (corrupt age, pure text) inverts and the copyists become creditors rather than debtors of the standard.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(recovery_paradox, empirical, 'Whether the pure form is separable from the transmission that preserves it.').

omega_variable(
    medieval_latin_autonomy,
    'Is medieval Latin a degraded approximation of Classical, or an autonomous learned variety with internally consistent norms?',
    'Descriptive grammar of medieval registers (subordination, prepositional drift, Greek and vernacular calques) against the Classical baseline, read by register rather than by error.',
    'If autonomous, the corruption predicate measures distance from a canon rather than linguistic deficiency, and the payer seats shift from the direction of deficiency toward displaced legitimacy.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(medieval_latin_autonomy, empirical, 'Whether the corruption predicate is a linguistic fact or a canonical comparison.').

omega_variable(
    humanist_standard_capture,
    'Was the restoration primarily an epistemic service to the texts or an institutional capture of the learned market by humanist scholars and printers?',
    'Accounting of patronage, print revenue, and university appointments accruing to the reformers relative to their philological output, compared with the medieval institutions they displaced.',
    'If capture dominates, the coordination function is largely cover and the arrangement is closer to pure extraction; if service dominates, the coordination component is genuine and the extraction is a surcharge on it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(humanist_standard_capture, conceptual, 'Whether the restoration was epistemic service or institutional capture.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the standard''s suppression structural (examinations, licensing, censorship) or internalized (the shame of barbarism carried by the users themselves)?',
    'Post-institutional trajectory: whether the stigma of medieval forms persists among users after the examination and licensing machinery no longer enforces it.',
    'If internalized, the effective suppression is higher than the structural measure, because the targets carry it after exit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(correct_latin__discontinuity_reading, 1400, 1700).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(corr_tr_t1400, correct_latin__discontinuity_reading, theater_ratio, 1400, 0.12).
narrative_ontology:measurement(corr_tr_t1450, correct_latin__discontinuity_reading, theater_ratio, 1450, 0.18).
narrative_ontology:measurement(corr_tr_t1500, correct_latin__discontinuity_reading, theater_ratio, 1500, 0.24).
narrative_ontology:measurement(corr_tr_t1550, correct_latin__discontinuity_reading, theater_ratio, 1550, 0.29).
narrative_ontology:measurement(corr_tr_t1600, correct_latin__discontinuity_reading, theater_ratio, 1600, 0.34).
narrative_ontology:measurement(corr_tr_t1650, correct_latin__discontinuity_reading, theater_ratio, 1650, 0.38).
narrative_ontology:measurement(corr_tr_t1700, correct_latin__discontinuity_reading, theater_ratio, 1700, 0.42).

% Extraction over time
narrative_ontology:measurement(corr_be_t1400, correct_latin__discontinuity_reading, base_extractiveness, 1400, 0.4).
narrative_ontology:measurement(corr_be_t1450, correct_latin__discontinuity_reading, base_extractiveness, 1450, 0.46).
narrative_ontology:measurement(corr_be_t1500, correct_latin__discontinuity_reading, base_extractiveness, 1500, 0.52).
narrative_ontology:measurement(corr_be_t1550, correct_latin__discontinuity_reading, base_extractiveness, 1550, 0.56).
narrative_ontology:measurement(corr_be_t1600, correct_latin__discontinuity_reading, base_extractiveness, 1600, 0.59).
narrative_ontology:measurement(corr_be_t1650, correct_latin__discontinuity_reading, base_extractiveness, 1650, 0.61).
narrative_ontology:measurement(corr_be_t1700, correct_latin__discontinuity_reading, base_extractiveness, 1700, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(corr_su_t1400, correct_latin__discontinuity_reading, suppression_requirement, 1400, 0.3).
narrative_ontology:measurement(corr_su_t1450, correct_latin__discontinuity_reading, suppression_requirement, 1450, 0.42).
narrative_ontology:measurement(corr_su_t1500, correct_latin__discontinuity_reading, suppression_requirement, 1500, 0.55).
narrative_ontology:measurement(corr_su_t1550, correct_latin__discontinuity_reading, suppression_requirement, 1550, 0.62).
narrative_ontology:measurement(corr_su_t1600, correct_latin__discontinuity_reading, suppression_requirement, 1600, 0.67).
narrative_ontology:measurement(corr_su_t1650, correct_latin__discontinuity_reading, suppression_requirement, 1650, 0.7).
narrative_ontology:measurement(corr_su_t1700, correct_latin__discontinuity_reading, suppression_requirement, 1700, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(correct_latin__discontinuity_reading, information_standard).
narrative_ontology:affects_constraint(correct_latin__discontinuity_reading, correct_latin__continuity_reading).
narrative_ontology:affects_constraint(correct_latin__discontinuity_reading, correct_latin__hybrid_reading).

% DUAL FORMULATION NOTE:
% The correct-Latin kernel decomposes into three readings that share a referent but not an epsilon: continuity (medieval Latin as legitimate evolved Latin), discontinuity (this story: rupture, reconstruction from texts), and hybrid (transmission plus targeted correction). They are linked because evidence cited for one is routinely cited for another; the edge records citation traffic, not agreement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
