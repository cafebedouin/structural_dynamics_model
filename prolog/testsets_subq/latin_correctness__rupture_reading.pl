% ============================================================================
% CONSTRAINT STORY: latin_correctness__rupture_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_latin_correctness__rupture_reading, []).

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
 *   constraint_id: latin_correctness__rupture_reading
 *   human_readable: Classical Latin Correctness Standard (Rupture Reading)
 *   domain: historical linguistics / intellectual history / philology
 *
 * SUMMARY:
 *   Latin correctness in the rupture reading: the humanist conviction that
 *   Classical Latin is a fixed textual standard recoverable from ancient
 *   sources, and that the Latin of the intervening centuries is corruption to
 *   be corrected. The story follows the standard as it is institutionalized
 *   in grammar schools, editions, and ecclesiastical administration, from its
 *   consolidation in the fifteenth century through the pedagogical hardening
 *   of the early modern period. The constraint genuinely coordinates: it
 *   gives the learned world one high-register written code, comparable across
 *   regions. It also extracts: cultural authority and credentials move from
 *   medieval textual communities to the classicizing elite, while medieval
 *   authors, scribes, and technical writers are posthumously delegitimized.
 *   This is one reading of the latin_correctness kernel; the continuity and
 *   hybrid readings are separate constraints linked in the network.
 *
 * KEY AGENTS:
 *   - humanist_philologists: primary agenda setter (organized/arbitrage) â define and administer the standard, collect its authority
 *   - ciceronian_literary_elite: primary beneficiary (powerful/arbitrage) â exemplars whose prestige the standard underwrites
 *   - medieval_latin_authors: primary target (powerless/trapped) â their corpus is reclassified as corrupt and edited accordingly
 *   - scholastic_technical_writers: target (moderate/identity_locked) â technical vocabulary with no classical equivalent is stigmatized
 *   - ecclesiastical_latin_administrators: secondary agenda setter (institutional/constrained) â enforce Latin while depending on medieval transmission
 *   - modern_historical_linguists: analytical observer (analytical/analytical) â document medieval Latin as a rule-governed continuation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(latin_correctness__rupture_reading, 0.68).
domain_priors:suppression_score(latin_correctness__rupture_reading, 0.62).
domain_priors:theater_ratio(latin_correctness__rupture_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(latin_correctness__rupture_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(latin_correctness__rupture_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(latin_correctness__rupture_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(latin_correctness__rupture_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(latin_correctness__rupture_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(latin_correctness__rupture_reading, tangled_rope).
narrative_ontology:human_readable(latin_correctness__rupture_reading, "Classical Latin Correctness Standard (Rupture Reading)").
narrative_ontology:topic_domain(latin_correctness__rupture_reading, "historical linguistics / intellectual history / philology").

domain_priors:requires_active_enforcement(latin_correctness__rupture_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(latin_correctness__rupture_reading, 'c299913e-367a-4c02-96db-984ccf7b25c1').
narrative_ontology:cs_kernel_codification('c299913e-367a-4c02-96db-984ccf7b25c1', fixed_text).
narrative_ontology:cs_authority_grounding('c299913e-367a-4c02-96db-984ccf7b25c1', lineage).
narrative_ontology:cs_interpretation_layer_present('c299913e-367a-4c02-96db-984ccf7b25c1').
narrative_ontology:cs_reading_relation('c299913e-367a-4c02-96db-984ccf7b25c1', latin_correctness__continuity_reading, forecloses).
narrative_ontology:cs_reading_relation('c299913e-367a-4c02-96db-984ccf7b25c1', latin_correctness__hybrid_reading, influences).
narrative_ontology:cs_axiom('c299913e-367a-4c02-96db-984ccf7b25c1', foundational, classical_corpus_fixes_latin_correctness).
narrative_ontology:cs_axiom_status(classical_corpus_fixes_latin_correctness, holdable).
narrative_ontology:cs_axiom_grounding('c299913e-367a-4c02-96db-984ccf7b25c1', classical_corpus_fixes_latin_correctness, conventional).
narrative_ontology:cs_axiom('c299913e-367a-4c02-96db-984ccf7b25c1', foundational, medieval_latin_is_corruption).
narrative_ontology:cs_axiom_status(medieval_latin_is_corruption, holdable).
narrative_ontology:cs_axiom_grounding('c299913e-367a-4c02-96db-984ccf7b25c1', medieval_latin_is_corruption, empirically_contingent).
narrative_ontology:cs_reference_frame('c299913e-367a-4c02-96db-984ccf7b25c1', reconstructed_classical_norm).
narrative_ontology:cs_drift_state('c299913e-367a-4c02-96db-984ccf7b25c1', contemporary_sociolinguistic_philology, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('c299913e-367a-4c02-96db-984ccf7b25c1', '').
narrative_ontology:cs_kernel_id(latin_correctness__rupture_reading, latin_correctness).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(latin_correctness__rupture_reading, humanist_philologists).
narrative_ontology:constraint_beneficiary(latin_correctness__rupture_reading, grammar_school_masters).
narrative_ontology:constraint_beneficiary(latin_correctness__rupture_reading, classical_text_publishers).
narrative_ontology:constraint_beneficiary(latin_correctness__rupture_reading, ciceronian_literary_elite).
narrative_ontology:constraint_victim(latin_correctness__rupture_reading, medieval_latin_authors).
narrative_ontology:constraint_victim(latin_correctness__rupture_reading, monastic_scribes).
narrative_ontology:constraint_victim(latin_correctness__rupture_reading, scholastic_technical_writers).
narrative_ontology:constraint_victim(latin_correctness__rupture_reading, vernacular_adjacent_writers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Recover, collate, and emend the ancient corpus, then publish grammars, lexica, and editions that define correct Latin. They hold the chairs and control the credentials the standard underwrites, and they can move among editing, teaching, and patronage without leaving the standard's authority.
narrative_ontology:constraint_stakeholder(latin_correctness__rupture_reading, humanist_philologists, agenda_setter,
    organized, generational, arbitrage, continental).

% Drill students in the classical idiom through parsing, composition, and memorized authors. They enforce correctness daily and depend on the standard for employment, but have little voice in defining it and must absorb curriculum directives from above.
narrative_ontology:constraint_stakeholder(latin_correctness__rupture_reading, grammar_school_masters, agenda_setter,
    moderate, biographical, constrained, regional).

% Print classical authors, dictionaries, and school grammars for an international market. They gain from the demand for correct texts and from the prestige of the canonical authors, and can shift their lists toward vernacular or practical works if the market changes.
narrative_ontology:constraint_stakeholder(latin_correctness__rupture_reading, classical_text_publishers, beneficiary,
    organized, biographical, mobile, continental).

% Write in a purified style that displays mastery of the classical norm and serves as the exemplar others imitate. Their standing rests on the distinction between polished and barbarous diction, and they move easily among court, chancery, and academy.
narrative_ontology:constraint_stakeholder(latin_correctness__rupture_reading, ciceronian_literary_elite, beneficiary,
    powerful, generational, arbitrage, continental).

% Run liturgy, canon law, and ecclesiastical correspondence in Latin. They need a stable administrative code and have both promoted humanist correction and defended the received Vulgate text, so they enforce the standard while depending on a medieval transmission that the standard labels corrupt.
narrative_ontology:constraint_stakeholder(latin_correctness__rupture_reading, ecclesiastical_latin_administrators, agenda_setter,
    institutional, civilizational, constrained, continental).

% Wrote chronicles, theology, poetry, and letters in the Latin of their own institutions. Their works survive chiefly through editions made by the scholars who judge their idiom defective, and they cannot answer: the correction happens to their texts after their death.
narrative_ontology:constraint_stakeholder(latin_correctness__rupture_reading, medieval_latin_authors, payer,
    powerless, civilizational, trapped, continental).

% Copied, abbreviated, and transmitted the texts on which both classical and medieval learning depended. Their orthography, vocabulary, and corrections are routinely edited away as errors, and they had no part in setting the standard their work is measured against.
narrative_ontology:constraint_stakeholder(latin_correctness__rupture_reading, monastic_scribes, payer,
    powerless, biographical, trapped, regional).

% Need Latin for philosophy, medicine, law, and natural inquiry where Greek and Arabic sources introduce concepts with no classical vocabulary. They coin terms and paraphrase, then find those terms classified as barbarisms; they can imitate classical style in some genres, but the technical core resists it and their professional identity is built on the idiom that resists.
narrative_ontology:constraint_stakeholder(latin_correctness__rupture_reading, scholastic_technical_writers, payer,
    moderate, generational, identity_locked, continental).

% Write in mixed registers for devotion, law, medicine, and administration, often on the edge of the vernacular. Their Latin is judged against a literary norm they never claimed, and their practical purposes give them little leverage to contest the judgment.
narrative_ontology:constraint_stakeholder(latin_correctness__rupture_reading, vernacular_adjacent_writers, payer,
    moderate, biographical, constrained, regional).

% Taught Latin from Priscian, Donatus, and medieval school texts, with a descriptive apparatus suited to a living learned language. Humanist reform displaced their curriculum; they would object that their Latin is a working language rather than a corruption, but they are no longer in the conversation that defines the standard.
narrative_ontology:constraint_stakeholder(latin_correctness__rupture_reading, pre_humanist_grammarians, excluded,
    moderate, generational, trapped, regional).

% Study medieval Latin as a natural language with its own registers and regular developments, producing dictionaries, corpora, and variation studies. They do not set the school standard, but they supply the evidence that the corruption diagnosis is a normative judgment rather than a linguistic description.
narrative_ontology:constraint_stakeholder(latin_correctness__rupture_reading, modern_historical_linguists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(latin_correctness__rupture_reading, humanist_philologists).
narrative_ontology:fixing_cost_class(latin_correctness__rupture_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single high-register written code across Europe's learned institutions: a shared orthography, lexicon, and syntax so that scholarly, legal, diplomatic, and liturgical texts are mutually intelligible and comparable across regions and generations.
% TRANSFER_FUNCTION: Moves cultural authority and educational credentials from medieval textual communities to the classicizing elite: the labor of medieval scribes and technical writers is reclassified as corruption, while the corrected classical canon becomes the currency of chairs, editions, and school positions.
% ABSENT_VOICES: Medieval Latin authors, monastic scribes, and technical writers are not in the conversation; their texts are edited and their idiom judged by a standard they never claimed to meet. Vernacular-adjacent writers and the pre-humanist grammarians who taught the living language are likewise absent from the assemblies that define correctness.
% DISAPPEARANCE_RATIONALE: If the classical standard vanished overnight, the grammar-school curriculum, the editorial apparatus, the credential economy of classics, and the hierarchy between pure and barbarous Latin would all reorganize. Medieval Latin would become one register among many and technical vocabulary would lose its stigma; the learned world would still communicate, but the authority structure that distributes prestige would be dismantled.
% FOUNDING_PROBLEM: By the fourteenth and fifteenth centuries Latin had differentiated into regional and register varieties, and the authoritative texts were transmitted through medieval copies whose language had drifted from the ancient authors; humanists sought a recoverable, teachable standard for a pan-European learned language.
% FOUNDING_PROBLEM_CORROBORATION: Humanist philologists and their institutions attest the transmission drift and the need for a teachable standard; no party outside the beneficiary set attests the corruption diagnosis. Modern historical linguists and medieval Latin scholars, working from the manuscripts themselves, attest medieval Latin as a rule-governed continuation with independent innovation, and the Church's own reliance on the Vulgate complicates the humanist claim.
narrative_ontology:disappearance_verdict(latin_correctness__rupture_reading, world_rearranges).
narrative_ontology:founding_problem_status(latin_correctness__rupture_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(latin_correctness__rupture_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(latin_correctness__rupture_reading, 'none', 1).
narrative_ontology:epsilon_provenance(latin_correctness__rupture_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(latin_correctness__rupture_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(latin_correctness__rupture_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(latin_correctness__rupture_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored high (0.68) because the standard's authority is sustained by delegitimizing a large body of prior Latinity, not only by serving its speakers' coordination needs; the coordination function is real, but the transfer of prestige and credentials is separable from it. Suppression (0.62) is the active editorial and pedagogical rejection of medieval forms: emendation, curriculum requirements, and stylistic policing. Theater (0.45) is moderate: much philological work is genuine reconstruction, but a share of the normative apparatus performs correctness rather than recovering anything. Accessibility collapse (0.55): alternatives such as documentary editing or register-specific norms remain available but are marginal in the school system. Resistance (0.42): medievalists, historical linguists, and technical users push back, but rarely from within the institutions that certify correctness. All three tracked metrics are authored on one shared seven-point grid; the values describe the arrangement and were not tuned to a predicted classification.
 *
 * PERSPECTIVAL GAP:
 *   From the humanist seat the standard is a recovery of clarity from a millennium of error, and its enforcement is pedagogy. From the medieval author's seat the same structure is a posthumous judgment that reclassifies a working language as failure. From the technical writer's seat it is an impossible demand, since the needed vocabulary does not exist in the canon. From the ecclesiastical seat it is both a tool and a threat, since the Vulgate it uses is itself a medieval transmission. The engine computes these seat differences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   humanist_philologists and the Ciceronian elite are beneficiaries: the standard confers authority, chairs, and aesthetic prestige (low d). medieval_latin_authors, monastic_scribes, and vernacular-adjacent writers are targets with little or no exit: their texts and idiom are judged after the fact and they cannot contest it (high d). Technical writers are targets with constrained exit: they can classicize in some genres, but the technical core resists and their professional identity is fused with the idiom that resists. Printers and schoolmasters sit between: they collect from the standard but depend on it for their livelihood. Modern historical linguists are analytical observers outside the transfer.
 *
 * MANDATROPHY ANALYSIS:
 *   The rupture mandate was to recover a shared, teachable Latin from a fragmented transmission. Whether that mandate is still live is exactly what the readings contest: the standardization problem was real and is largely solved, while the corruption diagnosis has been substantially weakened by historical linguistics. On this reading the arrangement is not labeled piton because the beneficiaries still actively capture authority and the enforcement is not merely theatrical; the omega medieval_latin_corruption_hypothesis records the open question. If the corruption diagnosis were refuted, the standard would still coordinate, but its extractive component would be pure credential rent.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Which reading of the latin_correctness kernel is authoritative: is medieval Latin a legitimate continuation, corruption, or a domain-specific hybrid?',
    'Cross-reading comparison: hold the standing arrangement of Latin instruction and textual authority fixed and compare extractiveness, victim sets, and seat classifications across continuity_reading, hybrid_reading, and rupture_reading.',
    'Adopting the continuity reading would move medieval authors from victims to beneficiaries and lower extractiveness; adopting the hybrid reading would split the victim set by domain. The rupture reading''s own values apply only under its premise.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'This story instantiates the rupture reading of kernel latin_correctness; sibling readings are separate constraints.').

omega_variable(
    medieval_latin_corruption_hypothesis,
    'Is medieval Latin a degraded deviation from classical norms or a rule-governed continuation with independent innovation?',
    'Historical-linguistic corpora of medieval Latin (dictionaries, parsed corpora, scribal variation studies) and comparison with contemporary vernacular developments.',
    'If continuation, the extraction is aesthetic-ideological rather than corrective and the victim set expands; if genuine degradation in specific registers, part of the measured extraction is coordination cost.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(medieval_latin_corruption_hypothesis, empirical, 'Whether the corruption diagnosis has empirical content.').

omega_variable(
    classical_standard_heterogeneity,
    'Is there a single classical standard to reconstruct, given the heterogeneity of the surviving corpus (Plautus to Apuleius, technical prose versus Ciceronian oratory)?',
    'Philological analysis of the corpus''s internal variation and of which authors were canonized by which humanist schools.',
    'If no single standard exists, the rupture reading''s referent is itself a construction, and the victim set includes classical authors excluded by the chosen canon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(classical_standard_heterogeneity, conceptual, 'Whether the classical standard is a coherent single referent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(latin_correctness__rupture_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lati_tr_t0, latin_correctness__rupture_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(lati_tr_t5, latin_correctness__rupture_reading, theater_ratio, 5, 0.26).
narrative_ontology:measurement(lati_tr_t10, latin_correctness__rupture_reading, theater_ratio, 10, 0.32).
narrative_ontology:measurement(lati_tr_t15, latin_correctness__rupture_reading, theater_ratio, 15, 0.37).
narrative_ontology:measurement(lati_tr_t20, latin_correctness__rupture_reading, theater_ratio, 20, 0.41).
narrative_ontology:measurement(lati_tr_t25, latin_correctness__rupture_reading, theater_ratio, 25, 0.43).
narrative_ontology:measurement(lati_tr_t30, latin_correctness__rupture_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(lati_be_t0, latin_correctness__rupture_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(lati_be_t5, latin_correctness__rupture_reading, base_extractiveness, 5, 0.45).
narrative_ontology:measurement(lati_be_t10, latin_correctness__rupture_reading, base_extractiveness, 10, 0.55).
narrative_ontology:measurement(lati_be_t15, latin_correctness__rupture_reading, base_extractiveness, 15, 0.61).
narrative_ontology:measurement(lati_be_t20, latin_correctness__rupture_reading, base_extractiveness, 20, 0.65).
narrative_ontology:measurement(lati_be_t25, latin_correctness__rupture_reading, base_extractiveness, 25, 0.67).
narrative_ontology:measurement(lati_be_t30, latin_correctness__rupture_reading, base_extractiveness, 30, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(lati_su_t0, latin_correctness__rupture_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(lati_su_t5, latin_correctness__rupture_reading, suppression_requirement, 5, 0.4).
narrative_ontology:measurement(lati_su_t10, latin_correctness__rupture_reading, suppression_requirement, 10, 0.5).
narrative_ontology:measurement(lati_su_t15, latin_correctness__rupture_reading, suppression_requirement, 15, 0.56).
narrative_ontology:measurement(lati_su_t20, latin_correctness__rupture_reading, suppression_requirement, 20, 0.59).
narrative_ontology:measurement(lati_su_t25, latin_correctness__rupture_reading, suppression_requirement, 25, 0.61).
narrative_ontology:measurement(lati_su_t30, latin_correctness__rupture_reading, suppression_requirement, 30, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(latin_correctness__rupture_reading, information_standard).
narrative_ontology:affects_constraint(latin_correctness__rupture_reading, latin_correctness__continuity_reading).
narrative_ontology:affects_constraint(latin_correctness__rupture_reading, latin_correctness__hybrid_reading).

% DUAL FORMULATION NOTE:
% The latin_correctness kernel decomposes into three readings of the same standing arrangement of Latin authority: continuity (organic development), hybrid (domain-split legitimacy), and rupture (fixed classical standard versus medieval corruption). They share a referent but not an extractiveness value or victim set; cross-reading comparisons must fix the referent and vary only the reading, per the Îµ-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
