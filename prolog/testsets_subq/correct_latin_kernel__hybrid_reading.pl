% ============================================================================
% CONSTRAINT STORY: correct_latin_kernel__hybrid_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_correct_latin_kernel__hybrid_reading, []).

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
 *   constraint_id: correct_latin_kernel__hybrid_reading
 *   human_readable: Correct Latin, Hybrid Reading: Morphology Transmitted, Syntax and Lexicon Textually Recovered
 *   domain: historical_linguistics/philology/intellectual_history
 *
 * SUMMARY:
 *   This is the hybrid reading of the kernel 'correct Latin': the commitment
 *   that a single correct Latin exists, carried by the classical corpus and
 *   its grammatical tradition. The constraint is the normative standard
 *   administered by the Roman chancery and the schools, reformed at the
 *   Carolingian court, taught by grammarians from Donatus and Priscian,
 *   recovered by humanist philologists, and re-constituted by modern critical
 *   editors. The hybrid reading holds that the inflectional core was
 *   transmitted continuously through the schools while syntax and lexicon had
 *   to be recovered from texts, so reconstruction is a layered partial
 *   reoccupation rather than either internal correction or a single symbolic
 *   break. Assumptions: the constraint is the STANDARD, not the Latin
 *   language as such; beneficiaries are seats that convert correctness into
 *   authority or revenue; victims are seats that bear the conformity cost.
 *   Metrics are authored for the standing arrangement under contest as this
 *   reading sees it, the historical regime of Latin correctness, never for
 *   the reading's preferred alternative.
 *
 * KEY AGENTS:
 *   - medieval_latin_writers: primary target (moderate/constrained) - bear the conformity cost; their usages are later classified as corruption
 *   - roman_curia_and_chancery: primary institutional beneficiary and agenda setter (institutional/mobile) - licenses literacy and holds the benefices
 *   - carolingian_court_school: agenda setter (institutional/arbitrage) - imposes classical norms from privileged manuscript access
 *   - medieval_grammarians: agenda setter (organized/constrained) - transmit the morphological core
 *   - renaissance_humanists: agenda setter and beneficiary (powerful/arbitrage) - recover, print and sell the standard
 *   - critical_editors_modern: agenda setter (organized/mobile) - constitute the texts everyone reads
 *   - latin_pupils: target (powerless/constrained) - acquire the standard by drill
 *   - romance_vernacular_speakers: target (powerless/constrained) - drift out of the standard's reach
 *   - women_excluded_from_latin_learning: excluded (powerless/trapped) - barred from certification
 *   - modern_latin_sociolinguists: analytical observer (analytical/analytical) - outside check on the recovery narrative
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(correct_latin_kernel__hybrid_reading, 0.55).
domain_priors:suppression_score(correct_latin_kernel__hybrid_reading, 0.42).
domain_priors:theater_ratio(correct_latin_kernel__hybrid_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(correct_latin_kernel__hybrid_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(correct_latin_kernel__hybrid_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(correct_latin_kernel__hybrid_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(correct_latin_kernel__hybrid_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(correct_latin_kernel__hybrid_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(correct_latin_kernel__hybrid_reading, tangled_rope).
narrative_ontology:human_readable(correct_latin_kernel__hybrid_reading, "Correct Latin, Hybrid Reading: Morphology Transmitted, Syntax and Lexicon Textually Recovered").
narrative_ontology:topic_domain(correct_latin_kernel__hybrid_reading, "historical_linguistics/philology/intellectual_history").

domain_priors:requires_active_enforcement(correct_latin_kernel__hybrid_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(correct_latin_kernel__hybrid_reading, '77505c5c-4b66-457d-b25b-e01b6135dbd7').
narrative_ontology:cs_kernel_codification('77505c5c-4b66-457d-b25b-e01b6135dbd7', fixed_text).
narrative_ontology:cs_authority_grounding('77505c5c-4b66-457d-b25b-e01b6135dbd7', lineage).
narrative_ontology:cs_interpretation_layer_present('77505c5c-4b66-457d-b25b-e01b6135dbd7').
narrative_ontology:cs_reading_relation('77505c5c-4b66-457d-b25b-e01b6135dbd7', correct_latin_kernel__continuity_reading, influences).
narrative_ontology:cs_reading_relation('77505c5c-4b66-457d-b25b-e01b6135dbd7', correct_latin_kernel__discontinuity_reading, influences).
narrative_ontology:cs_axiom('77505c5c-4b66-457d-b25b-e01b6135dbd7', foundational, morphological_core_transmitted_not_reconstructed).
narrative_ontology:cs_axiom_status(morphological_core_transmitted_not_reconstructed, holdable).
narrative_ontology:cs_axiom_grounding('77505c5c-4b66-457d-b25b-e01b6135dbd7', morphological_core_transmitted_not_reconstructed, empirically_contingent).
narrative_ontology:cs_axiom('77505c5c-4b66-457d-b25b-e01b6135dbd7', foundational, syntax_and_lexicon_recovered_from_texts).
narrative_ontology:cs_axiom_status(syntax_and_lexicon_recovered_from_texts, holdable).
narrative_ontology:cs_axiom_grounding('77505c5c-4b66-457d-b25b-e01b6135dbd7', syntax_and_lexicon_recovered_from_texts, instrumental).
narrative_ontology:cs_axiom('77505c5c-4b66-457d-b25b-e01b6135dbd7', secondary, recovery_occurred_in_layers_not_once).
narrative_ontology:cs_axiom_status(recovery_occurred_in_layers_not_once, holdable).
narrative_ontology:cs_axiom_grounding('77505c5c-4b66-457d-b25b-e01b6135dbd7', recovery_occurred_in_layers_not_once, empirically_contingent).
narrative_ontology:cs_axiom('77505c5c-4b66-457d-b25b-e01b6135dbd7', secondary, medieval_deviation_is_simple_corruption).
narrative_ontology:cs_axiom_status(medieval_deviation_is_simple_corruption, overridden).
narrative_ontology:cs_axiom_grounding('77505c5c-4b66-457d-b25b-e01b6135dbd7', medieval_deviation_is_simple_corruption, conventional).
narrative_ontology:cs_reference_frame('77505c5c-4b66-457d-b25b-e01b6135dbd7', layered_grammatical_transmission).
narrative_ontology:cs_drift_state('77505c5c-4b66-457d-b25b-e01b6135dbd7', contemporary_medieval_latin_studies, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('77505c5c-4b66-457d-b25b-e01b6135dbd7', '').
narrative_ontology:cs_kernel_id(correct_latin_kernel__hybrid_reading, correct_latin_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(correct_latin_kernel__hybrid_reading, roman_curia_and_chancery).
narrative_ontology:constraint_beneficiary(correct_latin_kernel__hybrid_reading, renaissance_humanists).
narrative_ontology:constraint_victim(correct_latin_kernel__hybrid_reading, medieval_latin_writers).
narrative_ontology:constraint_victim(correct_latin_kernel__hybrid_reading, latin_pupils).
narrative_ontology:constraint_victim(correct_latin_kernel__hybrid_reading, romance_vernacular_speakers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Clerks, monks and notaries who compose and copy in the inherited Latin of the schools. Their inflectional paradigms are the classical inventory, learned from Donatus and Priscian, but their word order, constructions and vocabulary are shaped by the vernacular, by legal formulas, and by the subject matter of their texts. Later editors treat what they wrote as scribal corruption, so their usages survive mainly as variant readings, as vulgarisms to be emended away, or in the rare manuscripts an editor chooses not to normalize.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__hybrid_reading, medieval_latin_writers, payer,
    moderate, biographical, constrained, regional).

% Maintains the chancery, the liturgy, the canon-law texts and the schools that license Latin literacy. It certifies who may write and who may teach, and it holds the benefices attached to those certifications; conformity is converted into administrative capacity and legitimacy. Its authority rests on custody of the tradition, so it has a standing interest in the standard being ancient, unified and recoverable rather than merely customary.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__hybrid_reading, roman_curia_and_chancery, agenda_setter,
    institutional, generational, mobile, continental).
narrative_ontology:stakeholder_secondary_role(correct_latin_kernel__hybrid_reading, roman_curia_and_chancery, beneficiary).

% Alcuin and the palace school reform orthography, grammar and punctuation against classical models, correcting manuscripts and imposing Roman pronunciation and spelling across an empire of speakers who no longer speak Latin. Privileged access to the best manuscripts is exactly what lets them define what counts as correct; their reform incidentally makes Latin a learned superstrate distinct from the Romance vernaculars.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__hybrid_reading, carolingian_court_school, agenda_setter,
    institutional, generational, arbitrage, continental).

% Schoolmasters and commentators who teach from Donatus and Priscian, gloss the ancients, and set the exercises that transmit the morphological core. They have no independent authority to revise the canon; their competence lies in applying inherited rules to texts, and their livelihood depends on the correctness they certify.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__hybrid_reading, medieval_grammarians, agenda_setter,
    organized, biographical, constrained, regional).

% Scholars and their printers who recover, collate and emend classical manuscripts, produce grammars and editions, and denounce medieval Latin as barbarous. Recovery is a market as much as a scholarship: editions, schoolbooks and chairs circulate through printing houses and patrons. They move between courts, universities and the press, and the standard they establish is the one they have the means to publish.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__hybrid_reading, renaissance_humanists, agenda_setter,
    powerful, generational, arbitrage, continental).
narrative_ontology:stakeholder_secondary_role(correct_latin_kernel__hybrid_reading, renaissance_humanists, beneficiary).

% Philologists who constitute the texts from which the standard is read, deciding which readings are classical, which are medieval, and which are errors. They work in universities and learned societies with reputations at stake in the layering of recovery; their editions are the practical form the kernel takes for everyone else.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__hybrid_reading, critical_editors_modern, agenda_setter,
    organized, generational, mobile, global).

% Children who spend years memorizing paradigms, vocabulary and idioms and are shamed or beaten for errors. They do not choose the standard and cannot renegotiate it. The morphology they learn was preserved by exactly this drill, while the syntax and lexicon they acquire come from the recovered texts.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__hybrid_reading, latin_pupils, payer,
    powerless, biographical, constrained, national).

% Speakers whose everyday tongue drifts steadily away from the written standard, until the Latin they hear in church is no longer intelligible as the Latin they would speak. They can move into vernacular literatures, but that means losing access to the prestige and administration the learned language carries; their speech is what the standard defines itself against.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__hybrid_reading, romance_vernacular_speakers, payer,
    powerless, generational, constrained, regional).

% Religious and lay women barred from the schools, universities and chanceries where correctness is certified. Some acquire Latin privately and are still shut out of the offices that make it count; they would contest the standard's authority to license only a male clerical class, but they are not in the rooms where the canon is set.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__hybrid_reading, women_excluded_from_latin_learning, excluded,
    powerless, biographical, trapped, local).

% Historians of Latin and of Romance who study the written record as evidence of changing spoken norms rather than as a fall from correctness. They sit outside the licensing apparatus and can compare the standard's self-description with the manuscript data; their analyses are the main outside check on whether continuity or recovery is doing the explanatory work.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__hybrid_reading, modern_latin_sociolinguists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(correct_latin_kernel__hybrid_reading, roman_curia_and_chancery).
narrative_ontology:fixing_cost_class(correct_latin_kernel__hybrid_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single written learned language across Latin Christendom so that law, liturgy, scholarship, diplomacy and archives stay mutually intelligible among people who share no spoken tongue; the school tradition transmits a common morphological core so a text written in one region can be read in another.
% TRANSFER_FUNCTION: Moves conformity labor (years of drill, scribal self-correction, editorial normalization) from writers and pupils into the institutions that certify correctness, and moves authority and material support (benefices, chairs, printing revenue, prestige) from the broad community of Latin users to those institutions; the recovered text is the medium through which both flows pass.
% ABSENT_VOICES: Women barred from the schools and chanceries where correctness is certified, vernacular speakers whose tongue was the actual medium of the drifting syntax and lexicon, and the medieval writers themselves, whose idiom enters the record only as corruption. Their objections survive in vernacular literatures, in unnormalized manuscripts, and in the apologies scribes wrote for their own Latin; none of them sat where the canon was set.
% DISAPPEARANCE_RATIONALE: If the standard vanished overnight, the licensing apparatus (schools, benefices, editorial canons, liturgical texts) would reorganize immediately around vernaculars or other learned codes; but the manuscript corpus would remain readable, because the morphology the standard preserved is in the texts themselves. The rearrangement is institutional, not textual, and that asymmetry is itself evidence for the hybrid reading.
% FOUNDING_PROBLEM: After the collapse of Roman schooling, a multilingual clerical class needed a written code that could connect law, liturgy and learning to the authoritative texts of the patristic and classical past, and a way to know who was competent to use it.
% FOUNDING_PROBLEM_CORROBORATION: The curia and the schools attest that the problem is still live: the corpus still needs competent readers and the liturgy still needs a stable text. Historians of Latin and Romance, working outside the licensing apparatus, attest that the communicative problem is dead and that what persists is a scholarly and ceremonial arrangement. The medieval writers' own apologies attest that the standard was already felt as external in the very period it claims to describe.
narrative_ontology:disappearance_verdict(correct_latin_kernel__hybrid_reading, world_rearranges).
narrative_ontology:founding_problem_status(correct_latin_kernel__hybrid_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(correct_latin_kernel__hybrid_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(correct_latin_kernel__hybrid_reading, 'none', 1).
narrative_ontology:epsilon_provenance(correct_latin_kernel__hybrid_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(correct_latin_kernel__hybrid_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(correct_latin_kernel__hybrid_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(correct_latin_kernel__hybrid_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.55 at the terminal point and peaks at 0.66 after the humanist and Tridentine consolidations: the standard demands years of acquisition and continuous textual conformity from agents who cannot renegotiate it, while delivering a genuine shared code. Suppression is 0.42 terminal against a 0.62 peak: enforcement was active at the Carolingian reform, in the schools, and in confessional censorship, but never total, and it declines as Latin loses institutional functions. Theater is 0.55 terminal against 0.08 at the start: early medieval Latin is mostly work, while in the modern period much of the standard's activity is ceremonial, editorial display and credentialing. Accessibility collapse (0.50) and resistance (0.45) are authored for the whole arrangement: alternatives existed (vernaculars, medieval registers) but were penalized inside the learned sphere, and resistance was intermittent rather than revolutionary. The claim (tangled_rope) and the metrics are authored independently: I claim a hybrid coordination/extraction structure because the code genuinely coordinated and the standard genuinely extracted, and I did not tune the metrics toward that claim. The terminal values describe a pitonward drift that the engine may well classify differently at the payer seats; that divergence is data, not an error. All three tracked metrics share one time grid (400, 600, 800, 850, 1200, 1450, 1550, 1700, 1900, 2000) so the Carolingian jump, the humanist rise and the modern decline are each visible in every series.
 *
 * PERSPECTIVAL GAP:
 *   From the curia's seat the standard is a trust that preserves an inheritance and licenses competence; from the medieval writer's seat it is an external norm applied retroactively by editors who never answer to the writer; from the humanist's seat it is a recovery and a market; from the pupil's seat it is drill and punishment. The engine computes these differences from power and exit options rather than from the narrative labels, so the same constraint should read as coordinated from the institutional seats and extractive from the constrained ones.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: roman_curia_and_chancery (licenses literacy, holds benefices, converts correctness into administrative authority) and renaissance_humanists (recover, print and sell the standard). Both have mobile or arbitrage-grade access to the textual base, so the derivation places them near the beneficiary end, moderated because both also carry administrative cost. Targets: medieval_latin_writers, latin_pupils, romance_vernacular_speakers. All pay conformity costs with constrained exits, so the derivation places them near the target end; the excluded seat (women barred from certification) is outside the exchange altogether and is trapped rather than constrained. The observer seat (modern_latin_sociolinguists) is analytically mobile and neither collects nor pays. No directionality overrides are declared: the beneficiary/victim declarations plus exit options already differentiate the seats, and an override would be honest only if the derived d were wrong.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question for this reading is whether the recovery mandate has outlived its function. The hybrid reading resists the strong version, because morphological continuity shows the standard was partly immanent; the recovery layer was not the whole of it. But the layered apparatus has its own inertia: at the terminal point the measurements show high theater (0.55), moderate extraction (0.55) and declining suppression (0.42), the profile of a standard maintained largely by institutional habit while the founding coordination problem is solved by other means. I do not declare mandatrophy_resolved, because the interpretive community still needs a norm for reading the corpus and the recovery layers are still being extended; the pitonward drift is real but partial, and the engine can weigh it against the tangled_rope claim.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_partition_location,
    'Where exactly does the continuity/recovery boundary fall: at morphology versus syntax-lexicon, or at the written register versus the spoken substrate?',
    'Compare the structural deltas the three readings predict against the manuscript evidence for inflectional paradigms, syntactic constructions and lexical strata; a corpus of dated texts can discriminate readings that predict different evidence.',
    'If the split is in the register rather than the subsystem, the hybrid reading''s extraction profile changes: morphology would be continuous only as a schooled artifact rather than as transmitted language.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_partition_location, conceptual, 'Where the hybrid reading locates the continuity/recovery divide; records that this constraint is one reading of correct_latin_kernel and what a sibling reading would change.').

omega_variable(
    morphology_continuity_artifact,
    'Is the continuity of morphology evidence of transmission, or an artifact of grammar-school drill preserving paradigms after the spoken language lost them?',
    'Compare written paradigms against the reconstructed spoken variety (Romance evidence, error patterns in manuscripts, grammarians'' complaints about pronunciation and case); if paradigm stability tracks schooling rather than speech, it is an artifact of the standard.',
    'If artifact, the hybrid reading''s continuity is produced by the same apparatus that produces recovery, and the extraction measure should rise rather than fall for the morphology component.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(morphology_continuity_artifact, empirical, 'Whether morphological continuity is transmitted or taught.').

omega_variable(
    layering_attribution,
    'Which layer of recovery should be credited with the standard we now have: Carolingian, twelfth-century, humanist, or modern critical editing?',
    'Stratigraphic comparison of editions and grammatical texts across periods, tracing when each norm entered the curriculum and the apparatus.',
    'Different attributions shift the receipt of extraction between the seats (curia, humanists, editors) and change the estimated fixing cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(layering_attribution, empirical, 'Which recovery layer is responsible for the contemporary standard.').

omega_variable(
    suppression_internalized_or_structural,
    'Is the suppression of non-classical usage structural (institutional enforcement) or internalized (writers policing themselves as barbarous)?',
    'Study of scribal self-correction, apology topoi and prologues; if writers apologize for their own idiom before any censor acts, the suppression is substantially internalized.',
    'If internalized, effective suppression is higher than the institutional measure suggests and the medieval writers'' seat sits closer to identity-locked than constrained.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_internalized_or_structural, empirical, 'Structural versus internalized suppression of medieval usage.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(correct_latin_kernel__hybrid_reading, 400, 2000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(corr_tr_t400, correct_latin_kernel__hybrid_reading, theater_ratio, 400, 0.08).
narrative_ontology:measurement(corr_tr_t600, correct_latin_kernel__hybrid_reading, theater_ratio, 600, 0.12).
narrative_ontology:measurement(corr_tr_t800, correct_latin_kernel__hybrid_reading, theater_ratio, 800, 0.18).
narrative_ontology:measurement(corr_tr_t850, correct_latin_kernel__hybrid_reading, theater_ratio, 850, 0.26).
narrative_ontology:measurement(corr_tr_t1200, correct_latin_kernel__hybrid_reading, theater_ratio, 1200, 0.3).
narrative_ontology:measurement(corr_tr_t1450, correct_latin_kernel__hybrid_reading, theater_ratio, 1450, 0.36).
narrative_ontology:measurement(corr_tr_t1550, correct_latin_kernel__hybrid_reading, theater_ratio, 1550, 0.42).
narrative_ontology:measurement(corr_tr_t1700, correct_latin_kernel__hybrid_reading, theater_ratio, 1700, 0.46).
narrative_ontology:measurement(corr_tr_t1900, correct_latin_kernel__hybrid_reading, theater_ratio, 1900, 0.51).
narrative_ontology:measurement(corr_tr_t2000, correct_latin_kernel__hybrid_reading, theater_ratio, 2000, 0.55).

% Extraction over time
narrative_ontology:measurement(corr_be_t400, correct_latin_kernel__hybrid_reading, base_extractiveness, 400, 0.3).
narrative_ontology:measurement(corr_be_t600, correct_latin_kernel__hybrid_reading, base_extractiveness, 600, 0.38).
narrative_ontology:measurement(corr_be_t800, correct_latin_kernel__hybrid_reading, base_extractiveness, 800, 0.45).
narrative_ontology:measurement(corr_be_t850, correct_latin_kernel__hybrid_reading, base_extractiveness, 850, 0.58).
narrative_ontology:measurement(corr_be_t1200, correct_latin_kernel__hybrid_reading, base_extractiveness, 1200, 0.56).
narrative_ontology:measurement(corr_be_t1450, correct_latin_kernel__hybrid_reading, base_extractiveness, 1450, 0.6).
narrative_ontology:measurement(corr_be_t1550, correct_latin_kernel__hybrid_reading, base_extractiveness, 1550, 0.66).
narrative_ontology:measurement(corr_be_t1700, correct_latin_kernel__hybrid_reading, base_extractiveness, 1700, 0.63).
narrative_ontology:measurement(corr_be_t1900, correct_latin_kernel__hybrid_reading, base_extractiveness, 1900, 0.58).
narrative_ontology:measurement(corr_be_t2000, correct_latin_kernel__hybrid_reading, base_extractiveness, 2000, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(corr_su_t400, correct_latin_kernel__hybrid_reading, suppression_requirement, 400, 0.15).
narrative_ontology:measurement(corr_su_t600, correct_latin_kernel__hybrid_reading, suppression_requirement, 600, 0.22).
narrative_ontology:measurement(corr_su_t800, correct_latin_kernel__hybrid_reading, suppression_requirement, 800, 0.34).
narrative_ontology:measurement(corr_su_t850, correct_latin_kernel__hybrid_reading, suppression_requirement, 850, 0.52).
narrative_ontology:measurement(corr_su_t1200, correct_latin_kernel__hybrid_reading, suppression_requirement, 1200, 0.48).
narrative_ontology:measurement(corr_su_t1450, correct_latin_kernel__hybrid_reading, suppression_requirement, 1450, 0.52).
narrative_ontology:measurement(corr_su_t1550, correct_latin_kernel__hybrid_reading, suppression_requirement, 1550, 0.62).
narrative_ontology:measurement(corr_su_t1700, correct_latin_kernel__hybrid_reading, suppression_requirement, 1700, 0.58).
narrative_ontology:measurement(corr_su_t1900, correct_latin_kernel__hybrid_reading, suppression_requirement, 1900, 0.5).
narrative_ontology:measurement(corr_su_t2000, correct_latin_kernel__hybrid_reading, suppression_requirement, 2000, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(correct_latin_kernel__hybrid_reading, identity_coordination).
narrative_ontology:affects_constraint(correct_latin_kernel__hybrid_reading, correct_latin_kernel__continuity_reading).
narrative_ontology:affects_constraint(correct_latin_kernel__hybrid_reading, correct_latin_kernel__discontinuity_reading).

% DUAL FORMULATION NOTE:
% Constraint family: correct_latin_kernel is one commitment read as three constraints (continuity, discontinuity, hybrid). This file is the hybrid reading; family members are separate stories because each reading assigns a different epsilon to the same referent, and the committer structure is recorded here in the omega variables rather than folded into this reading's metrics.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
