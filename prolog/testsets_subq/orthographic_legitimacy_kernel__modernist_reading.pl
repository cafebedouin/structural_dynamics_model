% ============================================================================
% CONSTRAINT STORY: orthographic_legitimacy_kernel__modernist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_orthographic_legitimacy_kernel__modernist_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: orthographic_legitimacy_kernel__modernist_reading
 *   human_readable: Republican Latin-Script Orthographic Legitimacy (Modernist Reading of the Orthographic Legitimacy Kernel)
 *   domain: political linguistics / state formation / commitment systems
 *
 * SUMMARY:
 *   On 1 November 1928 the Turkish Grand National Assembly enacted Law No.
 *   1353 on the Adoption and Application of the Turkish Alphabet, replacing
 *   the Arabic-script Ottoman orthography with a 29-letter Latin alphabet
 *   fitted to Turkish vowel harmony and barring the old script from public
 *   print, schooling, and official correspondence. This file instantiates the
 *   modernist reading of the orthographic legitimacy kernel: the reform's
 *   legitimacy derives from alignment with Western/European modernity and
 *   from rupture with the Ottoman/Islamic past, and the script change is
 *   treated as constitutive of the new national identity rather than merely
 *   instrumental to literacy. The referent assessed is the standing
 *   republican Latin-script arrangement as it governs public literacy,
 *   printing, education, and religious text from 1928 to the centennial. Per
 *   the epsilon-invariance principle this file authors only this reading; the
 *   sibling structure lives in kernel_context and the omegas, not in the
 *   metrics.
 *
 * KEY AGENTS:
 *   - - kemalist_state_apparatus: agenda setter and beneficiary (institutional/arbitrage) - administers and enforces the script rule, collects the print and schooling monopoly
 *   - - republican_educated_class: beneficiary (organized/mobile) - inherits the vacated cultural and professional positions
 *   - - ottoman_literate_elites: primary target (moderate/constrained) - bears the loss of public literacy and cultural authority
 *   - - religious_scholars_ulema: primary target (organized/identity_locked) - bears the severance of the canonical text from public literacy
 *   - - quran_school_students: secondary target (powerless/trapped) - bear the cost with no voice
 *   - - ottoman_script_press_editors: excluded (organized/trapped) - objectors removed from the conversation before the vote
 *   - - western_observers: analytical observer (organized/analytical) - sees the legitimation structure because it supplies the standard of modernity being cited
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(orthographic_legitimacy_kernel__modernist_reading, 0.6).
domain_priors:suppression_score(orthographic_legitimacy_kernel__modernist_reading, 0.55).
domain_priors:theater_ratio(orthographic_legitimacy_kernel__modernist_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__modernist_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__modernist_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__modernist_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__modernist_reading, accessibility_collapse, 0.66).
narrative_ontology:constraint_metric(orthographic_legitimacy_kernel__modernist_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(orthographic_legitimacy_kernel__modernist_reading, tangled_rope).
narrative_ontology:human_readable(orthographic_legitimacy_kernel__modernist_reading, "Republican Latin-Script Orthographic Legitimacy (Modernist Reading of the Orthographic Legitimacy Kernel)").
narrative_ontology:topic_domain(orthographic_legitimacy_kernel__modernist_reading, "political linguistics / state formation / commitment systems").

domain_priors:requires_active_enforcement(orthographic_legitimacy_kernel__modernist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(orthographic_legitimacy_kernel__modernist_reading, '4f66e430-3013-429c-8f6d-4bce20916980').
narrative_ontology:cs_kernel_codification('4f66e430-3013-429c-8f6d-4bce20916980', formalized).
narrative_ontology:cs_authority_grounding('4f66e430-3013-429c-8f6d-4bce20916980', extraction).
narrative_ontology:cs_interpretation_layer_present('4f66e430-3013-429c-8f6d-4bce20916980').
narrative_ontology:cs_reading_relation('4f66e430-3013-429c-8f6d-4bce20916980', orthographic_legitimacy_kernel__continuity_reading, forecloses).
narrative_ontology:cs_reading_relation('4f66e430-3013-429c-8f6d-4bce20916980', orthographic_legitimacy_kernel__instrumentalist_reading, influences).
narrative_ontology:cs_axiom('4f66e430-3013-429c-8f6d-4bce20916980', foundational, rupture_from_ottoman_inheritance_confers_legitimacy).
narrative_ontology:cs_axiom_status(rupture_from_ottoman_inheritance_confers_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('4f66e430-3013-429c-8f6d-4bce20916980', rupture_from_ottoman_inheritance_confers_legitimacy, conventional).
narrative_ontology:cs_axiom('4f66e430-3013-429c-8f6d-4bce20916980', foundational, western_civilizational_alignment_measures_modernity).
narrative_ontology:cs_axiom_status(western_civilizational_alignment_measures_modernity, holdable).
narrative_ontology:cs_axiom_grounding('4f66e430-3013-429c-8f6d-4bce20916980', western_civilizational_alignment_measures_modernity, instrumental).
narrative_ontology:cs_reference_frame('4f66e430-3013-429c-8f6d-4bce20916980', rupture_modernization_framework).
narrative_ontology:cs_drift_state('4f66e430-3013-429c-8f6d-4bce20916980', post_secular_revival, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('4f66e430-3013-429c-8f6d-4bce20916980', '').
narrative_ontology:cs_kernel_id(orthographic_legitimacy_kernel__modernist_reading, orthographic_legitimacy_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(orthographic_legitimacy_kernel__modernist_reading, kemalist_state_apparatus).
narrative_ontology:constraint_beneficiary(orthographic_legitimacy_kernel__modernist_reading, republican_educated_class).
narrative_ontology:constraint_victim(orthographic_legitimacy_kernel__modernist_reading, ottoman_literate_elites).
narrative_ontology:constraint_victim(orthographic_legitimacy_kernel__modernist_reading, religious_scholars_ulema).
narrative_ontology:constraint_victim(orthographic_legitimacy_kernel__modernist_reading, quran_school_students).
narrative_ontology:constraint_vindicates(orthographic_legitimacy_kernel__modernist_reading, linguistic_nationalism_doctrine).
narrative_ontology:constraint_vindicates(orthographic_legitimacy_kernel__modernist_reading, secular_laicist_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the 1928 alphabet law, the national schools, the education ministry's textbook and print monopoly, and later the language association. It defines what counts as public literacy, licenses what may be printed and taught, and enforces the exclusion of Arabic script from official and public correspondence. Its own legitimacy is fused with the reform: it can shift between strict and relaxed enforcement postures, but abandoning the script would be an identity crisis rather than a policy change.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__modernist_reading, kemalist_state_apparatus, agenda_setter,
    institutional, generational, arbitrage, national).

% Formed in the Republic's own schools and universities. Its cultural capital, career paths, and print positions are Latin-script, and it inherited the teaching, journalism, and civil-service posts vacated by Ottoman-trained literati. It collects the status transfer without administering the rule, and it can move between institutions, regions, and media within the national system.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__modernist_reading, republican_educated_class, beneficiary,
    organized, biographical, mobile, national).

% Ottoman-trained officials, journalists, poets, and lawyers whose professional competence was written in the Arabic-script register. After 1928 that literacy is unusable in public life; many relearn in adult schools, but their cultural authority is demoted and the texts they were formed on are barred from the new curriculum. Exit means abandoning the register that constituted their standing.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__modernist_reading, ottoman_literate_elites, payer,
    moderate, biographical, constrained, national).

% Religious scholars whose authority rests on the Quran, hadith, and Ottoman religious commentary written in Arabic script. The medreses were closed in 1924; after 1928 Quranic instruction is driven out of public schooling into monitored or clandestine settings, and Arabic teaching is restricted and supervised. Their identity is fused with the canonical text, so compliance would mean abandoning the basis of their authority.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__modernist_reading, religious_scholars_ulema, payer,
    organized, generational, identity_locked, national).

% Children in mosque-based instruction who learn an Arabic-script canon that is legally barred from public use. Their literacy is legitimate only in private religious settings, and their prospects depend on how far the state tolerates that instruction in any given decade. They bear the youngest share of the cost and have no voice in setting it.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__modernist_reading, quran_school_students, payer,
    powerless, biographical, trapped, local).

% Editors and printers of the Ottoman-language press who argued for a transition period or for retaining Arabic script for classical and religious texts. The 1928 vote occurred in a near-unanimous Assembly under a closed political field, so their objection is not represented in the reform's legitimation narrative; their presses were converted or closed.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__modernist_reading, ottoman_script_press_editors, excluded,
    organized, biographical, trapped, national).

% European diplomats, journalists, and philologists who received the reform as evidence of Turkey's accession to Western civilization. Their recognition underwrites the modernist claim that legitimacy derives from alignment with European modernity; they observe and applaud without bearing costs or setting rules.
narrative_ontology:constraint_stakeholder(orthographic_legitimacy_kernel__modernist_reading, western_observers, observer,
    organized, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(orthographic_legitimacy_kernel__modernist_reading, kemalist_state_apparatus).
narrative_ontology:fixing_cost_class(orthographic_legitimacy_kernel__modernist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single phonemic orthography matched to Turkish vowel harmony, unifies print and administration on one character set, and makes mass primary schooling tractable with a small alphabet.
% TRANSFER_FUNCTION: Moves cultural capital and print authority from the Ottoman literate and religious class to the republican state and its schooled class, and moves control over the written word of religion from the ulema to the state's education apparatus.
% ABSENT_VOICES: Ottoman-trained literati, the ulema, Quran-school students, and the Ottoman-language press were outside the decision; the 1928 Assembly vote was near-unanimous under a closed political field. Kurdish-speaking citizens, whose script tradition was Arabic-based and whose written language was later banned outright, would contest the equation of Turkish phonology with the national script.
% DISAPPEARANCE_RATIONALE: If the Latin-script requirement and its enforcement vanished, religious and Kurdish communities would return to Arabic script within a generation, Ottoman texts would re-enter the curriculum without transliteration, and the republic's civilizational self-presentation would lose its most concrete marker; print, schooling, and the bureaucracy would all reorganize around a different standard.
% FOUNDING_PROBLEM: The Ottoman written register fused script with Ottoman-Islamic authority, was ill-fitted to Turkish vowel structure, and locked literacy to a narrow elite while keeping the written word of religion under clerical control.
% FOUNDING_PROBLEM_CORROBORATION: Literacy statistics and comparative script-reform research corroborate the literacy half from outside the state's own testimony. Ottoman literary scholars, religious communities, and Kurdish-language advocates dispute that the rupture was necessary to the literacy gain, and no beneficiary attests the rupture's costs. The state attests that the problem is still live; its critics attest that the problem was solved and the rupture is now the point.
narrative_ontology:disappearance_verdict(orthographic_legitimacy_kernel__modernist_reading, world_rearranges).
narrative_ontology:founding_problem_status(orthographic_legitimacy_kernel__modernist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(orthographic_legitimacy_kernel__modernist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(orthographic_legitimacy_kernel__modernist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(orthographic_legitimacy_kernel__modernist_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(orthographic_legitimacy_kernel__modernist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(orthographic_legitimacy_kernel__modernist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(orthographic_legitimacy_kernel__modernist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.60 at the interval end with a peak of 0.76 around 1938-40: the reform transferred the value of print literacy, teaching, and religious reading from the Ottoman literate class and the ulema to a state-centred schooled class, and the transfer was not compensated. Suppression is 0.55 at the end and 0.86 at the peak: the ban was statutory and criminal, enforced through press conversion, a school monopoly, the closure of medreses (1924) and tekkes (1925), the Turkish call to prayer (1932), and later the prohibition of Kurdish in written public life (Law 2932, 1983), which eased after 1991. Theater is 0.42 at the end and rises across the interval: anniversary ritual, the tutelary rhetoric of the alphabet as the republic's foundation stone, and the recurring Ottoman-course controversies are performative defenses of a rule now maintained mostly by habit and schooling. Accessibility collapse is 0.66: the alternative register was legally barred and its teaching institutions destroyed, though it survived in religious and Kurdish settings. Resistance is 0.50 averaged over the interval: high at the outset (the 1925 Sheikh Said rebellion preceded the reform; Said Nursi's circles and press dissent), lower after 1950, rearticulated in the neo-Ottoman revival. The claimed type is the author's structural judgement - the reform solves a real coordination problem and extracts asymmetrically through the same structure - while the metrics are what I believe descriptively true of the operation; they were not tuned to the claim, and the engine may compute the ulema's seat as considerably more extractive than the state's. The measurement series oscillate rather than drift monotonically: enforcement hardens 1928-40, relaxes after 1950, plateaus through the 1960s-70s, re-hardens after the 1980 coup, and partially liberalizes from 1991 before the neo-Ottoman revival. That oscillation is part of how the reform stays non-revisable, each relaxation followed by reassertion.
 *
 * PERSPECTIVAL GAP:
 *   From the state seat the reform is the founding act of republican literacy, a coordination achievement that made a nation legible to itself. From the ulema seat the same structure is a confiscation of the written word of God: the canonical text was left intact but severed from public literacy, and the institutions that carried it were dissolved. From the Ottoman literati seat it is a demotion - relearning is possible, but accumulated competence and texts are barred. From the new educated class it is opportunity, since posts opened as others' cultural capital closed. The engine computes these divergences from power, exit options, and beneficiary/victim declarations; the author does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Two beneficiary groups get low directionality because the arrangement subsidizes them: the Kemalist state apparatus (arbitrage exit, since it sets the rules and can adjust enforcement, so not a full zero) and the republican educated class (mobile within the national system). Three victim groups get high directionality: Ottoman literati (constrained exit - relearning costs the register that formed them), the ulema (identity-locked - authority fused with the canonical text, so near the full-target end), and Quran-school students (trapped - powerless and dependent on state tolerance). Press editors are excluded rather than paying directly: their objection was removed before the vote, so they register as an absence rather than a seat. Western observers sit at the analytical end, neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint's mandate has two components with different life expectancies. The coordination mandate - a standard orthography for Turkish print and schooling - is live and self-sustaining after a century of practice. The rupture mandate - that legitimacy derives from severing the Ottoman/Islamic inheritance - has been contested since 1950 and is now openly renegotiated through Ottoman courses in religious secondary schools, neo-Ottoman official rhetoric, and Kurdish script rights. The R5 interview records the founding problem as contested rather than dead: the literacy problem is largely solved, but the parties dispute whether the rupture was ever the problem or the point. Because the status is contested while the disappearance verdict is world_rearranges, the mismatch consumer should not fire a capture flag; the theater ratio records that a growing share of the reform's defense is commemorative rather than functional.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'The kernel ''orthographic legitimacy'' is contested: is a script''s authority located in civilizational rupture (this reading), in continuity with the inherited tradition, or in instrumental literacy outcomes?',
    'Author the sibling readings as separate epsilon-invariant constraints over the same Ottoman/Turkish referent and compare their beneficiary and victim sets; the disagreement is located at the legitimacy source, not at the orthographic facts.',
    'If legitimacy is located in instrumental literacy outcomes, the victim set shifts from the Ottoman literate class to those excluded from literacy by the script; if in continuity, the religious and traditional inheritors become beneficiaries and the state a payer, which would move this story''s directionality assignments substantially.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the kernel readings disagree: the source of orthographic legitimacy, not the script facts.').

omega_variable(
    ottoman_literate_displacement_measure,
    'What fraction of the Ottoman literate class was actually rendered illiterate by the change, versus transliterating within a decade?',
    'Archival cohorts of Ottoman school graduates, press circulation before and after 1928, and enrollment records from the national schools and adult courses.',
    'If displacement was rapid and shallow, extractiveness is lower and the extraction story is about cultural authority rather than literacy loss; if deep and lasting, the authored extractiveness is conservative.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ottoman_literate_displacement_measure, empirical, 'The measured depth of literacy loss among the Ottoman literate class.').

omega_variable(
    constitutive_versus_instrumental,
    'Was the script change constitutive of the national identity transformation, or instrumental to literacy and administration?',
    'Compare with other script reforms - Soviet Latinization campaigns, Japanese occupation script policies, post-colonial script choices - where literacy outcomes were pursued under different legitimacy narratives.',
    'If constitutive, the extraction is the point and the constraint sits closer to a snare; if instrumental, the coordination function dominates and a rope or tangled-rope reading is better supported. This reading asserts the constitutive claim, so the two outcomes place the same facts in different types.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(constitutive_versus_instrumental, conceptual, 'Whether the script change was the identity transformation itself or a tool for literacy.').

omega_variable(
    resistance_attribution,
    'Is resistance to the reform about the script''s sacred status, or about the broader secularization program it was bundled with?',
    'Disentangle from contemporaneous reforms (caliphate abolition 1924, hat law 1925, tekke closure 1925, civil code 1926) by tracing the objects of Kurdish and religious opposition across the period.',
    'If resistance targets secularization generally, the script constraint''s own resistance is lower and part of its suppression is inherited from adjacent constraints rather than generated by it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(resistance_attribution, empirical, 'Whether the resistance measured belongs to this constraint or to its bundled neighbours.').

omega_variable(
    kurdish_script_differential,
    'Does the later enforcement of Arabic-script bans against Kurdish speakers (1983-1991) belong to this constraint, or to a separate assimilation constraint?',
    'Apply the epsilon-invariance test: if changing the observable (Kurdish written public life rather than Turkish religious text) changes epsilon, the observer is looking at a different constraint; compare the ban''s function for Turkish religious conservatives against its function for Kurdish speakers.',
    'If separate, the extractiveness attributed to this constraint drops and the constraint family grows by one, with the modernist reading influencing rather than containing the assimilation constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kurdish_script_differential, conceptual, 'Whether Kurdish script prohibition is the same constraint or a linked sibling.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(orthographic_legitimacy_kernel__modernist_reading, 0, 96).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(orth_tr_t0, orthographic_legitimacy_kernel__modernist_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement_basis(orth_tr_t0, observed).
narrative_ontology:measurement(orth_tr_t12, orthographic_legitimacy_kernel__modernist_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement_basis(orth_tr_t12, observed).
narrative_ontology:measurement(orth_tr_t24, orthographic_legitimacy_kernel__modernist_reading, theater_ratio, 24, 0.32).
narrative_ontology:measurement_basis(orth_tr_t24, observed).
narrative_ontology:measurement(orth_tr_t36, orthographic_legitimacy_kernel__modernist_reading, theater_ratio, 36, 0.36).
narrative_ontology:measurement_basis(orth_tr_t36, observed).
narrative_ontology:measurement(orth_tr_t48, orthographic_legitimacy_kernel__modernist_reading, theater_ratio, 48, 0.38).
narrative_ontology:measurement_basis(orth_tr_t48, observed).
narrative_ontology:measurement(orth_tr_t60, orthographic_legitimacy_kernel__modernist_reading, theater_ratio, 60, 0.4).
narrative_ontology:measurement_basis(orth_tr_t60, observed).
narrative_ontology:measurement(orth_tr_t72, orthographic_legitimacy_kernel__modernist_reading, theater_ratio, 72, 0.42).
narrative_ontology:measurement_basis(orth_tr_t72, observed).
narrative_ontology:measurement(orth_tr_t84, orthographic_legitimacy_kernel__modernist_reading, theater_ratio, 84, 0.42).
narrative_ontology:measurement_basis(orth_tr_t84, observed).
narrative_ontology:measurement(orth_tr_t96, orthographic_legitimacy_kernel__modernist_reading, theater_ratio, 96, 0.42).
narrative_ontology:measurement_basis(orth_tr_t96, observed).

% Extraction over time
narrative_ontology:measurement(orth_be_t0, orthographic_legitimacy_kernel__modernist_reading, base_extractiveness, 0, 0.66).
narrative_ontology:measurement_basis(orth_be_t0, observed).
narrative_ontology:measurement(orth_be_t12, orthographic_legitimacy_kernel__modernist_reading, base_extractiveness, 12, 0.76).
narrative_ontology:measurement_basis(orth_be_t12, observed).
narrative_ontology:measurement(orth_be_t24, orthographic_legitimacy_kernel__modernist_reading, base_extractiveness, 24, 0.7).
narrative_ontology:measurement_basis(orth_be_t24, observed).
narrative_ontology:measurement(orth_be_t36, orthographic_legitimacy_kernel__modernist_reading, base_extractiveness, 36, 0.62).
narrative_ontology:measurement_basis(orth_be_t36, observed).
narrative_ontology:measurement(orth_be_t48, orthographic_legitimacy_kernel__modernist_reading, base_extractiveness, 48, 0.58).
narrative_ontology:measurement_basis(orth_be_t48, observed).
narrative_ontology:measurement(orth_be_t60, orthographic_legitimacy_kernel__modernist_reading, base_extractiveness, 60, 0.7).
narrative_ontology:measurement_basis(orth_be_t60, observed).
narrative_ontology:measurement(orth_be_t72, orthographic_legitimacy_kernel__modernist_reading, base_extractiveness, 72, 0.64).
narrative_ontology:measurement_basis(orth_be_t72, observed).
narrative_ontology:measurement(orth_be_t84, orthographic_legitimacy_kernel__modernist_reading, base_extractiveness, 84, 0.58).
narrative_ontology:measurement_basis(orth_be_t84, observed).
narrative_ontology:measurement(orth_be_t96, orthographic_legitimacy_kernel__modernist_reading, base_extractiveness, 96, 0.6).
narrative_ontology:measurement_basis(orth_be_t96, observed).

% Suppression requirement over time
narrative_ontology:measurement(orth_su_t0, orthographic_legitimacy_kernel__modernist_reading, suppression_requirement, 0, 0.72).
narrative_ontology:measurement_basis(orth_su_t0, observed).
narrative_ontology:measurement(orth_su_t12, orthographic_legitimacy_kernel__modernist_reading, suppression_requirement, 12, 0.86).
narrative_ontology:measurement_basis(orth_su_t12, observed).
narrative_ontology:measurement(orth_su_t24, orthographic_legitimacy_kernel__modernist_reading, suppression_requirement, 24, 0.64).
narrative_ontology:measurement_basis(orth_su_t24, observed).
narrative_ontology:measurement(orth_su_t36, orthographic_legitimacy_kernel__modernist_reading, suppression_requirement, 36, 0.54).
narrative_ontology:measurement_basis(orth_su_t36, observed).
narrative_ontology:measurement(orth_su_t48, orthographic_legitimacy_kernel__modernist_reading, suppression_requirement, 48, 0.52).
narrative_ontology:measurement_basis(orth_su_t48, observed).
narrative_ontology:measurement(orth_su_t60, orthographic_legitimacy_kernel__modernist_reading, suppression_requirement, 60, 0.76).
narrative_ontology:measurement_basis(orth_su_t60, observed).
narrative_ontology:measurement(orth_su_t72, orthographic_legitimacy_kernel__modernist_reading, suppression_requirement, 72, 0.58).
narrative_ontology:measurement_basis(orth_su_t72, observed).
narrative_ontology:measurement(orth_su_t84, orthographic_legitimacy_kernel__modernist_reading, suppression_requirement, 84, 0.48).
narrative_ontology:measurement_basis(orth_su_t84, observed).
narrative_ontology:measurement(orth_su_t96, orthographic_legitimacy_kernel__modernist_reading, suppression_requirement, 96, 0.55).
narrative_ontology:measurement_basis(orth_su_t96, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(orthographic_legitimacy_kernel__modernist_reading, identity_coordination).
narrative_ontology:affects_constraint(orthographic_legitimacy_kernel__modernist_reading, turkish_language_reform).
narrative_ontology:affects_constraint(orthographic_legitimacy_kernel__modernist_reading, kurdish_script_prohibition).

% DUAL FORMULATION NOTE:
% This orthographic constraint is upstream of the 1932 language reform (vocabulary purism) and of the Kurdish written-language prohibitions: the script rupture established the state's authority over the written word, which the later reforms then exercised on lexicon and on minority scripts respectively.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
