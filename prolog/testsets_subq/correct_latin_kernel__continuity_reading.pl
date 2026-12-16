% ============================================================================
% CONSTRAINT STORY: correct_latin_kernel__continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_correct_latin_kernel__continuity_reading, []).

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
 *   constraint_id: correct_latin_kernel__continuity_reading
 *   human_readable: Humanist-Classicizing Standard of Correct Latin
 *   domain: historical linguistics/philology/intellectual history
 *
 * SUMMARY:
 *   A constraint on what counts as correct Latin, administered in Europe from
 *   roughly 1400 to the present: the classicizing standard that measured all
 *   Latinity against the ancient auctores and treated the Latin of the Middle
 *   Ages as corruption to be corrected. The continuity reading of the kernel
 *   holds that Medieval Latin is Classical Latin carried forward by ordinary
 *   linguistic change, and therefore that humanist restoration was internal
 *   correction within a tradition the humanists never left, not the recovery
 *   of a lost system. Extractiveness is assessed against the standing
 *   humanist-classicizing arrangement as the continuity reading sees it, not
 *   against the pluralistic norm the reading would prefer.
 *
 * KEY AGENTS:
 *   - humanist_grammarians: primary agenda-setter (organized/constrained) - codified the classicizing norm and administered its authority
 *   - early_modern_print_houses: beneficiary (institutional/mobile) - capitalized the standard through grammars, dictionaries, and editions
 *   - classicizing_clerical_elite: beneficiary (powerful/mobile) - consumed the standard as a credential of office and distinction
 *   - modern_latin_philologists: beneficiary (institutional/constrained) - the editorial apparatus that continues to normalize texts
 *   - medieval_authors_and_scribes: primary target (powerless/trapped) - their texts were emended and their norms stigmatized
 *   - scholastic_university_communities: secondary target (moderate/constrained) - their institutional Latinity was the humanists' foil
 *   - convent_latin_communities: excluded (powerless/constrained) - a real Latinity outside the humanist curriculum
 *   - comparative_romance_linguists: analytical observer (analytical/analytical) - evidence on whether the descent was continuous
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(correct_latin_kernel__continuity_reading, 0.62).
domain_priors:suppression_score(correct_latin_kernel__continuity_reading, 0.58).
domain_priors:theater_ratio(correct_latin_kernel__continuity_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(correct_latin_kernel__continuity_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(correct_latin_kernel__continuity_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(correct_latin_kernel__continuity_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(correct_latin_kernel__continuity_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(correct_latin_kernel__continuity_reading, resistance, 0.44).

% --- Constraint claim ---
narrative_ontology:constraint_claim(correct_latin_kernel__continuity_reading, tangled_rope).
narrative_ontology:human_readable(correct_latin_kernel__continuity_reading, "Humanist-Classicizing Standard of Correct Latin").
narrative_ontology:topic_domain(correct_latin_kernel__continuity_reading, "historical linguistics/philology/intellectual history").

domain_priors:requires_active_enforcement(correct_latin_kernel__continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(correct_latin_kernel__continuity_reading, '0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb').
narrative_ontology:cs_kernel_codification('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', fixed_text).
narrative_ontology:cs_authority_grounding('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', lineage).
narrative_ontology:cs_interpretation_layer_present('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb').
narrative_ontology:cs_reading_relation('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', correct_latin_kernel__discontinuity_reading, forecloses).
narrative_ontology:cs_reading_relation('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', correct_latin_kernel__hybrid_reading, influences).
narrative_ontology:cs_axiom('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', foundational, medieval_innovations_are_natural_developments).
narrative_ontology:cs_axiom_status(medieval_innovations_are_natural_developments, holdable).
narrative_ontology:cs_axiom_grounding('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', medieval_innovations_are_natural_developments, empirically_contingent).
narrative_ontology:cs_axiom('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', foundational, humanist_reform_is_prescriptive_purism).
narrative_ontology:cs_axiom_status(humanist_reform_is_prescriptive_purism, holdable).
narrative_ontology:cs_axiom_grounding('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', humanist_reform_is_prescriptive_purism, conventional).
narrative_ontology:cs_axiom('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', secondary, register_stratification_without_system_break).
narrative_ontology:cs_axiom_status(register_stratification_without_system_break, holdable).
narrative_ontology:cs_axiom_grounding('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', register_stratification_without_system_break, empirically_contingent).
narrative_ontology:cs_axiom('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', secondary, medieval_latin_is_unselfconscious_vernacular_transmission).
narrative_ontology:cs_axiom_status(medieval_latin_is_unselfconscious_vernacular_transmission, overridden).
narrative_ontology:cs_axiom_grounding('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', medieval_latin_is_unselfconscious_vernacular_transmission, empirically_contingent).
narrative_ontology:cs_reference_frame('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', continuous_grammatical_tradition).
narrative_ontology:cs_drift_state('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', contemporary_standardized_latinity, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('0597fec4-0c98-46a9-a6a7-b97b6d7ba2fb', '').
narrative_ontology:cs_kernel_id(correct_latin_kernel__continuity_reading, correct_latin_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(correct_latin_kernel__continuity_reading, humanist_grammarians).
narrative_ontology:constraint_beneficiary(correct_latin_kernel__continuity_reading, early_modern_print_houses).
narrative_ontology:constraint_beneficiary(correct_latin_kernel__continuity_reading, classicizing_clerical_elite).
narrative_ontology:constraint_beneficiary(correct_latin_kernel__continuity_reading, modern_latin_philologists).
narrative_ontology:constraint_victim(correct_latin_kernel__continuity_reading, medieval_authors_and_scribes).
narrative_ontology:constraint_victim(correct_latin_kernel__continuity_reading, scholastic_university_communities).
narrative_ontology:constraint_vindicates(correct_latin_kernel__continuity_reading, classical_normativity_as_philological_standard).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Compile the grammars, lexica, and editions that define correct usage, and teach them in the schools that credential the literate class. They gain authority and office from the standard they administer, and their own competence is judged by it. Leaving the standard would mean giving up the basis of their professional position, so they stay inside it even where they disagree with particular rules.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__continuity_reading, humanist_grammarians, agenda_setter,
    organized, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(correct_latin_kernel__continuity_reading, humanist_grammarians, beneficiary).

% Sell the grammars, dictionaries, schoolbooks, and editions through which the standard reaches every literate household. They do not set the rules, but their market grows with the standard's claim to be the only legitimate Latin, and they can shift from Latin to vernacular titles when demand changes. The standard is a product line they profit from and do not have to defend.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__continuity_reading, early_modern_print_houses, beneficiary,
    institutional, biographical, mobile, continental).

% Use a correct Latin style as a credential for office in church, court, and diplomacy. They consume the standard as a mark of distinction and are not the ones who bear the cost of maintaining it; their careers would continue under a different norm, though with a different distribution of prestige.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__continuity_reading, classicizing_clerical_elite, beneficiary,
    powerful, generational, mobile, national).

% Edit texts, compile dictionaries, and train students within an apparatus whose reference points are classical. They decide, edition by edition, whether a medieval manuscript's spelling is preserved or normalized. Their standing depends on competence in the classical norm, and they can move toward medieval or linguistic specialties only at a cost to their credentials.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__continuity_reading, modern_latin_philologists, beneficiary,
    institutional, biographical, constrained, global).

% Compose, copy, and gloss Latin for centuries in the institutions that actually carried the written tradition forward. Their orthography, constructions, and lexical choices were later renamed errors, and their texts were emended back toward a norm they were not attempting to violate. They cannot contest the editing of their own work; the standard that judges them was formulated after them.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__continuity_reading, medieval_authors_and_scribes, payer,
    powerless, generational, trapped, regional).

% Teach and dispute in the arts and theology faculties whose Latin was the humanists' primary target. They retained institutional positions after the reform but lost control of the curriculum and of the terms of legitimacy; their technical vocabulary was satirized as barbarous. They could accommodate to the standard or retreat into specialized registers, but they could not set it.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__continuity_reading, scholastic_university_communities, payer,
    moderate, biographical, constrained, national).

% Women's religious houses maintained their own Latin literacy, liturgy, and scholarship but stood outside the humanist curriculum and had no voice in defining the standard. What they wrote was read narrowly if at all. Their exclusion is not enforced by a rule aimed at them; it is carried by the absence of any seat where they could contest the definition of correctness.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__continuity_reading, convent_latin_communities, excluded,
    powerless, biographical, constrained, local).

% Reconstruct the relationship between Classical, Late, Medieval, and Romance forms from comparative evidence. They neither collect from the standard nor pay its costs, but their findings are the evidence on which the continuity question is actually adjudicated: if Romance descends from spoken Latin without a break, a system boundary in the written tradition must be argued on other grounds.
narrative_ontology:constraint_stakeholder(correct_latin_kernel__continuity_reading, comparative_romance_linguists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(correct_latin_kernel__continuity_reading, humanist_grammarians).
narrative_ontology:fixing_cost_class(correct_latin_kernel__continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single portable written code for a vernacular-divided learned Europe: one grammar, one lexicon, one set of textual conventions, so that a scholar in Krakow, a clerk in Toledo, and a printer in Basel could exchange work without sharing a spoken language.
% TRANSFER_FUNCTION: Moves cultural authority and institutional office toward the classicizing scholarly apparatus, and moves the burden of adjustment onto the inherited medieval textual community: the witnesses are re-spelled, re-punctuated, re-attributed, and their norms re-classified as errors to be corrected.
% ABSENT_VOICES: The medieval authors and scribes themselves, who cannot contest the editing of their own texts; women's religious communities, whose Latinity stood outside the curriculum that defined correctness; and vernacular speakers whose access to learning was gated by a Latin curriculum built on the standard. The first two have no seat where the standard is set, and the third is kept out by the cost of entry.
% DISAPPEARANCE_RATIONALE: The editorial conventions of every Latin text, the sequence of the school curriculum, the headwords of the dictionaries, the liturgical books, and the credentialing of an entire scholarly class are built on this standard. If it vanished overnight, medieval works would be read in their own orthography, the boundary between Latin and barbarous would dissolve into a continuous multi-register tradition, and the institutions that certify Latin competence would have to reconstitute their criteria from scratch.
% FOUNDING_PROBLEM: By the late fourteenth century the written Latin of the learned world had drifted far from the classical auctores that were still the acknowledged model, and there was no single stable code for a Europe divided by vernaculars. The humanists sought to make the ancient corpus legible again and to give the Republic of Letters one dependable written standard.
% FOUNDING_PROBLEM_CORROBORATION: Humanist grammarians attest the problem from the benefiting seat: their prefaces describe corruption and ignorance to be corrected. From outside that seat: medieval authors' own prefaces and the unbroken practice of medieval Latin composition attest that practitioners did not experience a breakdown of intelligibility; comparative Romance linguists attest continuous transmission of the underlying language; and modern medieval Latin philologists attest both the utility of the shared standard and the extent to which it distorted texts that were never intended as deviations.
narrative_ontology:disappearance_verdict(correct_latin_kernel__continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(correct_latin_kernel__continuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(correct_latin_kernel__continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(correct_latin_kernel__continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(correct_latin_kernel__continuity_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(correct_latin_kernel__continuity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(correct_latin_kernel__continuity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(correct_latin_kernel__continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.62) is high because the standard's cost fell on users who had no part in setting it and because the labor of correction was borne by the medieval witnesses themselves, while its coordination benefit was real: one code served a multilingual Europe for centuries. Suppression (0.58) is substantial but not maximal: it operated through curriculum, print monopoly, licensing, emendation, and the ridicule of barbarisms rather than through force, and medieval Latin never stopped being written and read in law, medicine, charters, and the church. Theater ratio (0.42) reflects a real function with a growing performative shell: school prize Latin, Ciceronian pastiche, and maintenance of a register after its communicative load had migrated to vernaculars. Accessibility collapse (0.48) and resistance (0.44) are moderate: the medieval alternative was never eliminated, only de-legitimated, and it kept being practiced by people who could not exit into the humanist curriculum. The measurement series runs on one shared time grid in decade units (0 = c. 1400, 60 = c. 2000), so every metric is authored at every examined point; the suppression series is included because the enforcement machinery itself (print, curriculum, licensing) changed substantially over the interval.
 *
 * PERSPECTIVAL GAP:
 *   From the humanist seat the arrangement is a service: it recovered the language of the sources, gave scholarship a common instrument, and punished only slovenliness. From the medieval author's seat the same structure is appropriation: a tradition that had carried the language for centuries was declared illegitimate, and its texts were rewritten to match a norm it had never attempted to violate. From the print house's seat it is simply a market. The engine derives these differences from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiaries sit near the subsidy end: humanist grammarians administer the norm and gain authority from it, print houses monetize it, the clerical elite consume it as a credential, and modern philologists inherit the apparatus. The victims sit near the target end: medieval authors and scribes had their norms reclassified as errors and their texts normalized without consent, and the scholastic communities lost control of the curriculum. The excluded convent communities bear costs without any seat at the table: nobody consults them, so their costs register as absence rather than as a transfer.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two mislabelings. A pure-extraction account would miss the real coordination function: a shared written code genuinely served scholars, diplomats, and the church across linguistic borders, and the world would rearrange if it vanished. A pure-coordination account would miss the asymmetric transfer: the standard's authority was sustained by declaring an inherited tradition corrupt, and the gains concentrated in the seats that administered the declaration. The genealogy is left contested rather than dead: the intelligibility problem was real but has migrated to the vernaculars and to historical reading, so the arrangement is neither a live solution to its founding problem nor a straightforward zombie. Because the status is contested, the mismatch consumer (status x disappearance verdict) does not fire, which is the honest result. On the receipt surface, the gains demonstrably land in the grammarian seat, and the cost of fixing is prohibitive precisely because the people who would have to implement the fix are credentialed by the standard.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is the continuity reading of kernel correct_latin_kernel. Where is the disagreement with the discontinuity and hybrid readings located structurally?',
    'Compare the readings'' treatments of the same evidence: medieval phonological and morphological correspondences to Classical forms, medieval grammatical treatises, scribal self-correction, and humanist editorial practice. A reading is displaced if the evidence forces a system boundary rather than a register boundary.',
    'If the evidence forces a system boundary, the continuity reading collapses into the discontinuity reading and this constraint''s account of internal correction fails; if the evidence shows only register stratification, the discontinuity reading''s claim of symbolic reoccupation is over-claimed and this reading''s account of the humanist norm as prescriptive purism holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the disagreement between this reading and its sibling readings of the correct-Latin kernel.').

omega_variable(
    continuity_of_what,
    'Is the continuity a continuity of the grammatical tradition carried in a learned written register, or of unbroken vernacular speech transmission?',
    'Sociolinguistic comparison of Romance vernacular descent from spoken Latin against the institutional transmission of written Latin through schools, scriptoria, and church. Editor''s test: does a medieval author''s usage follow Classical morphological rules acquirable only through the written tradition, or colloquial developments?',
    'If the continuity is only of the learned register, the humanist restoration claim is partly right (the written standard had to be repeatedly reacquired), but the correction remains internal to the tradition that carried it; if the continuity is of speech, the humanist standard is a purely superstructural overlay.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(continuity_of_what, empirical, 'Whether the continuity is of the written grammatical tradition or of vernacular speech.').

omega_variable(
    coordination_versus_distinction,
    'How much of the humanist standard''s persistence is genuine coordination benefit (a portable written code for a vernacular-divided Europe) versus elite distinction?',
    'Counterfactual and comparative analysis: costs borne by those outside the standard, the price of entering the Latin curriculum, and whether alternative written koines were available at comparable cost.',
    'If coordination dominates, the constraint is closer to a cooperative standard with incidental costs; if distinction dominates, it is an arrangement whose coordination story is cover for capture. The measured extraction sits between the two.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_versus_distinction, empirical, 'Decomposition of the humanist norm into coordination benefit and elite-distinction capture.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(correct_latin_kernel__continuity_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(corr_tr_t0, correct_latin_kernel__continuity_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(corr_tr_t10, correct_latin_kernel__continuity_reading, theater_ratio, 10, 0.2).
narrative_ontology:measurement(corr_tr_t20, correct_latin_kernel__continuity_reading, theater_ratio, 20, 0.28).
narrative_ontology:measurement(corr_tr_t30, correct_latin_kernel__continuity_reading, theater_ratio, 30, 0.36).
narrative_ontology:measurement(corr_tr_t40, correct_latin_kernel__continuity_reading, theater_ratio, 40, 0.44).
narrative_ontology:measurement(corr_tr_t50, correct_latin_kernel__continuity_reading, theater_ratio, 50, 0.48).
narrative_ontology:measurement(corr_tr_t60, correct_latin_kernel__continuity_reading, theater_ratio, 60, 0.42).

% Extraction over time
narrative_ontology:measurement(corr_be_t0, correct_latin_kernel__continuity_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(corr_be_t10, correct_latin_kernel__continuity_reading, base_extractiveness, 10, 0.52).
narrative_ontology:measurement(corr_be_t20, correct_latin_kernel__continuity_reading, base_extractiveness, 20, 0.66).
narrative_ontology:measurement(corr_be_t30, correct_latin_kernel__continuity_reading, base_extractiveness, 30, 0.7).
narrative_ontology:measurement(corr_be_t40, correct_latin_kernel__continuity_reading, base_extractiveness, 40, 0.68).
narrative_ontology:measurement(corr_be_t50, correct_latin_kernel__continuity_reading, base_extractiveness, 50, 0.65).
narrative_ontology:measurement(corr_be_t60, correct_latin_kernel__continuity_reading, base_extractiveness, 60, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(corr_su_t0, correct_latin_kernel__continuity_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(corr_su_t10, correct_latin_kernel__continuity_reading, suppression_requirement, 10, 0.5).
narrative_ontology:measurement(corr_su_t20, correct_latin_kernel__continuity_reading, suppression_requirement, 20, 0.62).
narrative_ontology:measurement(corr_su_t30, correct_latin_kernel__continuity_reading, suppression_requirement, 30, 0.66).
narrative_ontology:measurement(corr_su_t40, correct_latin_kernel__continuity_reading, suppression_requirement, 40, 0.62).
narrative_ontology:measurement(corr_su_t50, correct_latin_kernel__continuity_reading, suppression_requirement, 50, 0.6).
narrative_ontology:measurement(corr_su_t60, correct_latin_kernel__continuity_reading, suppression_requirement, 60, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(correct_latin_kernel__continuity_reading, information_standard).
narrative_ontology:affects_constraint(correct_latin_kernel__continuity_reading, correct_latin_kernel__discontinuity_reading).
narrative_ontology:affects_constraint(correct_latin_kernel__continuity_reading, correct_latin_kernel__hybrid_reading).

% DUAL FORMULATION NOTE:
% Constraint family: correct_latin_kernel decomposes into three readings of one contested commitment about what correct Latin is. The continuity reading holds that the medieval stage is the same system after natural evolution and that reconstruction was internal correction; the discontinuity reading holds that the systems are distinct and reconstruction was symbolic reoccupation; the hybrid reading holds that morphology was continuous while syntax and lexicon required textual recovery. They differ in extractiveness and beneficiary structure and are linked rather than merged, because a single story would have to average over incompatible structural claims.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
