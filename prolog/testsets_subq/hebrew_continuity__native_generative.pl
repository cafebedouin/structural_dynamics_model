% ============================================================================
% CONSTRAINT STORY: hebrew_continuity__native_generative
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2025-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_continuity__native_generative, []).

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
 *   constraint_id: hebrew_continuity__native_generative
 *   human_readable: Native-Generative Criterion of Hebrew Language Vitality
 *   domain: sociolinguistics/language_revitalization/commitment_system
 *
 * SUMMARY:
 *   Hebrew continuity is a contested kernel: what keeps Hebrew alive? This
 *   story instantiates the native_generative reading, on which Hebrew lives
 *   only through native speaker intuition and daily generative use. On this
 *   reading a language is alive when children acquire it as a mother tongue
 *   and speakers coin, parse, and transmit novel utterances without
 *   consulting a canon; liturgical recitation and textual transmission
 *   preserve a language but do not make it live. The reading is not merely an
 *   opinion. State education, the Hebrew Language Academy's standard-setting,
 *   dictionary and curriculum production, and cultural markets all allocate
 *   legitimacy, funding, and status on the native-generative criterion, and
 *   in doing so they classify liturgical-only Hebrew as museum material. The
 *   interval 0-30 indexes roughly 1890-2022 in units of about 4.4 years: T=0
 *   the founding of the Hebrew Language Committee, T=10 the consolidation of
 *   a native-speaking Yishuv generation, T=15 the early decades of statehood
 *   (mass immigration, schooling, the demotion of Yiddish and of inherited
 *   pronunciation traditions), T=30 the contemporary multilingual, digital,
 *   diaspora-linked ecology. The claim and the metrics are authored
 *   independently: the story is claimed as tangled rope (genuine coordination
 *   plus asymmetric extraction), while the metrics record moderate
 *   extraction, moderate suppression, and a theater component that peaks once
 *   the vernacular is secure.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_continuity__native_generative, 0.58).
domain_priors:suppression_score(hebrew_continuity__native_generative, 0.42).
domain_priors:theater_ratio(hebrew_continuity__native_generative, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_continuity__native_generative, extractiveness, 0.58).
narrative_ontology:constraint_metric(hebrew_continuity__native_generative, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(hebrew_continuity__native_generative, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_continuity__native_generative, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(hebrew_continuity__native_generative, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_continuity__native_generative, tangled_rope).
narrative_ontology:human_readable(hebrew_continuity__native_generative, "Native-Generative Criterion of Hebrew Language Vitality").
narrative_ontology:topic_domain(hebrew_continuity__native_generative, "sociolinguistics/language_revitalization/commitment_system").

domain_priors:requires_active_enforcement(hebrew_continuity__native_generative).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_continuity__native_generative, 'dc0ebf17-c785-4f40-84d9-86713aeae9aa').
narrative_ontology:cs_kernel_codification('dc0ebf17-c785-4f40-84d9-86713aeae9aa', implicit).
narrative_ontology:cs_authority_grounding('dc0ebf17-c785-4f40-84d9-86713aeae9aa', practice).
narrative_ontology:cs_interpretation_layer_present('dc0ebf17-c785-4f40-84d9-86713aeae9aa').
narrative_ontology:cs_reading_relation('dc0ebf17-c785-4f40-84d9-86713aeae9aa', hebrew_continuity__liturgical_preservation, coexists_with).
narrative_ontology:cs_reading_relation('dc0ebf17-c785-4f40-84d9-86713aeae9aa', hebrew_continuity__bridge_pidginized, influences).
narrative_ontology:cs_axiom('dc0ebf17-c785-4f40-84d9-86713aeae9aa', foundational, native_acquisition_constitutes_language_life).
narrative_ontology:cs_axiom_status(native_acquisition_constitutes_language_life, holdable).
narrative_ontology:cs_axiom_grounding('dc0ebf17-c785-4f40-84d9-86713aeae9aa', native_acquisition_constitutes_language_life, empirically_contingent).
narrative_ontology:cs_axiom('dc0ebf17-c785-4f40-84d9-86713aeae9aa', secondary, liturgical_transmission_is_not_generative_continuity).
narrative_ontology:cs_axiom_status(liturgical_transmission_is_not_generative_continuity, holdable).
narrative_ontology:cs_axiom_grounding('dc0ebf17-c785-4f40-84d9-86713aeae9aa', liturgical_transmission_is_not_generative_continuity, empirically_contingent).
narrative_ontology:cs_reference_frame('dc0ebf17-c785-4f40-84d9-86713aeae9aa', native_intuition_as_continuity).
narrative_ontology:cs_drift_state('dc0ebf17-c785-4f40-84d9-86713aeae9aa', post_revival_century, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('dc0ebf17-c785-4f40-84d9-86713aeae9aa', '').
narrative_ontology:cs_kernel_id(hebrew_continuity__native_generative, hebrew_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_continuity__native_generative, native_hebrew_speaker_public).
narrative_ontology:constraint_beneficiary(hebrew_continuity__native_generative, hebrew_cultural_industries).
narrative_ontology:constraint_victim(hebrew_continuity__native_generative, haredi_loshon_kodesh_communities).
narrative_ontology:constraint_victim(hebrew_continuity__native_generative, diaspora_liturgical_congregations).
narrative_ontology:constraint_victim(hebrew_continuity__native_generative, mizrahi_pronunciation_tradition_bearers).
narrative_ontology:constraint_vindicates(hebrew_continuity__native_generative, language_revival_through_native_acquisition).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the normative standard: compiles dictionaries, rules on grammar and orthography, accredits Hebrew teaching, and allocates language-education resources across the state. It does not speak the language the way a native community does; its authority rests on being the body that decides which Hebrew is normative and which varieties are heritage, dialect, or non-living. Its own mandate would dissolve if nativeness stopped being the criterion.
narrative_ontology:constraint_stakeholder(hebrew_continuity__native_generative, hebrew_language_establishment, agenda_setter,
    institutional, generational, constrained, national).

% Acquires Hebrew in childhood, speaks it daily, coins slang, borrows, and writes across media. It carries the vernacular that the criterion certifies as living, and it receives the status, services, and cultural capital that follow from that certification. Individual members can take up other languages, especially English, without losing their standing as Hebrew speakers.
narrative_ontology:constraint_stakeholder(hebrew_continuity__native_generative, native_hebrew_speaker_public, beneficiary,
    organized, biographical, mobile, national).

% Publishers, news and entertainment media, literary institutions, and Hebrew-language academic departments whose market and prestige are organized around a single standardized vernacular. A shared norm lowers their costs and concentrates their audience, and the classification of liturgical and dialectal Hebrew as archival confirms their position as the producers of the live language.
narrative_ontology:constraint_stakeholder(hebrew_continuity__native_generative, hebrew_cultural_industries, beneficiary,
    organized, biographical, mobile, national).

% Pray, study, and argue in Hebrew every day while often speaking Yiddish or other vernaculars at home, treating Hebrew as the sacred tongue whose character depends on liturgical rather than everyday use. The native criterion records their Hebrew as something other than ordinary living language, which discounts their institutions in funding, accreditation, and public status. They resist by running separate school systems and refusing the vernacular framing; their exit is constrained because they live inside the state whose standard applies to them.
narrative_ontology:constraint_stakeholder(hebrew_continuity__native_generative, haredi_loshon_kodesh_communities, payer,
    organized, generational, constrained, national).

% Pray, read, and teach Hebrew in synagogues outside Israel, frequently without native fluency. Their Hebrew is textually anchored and communally transmitted, but it is measured as second-language or liturgical use rather than life. They bear the status cost of that measurement, and their children's Hebrew instruction is shaped by curricula written in Israel.
narrative_ontology:constraint_stakeholder(hebrew_continuity__native_generative, diaspora_liturgical_congregations, payer,
    moderate, generational, constrained, global).

% Inherited Hebrew phonologies with distinct consonants and vowels (Yemenite, Iraqi, Moroccan, and others). As the vernacular standardized, their forms were ranked as archaic, mistaken, or ornamental; children were corrected in school and the traditions were reclassified as folklore. They carry the cost of a standard that treats their Hebrew as heritage display while the phonology survives mainly in prayer, and their power to change the standard is minimal.
narrative_ontology:constraint_stakeholder(hebrew_continuity__native_generative, mizrahi_pronunciation_tradition_bearers, payer,
    powerless, generational, constrained, national).

% Sociolinguists and language-policy comparativists who study Hebrew alongside other revived and revitalized languages. They hold no stake in the arrangement; they test whether native acquisition is necessary for generativity, whether liturgical transmission sustains a language, and how the Hebrew case compares with Maori, Cornish, Catalan, or Quechua.
narrative_ontology:constraint_stakeholder(hebrew_continuity__native_generative, comparative_language_revitalization_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hebrew_continuity__native_generative, hebrew_language_establishment).
narrative_ontology:fixing_cost_class(hebrew_continuity__native_generative, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a language as a shared, fully usable medium: a community of native speakers who can coin, parse, and transmit novel utterances without consulting a canon, giving everyday communication a stable intergenerational code in a small, immigration-heavy polity.
% TRANSFER_FUNCTION: Moves legitimacy, educational resources, and public status from communities whose Hebrew is transmitted liturgically (and from diaspora contact varieties) toward native-speaking institutions and the state linguistic establishment, and reclassifies the payers' linguistic capital as non-living or non-standard in the process.
% ABSENT_VOICES: Liturgical-only communities, diaspora congregations, and bearers of non-standard pronunciation traditions are present as payer seats but absent from the conversation that sets the criterion of life. They would argue that a language read, prayed, and argued in continuously for two millennia is continuous rather than dead, and that 'living' is being used to mean 'ours'.
% DISAPPEARANCE_RATIONALE: If the native-generative criterion vanished overnight, school curricula, dictionary and orthography policy, language-education budgets, immigrant-language policy, and the status hierarchy among Hebrew varieties would all have to be renegotiated. The vernacular itself would keep being spoken, but the apparatus that certifies which Hebrew counts as living would lose its organizing principle.
% FOUNDING_PROBLEM: After centuries in which Hebrew was transmitted liturgically and textually without native speakers, making it usable for everyday life in a modern polity required children to acquire it natively and speakers to generate vocabulary for modern life rather than recite inherited text.
% FOUNDING_PROBLEM_CORROBORATION: The Hebrew Language Academy and state education institutions attest the problem as still live, citing attrition to English, loanword penetration, and diaspora second-language learning. Comparative sociolinguists and the payer communities attest that native acquisition has been achieved for a century and that the criterion now allocates status rather than solving the original problem. No authority outside the benefiting parties settles the question.
narrative_ontology:disappearance_verdict(hebrew_continuity__native_generative, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_continuity__native_generative, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_continuity__native_generative, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hebrew_continuity__native_generative, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_continuity__native_generative, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_continuity__native_generative_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(hebrew_continuity__native_generative, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(hebrew_continuity__native_generative_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58: the criterion does real work, since it underwrites a functioning vernacular, but it also transfers legitimacy and resources away from communities whose Hebrew is not native. Suppression is 0.42: the arrangement is held by standard-setting, school correction, funding allocation, and public status rather than by force, though the statehood decades included real institutional coercion against Yiddish and against non-standard pronunciation. Theater is 0.35 and peaks near T=20 (0.40), when native speech was secure and the standardizing apparatus increasingly justified itself by a success it had already achieved. Accessibility collapse is 0.45: liturgical alternatives are practiced daily and remain practically available, but they are de-legitimated as living Hebrew, so the alternative is open in practice and closed in status. Resistance is 0.50: Haredi communities maintain autonomous institutions and refuse the vernacular framing, and bearers of non-standard traditions keep their phonologies alive liturgically. All three tracked metrics are authored on the same grid (0, 5, 10, 15, 20, 25, 30); suppression peaks at T=15 and declines as the vernacular's dominance made explicit coercion less necessary.
 *
 * PERSPECTIVAL GAP:
 *   From the native speaker's seat the criterion is simply what a language is: children learn it, adults change it, and recitation is a different activity from speech. From the liturgical seat the same arrangement looks like a confiscation of the word living: a language read, prayed, and argued in continuously for two millennia is declared dead by an institution that has spoken it natively for three generations. From the establishment's seat the standard is a public good that prevents fragmentation into mutually unintelligible dialects. The engine computes these seats separately from the structural data; none of them is the whole classification.
 *
 * DIRECTIONALITY LOGIC:
 *   The native-speaking public and the Hebrew cultural industries are the seats the criterion subsidizes: they receive status, resources, and a workable vernacular, so their directionality sits near the beneficiary end. The language establishment administers the criterion and converts it into authority, so it also sits on the beneficiary side, though its exit is constrained by its own mandate. Liturgical-only communities, diaspora congregations, and bearers of non-standard pronunciation pay, because their linguistic capital is reclassified as non-living or non-standard, which costs them status, funding, and the ability to define their own continuity. They sit near the target end, with the Mizrahi bearers nearest full-target because they are inside the state school system and have the least power to opt out. Scholars occupy the analytical seat with no directionality.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate that produced the revival, making Hebrew a spoken vernacular, is largely discharged, while the institutional criterion that administers life persists. The story does not claim this is a degraded inertial arrangement: there is a real, concentrated beneficiary of the standard (the vernacular public and its cultural industries) and a real, organized set of payers who resist, so the cost asymmetry is not the diffuse-inertia pattern of a vestigial institution. Nor is it pure extraction: the coordination function is genuine, since a shared normative register really does solve a collective-action problem in a small, immigration-heavy speech community. Tangled rope is the structural claim; the engine may compute a different answer at particular seats, and that divergence would be the measurement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'This constraint is one reading of the hebrew_continuity kernel. Is the kernel''s continuity actually carried by native generativity, by liturgical transmission, or by contact vernacular?',
    'Compare structural elements across the sibling stories: the carrier of continuity, the criterion for life, the victim set, and the epsilon each reading authors for the same standing arrangement. Historical evidence bears on it: Hebrew had no native speakers for centuries and yet produced new liturgical poetry, legal responsa, and philosophical prose.',
    'If continuity was in fact carried liturgically, this reading''s de-legitimation of liturgical communities is unjustified and epsilon should rise. If native acquisition is what generated modern Hebrew''s expansion, the coordination function is real and epsilon should fall.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Which mechanism actually carries Hebrew continuity, given that the kernel has multiple live readings.').

omega_variable(
    native_acquisition_necessity,
    'Is native child acquisition necessary for a language to remain generative, or can a community of fluent second-language users generate new utterances indefinitely?',
    'Comparative evidence from revitalization cases with few or no native speakers (Cornish, Maori, Native American language programs, Hebrew before 1900), measuring lexical innovation and grammatical stability over decades.',
    'If native acquisition is not necessary, the reading''s ''only'' is empirically false and the classification of liturgical Hebrew as dead is a status claim rather than a linguistic fact, which changes the directionality of the payer seats toward full-target.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(native_acquisition_necessity, empirical, 'Empirical necessity of native acquisition for generativity.').

omega_variable(
    standardization_coercion,
    'Was the standardization of Hebrew pronunciation and lexicon (adoption of a Sephardic norm, correction of Yemenite and Ashkenazi forms, discouragement of Yiddish) coordination around a shared norm or coercion against communities?',
    'Archival study of school practice, Histadrut policy, and the language-war records, alongside testimony from the payer communities.',
    'If mostly coercion, suppression should be read near the high end and the material cost falls on the payers. If mostly coordination around a shared norm with voluntary adoption, the cost is largely symbolic and the extraction lower.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(standardization_coercion, empirical, 'Whether Hebrew standardization was coordination or coercion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_continuity__native_generative, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t0, hebrew_continuity__native_generative, theater_ratio, 0, 0.18).
narrative_ontology:measurement(hebr_tr_t5, hebrew_continuity__native_generative, theater_ratio, 5, 0.24).
narrative_ontology:measurement(hebr_tr_t10, hebrew_continuity__native_generative, theater_ratio, 10, 0.3).
narrative_ontology:measurement(hebr_tr_t15, hebrew_continuity__native_generative, theater_ratio, 15, 0.38).
narrative_ontology:measurement(hebr_tr_t20, hebrew_continuity__native_generative, theater_ratio, 20, 0.4).
narrative_ontology:measurement(hebr_tr_t25, hebrew_continuity__native_generative, theater_ratio, 25, 0.38).
narrative_ontology:measurement(hebr_tr_t30, hebrew_continuity__native_generative, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(hebr_be_t0, hebrew_continuity__native_generative, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(hebr_be_t5, hebrew_continuity__native_generative, base_extractiveness, 5, 0.38).
narrative_ontology:measurement(hebr_be_t10, hebrew_continuity__native_generative, base_extractiveness, 10, 0.46).
narrative_ontology:measurement(hebr_be_t15, hebrew_continuity__native_generative, base_extractiveness, 15, 0.53).
narrative_ontology:measurement(hebr_be_t20, hebrew_continuity__native_generative, base_extractiveness, 20, 0.57).
narrative_ontology:measurement(hebr_be_t25, hebrew_continuity__native_generative, base_extractiveness, 25, 0.58).
narrative_ontology:measurement(hebr_be_t30, hebrew_continuity__native_generative, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(hebr_su_t0, hebrew_continuity__native_generative, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(hebr_su_t5, hebrew_continuity__native_generative, suppression_requirement, 5, 0.3).
narrative_ontology:measurement(hebr_su_t10, hebrew_continuity__native_generative, suppression_requirement, 10, 0.42).
narrative_ontology:measurement(hebr_su_t15, hebrew_continuity__native_generative, suppression_requirement, 15, 0.55).
narrative_ontology:measurement(hebr_su_t20, hebrew_continuity__native_generative, suppression_requirement, 20, 0.5).
narrative_ontology:measurement(hebr_su_t25, hebrew_continuity__native_generative, suppression_requirement, 25, 0.46).
narrative_ontology:measurement(hebr_su_t30, hebrew_continuity__native_generative, suppression_requirement, 30, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:affects_constraint(hebrew_continuity__native_generative, hebrew_continuity__liturgical_preservation).
narrative_ontology:affects_constraint(hebrew_continuity__native_generative, hebrew_continuity__bridge_pidginized).

% DUAL FORMULATION NOTE:
% This constraint is one member of the hebrew_continuity kernel family. It models the native-generative reading; siblings hebrew_continuity__liturgical_preservation and hebrew_continuity__bridge_pidginized model the other carriers of continuity. The epsilon values across the family should differ, because the cost of declaring a tradition non-living falls only on the reading that makes nativeness the criterion.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
