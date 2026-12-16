% ============================================================================
% CONSTRAINT STORY: orthographic_kernel__modernization_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_orthographic_kernel__modernization_reading, []).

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
 *   constraint_id: orthographic_kernel__modernization_reading
 *   human_readable: Turkish Latin-Script Orthographic Settlement (Modernization Reading)
 *   domain: political_linguistics/state_formation
 *
 * SUMMARY:
 *   This constraint is the orthographic settlement of the Turkish Republic
 *   after 1928: Turkish is written in a Latin alphabet, taught in state
 *   schools, administered by a state language academy, and enforced in public
 *   life by statute. Its coordination function is real: the alphabet writes
 *   Turkish vowels explicitly, so the mapping from sound to print is
 *   learnable as a small closed set, and presses, courts, schools and
 *   telegraph offices share one text. The same settlement transferred
 *   cultural authority from the Ottoman religious-scribal establishment to
 *   the state and its schooled clientele, closed the pre-1928 written
 *   inheritance to ordinary readers, and was extended into the prohibition of
 *   Kurdish and other minority written forms. The modernization reading is
 *   the state's own account of this: a change to the writing instrument that
 *   left the language's identity intact while making it technically modern.
 *
 * KEY AGENTS:
 *   - republican_state_bureaucracy: agenda setter (institutional/arbitrage) â enforces the settlement and gains direct administrative address
 *   - turkish_language_association: agenda setter (institutional/constrained) â administers the kernel's interpretation
 *   - new_literate_class: primary beneficiary (moderate/mobile) â collects the positions and prestige the scribal class lost
 *   - print_publishing_industry: beneficiary (organized/mobile) â cheaper composition and a mass literacy market
 *   - ottoman_ulema_scribal_class: primary payer (moderate/trapped) â competence made illegal in public life overnight
 *   - kurdish_and_minority_script_communities: payer (powerless/trapped) â bears the script change and later language prohibitions
 *   - rural_anatolian_population: payer (powerless/constrained) â transition costs now, literacy two generations later
 *   - quranic_script_reading_public: excluded payer (powerless/trapped) â objection has no standing in the official account
 *   - ottoman_archive_scholars: analytical observer (moderate/analytical) â mediates access to the pre-1928 corpus
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(orthographic_kernel__modernization_reading, 0.42).
domain_priors:suppression_score(orthographic_kernel__modernization_reading, 0.45).
domain_priors:theater_ratio(orthographic_kernel__modernization_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(orthographic_kernel__modernization_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(orthographic_kernel__modernization_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(orthographic_kernel__modernization_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(orthographic_kernel__modernization_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(orthographic_kernel__modernization_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(orthographic_kernel__modernization_reading, tangled_rope).
narrative_ontology:human_readable(orthographic_kernel__modernization_reading, "Turkish Latin-Script Orthographic Settlement (Modernization Reading)").
narrative_ontology:topic_domain(orthographic_kernel__modernization_reading, "political_linguistics/state_formation").

domain_priors:requires_active_enforcement(orthographic_kernel__modernization_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(orthographic_kernel__modernization_reading, '636f9f46-92f1-45dd-8aee-888b06fa7b8f').
narrative_ontology:cs_kernel_codification('636f9f46-92f1-45dd-8aee-888b06fa7b8f', formalized).
narrative_ontology:cs_authority_grounding('636f9f46-92f1-45dd-8aee-888b06fa7b8f', expertise).
narrative_ontology:cs_interpretation_layer_present('636f9f46-92f1-45dd-8aee-888b06fa7b8f').
narrative_ontology:cs_reading_relation('636f9f46-92f1-45dd-8aee-888b06fa7b8f', orthographic_kernel__continuity_reading, coexists_with).
narrative_ontology:cs_reading_relation('636f9f46-92f1-45dd-8aee-888b06fa7b8f', orthographic_kernel__rupture_reading, influences).
narrative_ontology:cs_axiom('636f9f46-92f1-45dd-8aee-888b06fa7b8f', foundational, script_is_instrumental_to_language_identity).
narrative_ontology:cs_axiom_status(script_is_instrumental_to_language_identity, holdable).
narrative_ontology:cs_axiom_grounding('636f9f46-92f1-45dd-8aee-888b06fa7b8f', script_is_instrumental_to_language_identity, instrumental).
narrative_ontology:cs_axiom('636f9f46-92f1-45dd-8aee-888b06fa7b8f', foundational, phonemic_vowel_notation_lowers_literacy_cost).
narrative_ontology:cs_axiom_status(phonemic_vowel_notation_lowers_literacy_cost, holdable).
narrative_ontology:cs_axiom_grounding('636f9f46-92f1-45dd-8aee-888b06fa7b8f', phonemic_vowel_notation_lowers_literacy_cost, empirically_contingent).
narrative_ontology:cs_axiom('636f9f46-92f1-45dd-8aee-888b06fa7b8f', secondary, script_change_is_culturally_neutral).
narrative_ontology:cs_axiom_status(script_change_is_culturally_neutral, overridden).
narrative_ontology:cs_axiom_grounding('636f9f46-92f1-45dd-8aee-888b06fa7b8f', script_change_is_culturally_neutral, conventional).
narrative_ontology:cs_reference_frame('636f9f46-92f1-45dd-8aee-888b06fa7b8f', instrumental_script_modernization_framework).
narrative_ontology:cs_drift_state('636f9f46-92f1-45dd-8aee-888b06fa7b8f', contemporary_post_reform_century, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('636f9f46-92f1-45dd-8aee-888b06fa7b8f', '').
narrative_ontology:cs_kernel_id(orthographic_kernel__modernization_reading, orthographic_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(orthographic_kernel__modernization_reading, republican_state_bureaucracy).
narrative_ontology:constraint_beneficiary(orthographic_kernel__modernization_reading, new_literate_class).
narrative_ontology:constraint_beneficiary(orthographic_kernel__modernization_reading, print_publishing_industry).
narrative_ontology:constraint_victim(orthographic_kernel__modernization_reading, ottoman_ulema_scribal_class).
narrative_ontology:constraint_victim(orthographic_kernel__modernization_reading, kurdish_and_minority_script_communities).
narrative_ontology:constraint_victim(orthographic_kernel__modernization_reading, rural_anatolian_population).
narrative_ontology:constraint_victim(orthographic_kernel__modernization_reading, quranic_script_reading_public).
narrative_ontology:constraint_vindicates(orthographic_kernel__modernization_reading, phonemic_orthography_lowers_literacy_cost).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Enacted the 1928 alphabet law and the 1929 prohibition on Arabic script in public life, runs the schools that transmit the new script, and staffs the courts, the press registry and the army literacy programs. It gained a citizenry it can address in print without religious intermediaries. It can revise the rules it enforces, so its own position is not constrained by them.
narrative_ontology:constraint_stakeholder(orthographic_kernel__modernization_reading, republican_state_bureaucracy, agenda_setter,
    institutional, generational, arbitrage, national).

% The state language academy founded in 1932: it publishes the dictionary and the orthographic guide, coins replacement vocabulary, and rules on what counts as correct Turkish. Its interpretive authority is real but derivative, since its budget and mandate come from the government whose ideology it codifies.
narrative_ontology:constraint_stakeholder(orthographic_kernel__modernization_reading, turkish_language_association, agenda_setter,
    institutional, generational, constrained, national).

% Teachers, journalists, civil servants, lawyers and the first university-trained professionals. They took the positions and cultural prestige the scribal and religious establishment vacated, and their competence is denominated in the new script. Their literacy is portable in the sense the reform promised: it opens European scientific and technical literature to them.
narrative_ontology:constraint_stakeholder(orthographic_kernel__modernization_reading, new_literate_class, beneficiary,
    moderate, biographical, mobile, national).

% Newspapers, textbook houses and private printers. Latin-script Turkish composition was far cheaper than Arabic-script typesetting with its ligatures and context-dependent letter forms, and a mass literacy market expanded their output. They print in the character set the state prescribes as a condition of operating.
narrative_ontology:constraint_stakeholder(orthographic_kernel__modernization_reading, print_publishing_industry, beneficiary,
    organized, biographical, mobile, national).

% Religious scholars, calligraphers, court scribes and medrese teachers whose professional competence was the Ottoman written word. Their institutions had already been closed or subordinated by 1924; the script law made their skill unusable in public life within a year. Their literacy had no other employer and no legal outlet, and the state that abolished their schools was the only body that could have exempted them.
narrative_ontology:constraint_stakeholder(orthographic_kernel__modernization_reading, ottoman_ulema_scribal_class, payer,
    moderate, biographical, trapped, national).

% Kurdish, Arabic-speaking and other communities whose written forms used Arabic script and whose languages were later prohibited outright (Kurdish language use was banned from 1983, and the letters q, w and x were prosecuted into the 1990s). They bore the script change and then a century of restrictions on writing their own languages, and their children were schooled only in the national script.
narrative_ontology:constraint_stakeholder(orthographic_kernel__modernization_reading, kurdish_and_minority_script_communities, payer,
    powerless, generational, trapped, regional).

% Village dwellers, still the large majority in 1928 and largely illiterate in any script. They attended the adult courses and the Village Institutes, and they lost what recitation access they had to the Quranic text. Their grandchildren became the first generation to be broadly literate: they paid the transition cost and collected part of its return two generations later.
narrative_ontology:constraint_stakeholder(orthographic_kernel__modernization_reading, rural_anatolian_population, payer,
    powerless, biographical, constrained, local).

% Readers attached to the Quran and to religious texts in their Arabic script, who demonstrated in Bursa in 1929 and were dispersed. Public religious reading in Arabic script became a criminal act, and their objection has no standing in the official account of the reform: they are the constituency the settlement was designed to override.
narrative_ontology:constraint_stakeholder(orthographic_kernel__modernization_reading, quranic_script_reading_public, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(orthographic_kernel__modernization_reading, quranic_script_reading_public, excluded).

% Historians, philologists and archivists who read pre-1928 Ottoman. The reform converted their competence from general literacy into a specialist credential, and they now mediate the public's access to the pre-republican written inheritance. They can document what was lost and gained, but they cannot alter the settlement.
narrative_ontology:constraint_stakeholder(orthographic_kernel__modernization_reading, ottoman_archive_scholars, observer,
    moderate, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(orthographic_kernel__modernization_reading, republican_state_bureaucracy).
narrative_ontology:fixing_cost_class(orthographic_kernel__modernization_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A script is a writing protocol: it fixes the mapping from spoken Turkish to printed marks so that schools, presses, courts, telegraph offices and publishers share one text. Arabic-script Turkish left most vowels to be supplied from context; the Latin alphabet writes them, so the phonetic inventory is taught as a small closed letter set.
% TRANSFER_FUNCTION: Moves cultural authority and administrative capacity from the Ottoman religious-scribal establishment to the state and the school-trained literate class; moves the cost of literacy (adult courses, army and village instruction) onto the general population; and moves the pre-1928 written inheritance behind a specialist gate.
% ABSENT_VOICES: The Quranic reading public, dispersed at Bursa in 1929, and the religious-conservative constituency generally; Kurdish and other minorities whose written forms were prohibited under the same national-language apparatus; and the rural majority, who were never consulted and whose illiteracy was the object of the reform rather than its author. No referendum or assembly consultation on the script was held.
% DISAPPEARANCE_RATIONALE: If the Latin-script settlement vanished overnight, the school system, textbook stock, press, legal records and the digital corpus would all have to be rebuilt in another script; the Ottoman archive would become directly legible again to a public that currently reads it only through specialists; and minority written forms would no longer be defined against a national script. The spoken language would not change; the reading infrastructure would.
% FOUNDING_PROBLEM: Ottoman Turkish was written in a script that represented Turkish vowels poorly and bound mass literacy to religious-scribal training. The new state, having abolished the medreses and the caliphate, needed a literate citizenry and a direct administrative relation with it.
% FOUNDING_PROBLEM_CORROBORATION: The literacy problem is corroborated from outside the benefiting parties by Ottoman-era literacy estimates (roughly one in ten) and by comparative cases: Japan and Korea modernized without Latin script, and Hebrew was revived inside a non-Latin script, which weakens the necessity claim in the founding account. Current education statistics are produced by the state, but independent demographers and UNESCO data corroborate near-universal literacy. Kurdish, religious-conservative and philological communities attest that the 'preserving linguistic identity' half of the claim was not honored.
narrative_ontology:disappearance_verdict(orthographic_kernel__modernization_reading, world_rearranges).
narrative_ontology:founding_problem_status(orthographic_kernel__modernization_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(orthographic_kernel__modernization_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(orthographic_kernel__modernization_reading, 'none', 1).
narrative_ontology:epsilon_provenance(orthographic_kernel__modernization_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(orthographic_kernel__modernization_reading_tests).
:- end_tests(orthographic_kernel__modernization_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.42: the settlement's coordination output is genuine (a phonemic alphabet, cheap typography, mass schooling), but the same apparatus dispossessed a literate class within a year, criminalized public use of the inherited script, and later prohibited minority written forms, so extraction sits well above the information-standard floor and well below a pure extraction regime. Suppression is 0.45 at the end of the interval but 0.82 at the start: the 1929 public prohibition and the later Kurdish letter bans are coercive, while the post-2000s relaxation shows the settlement can persist on habituation. Theater is 0.38 and rising: the orthography is functional, but the academy's purism campaigns and national-language rhetoric are increasingly ceremonial relative to the actual work of writing Turkish. Accessibility collapse is 0.65 because the pre-1928 corpus became illegible to the general reader; resistance is 0.40 because the settlement has always met objection (1929 religious demonstrations, Kurdish resistance, philological criticism) without organized challenge to the alphabet itself. All measurements share one time grid so every tracked metric is authored at every point.
 *
 * PERSPECTIVAL GAP:
 *   From the state's seat the settlement is a successful modernization that raised literacy from roughly one in ten to near-universal; from the scribal class's seat the same statute annihilated a profession in a year; from the Kurdish seat the alphabet reform was the opening move in a century of prohibitions on writing one's own language; from the rural seat the reform demanded adult literacy campaigns while removing the inherited text; from the reading public's seat the change made the Quranic script a criminal one. The seats diverge because the same statute redistributed existing cultural capital rather than creating it, so every gain has a matching loss at another seat.
 *
 * DIRECTIONALITY LOGIC:
 *   The state, the schooled literate class and the print industry are the beneficiaries: the state gained direct administrative address and control of the written word, the literate class gained the positions and prestige the scribal class lost, and printers gained a cheaper composition technology and a mass market. The scribal class, the Kurdish and other minority script communities, the rural population and the Quranic reading public are the payers: they lost competence, language rights, or access to the inherited text. No directionality override is used, because each seat's beneficiary or victim status already tracks its structural position; the one genuine ambiguity is the rural population, which paid the transition cost while its descendants collected the literacy benefit, and that is recorded in its situation rather than collapsed into an override.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification keeps two errors apart. Reading the settlement as pure rope would take the state's coordination story at face value and miss that a writing standard could have been served by a reformed Arabic script, and that the specific alphabet choice redistributed cultural capital and closed an archive. Reading it as pure snare would miss that the alphabet does real work: literacy rose, typography got cheaper, and the phonemic fit is not a cover story. Tangled rope holds both: a genuine information standard whose enforcement carried an asymmetric transfer. The mandatrophy question is whether the founding problem is dead: if the literacy problem is solved and the settlement now persists by habituation, the later phase trends toward inertial maintenance, which is why the settlement_naturalization omega is authored rather than a verdict asserted.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the orthographic kernel (modernization_reading); where do sibling readings differ structurally?',
    'Compare this story against orthographic_kernel__continuity_reading and orthographic_kernel__rupture_reading over the same referent: the continuity reading treats the Arabic-script inheritance as the good lost and the scribal class as dispossessed heirs; the rupture reading treats the same event as an intentional cultural break and reads the identity-preservation claim as ideology.',
    'If the rupture reading is structurally better supported, this reading''s extractiveness rises and its preservation axiom is defeated; if the continuity reading is better supported, the victim set expands from the scribal class to the whole reading public.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis omega: this is one reading of the orthographic kernel, not the kernel itself.').

omega_variable(
    identity_preservation_claim,
    'Did the script change preserve Turkish linguistic identity, or did the accompanying purism campaigns transform the language more than the script change did?',
    'Lexical and syntactic comparison of 1920s Ottoman Turkish with contemporary Turkish, and measurement of the Arabic and Persian loanword share over the twentieth century from the academy''s own dictionaries.',
    'If the language was substantially transformed, the modernization reading''s preservation claim collapses and the rupture account is better supported; extractiveness rises accordingly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_preservation_claim, empirical, 'Whether script is instrumental to language identity or constitutive of it.').

omega_variable(
    literacy_attribution,
    'How much of the literacy rise is attributable to the script change rather than to expanded state schooling, adult education campaigns, urbanization and the spread of print?',
    'Comparative historical analysis of literacy trajectories: states that modernized without script change (Japan, Korea with Hangul, Hebrew revival in a non-Latin script), and states with script change but weak schooling.',
    'If schooling rather than script does most of the work, the coordination function credited to the alphabet is smaller and the extractive component larger, since the script change would then be primarily ideological.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(literacy_attribution, empirical, 'Attribution of literacy gains between phonemic transparency and schooling.').

omega_variable(
    archive_access_externality,
    'Is the loss of direct access to the Ottoman textual corpus a transitional cost, a coordination benefit (a clean break enabling the new standard), or a durable extraction from the Turkish reading public?',
    'Measure Ottoman-script literacy rates, the market for facsimile and transliteration editions, and how much of the pre-1928 inheritance is mediated by a scholarly class rather than read directly.',
    'If access remains mediated by specialists, the reform transferred interpretive authority rather than democratizing it, and the extractive component is higher than the modernization reading claims.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(archive_access_externality, conceptual, 'Whether archive inaccessibility is a transitional cost or durable extraction.').

omega_variable(
    settlement_naturalization,
    'Has the Latin-script settlement become a de facto natural constraint with no realistic alternative, rather than an actively enforced political one?',
    'Observe whether enforcement capacity is still required: the legalization of Kurdish letters (2013) and the free private use of Arabic script did not destabilize the settlement, which suggests persistence by habituation rather than coercion.',
    'If the settlement persists without enforcement, the current suppression metric overstates its coercive component and an inertial-maintenance reading becomes more apt than the tangled-rope reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(settlement_naturalization, empirical, 'Whether the settlement is now inertial rather than enforced.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(orthographic_kernel__modernization_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(orth_tr_t0, orthographic_kernel__modernization_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement_basis(orth_tr_t0, observed).
narrative_ontology:measurement(orth_tr_t20, orthographic_kernel__modernization_reading, theater_ratio, 20, 0.22).
narrative_ontology:measurement_basis(orth_tr_t20, observed).
narrative_ontology:measurement(orth_tr_t40, orthographic_kernel__modernization_reading, theater_ratio, 40, 0.28).
narrative_ontology:measurement_basis(orth_tr_t40, observed).
narrative_ontology:measurement(orth_tr_t60, orthographic_kernel__modernization_reading, theater_ratio, 60, 0.33).
narrative_ontology:measurement_basis(orth_tr_t60, observed).
narrative_ontology:measurement(orth_tr_t80, orthographic_kernel__modernization_reading, theater_ratio, 80, 0.36).
narrative_ontology:measurement_basis(orth_tr_t80, observed).
narrative_ontology:measurement(orth_tr_t100, orthographic_kernel__modernization_reading, theater_ratio, 100, 0.38).
narrative_ontology:measurement_basis(orth_tr_t100, projected).

% Extraction over time
narrative_ontology:measurement(orth_be_t0, orthographic_kernel__modernization_reading, base_extractiveness, 0, 0.66).
narrative_ontology:measurement_basis(orth_be_t0, observed).
narrative_ontology:measurement(orth_be_t20, orthographic_kernel__modernization_reading, base_extractiveness, 20, 0.52).
narrative_ontology:measurement_basis(orth_be_t20, observed).
narrative_ontology:measurement(orth_be_t40, orthographic_kernel__modernization_reading, base_extractiveness, 40, 0.44).
narrative_ontology:measurement_basis(orth_be_t40, observed).
narrative_ontology:measurement(orth_be_t60, orthographic_kernel__modernization_reading, base_extractiveness, 60, 0.5).
narrative_ontology:measurement_basis(orth_be_t60, observed).
narrative_ontology:measurement(orth_be_t80, orthographic_kernel__modernization_reading, base_extractiveness, 80, 0.45).
narrative_ontology:measurement_basis(orth_be_t80, observed).
narrative_ontology:measurement(orth_be_t100, orthographic_kernel__modernization_reading, base_extractiveness, 100, 0.42).
narrative_ontology:measurement_basis(orth_be_t100, projected).

% Suppression requirement over time
narrative_ontology:measurement(orth_su_t0, orthographic_kernel__modernization_reading, suppression_requirement, 0, 0.82).
narrative_ontology:measurement_basis(orth_su_t0, observed).
narrative_ontology:measurement(orth_su_t20, orthographic_kernel__modernization_reading, suppression_requirement, 20, 0.62).
narrative_ontology:measurement_basis(orth_su_t20, observed).
narrative_ontology:measurement(orth_su_t40, orthographic_kernel__modernization_reading, suppression_requirement, 40, 0.55).
narrative_ontology:measurement_basis(orth_su_t40, observed).
narrative_ontology:measurement(orth_su_t60, orthographic_kernel__modernization_reading, suppression_requirement, 60, 0.74).
narrative_ontology:measurement_basis(orth_su_t60, observed).
narrative_ontology:measurement(orth_su_t80, orthographic_kernel__modernization_reading, suppression_requirement, 80, 0.5).
narrative_ontology:measurement_basis(orth_su_t80, observed).
narrative_ontology:measurement(orth_su_t100, orthographic_kernel__modernization_reading, suppression_requirement, 100, 0.45).
narrative_ontology:measurement_basis(orth_su_t100, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(orthographic_kernel__modernization_reading, information_standard).
narrative_ontology:affects_constraint(orthographic_kernel__modernization_reading, orthographic_kernel__continuity_reading).
narrative_ontology:affects_constraint(orthographic_kernel__modernization_reading, orthographic_kernel__rupture_reading).

% DUAL FORMULATION NOTE:
% The orthographic kernel decomposes into readings that share one referent (the 1928 script settlement) and disagree about what it did to identity. This file is the modernization reading. The continuity reading assesses the same settlement from the position of the Ottoman and Islamic textual inheritance; the rupture reading reads it as an intentional break. Extractiveness values differ because the readings weight the same facts differently, not because they describe different facts.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
