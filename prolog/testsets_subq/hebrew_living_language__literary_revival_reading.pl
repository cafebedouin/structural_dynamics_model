% ============================================================================
% CONSTRAINT STORY: hebrew_living_language__literary_revival_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_living_language__literary_revival_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: hebrew_living_language__literary_revival_reading
 *   human_readable: Haskalah Hebrew Literary Production as the Carrier of Linguistic Continuity
 *   domain: historical_linguistics/language_revitalization/commitment_systems
 *
 * SUMMARY:
 *   From roughly 1780 to 1900, Hebrew continuity in the diaspora was carried
 *   substantially by written production rather than daily speech. The
 *   Haskalah generated a secular Hebrew literature of grammar, philosophy,
 *   satire, fiction, journalism, and translation, circulating through
 *   subscription lists and Hebrew printing houses across Berlin, Breslau,
 *   Vienna, Lemberg, Vilna, Warsaw, and Odessa. Its authors treated the
 *   composition of new Hebrew sentences about non-sacred matters as evidence
 *   that the language was alive; the register was at first a mosaic of
 *   biblical quotation (melitzah) and was later reworked into flexible modern
 *   prose. Nobody in this arrangement spoke Hebrew at the table: the vitality
 *   claim rests on the generative capacity of a written corpus and on the
 *   unbroken chain of readers and writers who could produce and understand
 *   new texts. The interval is modeled in years, with t=0 at 1780 and t=120
 *   at 1900.
 *
 * KEY AGENTS:
 *   - - maskilim_hebrew_authors: standard-setting authors and editors (moderate/constrained) - compose and police the written register; collect prestige and a claim to custody
 *   - - hebrew_printing_houses: commercial carrier (moderate/mobile) - print and distribute; capture the material margin
 *   - - jewish_subscribing_readership: audience and funder (moderate/constrained) - receive modern texts in the inherited alphabet and pay the subscriptions
 *   - - rabbinic_traditionalist_establishment: displaced authority (organized/constrained) - hold the sacred-use claim and issue bans
 *   - - yiddish_reading_masses: excluded majority (powerless/constrained) - live the tradition through Yiddish, outside the Hebrew medium
 *   - - maskilot_women_writers: excluded insiders (powerless/constrained) - compose Hebrew without institutional access
 *   - - ben_yehuda_circle: rival standard-setters (moderate/mobile) - press for speech and coinage from the 1880s
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_living_language__literary_revival_reading, 0.18).
domain_priors:suppression_score(hebrew_living_language__literary_revival_reading, 0.22).
domain_priors:theater_ratio(hebrew_living_language__literary_revival_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_living_language__literary_revival_reading, extractiveness, 0.18).
narrative_ontology:constraint_metric(hebrew_living_language__literary_revival_reading, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(hebrew_living_language__literary_revival_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_living_language__literary_revival_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(hebrew_living_language__literary_revival_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_living_language__literary_revival_reading, rope).
narrative_ontology:human_readable(hebrew_living_language__literary_revival_reading, "Haskalah Hebrew Literary Production as the Carrier of Linguistic Continuity").
narrative_ontology:topic_domain(hebrew_living_language__literary_revival_reading, "historical_linguistics/language_revitalization/commitment_systems").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_living_language__literary_revival_reading, '3530f2ed-e652-46b1-920b-f9ee096d2aba').
narrative_ontology:cs_kernel_codification('3530f2ed-e652-46b1-920b-f9ee096d2aba', fixed_text).
narrative_ontology:cs_authority_grounding('3530f2ed-e652-46b1-920b-f9ee096d2aba', expertise).
narrative_ontology:cs_interpretation_layer_present('3530f2ed-e652-46b1-920b-f9ee096d2aba').
narrative_ontology:cs_reading_relation('3530f2ed-e652-46b1-920b-f9ee096d2aba', hebrew_living_language__liturgical_continuity_reading, coexists_with).
narrative_ontology:cs_reading_relation('3530f2ed-e652-46b1-920b-f9ee096d2aba', hebrew_living_language__native_generation_reading, influences).
narrative_ontology:cs_axiom('3530f2ed-e652-46b1-920b-f9ee096d2aba', foundational, written_generative_competence_sustains_vitality).
narrative_ontology:cs_axiom_status(written_generative_competence_sustains_vitality, holdable).
narrative_ontology:cs_axiom_grounding('3530f2ed-e652-46b1-920b-f9ee096d2aba', written_generative_competence_sustains_vitality, empirically_contingent).
narrative_ontology:cs_axiom('3530f2ed-e652-46b1-920b-f9ee096d2aba', secondary, literary_class_holds_language_custody).
narrative_ontology:cs_axiom_status(literary_class_holds_language_custody, holdable).
narrative_ontology:cs_axiom_grounding('3530f2ed-e652-46b1-920b-f9ee096d2aba', literary_class_holds_language_custody, conventional).
narrative_ontology:cs_reference_frame('3530f2ed-e652-46b1-920b-f9ee096d2aba', written_republic_of_letters_standard).
narrative_ontology:cs_drift_state('3530f2ed-e652-46b1-920b-f9ee096d2aba', era_of_native_speech_consolidation, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('3530f2ed-e652-46b1-920b-f9ee096d2aba', '').
narrative_ontology:cs_kernel_id(hebrew_living_language__literary_revival_reading, hebrew_living_language).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_living_language__literary_revival_reading, maskilim_hebrew_authors).
narrative_ontology:constraint_beneficiary(hebrew_living_language__literary_revival_reading, hebrew_printing_houses).
narrative_ontology:constraint_beneficiary(hebrew_living_language__literary_revival_reading, jewish_subscribing_readership).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write, edit, translate, and review secular Hebrew prose, poetry, grammar, and journalism in Berlin, Breslau, Lemberg, Vilna, Warsaw, and Odessa. They set the stylistic standard - at first the mosaic melitzah of biblical quotation, later a more flexible prose - and police it through journals, prefaces, and subscription appeals. What flows to them is prestige, a claim to be the custodians of the language, modest or no payment, and the power to define what counts as good Hebrew; what flows from them is the new corpus later readers inherit. Their exit is real but costly: they could write in Yiddish or German for far larger audiences, and several did.
narrative_ontology:constraint_stakeholder(hebrew_living_language__literary_revival_reading, maskilim_hebrew_authors, agenda_setter,
    moderate, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(hebrew_living_language__literary_revival_reading, maskilim_hebrew_authors, beneficiary).

% Print the Hebrew books and periodicals and manage subscription lists, while also printing Yiddish, German, and liturgical works, so the Hebrew line is one product among several. They capture the material margin of the arrangement and carry its commercial risk. Their exit is comparatively mobile: if secular Hebrew publishing falters they shift to other languages and genres without losing the business.
narrative_ontology:constraint_stakeholder(hebrew_living_language__literary_revival_reading, hebrew_printing_houses, beneficiary,
    moderate, biographical, mobile, regional).

% Educated laypeople, students, teachers, and communal figures who subscribe to Hebrew books and journals and constitute the audience that makes written vitality possible. They receive modern ideas in the inherited alphabet and membership in a shared textual community; they pay the subscriptions that fund printers and authors. Their position is constrained by the value they place on continuity with the tradition's language - substitute goods in German and Yiddish are abundant, which is exactly why the Hebrew readership remained small.
narrative_ontology:constraint_stakeholder(hebrew_living_language__literary_revival_reading, jewish_subscribing_readership, beneficiary,
    moderate, biographical, constrained, continental).

% Communal rabbis and yeshiva authorities who hold inherited authority over the language's sacred use. They are not in the maskilic conversation about secular Hebrew composition, though they are hardly silent: they issue bans and condemnations (the herem against Wessely, the disputes over Mendelssohn's Biur), and in some places can mobilize communal sanctions. What they stand to lose is the assumption that Hebrew belongs to the domain of sanctity; what they cannot do is stop the presses once the state licenses them.
narrative_ontology:constraint_stakeholder(hebrew_living_language__literary_revival_reading, rabbinic_traditionalist_establishment, excluded,
    organized, generational, constrained, continental).

% The great majority of Jews who could not read Hebrew prose fluently and lived their textual lives in Yiddish - devotional works, translations, eventually the Yiddish press. They have an interest in what counts as the people's language but no voice in the maskilic institutions that answer it. What flows from them is indirect at most (they buy the translations printers sell); what they experience is exclusion from the medium being declared the nation's vital core.
narrative_ontology:constraint_stakeholder(hebrew_living_language__literary_revival_reading, yiddish_reading_masses, excluded,
    powerless, biographical, constrained, continental).

% The handful of women who composed Hebrew (Rachel Morpurgo in Italy, later Hava Shapiro and others), often with strong command of the textual sources but without access to the networks, journals, and patronage that made a Hebrew writer's career. They are inside the language and outside its institutions. Their exit is constrained by the same gender norms that keep them out: writing was possible, publishing and recognition were not reliably so.
narrative_ontology:constraint_stakeholder(hebrew_living_language__literary_revival_reading, maskilot_women_writers, excluded,
    powerless, biographical, constrained, continental).

% Publishers, teachers, and activists centered on Jerusalem from the 1880s who argue that a written corpus is not enough and press for Hebrew speech in schools and homes. They work inside the same Hebrew press but set a different agenda: coinage, pronunciation standardization, and daily use. They are mobile in the specific sense that they have left the diaspora (or can) and their project can relocate; what constrains them is the small size of the community willing to speak.
narrative_ontology:constraint_stakeholder(hebrew_living_language__literary_revival_reading, ben_yehuda_circle, agenda_setter,
    moderate, generational, mobile, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hebrew_living_language__literary_revival_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a mutually intelligible written Hebrew across dispersed communities that shared no spoken vernacular: a common register lets texts, liturgy, scholarship, and modernizing discourse circulate across Ashkenaz, Sepharad, Italy, and the Ottoman lands, and lets the Haskalah import secular content into the ancestral alphabet instead of abandoning it.
% TRANSFER_FUNCTION: Moves subscription money and cultural authority from a broad reading public to a small circle of authors, editors, and printers; and moves lexical and stylistic innovation from those writers into the textual corpus that later generations inherit.
% ABSENT_VOICES: Women and the unlettered Yiddish-reading majority, who lived the textual tradition through translation and recitation but were excluded from Hebrew composition, are absent from the maskilic conversation; rabbinic traditionalists who objected were present but treated as obstacles rather than interlocutors; and the speech-centered activists who would later claim the corpus was insufficient were marginal until the end of the interval.
% DISAPPEARANCE_RATIONALE: If the Haskalah's Hebrew production had vanished overnight, the liturgical chain would have continued largely unchanged and Hebrew would have remained a recited and studied language; but the secular lexicon, prose style, and reading public on which vernacularization drew would have been missing, and it is disputed whether native speech could have been generated from the liturgical chain alone. The parties to the kernel disagree precisely on this consequence, so the verdict is contested rather than world_rearranges or world_unchanged.
% FOUNDING_PROBLEM: Diaspora Jewry had a sacred tongue and no shared vernacular: Hebrew was the language of prayer, study, and learned correspondence, while Yiddish and other Jewish vernaculars carried daily life. The Haskalah faced the problem of bringing modern, secular thought into Jewish letters without abandoning the language of the tradition, and of unifying a dispersed and plurilingual readership under one written standard.
% FOUNDING_PROBLEM_CORROBORATION: The maskilim themselves attest the modernizing goal, but they are the benefiting circle, so their attestation is not independent. Outside them: traditionalist opponents (the bans on Wessely and on Mendelssohn's Biur) attest that secular Hebrew publication really did break with the tradition's function; the later speech-centered activists attest that written production was insufficient; and modern historians of Hebrew attest both the continuity of the written chain and the transformative role of the press. No party outside the benefiting circle attests that written production alone made the language live.
narrative_ontology:disappearance_verdict(hebrew_living_language__literary_revival_reading, contested).
narrative_ontology:founding_problem_status(hebrew_living_language__literary_revival_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_living_language__literary_revival_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hebrew_living_language__literary_revival_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_living_language__literary_revival_reading, 0.18, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_living_language__literary_revival_reading_tests).
:- end_tests(hebrew_living_language__literary_revival_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored low (0.18): the arrangement's flows are subscriptions, modest printing margins, and cultural authority, with no coerced transfer and no group whose labor is appropriated; the series rises gently as the Hebrew press and subscription market grow after 1860. Suppression is low (0.22): there is real opposition - rabbinic bans, imperial censorship - but the arrangement does not depend on coercing participants, and writers could and did publish in other languages. The theater ratio falls from 0.45 to 0.30 because the early maskilic program was substantially performative (a rhetorical revival conducted largely in German and Yiddish), while the later press and prose were more functional. Accessibility collapse is moderate (0.40): the written standard was learnable and alternatives were available, but mastery of the biblical-genealogical style was genuinely difficult. Resistance is moderate-low (0.30) because the main opposition came from traditionalist authorities rather than from participants. The claimed type (rope) is authored from the structural read - a genuine coordination function with negligible coercive overhead and net beneficiaries - and the metrics are authored independently of that claim. All series share one time grid at twenty-year steps so no metric is sampled at a point another metric lacks.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge structurally rather than by opinion. From the maskilic seat the arrangement is a revival: the language is being made to say new things and continuity is evident in the corpus. From the rabbinic seat the same activity is an unauthorized transfer of a sacred medium into profane hands, so what the maskilim call vitality looks like expropriation. From the Yiddish-reading majority's seat the arrangement is barely visible: it speaks over their heads in a medium they do not command. The maskilot sit inside the language and outside its institutions, experiencing the standard as both enabling and excluding. The printers experience it as a small market, and the ben-Yehuda circle experiences it as insufficient - a corpus with no speakers. The engine computes these differences from the power and exit declarations; they are not authored as classifications.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations put the maskilim, printers, and subscribing readership near the beneficiary end (low d): the arrangement gives them a shared register, an audience, and cultural authority. No agent is declared a victim, because this reading finds no group from whom the arrangement extracts - the modest subscription transfer is voluntary payment for goods. The excluded seats are not extraction targets: the rabbinic establishment is an organized antagonist with its own communal power, the Yiddish masses are simply outside the medium, and the maskilot are inside it without the institutional returns. The maskilot should therefore compute nearer the symmetric-to-target side than the beneficiary seats, but the override surface is keyed by power atom and cannot separate them from the Yiddish masses, who share their powerlessness while bearing much less of the arrangement's institutional costs; no override is authored, and the ambiguity is recorded in the access_asymmetry_status omega rather than resolved by fiat.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether a low-extraction written arrangement is being mislabeled in either direction: as coordination when it is really an elite's self-serving custody, or as extraction when it is really a working textual culture. The structural data favor coordination with a real asymmetry of access: no one is coerced, everyone can exit into another language, and the corpus genuinely serves comprehension across communities. The mandatrophic risk runs the other way, in the later period: after native speech becomes the working carrier, the claim that written production is what makes Hebrew live can persist as prestige administration. The founding-problem interview is left contested rather than resolved, because the parties to the kernel genuinely dispute it, and the mismatch consumer reads only status against disappearance verdict.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    vitality_criterion_location,
    'Is Hebrew''s vitality located in the written chain, in the liturgical chain, or in a speech community? This story authors the written-chain reading of the kernel.',
    'Specify an operational test for linguistic vitality (for example productive generation of novel utterances about arbitrary subjects) and apply it to written-only continua such as Sanskrit, Latin as a scholarly medium, and Hebrew before 1880, comparing against languages with speech communities.',
    'If vitality requires a speech community, this reading measures textual continuity rather than living language and its claimed type would move toward a scaffold that prepared a later vernacular; if written generation suffices, the reading stands as a genuine continuity claim.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(vitality_criterion_location, conceptual, 'Where the criterion of linguistic vitality is located.').

omega_variable(
    written_chain_reachability,
    'Can a written-only register achieve strict reachability - the capacity to produce and understand novel utterances about any subject - without a speech community?',
    'Corpus analysis of Haskalah-era neologisms, calques, and syntactic innovation against their sources, plus comparison with other written-only continua.',
    'A positive answer supports the literary reading''s criterion; a negative answer supports the necessity claim of the speech-centered reading and weakens this constraint''s claim to be about living language.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(written_chain_reachability, empirical, 'Whether written generative competence reaches strict reachability.').

omega_variable(
    access_asymmetry_status,
    'Is the exclusion of women and the unlettered from Hebrew composition a distributional fact internal to this coordination arrangement, or a separate constraint with its own victim set?',
    'Apply the epsilon-invariance test: author the gender and class access constraint separately and see whether its extractiveness and beneficiary structure differ from this story''s.',
    'If separate, this reading''s no-victim declaration stands; if internal, the same arrangement has an extractive face for the excluded that the low aggregate extractiveness hides.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(access_asymmetry_status, conceptual, 'Whether the access asymmetry is internal or a separate constraint.').

omega_variable(
    subscription_surplus_receipt,
    'Do the modest material returns of Hebrew publishing accrue to printers, to authors, or to subscribers as cheap access?',
    'Subscription ledgers, printer account books, and author correspondence from the major Hebrew presses in Vilna, Warsaw, and Lemberg.',
    'Determines whether the receipt surface is diffuse or names a seat, and whether the arrangement''s extraction is commercial or purely definitional.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(subscription_surplus_receipt, empirical, 'Where the modest material returns accrue.').

omega_variable(
    liturgical_dependency_question,
    'Does literary revival depend on the liturgical chain, or could the written secular corpus have been generated without unbroken ritual continuity?',
    'Trace the provenance of the maskilic corpus''s stylistic and lexical resources to liturgical and study sources, and compare with secular written traditions that lacked a living liturgical chain.',
    'If dependent, the literary reading is downstream of the liturgical reading and the family link is a dependency, not a parallel; if independent, the two readings are genuinely separate carriers.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(liturgical_dependency_question, conceptual, 'Whether the literary chain depends on the liturgical chain.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_living_language__literary_revival_reading, 0, 120).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t0, hebrew_living_language__literary_revival_reading, theater_ratio, 0, 0.45).
narrative_ontology:measurement(hebr_tr_t20, hebrew_living_language__literary_revival_reading, theater_ratio, 20, 0.42).
narrative_ontology:measurement(hebr_tr_t40, hebrew_living_language__literary_revival_reading, theater_ratio, 40, 0.38).
narrative_ontology:measurement(hebr_tr_t60, hebrew_living_language__literary_revival_reading, theater_ratio, 60, 0.34).
narrative_ontology:measurement(hebr_tr_t80, hebrew_living_language__literary_revival_reading, theater_ratio, 80, 0.32).
narrative_ontology:measurement(hebr_tr_t100, hebrew_living_language__literary_revival_reading, theater_ratio, 100, 0.3).
narrative_ontology:measurement(hebr_tr_t120, hebrew_living_language__literary_revival_reading, theater_ratio, 120, 0.3).

% Extraction over time
narrative_ontology:measurement(hebr_be_t0, hebrew_living_language__literary_revival_reading, base_extractiveness, 0, 0.11).
narrative_ontology:measurement(hebr_be_t20, hebrew_living_language__literary_revival_reading, base_extractiveness, 20, 0.12).
narrative_ontology:measurement(hebr_be_t40, hebrew_living_language__literary_revival_reading, base_extractiveness, 40, 0.14).
narrative_ontology:measurement(hebr_be_t60, hebrew_living_language__literary_revival_reading, base_extractiveness, 60, 0.15).
narrative_ontology:measurement(hebr_be_t80, hebrew_living_language__literary_revival_reading, base_extractiveness, 80, 0.17).
narrative_ontology:measurement(hebr_be_t100, hebrew_living_language__literary_revival_reading, base_extractiveness, 100, 0.18).
narrative_ontology:measurement(hebr_be_t120, hebrew_living_language__literary_revival_reading, base_extractiveness, 120, 0.18).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(hebrew_living_language__literary_revival_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hebrew_living_language__literary_revival_reading, information_standard).
narrative_ontology:affects_constraint(hebrew_living_language__literary_revival_reading, hebrew_living_language__liturgical_continuity_reading).
narrative_ontology:affects_constraint(hebrew_living_language__literary_revival_reading, hebrew_living_language__native_generation_reading).

% DUAL FORMULATION NOTE:
% The kernel hebrew_living_language decomposes into three linked readings (literary revival, liturgical continuity, native generation). They share a referent - whether Hebrew is living - but not an epsilon: the literary reading measures a low-extraction elite written practice, the liturgical reading an unbroken ritual-textual chain, and the native-generation reading a speech community whose reproduction carries pedagogical and ideological costs. Because epsilon is reading-indexed over a fixed referent, the three are separate constraints rather than one constraint with an observer parameter; this reading is linked to both siblings for contamination-propagation analysis.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
