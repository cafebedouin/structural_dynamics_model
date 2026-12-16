% ============================================================================
% CONSTRAINT STORY: turkish_graphemic_substrate__secular_nationalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_turkish_graphemic_substrate__secular_nationalist_reading, []).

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
 *   constraint_id: turkish_graphemic_substrate__secular_nationalist_reading
 *   human_readable: Turkish Latin-Script Graphemic Substrate Mandate (Secular Nationalist Reading)
 *   domain: political_linguistics/state_formation/cultural_engineering
 *
 * SUMMARY:
 *   This constraint is the secular nationalist reading of the Turkish
 *   graphemic-substrate kernel: the claim that Turkish linguistic identity is
 *   the spoken vernacular of Anatolia and Rumelia rather than the
 *   Ottoman-Islamic written civilization, and that the Latin alphabet is the
 *   legitimate substrate because it represents that vernacular phonemically
 *   and aligns the nation with European modernity. The standing arrangement
 *   it describes is the post-1928 legal order: Law 1353 of 1 November 1928
 *   replaced the Arabic script with a 29-letter Latin alphabet for Turkish
 *   and criminalized the teaching and public use of the old letters. It was
 *   reinforced by the 1924 abolition of the caliphate and the medreses, the
 *   1928-1930 adult-school campaign (millet mektepleri), the 1932 founding of
 *   the Turkish Language Association with its 1930s Sun-Language Theory, the
 *   1932-1950 Turkish-language call to prayer and its 1950 restoration, the
 *   protection of the reform laws from constitutional review, and the 1983
 *   language law. Minority scripts (Greek, Armenian, Hebrew) remained legal
 *   while Kurdish in Latin letters was banned until the 1990s, which locates
 *   the prohibition's object both in the Islamic-Turkish written order and in
 *   the mono-Turkish project. The reading is contested by the Ottoman
 *   continuity reading (identity continuous; Arabic script legitimate) and
 *   the gradual transition reading (bilingual transition); this story
 *   generates only the secular nationalist reading, as Îµ-invariance
 *   requires.
 *
 * KEY AGENTS:
 *   - kemalist_state_elite: Primary agenda-setter and declared beneficiary (institutional/arbitrage) â legislates, enforces, and collects the symbolic authority of the reform
 *   - ottoman_ulema_and_medrese_networks: Primary declared target (moderate/trapped) â bears institutional closure and script dispossession
 *   - arabic_script_literate_cohort: Declared target (powerless/trapped) â bears abrupt illiteracy and criminalized use of the old script
 *   - kurdish_and_arabic_speaking_populations: Declared target (powerless/trapped) â bears mother-tongue exclusion and assimilation
 *   - religious_conservative_networks: Declared target (organized/constrained) â bears criminalized transmission, later re-enters through the Latin script
 *   - secular_turkish_reading_public: Declared beneficiary (organized/constrained) â receives cheap vernacular literacy
 *   - urban_print_publishing_sector: Declared beneficiary (organized/mobile) â receives a mass readership
 *   - turkish_language_association: Agenda-setter with secondary beneficiary role (institutional/arbitrage) â adjudicates the written norm
 *   - diyanet_affairs_presidency: Agenda-setter with secondary beneficiary role (institutional/constrained) â administers religion under state control
 *   - ministry_of_national_education_and_millet_mektepleri: Agenda-setter (organized/constrained) â delivers and polices the new literacy
 *   - historical_linguists_and_ottomanists: Analytical observer (analytical/analytical) â reads both scripts, sees the full structure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(turkish_graphemic_substrate__secular_nationalist_reading, 0.52).
domain_priors:suppression_score(turkish_graphemic_substrate__secular_nationalist_reading, 0.45).
domain_priors:theater_ratio(turkish_graphemic_substrate__secular_nationalist_reading, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(turkish_graphemic_substrate__secular_nationalist_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(turkish_graphemic_substrate__secular_nationalist_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(turkish_graphemic_substrate__secular_nationalist_reading, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(turkish_graphemic_substrate__secular_nationalist_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(turkish_graphemic_substrate__secular_nationalist_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(turkish_graphemic_substrate__secular_nationalist_reading, tangled_rope).
narrative_ontology:human_readable(turkish_graphemic_substrate__secular_nationalist_reading, "Turkish Latin-Script Graphemic Substrate Mandate (Secular Nationalist Reading)").
narrative_ontology:topic_domain(turkish_graphemic_substrate__secular_nationalist_reading, "political_linguistics/state_formation/cultural_engineering").

domain_priors:requires_active_enforcement(turkish_graphemic_substrate__secular_nationalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(turkish_graphemic_substrate__secular_nationalist_reading, '358ca340-52a4-4d7d-b517-34e19dbc95d5').
narrative_ontology:cs_kernel_codification('358ca340-52a4-4d7d-b517-34e19dbc95d5', formalized).
narrative_ontology:cs_authority_grounding('358ca340-52a4-4d7d-b517-34e19dbc95d5', expertise).
narrative_ontology:cs_interpretation_layer_present('358ca340-52a4-4d7d-b517-34e19dbc95d5').
narrative_ontology:cs_reading_relation('358ca340-52a4-4d7d-b517-34e19dbc95d5', turkish_graphemic_substrate__ottoman_continuity_reading, forecloses).
narrative_ontology:cs_reading_relation('358ca340-52a4-4d7d-b517-34e19dbc95d5', turkish_graphemic_substrate__gradual_transition_reading, influences).
narrative_ontology:cs_axiom('358ca340-52a4-4d7d-b517-34e19dbc95d5', foundational, rupture_with_ottoman_islamic_identity).
narrative_ontology:cs_axiom_status(rupture_with_ottoman_islamic_identity, holdable).
narrative_ontology:cs_axiom_grounding('358ca340-52a4-4d7d-b517-34e19dbc95d5', rupture_with_ottoman_islamic_identity, conventional).
narrative_ontology:cs_axiom('358ca340-52a4-4d7d-b517-34e19dbc95d5', foundational, latin_script_modernity_alignment).
narrative_ontology:cs_axiom_status(latin_script_modernity_alignment, holdable).
narrative_ontology:cs_axiom_grounding('358ca340-52a4-4d7d-b517-34e19dbc95d5', latin_script_modernity_alignment, instrumental).
narrative_ontology:cs_axiom('358ca340-52a4-4d7d-b517-34e19dbc95d5', secondary, sun_language_theory_eurasian_primacy).
narrative_ontology:cs_axiom_status(sun_language_theory_eurasian_primacy, overridden).
narrative_ontology:cs_axiom_grounding('358ca340-52a4-4d7d-b517-34e19dbc95d5', sun_language_theory_eurasian_primacy, empirically_contingent).
narrative_ontology:cs_reference_frame('358ca340-52a4-4d7d-b517-34e19dbc95d5', latinized_phonemic_national_language).
narrative_ontology:cs_drift_state('358ca340-52a4-4d7d-b517-34e19dbc95d5', post_kemalist_centenary, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('358ca340-52a4-4d7d-b517-34e19dbc95d5', '').
narrative_ontology:cs_kernel_id(turkish_graphemic_substrate__secular_nationalist_reading, turkish_graphemic_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(turkish_graphemic_substrate__secular_nationalist_reading, kemalist_state_elite).
narrative_ontology:constraint_beneficiary(turkish_graphemic_substrate__secular_nationalist_reading, secular_turkish_reading_public).
narrative_ontology:constraint_beneficiary(turkish_graphemic_substrate__secular_nationalist_reading, urban_print_publishing_sector).
narrative_ontology:constraint_beneficiary(turkish_graphemic_substrate__secular_nationalist_reading, turkish_language_association).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__secular_nationalist_reading, ottoman_ulema_and_medrese_networks).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__secular_nationalist_reading, arabic_script_literate_cohort).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__secular_nationalist_reading, kurdish_and_arabic_speaking_populations).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__secular_nationalist_reading, religious_conservative_networks).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(turkish_graphemic_substrate__secular_nationalist_reading, diyanet_affairs_presidency).
narrative_ontology:constraint_vindicates(turkish_graphemic_substrate__secular_nationalist_reading, phonemic_orthography_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the presidency, the assembly, the army command and the senior bureaucracy in the founding decades. Drafts and passes Law 1353 of 1928, appoints the alphabet commission, stages the public unveiling, and directs the adult schools. Its members move easily between Ottoman-trained and European-educated milieus and can read both scripts, so the change costs them little personally; what flows to them is the symbolic authority of having remade the nation's writing, plus the careers opened in the new educational and cultural apparatus.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__secular_nationalist_reading, kemalist_state_elite, agenda_setter,
    institutional, generational, arbitrage, national).

% Runs the school system and the 1928-1930 adult campaign, staffing thousands of night classes in town halls, mosques and coffee houses. It sets examinations, certifies the newly literate, and polices the classroom ban on Arabic letters. Its budget and prestige depend on the reform's success, and its teachers absorb the resentment of those who cannot keep up. It is a state body with no independent base, so its exit is constrained.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__secular_nationalist_reading, ministry_of_national_education_and_millet_mektepleri, agenda_setter,
    organized, biographical, constrained, national).

% Founded in 1932 under presidential patronage. Standardizes vocabulary, replaces Arabic and Persian loanwords, publishes dictionaries and grammar, and in the 1930s promotes the Sun-Language Theory. It decides what counts as correct Turkish, and its members' academic careers depend on that decision; it collects institutional standing and can operate across scholarly and political milieus, but it is chartered by the state.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__secular_nationalist_reading, turkish_language_association, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(turkish_graphemic_substrate__secular_nationalist_reading, turkish_language_association, beneficiary).

% Created in 1924 to administer Sunni Islam under state supervision after the abolition of the caliphate and the office of the ÅeyhÃ¼lislam. It controls mosques, preachers and approved religious printing; between 1932 and 1950 its imams give the call to prayer in Turkish. It holds a monopoly on legitimate religious authority but serves at the state's discretion, and its clergy read and copy the Qur'an in Arabic script privately while official religious output is Latinized.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__secular_nationalist_reading, diyanet_affairs_presidency, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(turkish_graphemic_substrate__secular_nationalist_reading, diyanet_affairs_presidency, beneficiary).

% The monolingual Turkish-speaking majority. It gains a 29-letter orthography that represents all eight vowels, cheap printing, schooling in its own vernacular, and access to European technical literature. Outside the previously literate minority it loses nothing it could read before; in the public sphere no alternative script is available to it, since the old letters are legally barred and instruction in them is marginal. Everyone who enters school enters through the Latin alphabet.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__secular_nationalist_reading, secular_turkish_reading_public, beneficiary,
    organized, biographical, constrained, national).

% Newspapers, textbooks, journals and the Istanbul and Ankara presses. They retool from Arabic to Latin type within months, under state subsidy and pressure, and gain a mass readership as literacy rises. Greek, Armenian and Hebrew-script presses continue in their own communities because the prohibition is aimed at Turkish written in Arabic letters. Their capital can migrate to other media and cities, so their exit is mobile; their fortunes nevertheless track the state's alphabet regime.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__secular_nationalist_reading, urban_print_publishing_sector, beneficiary,
    organized, biographical, mobile, national).

% The religious scholars and medrese students whose institutions were closed in 1924 and whose script capital was voided in 1928. They must teach and copy in secret or abandon their craft; their manuscripts become unreadable to their grandchildren; their buildings are reassigned. Some individuals find posts as state imams or teachers, but the network has no recognized outlet, teaching the old script is a criminal offence, and exit is unavailable to those whose standing is invested in the Ottoman written corpus.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__secular_nationalist_reading, ottoman_ulema_and_medrese_networks, payer,
    moderate, generational, trapped, national).

% The Ottoman-educated literate, from clerks and judges to poets, journalists and household managers, many of them older. Overnight they cannot read newspapers, contracts, letters or their own diaries, and their qualifications lose value in the new system. Relearning is possible but slow and humiliating, and public use of the old script is criminalized. Their horizon is biographical, so many never regain the literate standing they had.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__secular_nationalist_reading, arabic_script_literate_cohort, payer,
    powerless, biographical, trapped, national).

% Speakers of Kurdish, Zazaki, Arabic and other mother tongues in the east and southeast. The new alphabet reaches them only through Turkish-medium schooling, while Kurdish publication and education are banned from 1924 onward and hardened again by the 1982 constitution and the 1983 language law. They carry assimilation costs without the language-specific benefit the reform claims, and legal Kurdish publishing in Latin letters arrives only in the 1990s and expands in the 2000s. Exit is unavailable while the mother tongue cannot be written publicly.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__secular_nationalist_reading, kurdish_and_arabic_speaking_populations, payer,
    powerless, generational, trapped, national).

% Sufi orders, the Nur movement and later Islamist parties and communities. Barred from teaching in Arabic script, they copy Qur'ans by hand, circulate lithographs and build rural networks; after 1950 they win the restoration of the Arabic call to prayer, expand the imam-hatip schools from 1951, adopt the Latin alphabet for their own publishing, and eventually govern. Their exit is constrained rather than blocked: they cannot abandon the religious corpus, but they can re-enter public life by using the state's script.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__secular_nationalist_reading, religious_conservative_networks, payer,
    organized, generational, constrained, national).

% Comparative linguists, Ottomanists and literacy historians who read both scripts. They measure the phonemic gain, the literacy trajectory and the archival rupture, and they appear in policy debates without collecting the reform's benefits or bearing its costs. Their own access to the Ottoman archives has been shaped by the reform's effect on the archival profession.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__secular_nationalist_reading, historical_linguists_and_ottomanists, observer,
    analytical, generational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(turkish_graphemic_substrate__secular_nationalist_reading, kemalist_state_elite).
narrative_ontology:fixing_cost_class(turkish_graphemic_substrate__secular_nationalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one phonemically transparent writing system for a language with eight vowels and vowel harmony: 29 Latin letters with near one-to-one sound correspondence, mechanical type that matches European presses, and a shared medium through which schooling, law and administration address the whole population.
% TRANSFER_FUNCTION: Moves symbolic authority and cultural capital from the Ottoman religious-scholarly establishment and its scribal monopoly to the secular state and a new bureaucratic-professional class; widens reading access from a narrow literate stratum to the Turkish-speaking majority; and concentrates assimilation costs on non-Turkish-speaking populations and on bearers of the Arabic-script religious corpus.
% ABSENT_VOICES: Kurdish, Arabic, Zazaki and Alevi communities whose mother-tongue literacy was banned or ignored; the exiled Ottoman dynasty and the abolished caliphate; medrese scholars and elderly Arabic-script literates silenced by criminal law; Arabic-script Qur'an reciters. They would argue that the reform was a vehicle of homogenization and epistemic dispossession rather than a neutral technical fix; the alphabet commission and the assembly that passed Law 1353 were staffed by Ottoman-trained and European-educated reformers in which these voices had no seat.
% DISAPPEARANCE_RATIONALE: If the Latin substrate and its legal enforcement vanished overnight, Turkish schooling, publishing, legal drafting and administration would lose their medium; religious instruction and Ottoman archival work would immediately revert to Arabic script; Kurdish and other communities would re-enter Arabic-script or other-script literacy; the secular public sphere would be destabilized. The arrangement is load-bearing for the whole institutional fabric, which is why the reform law is protected from constitutional review.
% FOUNDING_PROBLEM: Near-universal illiteracy under an Ottoman written order in which Arabic-script scribal craft was fused with religious-scholarly authority: three Arabic vowel letters were stretched over eight Turkish vowels, print was typographically awkward, and reading was confined to a small urban and religious elite.
% FOUNDING_PROBLEM_CORROBORATION: The Kemalist elite and the Turkish Language Association attest that the script was the barrier and the reform the cure. Outside the beneficiary set: Ottomanist historians and comparative literacy scholars attest that mass literacy tracks schooling investment and print access more than script phonemicity, and point to high-literacy Arabic-script societies; medrese and religious-conservative voices attest that the Ottoman script was adequate for a literate religious civilization and that the reform addressed identity rather than literacy. The attestations disagree and none is dispositive.
narrative_ontology:disappearance_verdict(turkish_graphemic_substrate__secular_nationalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(turkish_graphemic_substrate__secular_nationalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(turkish_graphemic_substrate__secular_nationalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(turkish_graphemic_substrate__secular_nationalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(turkish_graphemic_substrate__secular_nationalist_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(turkish_graphemic_substrate__secular_nationalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(turkish_graphemic_substrate__secular_nationalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(turkish_graphemic_substrate__secular_nationalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The claim is tangled_rope: the arrangement coordinates real work (phonemic fit for an eight-vowel language, cheap mechanical type, a shared medium for schooling and law) and simultaneously allocates its costs asymmetrically to identifiable parties under criminal enforcement. The reading itself would prefer rope and the Ottoman continuity reading would prefer snare; the metric record supports neither extreme. Extraction is 0.52: substantial but not maximal, because the coordination benefit reaches a large population and the dispossessed retained religious and private outlets (the Qur'an continues to be printed in Arabic script, since the law governs Turkish texts). Suppression is 0.45 at the interval end because the prohibition never sunset but its enforcement intensity oscillated: 0.85 in the founding decade (Law 1353, medrese closure, Turkish ezan), a trough after 1950 (Arabic ezan restored, Democrat relaxations), a second peak after 1980 (constitutional entrenchment, 1983 language law), and partial liberalization after 1991. Theater is 0.25: the Sun-Language Theory, the annual alphabet festivals and the 'Citizen, speak Turkish!' campaigns were partly performative, while the pedagogical and typographic functions were real. Accessibility collapse is 0.65: the Arabic-script alternative collapsed in public Turkish life but survived in religious transmission. Resistance is 0.45: conservative, Kurdish and religious opposition was continuous even at the enforcement peak. The cs_structure declares a formally codified kernel whose authority the reading grounds in linguistic expertise, with the Language Association as the interpretation layer. All temporal series share one grid (0, 7, 22, 40, 55, 72, 95 = 1928, 1935, 1950, 1968, 1983, 2000, 2023) so that no metric is sampled on a different grid.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the reform is a completed civilizational act whose coercion was transitional; from the ulema and elderly literate seats it is an overnight expropriation completed by criminal law; from the Kurdish seat it is a gate that admits only Turkish; from the religious conservative seat it is an obstacle that was eventually converted into a ladder (Latin-script religious publishing, political power after 1950, imam-hatip schools). From the Diyanet seat it is both a monopoly granted and a leash held. The engine computes these divergences from role, power, exit and scope; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are the four seats that collect from the arrangement: kemalist_state_elite (symbolic authority and career structure), secular_turkish_reading_public (cheap literacy in the mother tongue), urban_print_publishing_sector (a mass market), turkish_language_association (an institutional mandate). Declared victims are the four seats that bear its costs: ottoman_ulema_and_medrese_networks (institutional closure), arabic_script_literate_cohort (abrupt illiteracy), kurdish_and_arabic_speaking_populations (mother-tongue exclusion), religious_conservative_networks (criminalized transmission). The ulema and the literate cohort are trapped by age and institution; the Kurdish and Arabic speakers are trapped by language prohibition; the religious networks are constrained rather than trapped because they can re-enter by adopting the Latin script. Diyanet and the observer sit outside both arrays: Diyanet is an agenda-setter with a secondary beneficiary role, the Ottomanists are analytical. No directionality override is declared because the structural derivation already separates these seats by exit options.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem has a technical component (phonemic fit, print economy) and an identity component (rupture with the Ottoman-Islamic order). The technical component is largely solved and could not by itself justify a continuing legal prohibition of the Arabic script; the identity component is what the constitutional entrenchment protects and what the Ottoman continuity reading denies. If the identity function were declared dead while the prohibition persisted, the R5 mismatch consumer would flag a zombie/capture pattern; the parties dispute whether the prohibition still serves the technical problem (Qur'an instruction, Ottoman archival access, Kurdish mother-tongue literacy), so the status is recorded as contested rather than dead. The classification prevents a mislabel in both directions: the coordination function forbids calling this pure extraction, and the enforcement record forbids calling it pure coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Which reading of the kernel is the correct frame for the graphemic substrate: identity rupture (this reading), civilizational continuity, or managed transition?',
    'Comparative assessment of the three readings'' beneficiary and victim sets against archival evidence of who gained and lost literacy, status and access between 1928 and 1950.',
    'If the Ottoman continuity reading is adopted, the beneficiary and victim sets invert (the medrese and the Arabic-script literate become the coordinated party and the state elite the extractor), extraction rises, and the constraint computes as a snare rather than a tangled rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Committer-axis under-determination: this story is one reading of kernel turkish_graphemic_substrate.').

omega_variable(
    phonemic_advantage_vs_schooling,
    'Did the Latin script''s phonemic fit drive the literacy rise, or did schooling investment and print expansion?',
    'Cross-national literacy comparison at matched schooling levels between Arabic-script and Latin-script countries, plus within-Turkey cohort analysis holding years of schooling constant.',
    'If schooling dominates, the coordination benefit attributed to the script is smaller and the measured extraction proportionally larger; if the script dominates, the coordination component is vindicated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(phonemic_advantage_vs_schooling, empirical, 'Causal attribution of the literacy rise to script choice versus schooling.').

omega_variable(
    coercion_vs_transition,
    'Was the criminal prohibition of the Arabic script a necessary transitional enforcement or an ongoing cultural expropriation?',
    'Assessment of whether the prohibition has a sunset: the 1928 penalties, the constitutional protection of the reform laws, the legal status of Arabic-script religious instruction, and the post-1950 relaxations.',
    'If the prohibition is constitutive of persistence (no sunset), the scaffold framing fails and the constraint stands as a tangled rope; if enforcement is transitional, suppression is weighted lower and the scaffold reading gains support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_vs_transition, conceptual, 'Whether the script prohibition is transitional or constitutive.').

omega_variable(
    homogenization_attribution,
    'How much of the assimilation pressure on Kurdish and Arabic-speaking populations is attributable to the alphabet reform itself rather than to the wider nationalization project?',
    'Comparative minority-language policy analysis isolating script policy from schooling, settlement laws and military policy; Kurdish publication records under the Latin-alphabet bans.',
    'High attribution raises the victim-side cost borne through this constraint; low attribution shifts it to adjacent constraints in the network and lowers this story''s extraction score.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(homogenization_attribution, empirical, 'Attribution of minority assimilation between script policy and the wider nationalization project.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(turkish_graphemic_substrate__secular_nationalist_reading, 0, 95).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(turk_tr_t0, turkish_graphemic_substrate__secular_nationalist_reading, theater_ratio, 0, 0.35).
narrative_ontology:measurement(turk_tr_t7, turkish_graphemic_substrate__secular_nationalist_reading, theater_ratio, 7, 0.45).
narrative_ontology:measurement(turk_tr_t22, turkish_graphemic_substrate__secular_nationalist_reading, theater_ratio, 22, 0.3).
narrative_ontology:measurement(turk_tr_t40, turkish_graphemic_substrate__secular_nationalist_reading, theater_ratio, 40, 0.2).
narrative_ontology:measurement(turk_tr_t55, turkish_graphemic_substrate__secular_nationalist_reading, theater_ratio, 55, 0.3).
narrative_ontology:measurement(turk_tr_t72, turkish_graphemic_substrate__secular_nationalist_reading, theater_ratio, 72, 0.2).
narrative_ontology:measurement(turk_tr_t95, turkish_graphemic_substrate__secular_nationalist_reading, theater_ratio, 95, 0.25).

% Extraction over time
narrative_ontology:measurement(turk_be_t0, turkish_graphemic_substrate__secular_nationalist_reading, base_extractiveness, 0, 0.68).
narrative_ontology:measurement(turk_be_t7, turkish_graphemic_substrate__secular_nationalist_reading, base_extractiveness, 7, 0.6).
narrative_ontology:measurement(turk_be_t22, turkish_graphemic_substrate__secular_nationalist_reading, base_extractiveness, 22, 0.48).
narrative_ontology:measurement(turk_be_t40, turkish_graphemic_substrate__secular_nationalist_reading, base_extractiveness, 40, 0.45).
narrative_ontology:measurement(turk_be_t55, turkish_graphemic_substrate__secular_nationalist_reading, base_extractiveness, 55, 0.58).
narrative_ontology:measurement(turk_be_t72, turkish_graphemic_substrate__secular_nationalist_reading, base_extractiveness, 72, 0.52).
narrative_ontology:measurement(turk_be_t95, turkish_graphemic_substrate__secular_nationalist_reading, base_extractiveness, 95, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(turk_su_t0, turkish_graphemic_substrate__secular_nationalist_reading, suppression_requirement, 0, 0.85).
narrative_ontology:measurement(turk_su_t7, turkish_graphemic_substrate__secular_nationalist_reading, suppression_requirement, 7, 0.85).
narrative_ontology:measurement(turk_su_t22, turkish_graphemic_substrate__secular_nationalist_reading, suppression_requirement, 22, 0.55).
narrative_ontology:measurement(turk_su_t40, turkish_graphemic_substrate__secular_nationalist_reading, suppression_requirement, 40, 0.4).
narrative_ontology:measurement(turk_su_t55, turkish_graphemic_substrate__secular_nationalist_reading, suppression_requirement, 55, 0.75).
narrative_ontology:measurement(turk_su_t72, turkish_graphemic_substrate__secular_nationalist_reading, suppression_requirement, 72, 0.5).
narrative_ontology:measurement(turk_su_t95, turkish_graphemic_substrate__secular_nationalist_reading, suppression_requirement, 95, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(turkish_graphemic_substrate__secular_nationalist_reading, information_standard).
narrative_ontology:affects_constraint(turkish_graphemic_substrate__secular_nationalist_reading, turkish_graphemic_substrate__ottoman_continuity_reading).
narrative_ontology:affects_constraint(turkish_graphemic_substrate__secular_nationalist_reading, turkish_graphemic_substrate__gradual_transition_reading).

% DUAL FORMULATION NOTE:
% The kernel turkish_graphemic_substrate decomposes into three readings that share one referent (the state-enforced graphemic regime installed in 1928) but differ in their assessment of it. This secular nationalist reading treats the Latin arrangement as a coordination achievement with enforced costs (extraction 0.52); the Ottoman continuity reading treats the same arrangement as cultural expropriation and would author a higher extraction and a snare-like structure; the gradual transition reading treats it as an avoidable speed of change and would author lower suppression with a scaffold-like structure. They are linked as a family because the 1928 settlement is the shared object each reading describes, not because they agree about it.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
