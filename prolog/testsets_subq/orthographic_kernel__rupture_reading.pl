% ============================================================================
% CONSTRAINT STORY: orthographic_kernel__rupture_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_orthographic_kernel__rupture_reading, []).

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
 *   constraint_id: orthographic_kernel__rupture_reading
 *   human_readable: Turkish Alphabet Reform (1928) as Deliberate Cultural Rupture
 *   domain: political_linguistics/state_formation/commitment_systems
 *
 * SUMMARY:
 *   In November 1928 the Turkish Grand National Assembly adopted a
 *   Latin-based alphabet for Turkish, and within a year the Arabic script was
 *   banned from public communication, publishing, and schooling. The
 *   Republican state ran a mass teaching campaign (the National Schools and
 *   Ataturk's public blackboard lessons), and from 1932 the Turkish Language
 *   Association pursued vocabulary purification alongside the script change.
 *   This story is the rupture reading of that orthographic kernel: the change
 *   was a deliberate cultural break meant to sever the Ottoman-Islamic past
 *   and constitute a new national identity, not merely a technical
 *   improvement in literacy. It is one of three readings (continuity,
 *   modernization, rupture); each instantiates a different constraint over
 *   the same referent, with different extractiveness and different victim
 *   sets. Here the pre-reform literate population is the primary target, the
 *   Republican state apparatus is the primary beneficiary, and the metrics
 *   describe a hybrid of a genuine literacy coordination function and a
 *   substantial, enforced transfer of textual authority.
 *
 * KEY AGENTS:
 *   - republican_state_apparatus: agenda setter and primary beneficiary (institutional/arbitrage) - administers the script regime and captures its legitimacy
 *   - kemalist_political_leadership: agenda setter (powerful/mobile) - drives the rupture and owns its founding story
 *   - turkish_language_association: agenda setter (organized/constrained) - administers purification and standardization
 *   - pre_reform_literate_population: primary target (moderate/trapped) - the Ottoman literate class rendered publicly illiterate
 *   - ottoman_ulema_and_sufi_lodges: target (organized/constrained) - religious establishment whose institutions and script were displaced
 *   - non_turkic_arabic_script_communities: target (powerless/trapped) - Kurdish, Arabic, and Persian speakers with no seat
 *   - latin_script_printing_industry: beneficiary (moderate/mobile) - converted presses and textbook contracts
 *   - post_reform_educated_cohort: beneficiary (moderate/mobile) - the generation whose literacy is the new standard
 *   - rural_anatolian_villagers: dual-positioned (moderate/mobile) - mass literacy access and religious disruption
 *   - language_policy_historians: analytical observer (analytical/analytical) - no stake, both losses and gains visible
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(orthographic_kernel__rupture_reading, 0.82).
domain_priors:suppression_score(orthographic_kernel__rupture_reading, 0.74).
domain_priors:theater_ratio(orthographic_kernel__rupture_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(orthographic_kernel__rupture_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(orthographic_kernel__rupture_reading, suppression_requirement, 0.74).
narrative_ontology:constraint_metric(orthographic_kernel__rupture_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(orthographic_kernel__rupture_reading, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(orthographic_kernel__rupture_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(orthographic_kernel__rupture_reading, tangled_rope).
narrative_ontology:human_readable(orthographic_kernel__rupture_reading, "Turkish Alphabet Reform (1928) as Deliberate Cultural Rupture").
narrative_ontology:topic_domain(orthographic_kernel__rupture_reading, "political_linguistics/state_formation/commitment_systems").

domain_priors:requires_active_enforcement(orthographic_kernel__rupture_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(orthographic_kernel__rupture_reading, 'd9db118e-44fd-4b2c-8e96-6dea86da5f92').
narrative_ontology:cs_kernel_codification('d9db118e-44fd-4b2c-8e96-6dea86da5f92', formalized).
narrative_ontology:cs_authority_grounding('d9db118e-44fd-4b2c-8e96-6dea86da5f92', extraction).
narrative_ontology:cs_interpretation_layer_present('d9db118e-44fd-4b2c-8e96-6dea86da5f92').
narrative_ontology:cs_reading_relation('d9db118e-44fd-4b2c-8e96-6dea86da5f92', orthographic_kernel__continuity_reading, coexists_with).
narrative_ontology:cs_reading_relation('d9db118e-44fd-4b2c-8e96-6dea86da5f92', orthographic_kernel__modernization_reading, influences).
narrative_ontology:cs_axiom('d9db118e-44fd-4b2c-8e96-6dea86da5f92', foundational, orthographic_break_constitutes_national_identity).
narrative_ontology:cs_axiom_status(orthographic_break_constitutes_national_identity, holdable).
narrative_ontology:cs_axiom_grounding('d9db118e-44fd-4b2c-8e96-6dea86da5f92', orthographic_break_constitutes_national_identity, conventional).
narrative_ontology:cs_axiom('d9db118e-44fd-4b2c-8e96-6dea86da5f92', secondary, arabic_script_continuity_obstructs_civilizational_reorientation).
narrative_ontology:cs_axiom_status(arabic_script_continuity_obstructs_civilizational_reorientation, holdable).
narrative_ontology:cs_axiom_grounding('d9db118e-44fd-4b2c-8e96-6dea86da5f92', arabic_script_continuity_obstructs_civilizational_reorientation, instrumental).
narrative_ontology:cs_axiom('d9db118e-44fd-4b2c-8e96-6dea86da5f92', secondary, latin_letters_are_the_original_turkic_script).
narrative_ontology:cs_axiom_status(latin_letters_are_the_original_turkic_script, overridden).
narrative_ontology:cs_axiom_grounding('d9db118e-44fd-4b2c-8e96-6dea86da5f92', latin_letters_are_the_original_turkic_script, empirically_contingent).
narrative_ontology:cs_reference_frame('d9db118e-44fd-4b2c-8e96-6dea86da5f92', secular_national_orthography).
narrative_ontology:cs_drift_state('d9db118e-44fd-4b2c-8e96-6dea86da5f92', contemporary_pluralism, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('d9db118e-44fd-4b2c-8e96-6dea86da5f92', '').
narrative_ontology:cs_kernel_id(orthographic_kernel__rupture_reading, orthographic_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(orthographic_kernel__rupture_reading, republican_state_apparatus).
narrative_ontology:constraint_beneficiary(orthographic_kernel__rupture_reading, latin_script_printing_industry).
narrative_ontology:constraint_beneficiary(orthographic_kernel__rupture_reading, post_reform_educated_cohort).
narrative_ontology:constraint_beneficiary(orthographic_kernel__rupture_reading, rural_anatolian_villagers).
narrative_ontology:constraint_victim(orthographic_kernel__rupture_reading, pre_reform_literate_population).
narrative_ontology:constraint_victim(orthographic_kernel__rupture_reading, ottoman_ulema_and_sufi_lodges).
narrative_ontology:constraint_victim(orthographic_kernel__rupture_reading, non_turkic_arabic_script_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(orthographic_kernel__rupture_reading, rural_anatolian_villagers).
narrative_ontology:constraint_vindicates(orthographic_kernel__rupture_reading, secular_national_identity).
narrative_ontology:constraint_vindicates(orthographic_kernel__rupture_reading, phonemic_orthography_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Drives the alphabet law through the Assembly in November 1928, stages the public blackboard lessons, and fuses the new script with the founding story of the Republic. The reform is its instrument of authority; it reads both scripts and can change course in a way no one below it can.
narrative_ontology:constraint_stakeholder(orthographic_kernel__rupture_reading, kemalist_political_leadership, agenda_setter,
    powerful, biographical, mobile, national).

% Administers the script regime through the education ministry, the press directorate, the courts, and the archives. It keeps the Ottoman records in the old script while requiring the new one in public life, so it operates on both sides of the change. The new order's legitimacy and the monopoly over legitimate writing flow to it.
narrative_ontology:constraint_stakeholder(orthographic_kernel__rupture_reading, republican_state_apparatus, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(orthographic_kernel__rupture_reading, republican_state_apparatus, beneficiary).

% Chartered by the state in 1932 to purify and standardize Turkish. It produces dictionaries, word lists, and spelling rules and runs the campaigns against Arabic and Persian vocabulary. It depends on state funding and approval, so it administers the language regime rather than choosing it.
narrative_ontology:constraint_stakeholder(orthographic_kernel__rupture_reading, turkish_language_association, agenda_setter,
    organized, generational, constrained, national).

% The Ottoman literate class: scribes, poets, journalists, medrese students, imams, and women who could read the old script. Their competence becomes publicly worthless within a year, and the books they own are closed to their children's schools. Some learn the new alphabet and enter the new bureaucracy, but the textual world that formed them is no longer public.
narrative_ontology:constraint_stakeholder(orthographic_kernel__rupture_reading, pre_reform_literate_population, payer,
    moderate, biographical, trapped, national).

% The religious establishment: medrese teachers, imams, and lodge networks already stripped of their institutions (caliphate 1924, medreses 1924, lodges 1925). The script change cuts the public transmission of the Quran and the religious sciences in the script they know; the state's religious directorate employs them on terms that exclude their old teaching. Arabic recitation survives privately and returns publicly with the ezan in 1950.
narrative_ontology:constraint_stakeholder(orthographic_kernel__rupture_reading, ottoman_ulema_and_sufi_lodges, payer,
    organized, generational, constrained, national).

% Kurdish-, Arabic-, and Persian-speaking citizens whose languages were written in Arabic script and whose public use was later banned or restricted. They had no seat in the 1928 decision; the new alphabet fits their languages no better than the old one did, while the old script becomes a marker of backwardness and their own written traditions are pushed out of public life.
narrative_ontology:constraint_stakeholder(orthographic_kernel__rupture_reading, non_turkic_arabic_script_communities, payer,
    powerless, generational, trapped, national).

% Presses, type foundries, and publishers who convert within months. The literacy campaign and textbook demand create a captive market, and the old Arabic type capital is wiped out. They can move between the two script markets and invest where the state contracts are.
narrative_ontology:constraint_stakeholder(orthographic_kernel__rupture_reading, latin_script_printing_industry, beneficiary,
    moderate, biographical, mobile, national).

% The generation schooled in Latin after 1928: teachers, civil servants, doctors, engineers, and journalists. Their literacy is the new standard, and state jobs, publishing opportunities, and cultural authority open to them. Ottoman texts become a foreign country; they need specialists to read their own grandparents' letters.
narrative_ontology:constraint_stakeholder(orthographic_kernel__rupture_reading, post_reform_educated_cohort, beneficiary,
    moderate, biographical, mobile, national).

% Most were illiterate in the old script. The village schools and the new alphabet offer a shorter path to reading, and the state presents the reform as literacy for the ordinary citizen. The same households also lose the religious instruction and recitation they knew, as the ezan is Turkified (1932-1950) and Arabic teaching is restricted.
narrative_ontology:constraint_stakeholder(orthographic_kernel__rupture_reading, rural_anatolian_villagers, beneficiary,
    moderate, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(orthographic_kernel__rupture_reading, rural_anatolian_villagers, payer).

% Read Ottoman and Latin sources and compare Turkey with Persian, Greek, Japanese, and Soviet script reforms. They hold no stake in the outcome and can measure both the literacy jump and the continuity loss; their assessments disagree because the readings of the kernel disagree.
narrative_ontology:constraint_stakeholder(orthographic_kernel__rupture_reading, language_policy_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(orthographic_kernel__rupture_reading, republican_state_apparatus).
narrative_ontology:fixing_cost_class(orthographic_kernel__rupture_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a single phonemic written standard for Turkish: one alphabet, one spelling convention, one school curriculum, so administration, publishing, and schooling encode the language the same way. The Latin letters with vowel signs fit Turkish vowel harmony better than the Arabic consonantal inventory, lowering the cost of teaching literacy.
% TRANSFER_FUNCTION: Moves textual authority and the right to define legitimate writing from the Ottoman-Islamic literate establishment to the Republican state and its schooled cadres; transfers printing capacity, teaching posts, and textbook contracts to the Latin-script press; transfers the reading public's competence from the old script to the new, and with it the ability to inherit the Ottoman corpus.
% ABSENT_VOICES: The ulema and Ottoman literati had no real seat in the 1928 Assembly decision; Kurdish, Arabic, and Persian speakers had none at all, and their languages were later banned from public use. Women literate in the Ottoman script were excluded from the public sphere the reform created. Those voices would have argued for a dual-script transition, continued religious instruction in Arabic, and protection of non-Turkish written cultures.
% DISAPPEARANCE_RATIONALE: If the Latin-script mandate and its enforcement vanished overnight, the school system, the press, the legal record, and the dictionary would all need to be re-tooled; the post-1928 cohorts would become illiterate in public life exactly as the pre-1928 cohort did; Ottoman texts would become readable again and the religious and literary field would reorganize around Arabic script. The state apparatus that draws legitimacy from the rupture would lose its founding act.
% FOUNDING_PROBLEM: Ottoman Turkish in Arabic script was hard to learn (consonantal, with a Persian-Arabic orthography poorly fitted to Turkish phonology), literacy was low, and the new Republic needed a cultural break from the Ottoman-Islamic order to legitimate a secular national identity.
% FOUNDING_PROBLEM_CORROBORATION: The Republican state and its historians attest the literacy problem and credit the reform with the literacy jump; the ulema and the pre-reform literati attest the rupture as a loss rather than a solution, and Ottomanist and sociolinguistic scholars outside the beneficiary set document both the literacy gain and the deliberate severance. The state's own language-purification campaigns after 1932 corroborate the rupture reading from its own record.
narrative_ontology:disappearance_verdict(orthographic_kernel__rupture_reading, world_rearranges).
narrative_ontology:founding_problem_status(orthographic_kernel__rupture_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(orthographic_kernel__rupture_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(orthographic_kernel__rupture_reading, 'none', 1).
narrative_ontology:epsilon_provenance(orthographic_kernel__rupture_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(orthographic_kernel__rupture_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(orthographic_kernel__rupture_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(orthographic_kernel__rupture_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. I claim tangled rope because the structure has both a real coordination function (a phonemic alphabet matching Turkish vowel harmony, one school standard) and asymmetric extraction (the pre-reform literate population's competence was made publicly worthless and the Ottoman corpus became inaccessible to its own heirs) held in place by active enforcement (the 1928 law, press controls, closed medreses and lodges). Extractiveness is 0.82 because the rupture reading assesses the extraction from cultural continuity as the constraint's core operation; the severance was not incidental to the literacy gain. Suppression is 0.74: the regime relied on legal bans, penalties, and institutional closures, but also on broad voluntary uptake, and the 1950 return of the Arabic ezan shows its limit. Theater is 0.35: the teaching campaign was real, while the 1930s purity campaigns and the Sun Language Theory were largely performative. Accessibility collapse is 0.70 (the public sphere closed to the old script, though private religious use persisted) and resistance is 0.42 (Assembly opposition, the ulema, Kurdish revolts, and the later Islamist revival). A modernization reading of the same referent would author extractiveness around 0.35 and treat most of these costs as transition expenses; that divergence between readings is the measurement, not an error. The interval 0-50 maps 1928-1978, and every metric is authored on the shared grid 0, 8, 16, 24, 32, 40, 50.
 *
 * PERSPECTIVAL GAP:
 *   From the state's seat the reform is coordination: a standard script, a literate citizenry, and a secular public sphere that it administers and from which it draws legitimacy. From the Ottoman literate seat the same structure is confiscation: the textual commons they were formed in became a private, suspect relic, and their children had to learn a new script to read their own letters. The ulema's seat sees public transmission of the Quran and the religious sciences cut; the non-Turkic communities see a double displacement, an Arabic script that did not fit their languages replaced by one that does not fit them either, while their languages were banned. The new cohort sees opportunity. The engine should compute these as different seat types from the same structural data; the divergence is the point.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations are the Republican state apparatus, the Latin-script printing industry, the post-reform educated cohort, and the rural villagers who gained a shorter path to literacy. The victim declarations are the pre-reform literate population, the ulema and lodge networks, and the non-Turkic Arabic-script communities. From these declarations the derivation puts the state apparatus nearest the beneficiary end (its arbitrage exit: it operates in both scripts while mandating one), the printing industry and educated cohort moderately beneficiary (mobile exits in a market the state created), the villagers near symmetric (literacy access gained, religious instruction lost), the ulema high on the target side (organized but institutionally constrained), and the pre-reform literati and non-Turkic communities nearest the full-target end (trapped, with no public use for their competence). No overrides are declared: the derivation from declarations plus exits already captures the structure, though the shared moderate atom mixes trapped victims and mobile beneficiaries, which this commentary records rather than masks.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was literacy under a phonemic standard; that function largely succeeded by mid-century, while the identity-rupture function persists and the purity campaigns of the 1930s show mandate hypertrophy: vocabulary purges and the Sun Language Theory did far less coordination work than the alphabet did. Classifying the constraint as tangled rope rather than snare keeps the real coordination function in view; classifying it as rope would hide the enforced transfer from the pre-reform literate population. The genealogy interview is authored as contested with a world-rearranges verdict: the founding problem (low literacy plus the need for a post-Ottoman identity) is disputed between the state and its critics, and if the constraint vanished the school, press, and legal order would have to be rebuilt around another script, so no capture flag is implied.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This story is one reading of the orthographic kernel: does the 1928 reform mean continuity severed (rupture), continuity preserved (continuity), or modernization within Turkish identity (modernization)? Which reading does the evidence support?',
    'Compare the readings'' predictions against the 1928 Assembly debates, the Alphabet Commission records, Ataturk''s own statements, and the subsequent language-reform trajectory; each reading authors a different extractiveness over the same referent.',
    'If the modernization reading were adopted, extractiveness would fall to roughly 0.35 and the victim set would shrink to the Ottoman bureaucracy; if continuity, the victim set would shift to the religious establishment and the identity claim would invert.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Kernel under-determination: which reading of the 1928 orthographic change is structurally load-bearing.').

omega_variable(
    motive_attribution,
    'Was the rupture the intended aim or a byproduct of a literacy and administrative reform?',
    'Archival evidence from the 1928 deliberations, the Alphabet Commission''s minutes, and private correspondence; the sequence and rhetoric of the language-purification campaigns after 1932.',
    'If rupture was a byproduct, the extraction from cultural continuity is incidental and the constraint is closer to a coordination arrangement with high transition costs; if intended, the rupture reading''s high extractiveness is structural.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(motive_attribution, empirical, 'Whether severance was the aim or the side effect of the script change.').

omega_variable(
    victim_set_boundary,
    'Does the victim set include the entire pre-reform literate population, or only the ulema and textual elite who could not convert?',
    'Prosopography of Ottoman literati after 1928: how many converted to Latin-script careers, how many were excluded, with what losses; include women literate in Ottoman who were excluded from public roles.',
    'If most literati converted and prospered, the victim set narrows and directionality for the literate class moves toward symmetric; if the exclusion was structural, it stays at the full-target end.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_boundary, empirical, 'How wide the victim set of the orthographic rupture actually is.').

omega_variable(
    literacy_counterfactual,
    'Would a reformed Arabic script (vowel notation, separated letters) have achieved comparable literacy?',
    'Comparative evidence: Persian and Urdu literacy under Arabic script; the 1914-17 Ottoman army experiments with separated letters; literacy differentials between Turkey and its neighbors over the following decades.',
    'If comparable literacy was achievable without the rupture, the coordination function of the specific Latin choice is weaker and more of the measured extraction is attributable to the rupture as such.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(literacy_counterfactual, empirical, 'Whether the literacy gain required the specific Latin rupture.').

omega_variable(
    rupture_durability,
    'Has the rupture held? The 1950 return of the Arabic ezan, the religious schools, and Ottoman-script revival suggest partial reversal.',
    'Trace Arabic-script domains over time (religious education, Quran printing, calligraphy, political movements) and the state''s responses; survey data on script attitudes.',
    'If the rupture is partial, the new national identity is one layer over a continuing Ottoman-Islamic textual practice and the continuity reading gains; if complete, the rupture reading''s identity claim holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rupture_durability, empirical, 'Whether the 1928 rupture remains stable or is being partially reversed.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(orthographic_kernel__rupture_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(orth_tr_t0, orthographic_kernel__rupture_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(orth_tr_t8, orthographic_kernel__rupture_reading, theater_ratio, 8, 0.34).
narrative_ontology:measurement(orth_tr_t16, orthographic_kernel__rupture_reading, theater_ratio, 16, 0.44).
narrative_ontology:measurement(orth_tr_t24, orthographic_kernel__rupture_reading, theater_ratio, 24, 0.42).
narrative_ontology:measurement(orth_tr_t32, orthographic_kernel__rupture_reading, theater_ratio, 32, 0.37).
narrative_ontology:measurement(orth_tr_t40, orthographic_kernel__rupture_reading, theater_ratio, 40, 0.34).
narrative_ontology:measurement(orth_tr_t50, orthographic_kernel__rupture_reading, theater_ratio, 50, 0.35).

% Extraction over time
narrative_ontology:measurement(orth_be_t0, orthographic_kernel__rupture_reading, base_extractiveness, 0, 0.86).
narrative_ontology:measurement(orth_be_t8, orthographic_kernel__rupture_reading, base_extractiveness, 8, 0.9).
narrative_ontology:measurement(orth_be_t16, orthographic_kernel__rupture_reading, base_extractiveness, 16, 0.88).
narrative_ontology:measurement(orth_be_t24, orthographic_kernel__rupture_reading, base_extractiveness, 24, 0.86).
narrative_ontology:measurement(orth_be_t32, orthographic_kernel__rupture_reading, base_extractiveness, 32, 0.84).
narrative_ontology:measurement(orth_be_t40, orthographic_kernel__rupture_reading, base_extractiveness, 40, 0.83).
narrative_ontology:measurement(orth_be_t50, orthographic_kernel__rupture_reading, base_extractiveness, 50, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(orth_su_t0, orthographic_kernel__rupture_reading, suppression_requirement, 0, 0.82).
narrative_ontology:measurement(orth_su_t8, orthographic_kernel__rupture_reading, suppression_requirement, 8, 0.86).
narrative_ontology:measurement(orth_su_t16, orthographic_kernel__rupture_reading, suppression_requirement, 16, 0.84).
narrative_ontology:measurement(orth_su_t24, orthographic_kernel__rupture_reading, suppression_requirement, 24, 0.8).
narrative_ontology:measurement(orth_su_t32, orthographic_kernel__rupture_reading, suppression_requirement, 32, 0.77).
narrative_ontology:measurement(orth_su_t40, orthographic_kernel__rupture_reading, suppression_requirement, 40, 0.75).
narrative_ontology:measurement(orth_su_t50, orthographic_kernel__rupture_reading, suppression_requirement, 50, 0.74).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(orthographic_kernel__rupture_reading, identity_coordination).
narrative_ontology:affects_constraint(orthographic_kernel__rupture_reading, orthographic_kernel__continuity_reading).
narrative_ontology:affects_constraint(orthographic_kernel__rupture_reading, orthographic_kernel__modernization_reading).

% DUAL FORMULATION NOTE:
% The orthographic kernel decomposes into three readings because the same 1928 change yields structurally different constraints under different readings: extractiveness ranges from roughly 0.35 (modernization) to 0.82 (rupture) over the same referent, and the victim sets differ (the Ottoman textual community for rupture, the religious establishment for continuity, the retooling bureaucracy for modernization). The readings are linked as a family; the rupture reading influences the modernization reading's legitimacy by relocating the reform's justification from utility to identity.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
