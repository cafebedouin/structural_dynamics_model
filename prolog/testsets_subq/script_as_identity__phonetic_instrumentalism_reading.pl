% ============================================================================
% CONSTRAINT STORY: script_as_identity__phonetic_instrumentalism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_script_as_identity__phonetic_instrumentalism_reading, []).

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
    narrative_ontology:disappearance_verdict/2,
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
 *   constraint_id: script_as_identity__phonetic_instrumentalism_reading
 *   human_readable: Turkish Alphabet Settlement as Phonetic Instrument (Instrumentalist Reading)
 *   domain: linguistic/political
 *
 * SUMMARY:
 *   The Turkish alphabet reform (Law 1353, 1 November 1928) replaced Ottoman
 *   Turkish's Arabic script with a 29-letter Latin-based alphabet. This story
 *   is the phonetic-instrumentalism reading of the script_as_identity kernel:
 *   the reading that script is neutral technology and that Latin simply
 *   represents Turkish's eight vowels and its vowel-harmony system more
 *   transparently than an Arabic consonantal skeleton does. The reading is
 *   one of three declared readings of the kernel (with ottoman_continuity and
 *   kemalist_rupture); per the epsilon-invariance principle it is authored as
 *   a single clean constraint with one epsilon, and the kernel structure is
 *   carried in cs_structure and in the omegas rather than folded into the
 *   metrics. The reading's structural claim is a rope: a shared information
 *   standard chosen for fit. The authored metrics describe what the
 *   settlement also does: it transfers literate authority from Ottoman
 *   religious institutions to the secular state, it was enforced by law and
 *   prosecution, and it reaches minority scripts differently. The
 *   claim/metric gap is deliberate and is the measurement this corpus exists
 *   to take: the engine computes the type from the structural data, and the
 *   divergence between the instrumentalist claim and the computed type is the
 *   reading's depoliticization made visible. Assumptions: the interval
 *   1928-2024 covers the reform through the partial liberalization of
 *   non-Latin scripts (Kurdish q, w, x legalized in practice from 2013); the
 *   stakeholders are structural seats, not a census of individuals.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(script_as_identity__phonetic_instrumentalism_reading, 0.38).
domain_priors:suppression_score(script_as_identity__phonetic_instrumentalism_reading, 0.35).
domain_priors:theater_ratio(script_as_identity__phonetic_instrumentalism_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(script_as_identity__phonetic_instrumentalism_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(script_as_identity__phonetic_instrumentalism_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(script_as_identity__phonetic_instrumentalism_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(script_as_identity__phonetic_instrumentalism_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(script_as_identity__phonetic_instrumentalism_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(script_as_identity__phonetic_instrumentalism_reading, rope).
narrative_ontology:human_readable(script_as_identity__phonetic_instrumentalism_reading, "Turkish Alphabet Settlement as Phonetic Instrument (Instrumentalist Reading)").
narrative_ontology:topic_domain(script_as_identity__phonetic_instrumentalism_reading, "linguistic/political").

domain_priors:requires_active_enforcement(script_as_identity__phonetic_instrumentalism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(script_as_identity__phonetic_instrumentalism_reading, '01fe81c6-5467-4f82-ac1c-c21622b219bf').
narrative_ontology:cs_kernel_codification('01fe81c6-5467-4f82-ac1c-c21622b219bf', formalized).
narrative_ontology:cs_authority_grounding('01fe81c6-5467-4f82-ac1c-c21622b219bf', expertise).
narrative_ontology:cs_interpretation_layer_present('01fe81c6-5467-4f82-ac1c-c21622b219bf').
narrative_ontology:cs_reading_relation('01fe81c6-5467-4f82-ac1c-c21622b219bf', script_as_identity__ottoman_continuity_reading, coexists_with).
narrative_ontology:cs_reading_relation('01fe81c6-5467-4f82-ac1c-c21622b219bf', script_as_identity__kemalist_rupture_reading, influences).
narrative_ontology:cs_axiom('01fe81c6-5467-4f82-ac1c-c21622b219bf', foundational, orthographic_neutrality).
narrative_ontology:cs_axiom_status(orthographic_neutrality, holdable).
narrative_ontology:cs_axiom_grounding('01fe81c6-5467-4f82-ac1c-c21622b219bf', orthographic_neutrality, instrumental).
narrative_ontology:cs_axiom('01fe81c6-5467-4f82-ac1c-c21622b219bf', secondary, phonetic_transparency_is_decisive).
narrative_ontology:cs_axiom_status(phonetic_transparency_is_decisive, holdable).
narrative_ontology:cs_axiom_grounding('01fe81c6-5467-4f82-ac1c-c21622b219bf', phonetic_transparency_is_decisive, empirically_contingent).
narrative_ontology:cs_reference_frame('01fe81c6-5467-4f82-ac1c-c21622b219bf', phonemic_orthography_standard).
narrative_ontology:cs_drift_state('01fe81c6-5467-4f82-ac1c-c21622b219bf', contemporary_multiscript_turkey, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('01fe81c6-5467-4f82-ac1c-c21622b219bf', '').
narrative_ontology:cs_kernel_id(script_as_identity__phonetic_instrumentalism_reading, script_as_identity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(script_as_identity__phonetic_instrumentalism_reading, latin_script_publishing_industry).
narrative_ontology:constraint_beneficiary(script_as_identity__phonetic_instrumentalism_reading, republican_reform_coalition).
narrative_ontology:constraint_beneficiary(script_as_identity__phonetic_instrumentalism_reading, secular_educated_cohort).
narrative_ontology:constraint_victim(script_as_identity__phonetic_instrumentalism_reading, kurdish_arabic_script_speakers).
narrative_ontology:constraint_victim(script_as_identity__phonetic_instrumentalism_reading, ottoman_arabic_literate_ulema).
narrative_ontology:constraint_victim(script_as_identity__phonetic_instrumentalism_reading, religious_conservative_communities).
narrative_ontology:constraint_vindicates(script_as_identity__phonetic_instrumentalism_reading, phonemic_orthography_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The Kemalist leadership, the education ministry, and the alphabet commission that drafted and enacted the 1928 Latin-script law. It sets orthographic policy, trains the teachers, and enforces the alphabet through courts and administration. Its public case is phonetic: eight Turkish vowels and vowel harmony cannot be cleanly written in an Arabic consonantal skeleton. It also gains governing legitimacy and cultural authority from the change, since the new schools, press, and bureaucracy answer to it.
narrative_ontology:constraint_stakeholder(script_as_identity__phonetic_instrumentalism_reading, republican_reform_coalition, agenda_setter,
    institutional, generational, constrained, national).

% The state linguistic academy that codifies spelling, publishes dictionaries and usage guides, and adjudicates orthographic disputes. It administers the standard and also holds institutional standing that depends on the settlement, so it is both rule-setter and holder. Its authority rests on linguistic expertise rather than on lineage or scripture.
narrative_ontology:constraint_stakeholder(script_as_identity__phonetic_instrumentalism_reading, turkish_language_association, agenda_setter,
    institutional, generational, constrained, national).

% The urban, schooled generation that grows up reading Latin letters. It gains cheap literacy, access to European print and science, and state employment; Ottoman-script texts are closed to it except through translation. Leaving the settlement is not something it seeks: its cultural capital is denominated in the new alphabet.
narrative_ontology:constraint_stakeholder(script_as_identity__phonetic_instrumentalism_reading, secular_educated_cohort, beneficiary,
    organized, biographical, mobile, national).

% Printers, type founders, and newspaper publishers who convert to Latin type. The state commissions and subsidizes the transition, and the new alphabet widens the reading public. They collect the commercial side of the standard's spread; a return to the old script would strand their presses and type.
narrative_ontology:constraint_stakeholder(script_as_identity__phonetic_instrumentalism_reading, latin_script_publishing_industry, beneficiary,
    moderate, biographical, mobile, national).

% Medrese teachers, religious scholars, and Ottoman-trained clerks whose literate skill is Arabic script. Overnight their competence becomes a legal liability: teaching the old letters is banned, their books are unreadable to the young, and their students move to state schools. Their office is fused with the script they read, so leaving it would mean ceasing to be what they are.
narrative_ontology:constraint_stakeholder(script_as_identity__phonetic_instrumentalism_reading, ottoman_arabic_literate_ulema, payer,
    moderate, biographical, identity_locked, national).

% Kurdish-speaking communities whose written tradition used Arabic script. The alphabet law reaches them too; later the state's Latin alphabet lacks q, w, and x for their phonology, and using those letters brings prosecution. They pay first for a banned script and then for a mismatched one, with little movement out of either situation.
narrative_ontology:constraint_stakeholder(script_as_identity__phonetic_instrumentalism_reading, kurdish_arabic_script_speakers, payer,
    powerless, generational, trapped, regional).

% Practicing Muslims for whom the Quran and devotional literature are in Arabic script. Recitation from the Arabic text is eventually tolerated, but Turkish religious works must be printed in Latin letters, and religious schools are closed and later restricted. They bear the cost of mediated access to their own canon and carry the old script as a sacred marker.
narrative_ontology:constraint_stakeholder(script_as_identity__phonetic_instrumentalism_reading, religious_conservative_communities, payer,
    moderate, generational, constrained, national).

% Poets, journalists, and religious publicists committed to the Ottoman script. They argue that the old writing carried a literary culture and that vowel marks could meet the phonetic objection; their objections are not admitted to the alphabet commission, and after the law their presses are closed or converted.
narrative_ontology:constraint_stakeholder(script_as_identity__phonetic_instrumentalism_reading, ottoman_script_literati, excluded,
    moderate, biographical, constrained, national).

% Linguists outside the state academy who compare Turkic orthographies and measure grapheme-to-phoneme transparency. They take no revenue from the settlement and hold no enforcement power; their evidence bears on whether the phonetic rationale is a necessity, a strong preference, or a rationalization.
narrative_ontology:constraint_stakeholder(script_as_identity__phonetic_instrumentalism_reading, comparative_linguists, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(script_as_identity__phonetic_instrumentalism_reading, republican_reform_coalition).
narrative_ontology:fixing_cost_class(script_as_identity__phonetic_instrumentalism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A shared, phonemically transparent orthography for Turkish: vowel letters for all eight vowels plus consistent consonant mapping let vowel harmony be read off the page, and one standard serves schools, print, courts, and administration. The Arabic-script alternative, as Ottoman practice used it without full vowel notation, leaves short vowels to context and years of rote instruction.
% TRANSFER_FUNCTION: Moves literate authority and print capital from Ottoman religious-textual institutions to the secular state, its schools, and its publishing sector; moves the cost of relearning onto adults, religious communities, and minority-language speakers.
% ABSENT_VOICES: The medrese ulema, the Ottoman-script literati, and the Kurdish script communities were not in the room when the alphabet commission drafted the law; women, largely outside schooling in either script, had no seat at all. The excluded literati would argue that vowel marks could answer the phonetic objection, and the Kurds would argue that the new alphabet does not fit their phonology.
% DISAPPEARANCE_RATIONALE: If the alphabet mandate vanished overnight, Kurdish, Arabic, and Ottoman-script communities would revert to other scripts, religious schools would teach the old letters, printing would fragment across alphabets, and school curricula, legal records, and type foundries would all need conversion. The spoken language and its phonology would not change; the organizational arrangements built on the standard would reorganize.
narrative_ontology:disappearance_verdict(script_as_identity__phonetic_instrumentalism_reading, world_rearranges).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(script_as_identity__phonetic_instrumentalism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(script_as_identity__phonetic_instrumentalism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(script_as_identity__phonetic_instrumentalism_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(script_as_identity__phonetic_instrumentalism_reading_tests).
:- end_tests(script_as_identity__phonetic_instrumentalism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.38: a real coordination benefit (a phonemically transparent orthography, dramatically lower learning cost, typographic alignment with European print) operates together with a real transfer (Ottoman literate capital invalidated; medrese authority moved to state schools; Kurdish and religious communities restricted in their own scripts). It is not near zero because the neutral-technology account leaves out the identity-encoding work the settlement performs; it is not high because the phonetic fit is genuine and the reading public does broadly gain. Suppression is 0.35 today, but the suppression_requirement series records the enforcement history: 0.68 at the 1928 law, 0.72 in the 1930s prosecutions for old-letter use, falling after 1950 as religious material was tolerated, rising again around the Kurdish-letter prosecutions of the 1980s-1990s, and falling to 0.35 after the 2013 legalization of q, w, x. Theater ratio rises from 0.20 to 0.40 as the phonetic problem is substantially solved and the settlement persists for reasons the instrumentalist frame does not name. Accessibility collapse is 0.60: alternatives were legally closed in 1928 and remain partly closed for official use, though multi-script practice persists privately. Resistance is 0.40: religious, Kurdish, and Ottoman-continuity opposition has been real but fragmented, and the three do not coalition because their identity projects are different. All temporal metrics share one grid (1928, 1938, 1950, 1965, 1980, 1995, 2010, 2024), so no metric is sampled at a point where another is absent.
 *
 * PERSPECTIVAL GAP:
 *   From the reform coalition's seat the settlement is a technical upgrade with a transition cost, and the coercion is transitional dressing on a coordination gain. From the ulema's seat the same law is an expropriation of a textual world: their skill became a legal liability and their students were reassigned to schools teaching an alphabet they could not read. From the Kurdish seat the state's alphabet never fit their phonology while their own script was banned. The engine computes these seats from directionality: beneficiaries near the low-d end, the identity-locked ulema near the high-d end, the trapped Kurdish speakers nearer still to the full-target end. The instrumentalist reading's low-epsilon self-description is what the payer seats would dispute.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the republican reform coalition collects legitimacy and institutional authority (low d); the secular educated cohort collects cultural capital and employment (low d); the Latin publishing industry collects the commercial transition gains and is mobile (low d). Victims: the Ottoman-literate ulema pay with their literate capital and are identity_locked to the script that constitutes their office (high d); Kurdish Arabic-script speakers pay twice, first for a banned script and then for a mismatched one, and are trapped by language and geography (d near 1); religious conservatives pay the cost of mediated access to their canon and are constrained (high d). The Turkish Language Association administers the standard and depends on it, sitting near the middle. The Ottoman-script literati are excluded rather than coordinated, and comparative linguists are an analytical seat. No directionality overrides are authored: the derivation from beneficiary/victim declarations plus exit options already separates the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was a grapheme-phoneme mismatch and low literacy in Ottoman Turkish. For standard Turkish that problem is substantially solved: Latin script represents the vowel inventory and harmony, and literacy rose by an order of magnitude. If the founding problem is solved while the settlement persists and its removal would still rearrange the world, the arrangement is a candidate for the mandatrophy path: persistence would be explained by the identity-encoding and institutional functions rather than by the technical problem. The instrumentalist reading resists this by treating ongoing orthographic debates (the letter g-breve, the e allophones, Kurdish letters) as evidence the problem is live. The status is authored as contested because the technical problem is solved for majority Turkish but not for minority phonologies, and because the parties dispute whether phonetics was ever the operative driver. The R5 mismatch consumer reads only the status x disappearance_verdict pair, so the contested verdict does not trigger a capture flag; the omega records what a dead verdict would imply.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Is this constraint one reading of the script_as_identity kernel rather than a freestanding technical constraint?',
    'Compile the sibling readings (ottoman_continuity, kemalist_rupture) from the same kernel and compare the computed persistence mechanisms; if all three converge on identity maintenance despite their different claims, the kernel frame is corroborated and this reading''s low-epsilon self-description is an artifact.',
    'If corroborated, the identity-encoding function should be weighted into this constraint''s extractiveness and the reading''s neutral-technology claim loses explanatory force.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'One reading of the script_as_identity kernel; what differs between sibling stories is the reading''s frame, not the referent.').

omega_variable(
    vowel_harmony_representability,
    'Can Arabic script represent Turkish vowel harmony adequately when full vowel notation is used, as in other Turkic orthographies?',
    'Comparative evidence from Turkic languages written in Arabic script with explicit vowel letters (Uyghur uses them) plus reading-time studies comparing Ottoman-script and Latin-script Turkish.',
    'If Arabic script is adaptable, the phonetic justification is a strong preference rather than a necessity and the identity function carries more explanatory weight; if not, the reading''s technical claim is vindicated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(vowel_harmony_representability, empirical, 'Whether the phonetic-transparency rationale is a technical necessity or a strong but non-unique preference.').

omega_variable(
    reform_motive_weights,
    'What weight did phonetic reasoning carry in the 1928 decision relative to civilizational and identity politics?',
    'Close reading of the alphabet commission''s records, the assembly debates, and the reformers'' own speeches, which argued both easier literacy and Western civilization.',
    'If identity motives dominate, the reading''s depoliticization is measured as such and the constraint computes as a hybrid rather than a pure coordination standard.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reform_motive_weights, empirical, 'The mix of technical and identity motives behind the alphabet change.').

omega_variable(
    script_pluralism_removability,
    'Is the continuing restriction on non-Latin scripts intrinsic to the alphabet settlement or an accretion removable without changing it?',
    'Observe the post-2013 partial legalization of Kurdish letters and the standing Arabic-script exemption for the Quran: if the standard''s function is unchanged, the restriction is an accretion.',
    'If removable, the measured extraction belongs to enforcement policy rather than the phonetic standard, supporting the reading; if intrinsic, the neutrality claim fails.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(script_pluralism_removability, empirical, 'Whether the identity-enforcing restrictions can be separated from the orthographic standard.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(script_as_identity__phonetic_instrumentalism_reading, 1928, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(scri_tr_t1928, script_as_identity__phonetic_instrumentalism_reading, theater_ratio, 1928, 0.2).
narrative_ontology:measurement(scri_tr_t1938, script_as_identity__phonetic_instrumentalism_reading, theater_ratio, 1938, 0.24).
narrative_ontology:measurement(scri_tr_t1950, script_as_identity__phonetic_instrumentalism_reading, theater_ratio, 1950, 0.28).
narrative_ontology:measurement(scri_tr_t1965, script_as_identity__phonetic_instrumentalism_reading, theater_ratio, 1965, 0.3).
narrative_ontology:measurement(scri_tr_t1980, script_as_identity__phonetic_instrumentalism_reading, theater_ratio, 1980, 0.32).
narrative_ontology:measurement(scri_tr_t1995, script_as_identity__phonetic_instrumentalism_reading, theater_ratio, 1995, 0.36).
narrative_ontology:measurement(scri_tr_t2010, script_as_identity__phonetic_instrumentalism_reading, theater_ratio, 2010, 0.38).
narrative_ontology:measurement(scri_tr_t2024, script_as_identity__phonetic_instrumentalism_reading, theater_ratio, 2024, 0.4).

% Extraction over time
narrative_ontology:measurement(scri_be_t1928, script_as_identity__phonetic_instrumentalism_reading, base_extractiveness, 1928, 0.62).
narrative_ontology:measurement(scri_be_t1938, script_as_identity__phonetic_instrumentalism_reading, base_extractiveness, 1938, 0.58).
narrative_ontology:measurement(scri_be_t1950, script_as_identity__phonetic_instrumentalism_reading, base_extractiveness, 1950, 0.52).
narrative_ontology:measurement(scri_be_t1965, script_as_identity__phonetic_instrumentalism_reading, base_extractiveness, 1965, 0.46).
narrative_ontology:measurement(scri_be_t1980, script_as_identity__phonetic_instrumentalism_reading, base_extractiveness, 1980, 0.42).
narrative_ontology:measurement(scri_be_t1995, script_as_identity__phonetic_instrumentalism_reading, base_extractiveness, 1995, 0.45).
narrative_ontology:measurement(scri_be_t2010, script_as_identity__phonetic_instrumentalism_reading, base_extractiveness, 2010, 0.4).
narrative_ontology:measurement(scri_be_t2024, script_as_identity__phonetic_instrumentalism_reading, base_extractiveness, 2024, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(scri_su_t1928, script_as_identity__phonetic_instrumentalism_reading, suppression_requirement, 1928, 0.68).
narrative_ontology:measurement(scri_su_t1938, script_as_identity__phonetic_instrumentalism_reading, suppression_requirement, 1938, 0.72).
narrative_ontology:measurement(scri_su_t1950, script_as_identity__phonetic_instrumentalism_reading, suppression_requirement, 1950, 0.6).
narrative_ontology:measurement(scri_su_t1965, script_as_identity__phonetic_instrumentalism_reading, suppression_requirement, 1965, 0.45).
narrative_ontology:measurement(scri_su_t1980, script_as_identity__phonetic_instrumentalism_reading, suppression_requirement, 1980, 0.5).
narrative_ontology:measurement(scri_su_t1995, script_as_identity__phonetic_instrumentalism_reading, suppression_requirement, 1995, 0.58).
narrative_ontology:measurement(scri_su_t2010, script_as_identity__phonetic_instrumentalism_reading, suppression_requirement, 2010, 0.42).
narrative_ontology:measurement(scri_su_t2024, script_as_identity__phonetic_instrumentalism_reading, suppression_requirement, 2024, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(script_as_identity__phonetic_instrumentalism_reading, information_standard).
narrative_ontology:affects_constraint(script_as_identity__phonetic_instrumentalism_reading, kemalist_rupture_reading).
narrative_ontology:affects_constraint(script_as_identity__phonetic_instrumentalism_reading, ottoman_continuity_reading).

% DUAL FORMULATION NOTE:
% The script_as_identity kernel decomposes into three readings authored as separate constraints linked here: phonetic_instrumentalism (script as neutral tool), ottoman_continuity (script as constitutive identity), and kemalist_rupture (script as instrument of secular severance). The instrumentalist reading supplies the technical warrant the rupture reading uses publicly and the technical rebuttal the continuity reading must answer, which is why both siblings appear as downstream edges even though the continuity reading coexists with this one in the actual multi-script settlement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
