% ============================================================================
% CONSTRAINT STORY: script_as_identity__ottoman_continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_script_as_identity__ottoman_continuity_reading, []).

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
    narrative_ontology:measurement_basis/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: script_as_identity__ottoman_continuity_reading
 *   human_readable: Latin-Script Monopoly over Turkish Public Literacy and the Ottoman-Islamic Textual Inheritance
 *   domain: Comparative Linguistics / Political Authority / State-Building
 *
 * SUMMARY:
 *   This constraint is one reading of the kernel script_as_identity: the
 *   ottoman_continuity_reading, which holds that the Arabic script is
 *   constitutive of Turkish-Islamic identity and historical continuity rather
 *   than an interchangeable encoding. The standing arrangement under contest
 *   is the Turkish state's Latin-script monopoly: the 1928 alphabet law, its
 *   enforcement through the school system and the legal record, and the
 *   supervised carve-out through which the Diyanet administers the
 *   Arabic-script sacred corpus. Assessed by this reading's lights, the
 *   arrangement delivers a genuine coordination good (a mass literate public
 *   in one standardized encoding) while extracting from the population for
 *   whom Arabic script is the medium of scripture, family records, and
 *   institutional memory. The reading's endorsed alternative, restoration of
 *   Arabic script, is not the referent of epsilon: the arrangement as it
 *   stands is. Claim and metrics are independently authored: the constraint
 *   is claimed as a tangled rope (real coordination plus asymmetric
 *   extraction under active enforcement), and the metrics describe what this
 *   reading measures, not what the claim needs.
 *
 * KEY AGENTS:
 *   - republican_secular_establishment: agenda setter (institutional/arbitrage) - administers the Latin monopoly and the school system built on it
 *   - diyanet_religious_authority: agenda setter and beneficiary (institutional/constrained) - licensed gatekeeper to the Arabic-script sacred corpus
 *   - ottomanist_academic_class: beneficiary (moderate/mobile) - credentialed intermediaries between archive and public
 *   - madrasa_trained_scholars: target (powerless/trapped) - uncredentialed inheritors of the traditional script competence
 *   - quran_course_families: target (powerless/identity_locked) - reach their own scripture through state licensing
 *   - kurdish_arabic_script_communities: target and excluded (powerless/trapped) - bear the double restriction of the Latin monopoly and non-Turkish language bans
 *   - ottoman_chancery_archive: non-agent record holder (analytical) - the object the arrangement is about
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(script_as_identity__ottoman_continuity_reading, 0.62).
domain_priors:suppression_score(script_as_identity__ottoman_continuity_reading, 0.72).
domain_priors:theater_ratio(script_as_identity__ottoman_continuity_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(script_as_identity__ottoman_continuity_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(script_as_identity__ottoman_continuity_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(script_as_identity__ottoman_continuity_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(script_as_identity__ottoman_continuity_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(script_as_identity__ottoman_continuity_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(script_as_identity__ottoman_continuity_reading, tangled_rope).
narrative_ontology:human_readable(script_as_identity__ottoman_continuity_reading, "Latin-Script Monopoly over Turkish Public Literacy and the Ottoman-Islamic Textual Inheritance").
narrative_ontology:topic_domain(script_as_identity__ottoman_continuity_reading, "Comparative Linguistics / Political Authority / State-Building").

domain_priors:requires_active_enforcement(script_as_identity__ottoman_continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(script_as_identity__ottoman_continuity_reading, '3d4fe343-61ed-48eb-a844-7be6be068fa8').
narrative_ontology:cs_kernel_codification('3d4fe343-61ed-48eb-a844-7be6be068fa8', fixed_text).
narrative_ontology:cs_authority_grounding('3d4fe343-61ed-48eb-a844-7be6be068fa8', lineage).
narrative_ontology:cs_interpretation_layer_present('3d4fe343-61ed-48eb-a844-7be6be068fa8').
narrative_ontology:cs_reading_relation('3d4fe343-61ed-48eb-a844-7be6be068fa8', script_as_identity__kemalist_rupture_reading, coexists_with).
narrative_ontology:cs_reading_relation('3d4fe343-61ed-48eb-a844-7be6be068fa8', script_as_identity__phonetic_instrumentalism_reading, forecloses).
narrative_ontology:cs_axiom('3d4fe343-61ed-48eb-a844-7be6be068fa8', foundational, arabic_script_bears_sacred_transmission).
narrative_ontology:cs_axiom_status(arabic_script_bears_sacred_transmission, holdable).
narrative_ontology:cs_axiom_grounding('3d4fe343-61ed-48eb-a844-7be6be068fa8', arabic_script_bears_sacred_transmission, theological).
narrative_ontology:cs_axiom('3d4fe343-61ed-48eb-a844-7be6be068fa8', secondary, continuity_of_transmission_requires_the_received_medium).
narrative_ontology:cs_axiom_status(continuity_of_transmission_requires_the_received_medium, holdable).
narrative_ontology:cs_axiom_grounding('3d4fe343-61ed-48eb-a844-7be6be068fa8', continuity_of_transmission_requires_the_received_medium, empirically_contingent).
narrative_ontology:cs_reference_frame('3d4fe343-61ed-48eb-a844-7be6be068fa8', ottoman_learned_transmission).
narrative_ontology:cs_drift_state('3d4fe343-61ed-48eb-a844-7be6be068fa8', post_1928_settlement, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('3d4fe343-61ed-48eb-a844-7be6be068fa8', '').
narrative_ontology:cs_kernel_id(script_as_identity__ottoman_continuity_reading, script_as_identity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(script_as_identity__ottoman_continuity_reading, republican_secular_establishment).
narrative_ontology:constraint_beneficiary(script_as_identity__ottoman_continuity_reading, diyanet_religious_authority).
narrative_ontology:constraint_beneficiary(script_as_identity__ottoman_continuity_reading, ottomanist_academic_class).
narrative_ontology:constraint_victim(script_as_identity__ottoman_continuity_reading, madrasa_trained_scholars).
narrative_ontology:constraint_victim(script_as_identity__ottoman_continuity_reading, quran_course_families).
narrative_ontology:constraint_victim(script_as_identity__ottoman_continuity_reading, kurdish_arabic_script_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the alphabet law and the school system built on it: it sets the curriculum, certifies teachers, and decides which past texts enter public education and in what form. It collects the state's interpretive monopoly over the Ottoman record, since every public reading of the old corpus passes through institutions it funds. Revision is administratively cheap for it, which is why its own position under the constraint is arbitrage rather than burden.
narrative_ontology:constraint_stakeholder(script_as_identity__ottoman_continuity_reading, republican_secular_establishment, agenda_setter,
    institutional, generational, arbitrage, national).

% Operates the state religious establishment, which prints the Quran in Arabic script while administering a Latin-script educational system around it. Its statutory authority over religious instruction makes it the licensed gatekeeper to the Arabic text; it collects authority from that gate and also sets the terms of access. Its legal existence is charter-bound, so exit from the arrangement is constrained: it cannot renounce the state's script regime without renouncing itself.
narrative_ontology:constraint_stakeholder(script_as_identity__ottoman_continuity_reading, diyanet_religious_authority, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(script_as_identity__ottoman_continuity_reading, diyanet_religious_authority, beneficiary).

% Reads Ottoman in Arabic script professionally and publishes it in Latin transliteration for the rest of the society. It holds a scarce credential that makes it the necessary intermediary between the archive and the public, and its careers are built on the gap it bridges. It is mobile: it can work in any script regime, and its skills would be employable under institutions that no longer needed the monopoly.
narrative_ontology:constraint_stakeholder(script_as_identity__ottoman_continuity_reading, ottomanist_academic_class, beneficiary,
    moderate, biographical, mobile, national).

% Carry the traditional Arabic-script competence of the Ottoman learned class, but the madrasas were closed in 1924 and their credentials are not recognized by the university system. They can teach only through licensed courses, and their inherited authority has no institutional seat. Exit is effectively unavailable: their competence, their standing, and their family roles are all bound up with the script they read.
narrative_ontology:constraint_stakeholder(script_as_identity__ottoman_continuity_reading, madrasa_trained_scholars, payer,
    powerless, biographical, trapped, national).

% Send their children to state-licensed Quran courses to learn the script of their own scripture. The text they hold sacred is available to them through a supervised channel that determines who may teach, where, and for how long, and they bear the cost of that mediation. Their sense of self is fused with the script and the practice, so exit would mean abandoning the transmission they exist to perform.
narrative_ontology:constraint_stakeholder(script_as_identity__ottoman_continuity_reading, quran_course_families, payer,
    powerless, biographical, identity_locked, local).

% Have used Arabic script for religious instruction and manuscript culture in the southeast, and experienced republican language policy as a double restriction: the Latin monopoly plus the long bans on non-Turkish publication and religious instruction. They stand outside the Turkish Ottoman-continuity debate, which is conducted in Turkish among Sunni conservative and secular actors, and they bear costs that neither side of that debate registers.
narrative_ontology:constraint_stakeholder(script_as_identity__ottoman_continuity_reading, kurdish_arabic_script_communities, payer,
    powerless, biographical, trapped, regional).
narrative_ontology:stakeholder_secondary_role(script_as_identity__ottoman_continuity_reading, kurdish_arabic_script_communities, excluded).

% Holds several centuries of court registers, title deeds, endowment records, and literary manuscripts in Arabic script. It is not an agent: it neither collects nor pays. But it is the object the whole arrangement is about: access to it passes entirely through the credentialed intermediaries above, and each generation's ability to read it directly depends on the script regime.
narrative_ontology:constraint_stakeholder(script_as_identity__ottoman_continuity_reading, ottoman_chancery_archive, observer,
    analytical, generational, analytical, national).
narrative_ontology:stakeholder_non_agent(script_as_identity__ottoman_continuity_reading, ottoman_chancery_archive).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(script_as_identity__ottoman_continuity_reading, republican_secular_establishment).
narrative_ontology:fixing_cost_class(script_as_identity__ottoman_continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one standardized literate medium for a modern state: a single alphabet whose letter-to-sound mapping fits Turkish phonology, so that mass schooling, printing, administration, and legal codification can operate on one shared encoding across a whole population.
% TRANSFER_FUNCTION: Moves interpretive authority over the inherited Ottoman-Islamic textual corpus from madrasa-trained scholars and religious families to the state education system, the Diyanet, and the university Ottomanist class. It also moves literacy itself from a script-community skill to a state-certified one, and the sacred text from the household and the mosque to a licensed channel.
% ABSENT_VOICES: The madrasa scholars who lost both institution and script are present only through licensed courses; the calligraphers and manuscript copyists hold the script as heritage rather than authority; Kurdish and Arabic-script manuscript communities are represented in the continuity debate by no one who reads what they wrote. They would argue that a script regime which requires a permit to teach a child to read the Quran is not a neutral literacy policy.
% DISAPPEARANCE_RATIONALE: If the Latin-script monopoly vanished overnight, the school system, legal publication, and the entire printed record would need re-encoding, the Diyanet's licensing rationale would dissolve, and the madrasa-trained scholars would instantly become the only competent readers of the archive. The literate class, the publishing economy, and the authority structure of religious instruction would all reorganize around a different set of readers.
% FOUNDING_PROBLEM: In 1928 the Republic inherited an empire whose administrative, legal, and religious corpus was written in Ottoman Arabic script, a small literate fraction, and a print economy bound to a script that represents Turkish vowels poorly. The reform was built to create one mass-literate public and to re-encode the state record in a Western-facing alphabet.
% FOUNDING_PROBLEM_CORROBORATION: The mass-illiteracy problem is corroborated from outside the benefiting parties by Ottoman and Republican schooling statistics and by demographic historians. Whether the script change was necessary for literacy is contested by linguists working outside Turkish state institutions, and the continued use of Arabic script for the sacred corpus is attested by the Diyanet's own Quran editions: the founding problem was contained for the religious sphere, not solved.
narrative_ontology:disappearance_verdict(script_as_identity__ottoman_continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(script_as_identity__ottoman_continuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(script_as_identity__ottoman_continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(script_as_identity__ottoman_continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(script_as_identity__ottoman_continuity_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(script_as_identity__ottoman_continuity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(script_as_identity__ottoman_continuity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(script_as_identity__ottoman_continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high (0.62 at the interval end) because the transfer is not marginal cost recovery but a wholesale re-encoding of a society's inherited text: the literate class of 1928 became illiterate in a year, and access to five centuries of records now runs through credentialed intermediaries. Suppression is higher (0.72) because persistence depends on enforcement: the alphabet law, the closure of the madrasas, the long restriction of Arabic-script religious instruction, and today the licensing of Quran courses. Theater is moderate (0.34): the literacy function is real, but a growing share of maintenance effort is the ceremonial defense of Turkish letters and the supervised staging of Arabic-script piety. Accessibility collapse (0.55) is middling because alternatives never fully vanished: mosque instruction, manuscripts, family transmission, digital archives, and the Diyanet's own Arabic editions keep a parallel channel alive. Resistance (0.45) reflects a century of continued refusal, from manuscript networks prosecuted in the single-party era through the 1950 return of Quran teaching to the imam-hatip movement. The temporal series traces rupture (1928), consolidation (1940), partial restoration under multi-party politics (1950), re-hardening after the 1980 coup, liberalization around 2000, and renewed state management of religious instruction afterward. All three metrics are authored on one shared grid so no point is backfilled from the story-level scalar.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge sharply. From the republican establishment's seat the arrangement is coordination it built and maintains, and the Arabic-script demand looks like a claim for clerical privilege. From the Quran-course family's seat the same arrangement is a supervised gate between them and their own scripture. From the Diyanet's seat it is both at once: it collects authority from the gate and is constrained by the state that licenses it. The engine computes these divergences from power, exit options, and beneficiary or victim position; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the republican secular establishment collects the interpretive monopoly over the Ottoman record, so d sits near the beneficiary end; the Diyanet collects the gatekeeping monopoly but is charter-bound, so its d sits nearer the middle; the Ottomanist academic class collects career rents from the archive gap, with d low but not zero because its skills are also a product of the constraint. Targets: the madrasa-trained scholars, whose competence is uncredentialed and whose identity is fused with the script, sit near the full-target end; the Quran-course families are identity-locked and sit high; the Kurdish and Arabic-script communities are trapped and also sit high. The archive is a non-agent and is excluded from directionality by the agent-hood gate.
 *
 * MANDATROPHY ANALYSIS:
 *   The 1928 law's mandate was mass literacy in a simplified encoding. That coordination function is still live, which is why a pure snare reading would be wrong: the arrangement does solve a real problem for millions of people who never read Ottoman. But the identity-engineering function has outlived its own justification: once mass schooling exists, the marginal necessity of the script monopoly for literacy is exactly the open question recorded in the omegas. Classifying the constraint as a tangled rope keeps both facts in view and prevents the literacy record from laundering the extraction, while also preventing the continuity reading from dismissing the coordination good. A piton verdict would be premature: the arrangement is still actively enforced and still generates concentrated beneficiaries. Fixing cost is prohibitive for full restoration, which would require re-encoding the legal corpus, retraining the literate population, and reprinting a century of print; it is cheap for partial fixes such as removing the licensing of Quran courses or making Ottoman script a standard school subject, which is why the cost class is authored for the whole constraint rather than for its parts.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus,
    'This constraint is one reading (ottoman_continuity_reading) of the kernel script_as_identity. Where exactly does the disagreement with the sibling readings sit?',
    'Compare the three readings'' structural data over the same referent: whether script is a neutral encoding (phonetic_instrumentalism_reading), a marker of national identity (kemalist_rupture_reading), or a constitutive element of religious-historical identity (this reading). The disagreement is located on the nature of script, not on the literacy outcome.',
    'If script is a neutral medium, the extraction measured here is transitional cost and the religious carve-out is mere inefficiency; if script is identity-constitutive, the carve-out is a supervised access channel to the sacred and the extraction is identity-level rather than economic.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'Where the three readings of the script_as_identity kernel locate their disagreement.').

omega_variable(
    literacy_attribution,
    'How much of the post-1928 literacy rise is attributable to the script change itself rather than to expanded schooling, urbanization, and print?',
    'Decompose the literacy trajectory into a script-simplicity component and a schooling-expansion component, using Ottoman-era schooling data and comparison cases that expanded schooling without changing script.',
    'If most of the gain came from schooling, the coordination function is separable from the Latin monopoly and the measured extraction is closer to pure rent; if the script change was decisive, the coordination component is larger and the tangled-rope claim is stronger than the snare reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(literacy_attribution, empirical, 'Whether the literacy gain is attributable to the script change or to schooling expansion.').

omega_variable(
    carveout_continuity_or_containment,
    'Is the religious sphere''s retention of Arabic script (Quran teaching, Diyanet editions) a preserved continuity or a supervised containment?',
    'Examine whether the retained script stays under state licensing and curriculum control, and whether uncertified Arabic instruction is permitted; compare access outcomes for licensed versus independent religious instruction.',
    'If containment, the effective suppression is higher than the structural measure suggests and the maintained religious authority is a state-mediated substitution; if continuity, the extraction is lower for the religious sphere than for the lay population.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(carveout_continuity_or_containment, conceptual, 'Whether the religious carve-out preserves the script or contains it.').

omega_variable(
    ottoman_memory_access,
    'Can descendants of Ottoman subjects reach their family and institutional records without passing through the credentialed intermediary class?',
    'Measure the share of Ottoman archival holdings available in Latin transliteration versus Arabic-script originals, and the share of the population able to read the originals.',
    'If access is effectively mediated, the archive functions as a rent-extracting asset for the academic class; if widely accessible, the extraction is lower than authored.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ottoman_memory_access, empirical, 'How mediated access to the Ottoman archive actually is.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(script_as_identity__ottoman_continuity_reading, 1928, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(scri_tr_t1928, script_as_identity__ottoman_continuity_reading, theater_ratio, 1928, 0.12).
narrative_ontology:measurement_basis(scri_tr_t1928, observed).
narrative_ontology:measurement(scri_tr_t1940, script_as_identity__ottoman_continuity_reading, theater_ratio, 1940, 0.18).
narrative_ontology:measurement_basis(scri_tr_t1940, observed).
narrative_ontology:measurement(scri_tr_t1950, script_as_identity__ottoman_continuity_reading, theater_ratio, 1950, 0.22).
narrative_ontology:measurement_basis(scri_tr_t1950, observed).
narrative_ontology:measurement(scri_tr_t1980, script_as_identity__ottoman_continuity_reading, theater_ratio, 1980, 0.28).
narrative_ontology:measurement_basis(scri_tr_t1980, observed).
narrative_ontology:measurement(scri_tr_t2000, script_as_identity__ottoman_continuity_reading, theater_ratio, 2000, 0.36).
narrative_ontology:measurement_basis(scri_tr_t2000, observed).
narrative_ontology:measurement(scri_tr_t2026, script_as_identity__ottoman_continuity_reading, theater_ratio, 2026, 0.34).
narrative_ontology:measurement_basis(scri_tr_t2026, projected).

% Extraction over time
narrative_ontology:measurement(scri_be_t1928, script_as_identity__ottoman_continuity_reading, base_extractiveness, 1928, 0.78).
narrative_ontology:measurement_basis(scri_be_t1928, observed).
narrative_ontology:measurement(scri_be_t1940, script_as_identity__ottoman_continuity_reading, base_extractiveness, 1940, 0.72).
narrative_ontology:measurement_basis(scri_be_t1940, observed).
narrative_ontology:measurement(scri_be_t1950, script_as_identity__ottoman_continuity_reading, base_extractiveness, 1950, 0.6).
narrative_ontology:measurement_basis(scri_be_t1950, observed).
narrative_ontology:measurement(scri_be_t1980, script_as_identity__ottoman_continuity_reading, base_extractiveness, 1980, 0.65).
narrative_ontology:measurement_basis(scri_be_t1980, observed).
narrative_ontology:measurement(scri_be_t2000, script_as_identity__ottoman_continuity_reading, base_extractiveness, 2000, 0.59).
narrative_ontology:measurement_basis(scri_be_t2000, observed).
narrative_ontology:measurement(scri_be_t2026, script_as_identity__ottoman_continuity_reading, base_extractiveness, 2026, 0.62).
narrative_ontology:measurement_basis(scri_be_t2026, projected).

% Suppression requirement over time
narrative_ontology:measurement(scri_su_t1928, script_as_identity__ottoman_continuity_reading, suppression_requirement, 1928, 0.88).
narrative_ontology:measurement_basis(scri_su_t1928, observed).
narrative_ontology:measurement(scri_su_t1940, script_as_identity__ottoman_continuity_reading, suppression_requirement, 1940, 0.84).
narrative_ontology:measurement_basis(scri_su_t1940, observed).
narrative_ontology:measurement(scri_su_t1950, script_as_identity__ottoman_continuity_reading, suppression_requirement, 1950, 0.55).
narrative_ontology:measurement_basis(scri_su_t1950, observed).
narrative_ontology:measurement(scri_su_t1980, script_as_identity__ottoman_continuity_reading, suppression_requirement, 1980, 0.76).
narrative_ontology:measurement_basis(scri_su_t1980, observed).
narrative_ontology:measurement(scri_su_t2000, script_as_identity__ottoman_continuity_reading, suppression_requirement, 2000, 0.62).
narrative_ontology:measurement_basis(scri_su_t2000, observed).
narrative_ontology:measurement(scri_su_t2026, script_as_identity__ottoman_continuity_reading, suppression_requirement, 2026, 0.72).
narrative_ontology:measurement_basis(scri_su_t2026, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(script_as_identity__ottoman_continuity_reading, information_standard).
narrative_ontology:affects_constraint(script_as_identity__ottoman_continuity_reading, kemalist_rupture_reading).
narrative_ontology:affects_constraint(script_as_identity__ottoman_continuity_reading, phonetic_instrumentalism_reading).

% DUAL FORMULATION NOTE:
% Constraint family: script_as_identity decomposes into three readings of one kernel. The ottoman_continuity_reading (this file) holds that script is identity-constitutive and measures the severance; the kemalist_rupture_reading holds that Latin script enabled modernization by severance and measures the inaccessibility of the Ottoman script; the phonetic_instrumentalism_reading holds that script is neutral technology and measures the cost of a mismatched encoding. They share a referent, the Turkish script regime, but locate epsilon differently, so they are separate constraints rather than one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
