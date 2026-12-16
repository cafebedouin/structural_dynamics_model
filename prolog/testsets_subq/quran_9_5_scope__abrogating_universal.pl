% ============================================================================
% CONSTRAINT STORY: quran_9_5_scope__abrogating_universal
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_quran_9_5_scope__abrogating_universal, []).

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
 *   constraint_id: quran_9_5_scope__abrogating_universal
 *   human_readable: Quran 9:5 as Abrogating Universal Offensive Obligation (the 'Sword Verse' reading)
 *   domain: religious/hermeneutical/legal
 *
 * SUMMARY:
 *   This story is the abrogating_universal reading of the quran_9_5_scope
 *   kernel. Q 9:5 ('the sword verse') commands fighting against polytheists
 *   once the sacred months have passed, offering repentance with prayer and
 *   alms as the alternative. On this reading the verse is the last legal
 *   enactment of the Medinan corpus and therefore abrogates (nasikh) earlier
 *   commands to pardon, to turn away, and to fight only those who fight: the
 *   classical catalogues list it as superseding dozens of verses (Ibn Kathir
 *   reports al-Dahhak's count of 124), and fighting non-Muslims until
 *   submission becomes standing law rather than an episode. The reading is
 *   reported and often endorsed in the exegetical and usul literature
 *   (al-Jassas, al-Qurtubi, and Ibn Kathir among others), was the operative
 *   frame of the conquest-era legal order, and is reasserted today by
 *   militant movements claiming a divine mandate. It is one of three declared
 *   readings of this kernel and is contested by the other two; nothing in
 *   this file adjudicates that contest.
 *
 * KEY AGENTS:
 *   - - classical_abrogation_jurists: Primary agenda setter (institutional/constrained) â administers the abrogation catalogue and derives the standing obligation
 *   - - military_expansionist_polities: Primary beneficiary (institutional/arbitrage) â collects tribute, land, and legitimacy from the doctrine
 *   - - jihadist_movements: Secondary beneficiary (organized/constrained) â reasserts the doctrine as constitutional basis for a claimed state
 *   - - polytheist_arabian_tribes: Primary target (moderate/trapped) â the verse's addressees, offered conversion or war
 *   - - conquered_non_muslim_populations: Target of the submission path (powerless/constrained) â tribute-bearing subjects without sovereignty
 *   - - captive_and_enslaved_persons: Target of the capture clause (powerless/trapped) â no legal voice, no exit
 *   - - muslim_contextualist_scholars: Excluded dissent (organized/constrained) â deny abrogation from inside the tradition
 *   - - historians_of_quranic_exegesis: Analytical observer (analytical/analytical) â reconstructs occasion, chronology, and doctrine
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quran_9_5_scope__abrogating_universal, 0.8).
domain_priors:suppression_score(quran_9_5_scope__abrogating_universal, 0.82).
domain_priors:theater_ratio(quran_9_5_scope__abrogating_universal, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quran_9_5_scope__abrogating_universal, extractiveness, 0.8).
narrative_ontology:constraint_metric(quran_9_5_scope__abrogating_universal, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(quran_9_5_scope__abrogating_universal, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quran_9_5_scope__abrogating_universal, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(quran_9_5_scope__abrogating_universal, resistance, 0.75).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quran_9_5_scope__abrogating_universal, tangled_rope).
narrative_ontology:human_readable(quran_9_5_scope__abrogating_universal, "Quran 9:5 as Abrogating Universal Offensive Obligation (the 'Sword Verse' reading)").
narrative_ontology:topic_domain(quran_9_5_scope__abrogating_universal, "religious/hermeneutical/legal").

domain_priors:requires_active_enforcement(quran_9_5_scope__abrogating_universal).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quran_9_5_scope__abrogating_universal, 'f12bd87a-81b6-46c6-8c88-b3cf967d7650').
narrative_ontology:cs_kernel_codification('f12bd87a-81b6-46c6-8c88-b3cf967d7650', fixed_text).
narrative_ontology:cs_authority_grounding('f12bd87a-81b6-46c6-8c88-b3cf967d7650', lineage).
narrative_ontology:cs_interpretation_layer_present('f12bd87a-81b6-46c6-8c88-b3cf967d7650').
narrative_ontology:cs_reading_relation('f12bd87a-81b6-46c6-8c88-b3cf967d7650', quran_9_5_scope__contextual_defensive, forecloses).
narrative_ontology:cs_reading_relation('f12bd87a-81b6-46c6-8c88-b3cf967d7650', quran_9_5_scope__progressive_synthesis, influences).
narrative_ontology:cs_axiom('f12bd87a-81b6-46c6-8c88-b3cf967d7650', foundational, sword_verse_supersedes_earlier_peace_commands).
narrative_ontology:cs_axiom_status(sword_verse_supersedes_earlier_peace_commands, holdable).
narrative_ontology:cs_axiom_grounding('f12bd87a-81b6-46c6-8c88-b3cf967d7650', sword_verse_supersedes_earlier_peace_commands, conventional).
narrative_ontology:cs_axiom('f12bd87a-81b6-46c6-8c88-b3cf967d7650', foundational, unbelief_forfeits_autonomous_political_standing).
narrative_ontology:cs_axiom_status(unbelief_forfeits_autonomous_political_standing, holdable).
narrative_ontology:cs_axiom_grounding('f12bd87a-81b6-46c6-8c88-b3cf967d7650', unbelief_forfeits_autonomous_political_standing, theological).
narrative_ontology:cs_axiom('f12bd87a-81b6-46c6-8c88-b3cf967d7650', secondary, captivity_is_a_permitted_war_outcome).
narrative_ontology:cs_axiom_status(captivity_is_a_permitted_war_outcome, overridden).
narrative_ontology:cs_axiom_grounding('f12bd87a-81b6-46c6-8c88-b3cf967d7650', captivity_is_a_permitted_war_outcome, conventional).
narrative_ontology:cs_reference_frame('f12bd87a-81b6-46c6-8c88-b3cf967d7650', final_medinan_legislative_order).
narrative_ontology:cs_drift_state('f12bd87a-81b6-46c6-8c88-b3cf967d7650', contemporary_international_legal_order, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('f12bd87a-81b6-46c6-8c88-b3cf967d7650', '').
narrative_ontology:cs_kernel_id(quran_9_5_scope__abrogating_universal, quran_9_5_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quran_9_5_scope__abrogating_universal, military_expansionist_polities).
narrative_ontology:constraint_beneficiary(quran_9_5_scope__abrogating_universal, jihadist_movements).
narrative_ontology:constraint_victim(quran_9_5_scope__abrogating_universal, polytheist_arabian_tribes).
narrative_ontology:constraint_victim(quran_9_5_scope__abrogating_universal, conquered_non_muslim_populations).
narrative_ontology:constraint_victim(quran_9_5_scope__abrogating_universal, captive_and_enslaved_persons).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Compile and transmit the naskh/mansukh catalogues, argue that the sword verse is the last legal enactment of the Medinan corpus and therefore overrides earlier commands to pardon and to fight only those who fight, and derive the polity's war, treaty, and taxation rules from it. Their standing rests on the coherence of the transmitted text: a verse that will not fit the doctrine must be assigned to a superseded stratum. They do not fight, but they define the categories that commanders and tax officials apply.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__abrogating_universal, classical_abrogation_jurists, agenda_setter,
    institutional, generational, constrained, continental).

% Caliphal and successor states that invoke the standing obligation to raise armies, treat from a position of claimed supremacy, and collect tribute, conquered land, and captive labor. The doctrine gives their wars a legal form and their revenues a religious warrant; they can escalate, accept tribute, or grant a truce as their advantage dictates, which is the room they have to maneuver.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__abrogating_universal, military_expansionist_polities, beneficiary,
    institutional, generational, arbitrage, continental).

% Contemporary armed groups that quote the sword verse as a constitutional basis for a claimed state, levy taxes and spoils, and treat the refusal of non-Muslim polities to submit as a standing casus belli. They recruit where other routes to status, pay, and protection are thin, and their commanders gain revenue and religious prestige from administering the doctrine.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__abrogating_universal, jihadist_movements, beneficiary,
    organized, generational, constrained, global).

% The mushrikun addressed by the verse, including tribes that held treaties with the Medinan polity. The exits offered are short: acceptance of the new religion with its prayer and alms, or war, siege, ambush, and capture. Treaty standing is precisely what the abrogation claim dissolves, so their prior agreements provide no protection they can invoke.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__abrogating_universal, polytheist_arabian_tribes, payer,
    moderate, biographical, trapped, regional).

% Jewish, Christian, Zoroastrian, and other communities that became subjects under the dhimma: worship is tolerated within limits, the poll tax and land tax fall on them, legal testimony and office are restricted, and sovereignty is closed to them. Submission, conversion, or flight are their alternatives, and under the maximal reading their political autonomy has no standing at all.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__abrogating_universal, conquered_non_muslim_populations, payer,
    powerless, generational, constrained, continental).

% The people taken as prisoners, concubines, and laborers under the verse's explicit command to capture. They have no standing in the legal conversation and no exit except manumission, ransom, or conversion; their labor and the inherited status of their children are among the goods the arrangement moves to households and to the treasury.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__abrogating_universal, captive_and_enslaved_persons, payer,
    powerless, biographical, trapped, regional).

% Scholars and preachers who read the verse as addressed to specific treaty-breaking tribes, or as a time-bound political directive, and who deny that it abrogates the peace verses. They argue that the abrogation catalogue is a juristic construction, that the verse's neighbors protect treaty partners and asylum-seekers, and that the corpus's broader ethics govern application. In the classical legal conversation they are seated only as dissent, and under militant governance they face excommunication and worse.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__abrogating_universal, muslim_contextualist_scholars, excluded,
    organized, biographical, constrained, global).

% Academic historians and text scholars who reconstruct the verse's occasion, the corpus's chronology, and the development of the naskh doctrine. They take no side in the theological dispute, but they can date the abrogation claim, identify who benefited from it, and show how its scope was narrowed or widened in practice.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__abrogating_universal, historians_of_quranic_exegesis, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(quran_9_5_scope__abrogating_universal, military_expansionist_polities).
narrative_ontology:fixing_cost_class(quran_9_5_scope__abrogating_universal, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single uniform determination of war and peace between the polity and outsiders, replacing a patchwork of bilateral treaties with a rule jurists and commanders can apply without negotiation: a standing obligation, a specified set of exits (conversion, tribute-bearing submission), and a legal status for subject communities within which residence and taxation are administered.
% TRANSFER_FUNCTION: Moves sovereignty, land, tribute (poll tax and land tax), and captive labor from non-Muslim populations and polities to the treasury and the conquering elite, and moves authority over the meaning of the text from the community at large to the juristic class that administers the abrogation catalogue.
% ABSENT_VOICES: The polytheist tribes addressed by the verse are objects of the rule rather than participants in its interpretation; the captive and enslaved have no legal voice at all; and scholars who deny the abrogation are absent from the classical conversation except as recorded dissent. They would argue that 9:4 protects treaty partners and 9:6 grants asylum, that the occasion was specific, and that the naskh catalogue is a juristic construction.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, the classical war/peace ordering, the dhimma status system and its taxes, the doctrine of a standing obligation, and the constitutional claims of militant groups would all reorganize: treaty relations and coexistence frameworks would recover ground the abrogation claim foreclosed, and the juristic authority resting on the catalogue's coherence would have to be rebuilt on another basis.
% FOUNDING_PROBLEM: The consolidation of the Medinan polity in the last years of the Prophet's life, as tribes bound by treaty were brought into a single order, and the need for a durable legal determination of the polity's relations with outsiders thereafter.
% FOUNDING_PROBLEM_CORROBORATION: Proponents within the tradition (the exegetes and usul authors who transmit the naskh catalogue) attest that the obligation is standing. Outside the benefiting parties, historians of early Islam corroborate the seventh-century Arabian occasion but not the eternal-obligation reading; the sibling contextual and progressive readings of the same kernel, and the modern international legal order, reject it. No party outside the tradition's own juristic structure attests that the verse's function is a perpetual obligation.
narrative_ontology:disappearance_verdict(quran_9_5_scope__abrogating_universal, world_rearranges).
narrative_ontology:founding_problem_status(quran_9_5_scope__abrogating_universal, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quran_9_5_scope__abrogating_universal, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quran_9_5_scope__abrogating_universal, 'none', 1).
narrative_ontology:epsilon_provenance(quran_9_5_scope__abrogating_universal, 0.8, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quran_9_5_scope__abrogating_universal_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(quran_9_5_scope__abrogating_universal, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(quran_9_5_scope__abrogating_universal_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The claimed type is tangled_rope because the doctrine does a real coordinating job â one war/peace determination, treaty ordering, and a workable legal status for subject communities administered for centuries â while transferring sovereignty, land, tribute, and captive labor to identifiable seats. The metrics describe how that operation falls out in practice: extractiveness 0.80 because the obligation is open-ended against non-Muslims until submission and the verse's own terms include siege and capture; suppression 0.82 because the reading forecloses treaty parity, coexistence frameworks, and internal dissent, and because the abrogation device resolves contradictory texts in favor of the war command; theater 0.45 because much naskh activity is formal cataloguing and citation whose practical yield is juristic authority rather than military effect, and because modern invocations often dress state-building in legal form. Accessibility collapse is 0.70 (conversion, tribute, and migration are real exits, but each is costly and subordinate), resistance 0.75 (targets resist, and internal interpreters contest). The measurement series runs on one shared grid of six time points in approximate Hijri years, tracing formation, conquest consolidation, imperial administration, frontier warfare, colonial suspension, and contemporary reassertion.
 *
 * PERSPECTIVAL GAP:
 *   From the juristic seat the verse is a legal fact with a fixed meaning, and the catalogue is fidelity rather than construction. From the conquest administration's seat it is legitimacy for revenue and war. From the tribe's seat it is an ultimatum delivered precisely where treaty obligations were supposed to protect. From the dhimmi community's seat it is a permanent minority status with real communal life inside it and no political horizon. From the captive's seat it is the loss of personhood. The engine computes each seat's classification from power, exit options, and the declared beneficiary/victim structure; the divergence is structural, not a matter of opinion.
 *
 * DIRECTIONALITY LOGIC:
 *   military_expansionist_polities and jihadist_movements are declared beneficiaries: they collect tribute, land, command, and legitimacy, so their structural direction is near the beneficiary end. polytheist_arabian_tribes, conquered_non_muslim_populations, and captive_and_enslaved_persons are declared victims: they pay, and their exit options (trapped for the first and third, constrained for the second) place them near the full-target end rather than in the symmetric middle. The jurists are agenda setters rather than declared beneficiaries: they gain authority from administering the text but are themselves bound by the tradition they transmit and by the political order that funds them. The contextualist scholars are excluded rather than coordinated, and the historians sit at the analytical seat with no stake in the outcome either way.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was the consolidation of the Medinan polity and the settlement of treaty relations with Arabian tribes; that specific problem is historically exhausted. The arrangement nevertheless persists as a standing obligation, and the R5 fields mark the mismatch: the founding problem is contested (proponents claim the problem is ongoing unbelief and non-Muslim sovereignty; historians locate it in the seventh-century Arabian settlement) while the disappearance verdict is world_rearranges. A concentrated beneficiary exists (the expansionist polity, the militant movement), which distinguishes this from an inert vestige no one profits from: it is a captured doctrine whose administrative class and military entrepreneurs continue to draw on it. Reading it as pure coordination would misdescribe the tribute, the captives, and the closed sovereignty; reading it as pure extraction would miss the legal ordering that subject communities actually inhabited for centuries and the genuine problem of a polity needing a rule for war and peace.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'This story instantiates only the abrogating_universal reading; what would the sibling readings change structurally?',
    'Compare the three compiled readings of quran_9_5_scope: contextual_defensive and progressive_synthesis both narrow the victim set and the temporal scope of the obligation.',
    'If a sibling reading is correct, the victim set shrinks from all non-Muslims to treaty-breakers (contextual) or to a historical occasion (progressive) and extractiveness falls accordingly; the disagreement is located at whether naskh operates across suras and at what the verse''s object is.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'One reading of a contested kernel; sibling readings would restructure the victim set.').

omega_variable(
    abrogation_count_and_chronology,
    'How many verses does 9:5 actually abrogate, and is the chronological premise (that it is later than the peace verses) secure?',
    'Source-critical reconstruction of Medinan chronology and comparison of the classical naskh catalogues, which range from a handful to 124 verses.',
    'If the abrogation set is narrow, the standing obligation loses its textual basis and the extractiveness attributable to this reading drops toward the contextual reading''s.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(abrogation_count_and_chronology, empirical, 'Scope and evidential basis of the naskh claim.').

omega_variable(
    conversion_or_dhimma_boundary,
    'Does the standing obligation require conversion, or does tribute-bearing submission suffice?',
    'Comparison of 9:5 with 9:29 and with conquest-era practice, where People of the Book were generally granted tribute status rather than forced conversion.',
    'If submission is political, the coerced are subjects rather than converts and the extraction is fiscal and civic; if conversion is required, the extraction reaches conscience and community directly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(conversion_or_dhimma_boundary, conceptual, 'Whether submission is religious or political.').

omega_variable(
    who_captures_the_gains,
    'Do the material gains of the doctrine accrue to the juristic class, to the treasury and conquering elite, or are they diffuse?',
    'Fiscal history of the conquests (poll tax, land tax, the fifth, spoils) and modern analysis of armed-group financing.',
    'If gains concentrate in a seat, the arrangement is captured extraction riding on a coordination function; if diffuse, the more inertial reading holds and the classification shifts.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(who_captures_the_gains, empirical, 'Beneficiary structure of the doctrine.').

omega_variable(
    modern_reassertion_identity,
    'Is contemporary militant deployment the same constraint as the classical imperial doctrine, or a structurally different one?',
    'Compare the seats: classical doctrine was administered by a stable juristic class within a recognized polity; the modern version is administered by non-state movements with a different revenue base and a different relation to the populations it governs.',
    'If they are different constraints, the modern period''s metrics should not be integrated with the imperial period''s, and the family should be split into two stories linked by influence.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(modern_reassertion_identity, conceptual, 'Whether the imperial and militant deployments share one epsilon.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quran_9_5_scope__abrogating_universal, 0, 1400).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qura_tr_t0, quran_9_5_scope__abrogating_universal, theater_ratio, 0, 0.2).
narrative_ontology:measurement(qura_tr_t200, quran_9_5_scope__abrogating_universal, theater_ratio, 200, 0.3).
narrative_ontology:measurement(qura_tr_t500, quran_9_5_scope__abrogating_universal, theater_ratio, 500, 0.4).
narrative_ontology:measurement(qura_tr_t800, quran_9_5_scope__abrogating_universal, theater_ratio, 800, 0.5).
narrative_ontology:measurement(qura_tr_t1100, quran_9_5_scope__abrogating_universal, theater_ratio, 1100, 0.38).
narrative_ontology:measurement(qura_tr_t1400, quran_9_5_scope__abrogating_universal, theater_ratio, 1400, 0.45).

% Extraction over time
narrative_ontology:measurement(qura_be_t0, quran_9_5_scope__abrogating_universal, base_extractiveness, 0, 0.6).
narrative_ontology:measurement(qura_be_t200, quran_9_5_scope__abrogating_universal, base_extractiveness, 200, 0.72).
narrative_ontology:measurement(qura_be_t500, quran_9_5_scope__abrogating_universal, base_extractiveness, 500, 0.8).
narrative_ontology:measurement(qura_be_t800, quran_9_5_scope__abrogating_universal, base_extractiveness, 800, 0.82).
narrative_ontology:measurement(qura_be_t1100, quran_9_5_scope__abrogating_universal, base_extractiveness, 1100, 0.66).
narrative_ontology:measurement(qura_be_t1400, quran_9_5_scope__abrogating_universal, base_extractiveness, 1400, 0.8).

% Suppression requirement over time
narrative_ontology:measurement(qura_su_t0, quran_9_5_scope__abrogating_universal, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(qura_su_t200, quran_9_5_scope__abrogating_universal, suppression_requirement, 200, 0.68).
narrative_ontology:measurement(qura_su_t500, quran_9_5_scope__abrogating_universal, suppression_requirement, 500, 0.8).
narrative_ontology:measurement(qura_su_t800, quran_9_5_scope__abrogating_universal, suppression_requirement, 800, 0.85).
narrative_ontology:measurement(qura_su_t1100, quran_9_5_scope__abrogating_universal, suppression_requirement, 1100, 0.62).
narrative_ontology:measurement(qura_su_t1400, quran_9_5_scope__abrogating_universal, suppression_requirement, 1400, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quran_9_5_scope__abrogating_universal, enforcement_mechanism).
narrative_ontology:affects_constraint(quran_9_5_scope__abrogating_universal, quran_9_5_scope__contextual_defensive).
narrative_ontology:affects_constraint(quran_9_5_scope__abrogating_universal, quran_9_5_scope__progressive_synthesis).

% DUAL FORMULATION NOTE:
% quran_9_5_scope is a kernel with three declared readings. This story is abrogating_universal. The readings differ in the verse's object (all non-Muslims vs. treaty-breaking tribes vs. historical occasion), in whether naskh operates, and in the text's normativity today, so each carries a different epsilon and a different victim set; they are linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
