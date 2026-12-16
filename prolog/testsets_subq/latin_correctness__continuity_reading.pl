% ============================================================================
% CONSTRAINT STORY: latin_correctness__continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-20
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_latin_correctness__continuity_reading, []).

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
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
 *   constraint_id: latin_correctness__continuity_reading
 *   human_readable: Medieval Latin as the Legitimate Continuation of Classical Latin
 *   domain: historical_linguistics/intellectual_history
 *
 * SUMMARY:
 *   Medieval Latin is the continuation of classical Latin through late
 *   antiquity and the Middle Ages: vowel quantity gives way to stress-based
 *   distinctions, inflection simplifies, syntax shifts, and the lexicon
 *   expands through Greek, Germanic, and Arabic borrowing and scholastic
 *   coinage. Correctness is transmitted by monastic and cathedral schools
 *   that teach grammar from Donatus and Priscian and that copy and correct
 *   the textual heritage; the standard is what the community of users and
 *   teachers hands on. The parties are the clerks, notaries, jurists, and
 *   monks who staff the Church, chanceries, and universities, together with
 *   the vernacular communities whose languages descend from the same speech
 *   tradition. The constraint is a coordination standard: it solves a real
 *   communication problem across regions and generations, its coercive
 *   overhead is low, and no group is designated as its victim. The metrics
 *   describe a modestly extractive arrangement that becomes slowly more
 *   institutionalized across the interval as grammar teaching and clerical
 *   credentialing tighten; the claim is rope because the standard coordinates
 *   a community of net beneficiaries and vernacular alternatives remain
 *   available.
 *
 * KEY AGENTS:
 *   - latinate_clerical_community: Primary beneficiary (organized/constrained) â inherits and uses the standard; gains office and mobility
 *   - monastic_and_cathedral_schools: Agenda setter (organized/constrained) â teaches, copies, and transmits the standard
 *   - ecclesiastical_hierarchy: Agenda setter and beneficiary (institutional/constrained) â administers canon law and liturgy, licenses teachers, holds the authority the standard underwrites
 *   - romance_vernacular_communities: Beneficiary and excluded (organized/mobile) â legitimate descendants whose written forms have no standing in the Latin curriculum
 *   - classicizing_humanist_grammarians: Excluded (moderate/arbitrage) â read the ancient corpus and would judge medieval usage corrupt
 *   - modern_historical_linguists: Analytical observer (analytical/analytical) â reconstruct continuity from outside the circles that gain from the standard
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(latin_correctness__continuity_reading, 0.2).
domain_priors:suppression_score(latin_correctness__continuity_reading, 0.18).
domain_priors:theater_ratio(latin_correctness__continuity_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(latin_correctness__continuity_reading, extractiveness, 0.2).
narrative_ontology:constraint_metric(latin_correctness__continuity_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(latin_correctness__continuity_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(latin_correctness__continuity_reading, accessibility_collapse, 0.25).
narrative_ontology:constraint_metric(latin_correctness__continuity_reading, resistance, 0.12).

% --- Constraint claim ---
narrative_ontology:constraint_claim(latin_correctness__continuity_reading, rope).
narrative_ontology:human_readable(latin_correctness__continuity_reading, "Medieval Latin as the Legitimate Continuation of Classical Latin").
narrative_ontology:topic_domain(latin_correctness__continuity_reading, "historical_linguistics/intellectual_history").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(latin_correctness__continuity_reading, '16fdbcfc-0978-416c-9147-41c340d4de6d').
narrative_ontology:cs_kernel_codification('16fdbcfc-0978-416c-9147-41c340d4de6d', fixed_text).
narrative_ontology:cs_authority_grounding('16fdbcfc-0978-416c-9147-41c340d4de6d', practice).
narrative_ontology:cs_interpretation_layer_present('16fdbcfc-0978-416c-9147-41c340d4de6d').
narrative_ontology:cs_reading_relation('16fdbcfc-0978-416c-9147-41c340d4de6d', latin_correctness__rupture_reading, coexists_with).
narrative_ontology:cs_reading_relation('16fdbcfc-0978-416c-9147-41c340d4de6d', latin_correctness__hybrid_reading, influences).
narrative_ontology:cs_axiom('16fdbcfc-0978-416c-9147-41c340d4de6d', foundational, linguistic_change_is_organic_development).
narrative_ontology:cs_axiom_status(linguistic_change_is_organic_development, holdable).
narrative_ontology:cs_axiom_grounding('16fdbcfc-0978-416c-9147-41c340d4de6d', linguistic_change_is_organic_development, empirically_contingent).
narrative_ontology:cs_axiom('16fdbcfc-0978-416c-9147-41c340d4de6d', foundational, usage_community_defines_latinitas).
narrative_ontology:cs_axiom_status(usage_community_defines_latinitas, holdable).
narrative_ontology:cs_axiom_grounding('16fdbcfc-0978-416c-9147-41c340d4de6d', usage_community_defines_latinitas, conventional).
narrative_ontology:cs_reference_frame('16fdbcfc-0978-416c-9147-41c340d4de6d', usage_governed_latinitas).
narrative_ontology:cs_drift_state('16fdbcfc-0978-416c-9147-41c340d4de6d', humanist_reform_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('16fdbcfc-0978-416c-9147-41c340d4de6d', '').
narrative_ontology:cs_kernel_id(latin_correctness__continuity_reading, latin_correctness).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(latin_correctness__continuity_reading, latinate_clerical_community).
narrative_ontology:constraint_beneficiary(latin_correctness__continuity_reading, ecclesiastical_hierarchy).
narrative_ontology:constraint_beneficiary(latin_correctness__continuity_reading, romance_vernacular_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Clerks, notaries, jurists, and monks who use Latin daily for liturgy, law, administration, and learning. They inherit the language with its living pronunciation and expanding vocabulary, gain access to office and to a pan-European written medium, and depend on the schools' transmission for advancement. Leaving the medium means leaving clerical and administrative life; vernacular varieties exist but do not carry these offices.
narrative_ontology:constraint_stakeholder(latin_correctness__continuity_reading, latinate_clerical_community, beneficiary,
    organized, biographical, constrained, continental).

% Teach grammar from Donatus and Priscian, copy and correct manuscripts, and decide what counts as acceptable Latin in the curriculum. Their authority is transmitted practice rather than recovery of a fixed ancient corpus, and their standing depends on the standard they reproduce. They bear the cost of maintaining the teaching apparatus and can adjust the curriculum only slowly.
narrative_ontology:constraint_stakeholder(latin_correctness__continuity_reading, monastic_and_cathedral_schools, agenda_setter,
    organized, generational, constrained, continental).

% Administers canon law and liturgy in Latin, convenes councils, licenses teachers, and staffs offices that require Latin literacy. It holds the institutional authority the standard underwrites and collects the service of the clerks trained in it. Its exit from the standard is constrained by its own canon and by the absence of a comparable administrative medium.
narrative_ontology:constraint_stakeholder(latin_correctness__continuity_reading, ecclesiastical_hierarchy, agenda_setter,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(latin_correctness__continuity_reading, ecclesiastical_hierarchy, beneficiary).

% Speak the descended varieties of Latin that become the Romance languages. They are legitimate inheritors of the same speech tradition, but their written forms have no standing in the Latin curriculum, so they are kept out of the learned register while their vocabulary and structures continue to draw on it. Their exit is mobile: they can and do write in their own varieties.
narrative_ontology:constraint_stakeholder(latin_correctness__continuity_reading, romance_vernacular_communities, beneficiary,
    organized, generational, mobile, regional).
narrative_ontology:stakeholder_secondary_role(latin_correctness__continuity_reading, romance_vernacular_communities, excluded).

% Read the ancient corpus and judge medieval usage against it. They hold that correctness must be recovered from classical texts rather than transmitted by the schools, and they would object that the schools' Latin is corrupt. They are not part of the schools' transmission, but they have arbitrage through the classical corpus: they can adopt the ancient standard without leaving Latin.
narrative_ontology:constraint_stakeholder(latin_correctness__continuity_reading, classicizing_humanist_grammarians, excluded,
    moderate, biographical, arbitrage, regional).

% Reconstruct the development of Latin into Romance through the comparative method and the study of medieval documents. They neither collect from nor pay the standard; they work from outside the circles that gain from it and can compare its competing accounts.
narrative_ontology:constraint_stakeholder(latin_correctness__continuity_reading, modern_historical_linguists, observer,
    analytical, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared written and spoken medium across regions and generations so that liturgy, law, administration, and scholarship can be transmitted and understood across Europe; grammar teaching coordinates the standard so texts remain mutually intelligible.
% TRANSFER_FUNCTION: Transmits linguistic competence, texts, and cultural capital from schools to clerical users, and carries Latin vocabulary and structures into the vernaculars; access to ecclesiastical and administrative office flows to those who master the inherited medium.
% ABSENT_VOICES: Classicizing humanist grammarians would object that medieval Latin is corruption and that correctness must be recovered from the ancient corpus; they sit outside the schools' transmission. The unlettered and vernacular-only communities also have no standing in the Latin curriculum, though their varieties continue the same speech tradition.
% DISAPPEARANCE_RATIONALE: If the Latin standard vanished overnight, the Church, courts, chanceries, and universities would have to reorganize around vernacular media; manuscript transmission and the curriculum would change; the Romance varieties would continue, but the pan-European medium and the offices tied to it would be reconstituted.
% FOUNDING_PROBLEM: With the western empire's administrative collapse, the Church and successor kingdoms needed a common written language and a corps of literate clerks able to transmit law, liturgy, and learning across regions.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the circles that gain by the continuing flow of charters, conciliar acts, and vernacular glosses, and by modern historical linguists who reconstruct the continuity from comparative Romance evidence; the clerical community itself also attests it, but it is a party that gains.
narrative_ontology:disappearance_verdict(latin_correctness__continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(latin_correctness__continuity_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(latin_correctness__continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(latin_correctness__continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(latin_correctness__continuity_reading, 0.2, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(latin_correctness__continuity_reading_tests).
:- end_tests(latin_correctness__continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The constraint is claimed as rope because its operation is a shared-medium coordination: the standard is reproduced by teaching and use, participants are net beneficiaries, and vernacular alternatives are not suppressed. Extractiveness is low (0.20 at the interval's end) because the standard's costs are the ordinary costs of acquiring a prestige medium rather than a transfer to a capturing seat; suppression is lower still (0.18) because exit into the vernaculars is available. Theater rises modestly from 0.15 to 0.32 as correctness displays become a credentialing marker in the schools and chanceries, but the teaching function remains real. Accessibility collapse (0.25) and resistance (0.12) are low for the same reason: the standard does not close off alternatives and meets little active opposition inside the interval. All three measured series share one time grid (500, 700, 900, 1100, 1300, 1500) so no metric's end value is projected backward onto an earlier point.
 *
 * PERSPECTIVAL GAP:
 *   From the clerical seat the standard is enabling: it provides a vehicle for office, mobility, and the transmission of texts. From the vernacular seat the same standard is both inheritance and exclusion: the vernaculars descend from the same speech tradition but have no standing in the Latin curriculum. From the excluded humanist seat the standard appears as a closed transmission that has lost touch with the ancient corpus. The engine computes these per-seat differences from power, exit, and the beneficiary/exclusion declarations; the story does not adjudicate them in the metric values.
 *
 * DIRECTIONALITY LOGIC:
 *   The clerical community, the hierarchy, and the romance communities are declared beneficiaries: the standard subsidizes their communication, office access, and inheritance, so their directionality sits near the beneficiary end. The schools administer the standard and collect authority from it; they are agenda setters rather than targets. The humanist grammarians are excluded without being targeted: they are not made to pay the standard, they are kept out of the conversation, and their exit is arbitrage through the classical corpus. The modern linguists are analytical observers with no stake in the standard's operation. No agent is declared a victim, so no seat sits at the full-target end.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem remains live: a trans-regional learned medium is still needed, and the standard still serves it, so there is no mandate/function mismatch of the kind that marks a piton. The risk the metrics do not settle is whether the credentialing function could outlive the communicative one; the omega on usage versus textual canon records that question. If the standard were maintained only for ceremonial display, theater would be high and extraction would rise while the coordination function decayed; the authored series show theater rising but not dominating, so the classification stays with coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_continuity,
    'This constraint is the continuity reading of the latin_correctness kernel; where is the disagreement between readings structurally located?',
    'Comparative analysis of the readings'' structural elements: the legitimacy of medieval usage, the criterion of correctness (living use versus textual canon), and the presence or absence of a victim set.',
    'If the rupture reading is adopted, extraction rises and medieval Latin users become a victim set subject to correction; if the hybrid reading is adopted, extraction is scoped to literary domains and medieval forms remain legitimate only in technical registers.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_continuity, conceptual, 'Committer-frame omega recording that this story instantiates one reading of the latin_correctness kernel.').

omega_variable(
    organic_change_vs_rupture,
    'Are the phonological, morphological, and lexical differences between classical and medieval Latin continuous developments of one speech community or evidence of a broken standard?',
    'Quantitative historical linguistics, comparative Romance reconstruction, and register analysis of medieval Latin documents.',
    'Continuity keeps extraction low and leaves no victim set; rupture would make medieval usage a deviation to be corrected, raising extraction and creating victims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(organic_change_vs_rupture, empirical, 'Whether the linguistic record supports continuity or rupture.').

omega_variable(
    usage_versus_textual_canon,
    'Is Latin correctness adjudicated by the living usage of the schools and chanceries or by fidelity to a fixed classical canon?',
    'Institutional analysis of how correctness was actually enforced in medieval teaching, manuscript correction, and chancery practice.',
    'If usage governs, authority grounding is practice and extraction is low; if the canon governs, authority shifts toward lineage or extraction and the constraint becomes substantially more extractive.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(usage_versus_textual_canon, conceptual, 'The criterion of correctness underlying the kernel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(latin_correctness__continuity_reading, 500, 1500).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lati_tr_t500, latin_correctness__continuity_reading, theater_ratio, 500, 0.15).
narrative_ontology:measurement(lati_tr_t700, latin_correctness__continuity_reading, theater_ratio, 700, 0.18).
narrative_ontology:measurement(lati_tr_t900, latin_correctness__continuity_reading, theater_ratio, 900, 0.22).
narrative_ontology:measurement(lati_tr_t1100, latin_correctness__continuity_reading, theater_ratio, 1100, 0.25).
narrative_ontology:measurement(lati_tr_t1300, latin_correctness__continuity_reading, theater_ratio, 1300, 0.28).
narrative_ontology:measurement(lati_tr_t1500, latin_correctness__continuity_reading, theater_ratio, 1500, 0.32).

% Extraction over time
narrative_ontology:measurement(lati_be_t500, latin_correctness__continuity_reading, base_extractiveness, 500, 0.1).
narrative_ontology:measurement(lati_be_t700, latin_correctness__continuity_reading, base_extractiveness, 700, 0.12).
narrative_ontology:measurement(lati_be_t900, latin_correctness__continuity_reading, base_extractiveness, 900, 0.14).
narrative_ontology:measurement(lati_be_t1100, latin_correctness__continuity_reading, base_extractiveness, 1100, 0.16).
narrative_ontology:measurement(lati_be_t1300, latin_correctness__continuity_reading, base_extractiveness, 1300, 0.18).
narrative_ontology:measurement(lati_be_t1500, latin_correctness__continuity_reading, base_extractiveness, 1500, 0.2).

% Suppression requirement over time
narrative_ontology:measurement(lati_su_t500, latin_correctness__continuity_reading, suppression_requirement, 500, 0.08).
narrative_ontology:measurement(lati_su_t700, latin_correctness__continuity_reading, suppression_requirement, 700, 0.09).
narrative_ontology:measurement(lati_su_t900, latin_correctness__continuity_reading, suppression_requirement, 900, 0.11).
narrative_ontology:measurement(lati_su_t1100, latin_correctness__continuity_reading, suppression_requirement, 1100, 0.13).
narrative_ontology:measurement(lati_su_t1300, latin_correctness__continuity_reading, suppression_requirement, 1300, 0.15).
narrative_ontology:measurement(lati_su_t1500, latin_correctness__continuity_reading, suppression_requirement, 1500, 0.18).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(latin_correctness__continuity_reading, information_standard).
narrative_ontology:affects_constraint(latin_correctness__continuity_reading, latin_correctness__rupture_reading).
narrative_ontology:affects_constraint(latin_correctness__continuity_reading, latin_correctness__hybrid_reading).

% DUAL FORMULATION NOTE:
% The latin_correctness kernel is decomposed into three readings because the single label conflates structurally distinct claims. Continuity (this story) treats medieval Latin as legitimate organic continuation: low extraction, no victim set. Rupture treats classical Latin as the fixed standard and medieval usage as corruption: extraction rises and medieval users become correction subjects. Hybrid scopes classical norms to literary and rhetorical domains and leaves medieval forms legitimate for technical and practical ones: extraction is domain-dependent. The three stories share a kernel but have different extraction values, different beneficiary and victim structures, and different institutional seats.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
