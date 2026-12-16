% ============================================================================
% CONSTRAINT STORY: hebrew_continuity__liturgical_preservation
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-28
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_continuity__liturgical_preservation, []).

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
 *   constraint_id: hebrew_continuity__liturgical_preservation
 *   human_readable: Hebrew Liturgical-Textual Transmission Apparatus
 *   domain: sociolinguistics/language_revitalization/commitment_systems
 *
 * SUMMARY:
 *   For roughly seventeen centuries Hebrew had no native-speaking community.
 *   It was carried instead by recitation of a fixed liturgy, study of a
 *   canonical corpus, scribal copying, and eventually printing, all embedded
 *   in communal institutions that trained readers, licensed interpreters, and
 *   enforced the canon. This constraint is that transmission apparatus. Its
 *   coordination function is real: it gave a dispersed people a shared text,
 *   calendar, and legal language with no territorial polity to enforce them.
 *   Its costs are also real: household wealth, years of childhood, the
 *   exclusion of women from the interpretive center, and discipline of those
 *   who challenged the monopoly. This file instantiates the
 *   liturgical-preservation reading of the hebrew_continuity kernel, which
 *   holds that Hebrew lives through preserved recitation and textual
 *   transmission rather than through native generation or contact use. The
 *   claim/metric gap is deliberate: the reading's own framing is that the
 *   arrangement is faithful coordination, while the authored metrics describe
 *   an actively enforced structure with an asymmetric beneficiary seat. The
 *   engine measures that divergence; it is not reconciled here.
 *
 * KEY AGENTS:
 *   - rabbinic_scholarly_elite: primary beneficiary and agenda-setter (institutional power, arbitrage exit) â administers the canon and captures the authority and support it yields
 *   - communal_leadership_elders: beneficiary and enforcer (organized power, mobile exit) â administers revenues and bans, carries financial burdens
 *   - lay_householders: target (moderate power, constrained exit) â finances the institutions and bears the educational levy
 *   - women_excluded_from_study_house: target and excluded seat (powerless, constrained exit) â governed by courts they cannot join
 *   - haskalah_secularizers: target (organized power, constrained exit that loosens with emancipation) â subject to bans and boycotts
 *   - modern_state_authorities: external agenda-setter (institutional power, analytical exit) â censors, conscripts, emancipates
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_continuity__liturgical_preservation, 0.48).
domain_priors:suppression_score(hebrew_continuity__liturgical_preservation, 0.42).
domain_priors:theater_ratio(hebrew_continuity__liturgical_preservation, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_continuity__liturgical_preservation, extractiveness, 0.48).
narrative_ontology:constraint_metric(hebrew_continuity__liturgical_preservation, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(hebrew_continuity__liturgical_preservation, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_continuity__liturgical_preservation, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(hebrew_continuity__liturgical_preservation, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_continuity__liturgical_preservation, tangled_rope).
narrative_ontology:human_readable(hebrew_continuity__liturgical_preservation, "Hebrew Liturgical-Textual Transmission Apparatus").
narrative_ontology:topic_domain(hebrew_continuity__liturgical_preservation, "sociolinguistics/language_revitalization/commitment_systems").

domain_priors:requires_active_enforcement(hebrew_continuity__liturgical_preservation).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_continuity__liturgical_preservation, '66d4c141-736e-4bab-a64e-1a47718375ee').
narrative_ontology:cs_kernel_codification('66d4c141-736e-4bab-a64e-1a47718375ee', fixed_text).
narrative_ontology:cs_authority_grounding('66d4c141-736e-4bab-a64e-1a47718375ee', lineage).
narrative_ontology:cs_interpretation_layer_present('66d4c141-736e-4bab-a64e-1a47718375ee').
narrative_ontology:cs_reading_relation('66d4c141-736e-4bab-a64e-1a47718375ee', hebrew_continuity__native_generative, coexists_with).
narrative_ontology:cs_reading_relation('66d4c141-736e-4bab-a64e-1a47718375ee', hebrew_continuity__bridge_pidginized, influences).
narrative_ontology:cs_axiom('66d4c141-736e-4bab-a64e-1a47718375ee', foundational, recitational_transmission_constitutes_language_life).
narrative_ontology:cs_axiom_status(recitational_transmission_constitutes_language_life, holdable).
narrative_ontology:cs_axiom_grounding('66d4c141-736e-4bab-a64e-1a47718375ee', recitational_transmission_constitutes_language_life, empirically_contingent).
narrative_ontology:cs_axiom('66d4c141-736e-4bab-a64e-1a47718375ee', secondary, canonical_text_authorizes_intergenerational_obligation).
narrative_ontology:cs_axiom_status(canonical_text_authorizes_intergenerational_obligation, holdable).
narrative_ontology:cs_axiom_grounding('66d4c141-736e-4bab-a64e-1a47718375ee', canonical_text_authorizes_intergenerational_obligation, theological).
narrative_ontology:cs_reference_frame('66d4c141-736e-4bab-a64e-1a47718375ee', recitational_transmission_continuity).
narrative_ontology:cs_drift_state('66d4c141-736e-4bab-a64e-1a47718375ee', post_vernacular_revival, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('66d4c141-736e-4bab-a64e-1a47718375ee', '').
narrative_ontology:cs_kernel_id(hebrew_continuity__liturgical_preservation, hebrew_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_continuity__liturgical_preservation, rabbinic_scholarly_elite).
narrative_ontology:constraint_beneficiary(hebrew_continuity__liturgical_preservation, communal_leadership_elders).
narrative_ontology:constraint_victim(hebrew_continuity__liturgical_preservation, lay_householders).
narrative_ontology:constraint_victim(hebrew_continuity__liturgical_preservation, women_excluded_from_study_house).
narrative_ontology:constraint_victim(hebrew_continuity__liturgical_preservation, haskalah_secularizers).
narrative_ontology:constraint_vindicates(hebrew_continuity__liturgical_preservation, masoretic_textual_standard).
narrative_ontology:constraint_vindicates(hebrew_continuity__liturgical_preservation, recitational_transmission_sufficiency).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Runs the textual apparatus: decides which recensions and commentaries are authoritative, who may teach, who may be licensed, who may officiate at marriage and divorce, and which books circulate. Lives on communal salaries, fees, honors, and patronage, and holds an authority that depends on being the licensed reader of a language most others cannot fully read. A scholar can move to another community, but only within a world that recognizes the same credentials.
narrative_ontology:constraint_stakeholder(hebrew_continuity__liturgical_preservation, rabbinic_scholarly_elite, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(hebrew_continuity__liturgical_preservation, rabbinic_scholarly_elite, beneficiary).

% Lay notables who administer the synagogue and its revenues, including the sale of ritual honors, seats, and appointments, and who work with the rabbinate to collect communal taxes and enforce bans. They gain standing and influence from the arrangement and also carry its financial burdens. Their position is portable to another town, but not to a society that no longer grants the community corporate authority.
narrative_ontology:constraint_stakeholder(hebrew_continuity__liturgical_preservation, communal_leadership_elders, beneficiary,
    organized, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(hebrew_continuity__liturgical_preservation, communal_leadership_elders, agenda_setter).

% Heads of households who pay dues, buy honors, hire teachers and cantors, and send their sons to heder, where years of childhood go into a language most will use only in prayer and study. They depend on the scholars for marriage, burial, and kosher certification, and leaving the community costs them family and livelihood. They receive real communal and ritual goods while financing the institutions that govern them.
narrative_ontology:constraint_stakeholder(hebrew_continuity__liturgical_preservation, lay_householders, payer,
    moderate, biographical, constrained, local).

% Obligated in prayer and household ritual but barred from the study house, the rabbinate, and the courts; their literacy in the sacred text is mediated, though some women in wealthy families did read Hebrew. They are subject to a divorce law administered entirely by men, bear its costs (the waiting wife, the refused writ) without a vote in its interpretation, and exit only by leaving the community and often the family.
narrative_ontology:constraint_stakeholder(hebrew_continuity__liturgical_preservation, women_excluded_from_study_house, payer,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(hebrew_continuity__liturgical_preservation, women_excluded_from_study_house, excluded).

% Advocates of modern education, vernacular acculturation, and civil equality who wrote Hebrew prose, science, and satire while rejecting the authority of its interpreters. During the period of communal autonomy they were banned, boycotted, and denied marriage rights; as states granted civil rights they gained exit and, in western Europe, became the communal establishment, while in eastern Europe they remained the target of the traditional leadership.
narrative_ontology:constraint_stakeholder(hebrew_continuity__liturgical_preservation, haskalah_secularizers, payer,
    organized, biographical, constrained, continental).

% Crown and later national states that licensed, censored (Christian censors reviewed Hebrew books), conscripted, and eventually emancipated the community. The state decides whether the community keeps civil jurisdiction, whether rabbis are state-appointed, and whether Hebrew is taught in state schools. It neither recites nor transmits the text, but it sets the envelope within which the others do.
narrative_ontology:constraint_stakeholder(hebrew_continuity__liturgical_preservation, modern_state_authorities, agenda_setter,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hebrew_continuity__liturgical_preservation, rabbinic_scholarly_elite).
narrative_ontology:fixing_cost_class(hebrew_continuity__liturgical_preservation, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared canonical text, a common liturgical code, a calendar, and a legal curriculum for a dispersed population with no territorial polity, so that communities separated by continents recite the same words on the same days, train jurists from a common corpus, and transmit literacy across generations without a vernacular speech community.
% TRANSFER_FUNCTION: Moves childhood years, household money, and communal authority: boys' time and family resources flow into heder, yeshiva, and synagogue; dues, honors, and donations flow to scholars, cantors, scribes, printers, and communal officers; interpretive authority flows to those licensed to read. It also transfers the text itself, from copyists and printers to reciters and jurists, across generations.
% ABSENT_VOICES: Women, barred from the study house, the rabbinate, and the courts, would contest the interpretive monopoly and the male administration of marriage and divorce. The laboring householders whose sons were the raw material of the educational levy would contest its cost. The banned and boycotted secularizers would contest the enforcement. They are present in the household economy, in the modern civil sphere, and in rival institutions, but not in the councils that decide.
% DISAPPEARANCE_RATIONALE: If the recitational apparatus vanished overnight, the common code would lose its chain of transmission: diaspora communities would keep their vernaculars but lose the shared liturgical language and jurisprudential curriculum that bind them, printed canons would persist without a trained readership, and communal authority, courts, education, and calendar would reorganize around whatever replaced it. Stakeholders exist on every side of this arrangement, so the world rearranges rather than staying the same.
% FOUNDING_PROBLEM: How to keep a canon, a calendar, a legal system, and a common language alive across a dispersed people that had lost its political center and its vernacular.
% FOUNDING_PROBLEM_CORROBORATION: The rabbinic institutions attest that the problem is live and that faithful transmission is the only answer. Outside the benefiting parties, secular Jewish historians and Haskalah critics attest the founding problem but argue it was answered otherwise (acculturation, vernacular revival), and the modern state's emancipation policy attests that communal maintenance was no longer the only path. No independent source corroborates the claim that the recitational method is the sole answer; the status is contested precisely because the parties agree on the problem and disagree on whether it is still open.
narrative_ontology:disappearance_verdict(hebrew_continuity__liturgical_preservation, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_continuity__liturgical_preservation, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_continuity__liturgical_preservation, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hebrew_continuity__liturgical_preservation, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_continuity__liturgical_preservation, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_continuity__liturgical_preservation_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(hebrew_continuity__liturgical_preservation, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(hebrew_continuity__liturgical_preservation_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The interval is years CE, from 70 (after the Temple's destruction) to 1939 (eve of the Holocaust, after the vernacular revival's establishment in Palestine). Suppression peaks with communal autonomy: pre-modern communities could ban, tax, and control education, so enforcement capacity climbs from the post-Temple rabbinic reorganization through the geonic and medieval communal system to the early modern councils, then collapses when emancipation strips the community of civil jurisdiction. Extraction follows institutionalization rather than coercion alone: the yeshiva system, printing monopolies, and honor economies deepen the material and educational demands on members through the nineteenth century, when the tradition was both expanding and defensive, and ease at the end as affiliation becomes voluntary, though within the self-selected Orthodox core the per-member demands remain high. Theater rises slowly because ritual recitation is the tradition's functional core rather than a substitute for it, but boundary maintenance and honor administration occupy a growing share of activity as the vernacular function fades. Accessibility collapse (0.52) is moderate: conversion, Karaism, and secular exit were always available at high cost. Resistance (0.58) is substantial: Karaite, Sabbatean, Frankist, Hasidic-Mitnagdic, Haskalah, Reform, and Zionist challenges all contested the apparatus's authority. Measurements share one time grid (70, 500, 1000, 1400, 1700, 1800, 1880, 1939) so every metric is authored at every examined point; the final values are the base_properties scalars. For Boltzmann purposes the dominant coordination function is taken to be identity_coordination (membership and boundary maintenance); information_standard is the alternative framing if the textual code is taken as primary.
 *
 * PERSPECTIVAL GAP:
 *   From the rabbinic seat the arrangement looks like a fragile chain of transmission that must be defended against indifference, heresy, and assimilation, and its costs look like the price of keeping the language and the people alive. From the householder's seat it looks like a tax on money and childhood whose benefits are mediated by men who control access to the text. From the women's seat it looks like an authority that legislates marriage and literacy without admitting them. From the secularizer's seat it looks like enforced backwardness, and the language's persistence looks like literature created despite the apparatus. The engine computes these divergent seat classifications from the same structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The scholarly elite sits at the beneficiary end: it administers the canon and collects the authority, honors, and material support that administration yields, and its exit is arbitrage because credentials travel between communities. Communal elders benefit from administering revenues and bans but also fund the enterprise, so their position is dual. Householders are targets: they pay dues, surrender their sons' childhood, and face real social costs for noncompliance, with exit constrained by family and livelihood. Women are the most trapped targets: they are governed by courts and interpretive bodies they cannot join, and their costs are legal as well as educational. Secularizers are targets during the period of communal autonomy, bearing bans and boycotts, though their exit opened as states granted civil equality, which is why their power atom is organized rather than powerless. The state is an external setter, not a beneficiary of the transmission itself. No directionality override is authored: the declared roles and exit options already separate these seats, and an override would only be justified if the derivation collapsed them.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, maintaining a canon and a common language without a vernacular or a polity, is not plainly dead, so mandatrophy is unresolved: the transmission problem persists even where the coercive apparatus has ended. The liturgical reading's mandate is narrower than the problem: it claims that recitational transmission is what keeps Hebrew alive. The vernacular revival shows the problem could be answered otherwise, which is why the founding-problem status is contested rather than live or dead. Classification here prevents two mislabels: hearing only the institutions' self-account would yield a pure coordination story, and measuring only the bans would yield a pure extraction story. The structural record supports both at once, which is what tangled_rope names. Gain flow is concentrated in the scholarly seat, and fixing cost is prohibitive because any intervention that removes the apparatus also removes the transmission chain that payers and targets rely on to read the language at all.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Where is the disagreement between the liturgical_preservation, native_generative, and bridge_pidginized readings of hebrew_continuity located?',
    'Compare the readings'' declared structural deltas: whether continuity is carried by recitational transmission, native acquisition, or contact use, and check which mechanism actually maintained competence during the seventeen-century non-native period.',
    'If native generation is the criterion of a living language, this reading describes a museum function; if intergenerational use is the criterion, the liturgical apparatus is the primary vehicle and the revival is a late partial replacement. The kernel''s classification flips on this location.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'The committer-axis disagreement among the three Hebrew-continuity readings.').

omega_variable(
    native_speaker_necessity,
    'Can a language remain living without native speakers?',
    'Comparative measurement across communities that sustained Hebrew without L1 speakers: comprehension of the canon, productive composition (responsa, piyyut, philosophy, science), lexical and morphological stability, and whether children acquired it.',
    'If non-native continuity suffices, the native_generative reading mislabels seventeen centuries as a dead interval; if native acquisition is necessary for full linguistic life, the liturgical reading describes preservation of a text rather than a living language.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(native_speaker_necessity, empirical, 'Whether recitational transmission can sustain a living language.').

omega_variable(
    secularization_threat_or_release,
    'Are the secularizing forces the victims of the apparatus, its beneficiaries, or both?',
    'Post-emancipation trajectories: measure observance, literacy, welfare, and mobility in communities after the communal coercion was removed; compare with the sanctions recorded before.',
    'If secularization released people from extraction, the victim set is the community''s members and the reading''s framing of the secularizers as aggressors fails; if it severed people from a sustaining good, the reading''s account gains force and the secularizers are agents of the arrangement''s destruction. The directionality of the whole story changes.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(secularization_threat_or_release, preference, 'Whether secularization is a threat to continuity or a release from extraction.').

omega_variable(
    extraction_or_maintenance_cost,
    'Are the communal levies and the educational burden extraction, or the unavoidable maintenance cost of any transgenerational institution?',
    'Compare per-capita resource flows, exit penalties, and the distribution of benefits against other literacy-preserving institutions (monastic orders, madrasas, examination systems).',
    'If these are maintenance costs, the arrangement sits nearer the rope end and the beneficiary structure is incidental; if extraction, the asymmetry is load-bearing and the tangled-rope classification is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_or_maintenance_cost, empirical, 'Whether the costs borne by members are maintenance or extraction.').

omega_variable(
    voluntary_persistence_ambiguity,
    'After the coercive apparatus ended, is the tradition''s persistence in the Orthodox core evidence of genuine consent or of internalized suppression?',
    'Post-emancipation exit data: who left, who stayed, and at what cost; whether observance tracks belief or social ties in communities without civil enforcement.',
    'If consent, the tangled-rope characterization softens toward rope in the modern period; if internalized coercion, the extraction persists after the enforcement machinery ends and the modern arrangement is still tangled or worse.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(voluntary_persistence_ambiguity, empirical, 'Whether voluntary-era persistence is consent or internalized suppression.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_continuity__liturgical_preservation, 70, 1939).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t70, hebrew_continuity__liturgical_preservation, theater_ratio, 70, 0.12).
narrative_ontology:measurement(hebr_tr_t500, hebrew_continuity__liturgical_preservation, theater_ratio, 500, 0.16).
narrative_ontology:measurement(hebr_tr_t1000, hebrew_continuity__liturgical_preservation, theater_ratio, 1000, 0.2).
narrative_ontology:measurement(hebr_tr_t1400, hebrew_continuity__liturgical_preservation, theater_ratio, 1400, 0.24).
narrative_ontology:measurement(hebr_tr_t1700, hebrew_continuity__liturgical_preservation, theater_ratio, 1700, 0.3).
narrative_ontology:measurement(hebr_tr_t1800, hebrew_continuity__liturgical_preservation, theater_ratio, 1800, 0.34).
narrative_ontology:measurement(hebr_tr_t1880, hebrew_continuity__liturgical_preservation, theater_ratio, 1880, 0.38).
narrative_ontology:measurement(hebr_tr_t1939, hebrew_continuity__liturgical_preservation, theater_ratio, 1939, 0.42).

% Extraction over time
narrative_ontology:measurement(hebr_be_t70, hebrew_continuity__liturgical_preservation, base_extractiveness, 70, 0.28).
narrative_ontology:measurement(hebr_be_t500, hebrew_continuity__liturgical_preservation, base_extractiveness, 500, 0.34).
narrative_ontology:measurement(hebr_be_t1000, hebrew_continuity__liturgical_preservation, base_extractiveness, 1000, 0.4).
narrative_ontology:measurement(hebr_be_t1400, hebrew_continuity__liturgical_preservation, base_extractiveness, 1400, 0.45).
narrative_ontology:measurement(hebr_be_t1700, hebrew_continuity__liturgical_preservation, base_extractiveness, 1700, 0.5).
narrative_ontology:measurement(hebr_be_t1800, hebrew_continuity__liturgical_preservation, base_extractiveness, 1800, 0.55).
narrative_ontology:measurement(hebr_be_t1880, hebrew_continuity__liturgical_preservation, base_extractiveness, 1880, 0.58).
narrative_ontology:measurement(hebr_be_t1939, hebrew_continuity__liturgical_preservation, base_extractiveness, 1939, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(hebr_su_t70, hebrew_continuity__liturgical_preservation, suppression_requirement, 70, 0.2).
narrative_ontology:measurement(hebr_su_t500, hebrew_continuity__liturgical_preservation, suppression_requirement, 500, 0.3).
narrative_ontology:measurement(hebr_su_t1000, hebrew_continuity__liturgical_preservation, suppression_requirement, 1000, 0.4).
narrative_ontology:measurement(hebr_su_t1400, hebrew_continuity__liturgical_preservation, suppression_requirement, 1400, 0.5).
narrative_ontology:measurement(hebr_su_t1700, hebrew_continuity__liturgical_preservation, suppression_requirement, 1700, 0.6).
narrative_ontology:measurement(hebr_su_t1800, hebrew_continuity__liturgical_preservation, suppression_requirement, 1800, 0.68).
narrative_ontology:measurement(hebr_su_t1880, hebrew_continuity__liturgical_preservation, suppression_requirement, 1880, 0.6).
narrative_ontology:measurement(hebr_su_t1939, hebrew_continuity__liturgical_preservation, suppression_requirement, 1939, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hebrew_continuity__liturgical_preservation, identity_coordination).
narrative_ontology:affects_constraint(hebrew_continuity__liturgical_preservation, hebrew_continuity__native_generative).
narrative_ontology:affects_constraint(hebrew_continuity__liturgical_preservation, hebrew_continuity__bridge_pidginized).

% DUAL FORMULATION NOTE:
% Constraint family for the hebrew_continuity kernel. One commitment (the Hebrew language as the vehicle of Jewish continuity) is read three ways: native_generative (continuity through native intuition and daily use), liturgical_preservation (continuity through recitational and textual transmission), bridge_pidginized (continuity through contact use across the diaspora). The readings share a kernel and a referent but differ in where they locate continuity, so each carries its own Îµ, its own beneficiary/victim structure, and its own type. They are linked rather than merged because a single story would have to average incompatible Îµ values, which the Îµ-invariance principle forbids.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
