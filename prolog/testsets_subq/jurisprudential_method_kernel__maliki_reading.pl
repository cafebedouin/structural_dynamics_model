% ============================================================================
% CONSTRAINT STORY: jurisprudential_method_kernel__maliki_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jurisprudential_method_kernel__maliki_reading, []).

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
 *   constraint_id: jurisprudential_method_kernel__maliki_reading
 *   human_readable: Maliki 'Amal Ahl al-Madina as a Legal Source
 *   domain: religious-legal/jurisprudential/institutional
 *
 * SUMMARY:
 *   A reading of the jurisprudential-method kernel: law derives from Qur'an
 *   and Hadith as actually practiced in the Medinan community, and the living
 *   tradition of Medina ('amal ahl al-Madina) is a valid source because
 *   Medina preserved the Prophet's practice most faithfully. The constraint
 *   is a real evidentiary coordination device (a public, checkable criterion
 *   for settling conflicting reports) that simultaneously privileges a
 *   particular scholarly lineage and discounts non-Medenian claims to equal
 *   authenticity. It is one of four readings of the same kernel; the hanafi,
 *   shafii and hanbali readings are separate constraint files with their own
 *   epsilon, beneficiary structure and type.
 *
 * KEY AGENTS:
 *   - medinan_scholarly_lineage: primary beneficiary and agenda-setter (organized/arbitrage) - defines and transmits 'amal
 *   - maliki_judicial_network: institutional beneficiary (institutional/arbitrage) - applies the doctrine in courts across the Maghreb and West Africa
 *   - iraqi_hadith_transmitters: target (moderate/constrained) - their audited reports yield to Medinan practice
 *   - kufan_ra_y_jurists: target (organized/constrained) - their analogical method is ranked below preserved custom
 *   - shafii_isnad_methodologists: target with mobile exit (organized/mobile) - the isnad-based rival that eventually reshapes the field
 *   - ordinary_medinan_residents: excluded (powerless/constrained) - named as the source of 'amal but given no voice in defining it
 *   - modern_islamic_law_historian: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jurisprudential_method_kernel__maliki_reading, 0.41).
domain_priors:suppression_score(jurisprudential_method_kernel__maliki_reading, 0.38).
domain_priors:theater_ratio(jurisprudential_method_kernel__maliki_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jurisprudential_method_kernel__maliki_reading, extractiveness, 0.41).
narrative_ontology:constraint_metric(jurisprudential_method_kernel__maliki_reading, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(jurisprudential_method_kernel__maliki_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jurisprudential_method_kernel__maliki_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(jurisprudential_method_kernel__maliki_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jurisprudential_method_kernel__maliki_reading, tangled_rope).
narrative_ontology:human_readable(jurisprudential_method_kernel__maliki_reading, "Maliki 'Amal Ahl al-Madina as a Legal Source").
narrative_ontology:topic_domain(jurisprudential_method_kernel__maliki_reading, "religious-legal/jurisprudential/institutional").

domain_priors:requires_active_enforcement(jurisprudential_method_kernel__maliki_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jurisprudential_method_kernel__maliki_reading, 'ae6b47d7-aec8-478f-a39b-1c4f3ce6a15b').
narrative_ontology:cs_kernel_codification('ae6b47d7-aec8-478f-a39b-1c4f3ce6a15b', distributed).
narrative_ontology:cs_authority_grounding('ae6b47d7-aec8-478f-a39b-1c4f3ce6a15b', practice).
narrative_ontology:cs_interpretation_layer_present('ae6b47d7-aec8-478f-a39b-1c4f3ce6a15b').
narrative_ontology:cs_reading_relation('ae6b47d7-aec8-478f-a39b-1c4f3ce6a15b', jurisprudential_method_kernel__hanafi_reading, coexists_with).
narrative_ontology:cs_reading_relation('ae6b47d7-aec8-478f-a39b-1c4f3ce6a15b', jurisprudential_method_kernel__shafii_reading, influences).
narrative_ontology:cs_reading_relation('ae6b47d7-aec8-478f-a39b-1c4f3ce6a15b', jurisprudential_method_kernel__hanbali_reading, coexists_with).
narrative_ontology:cs_axiom('ae6b47d7-aec8-478f-a39b-1c4f3ce6a15b', foundational, medinan_amal_is_independent_legal_evidence).
narrative_ontology:cs_axiom_status(medinan_amal_is_independent_legal_evidence, holdable).
narrative_ontology:cs_axiom_grounding('ae6b47d7-aec8-478f-a39b-1c4f3ce6a15b', medinan_amal_is_independent_legal_evidence, empirically_contingent).
narrative_ontology:cs_axiom('ae6b47d7-aec8-478f-a39b-1c4f3ce6a15b', foundational, prophetic_sunna_is_carried_by_living_community_practice).
narrative_ontology:cs_axiom_status(prophetic_sunna_is_carried_by_living_community_practice, holdable).
narrative_ontology:cs_axiom_grounding('ae6b47d7-aec8-478f-a39b-1c4f3ce6a15b', prophetic_sunna_is_carried_by_living_community_practice, theological).
narrative_ontology:cs_reference_frame('ae6b47d7-aec8-478f-a39b-1c4f3ce6a15b', medinan_practice_as_living_source).
narrative_ontology:cs_drift_state('ae6b47d7-aec8-478f-a39b-1c4f3ce6a15b', modern_madhhab_pluralism, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('ae6b47d7-aec8-478f-a39b-1c4f3ce6a15b', '').
narrative_ontology:cs_kernel_id(jurisprudential_method_kernel__maliki_reading, jurisprudential_method_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jurisprudential_method_kernel__maliki_reading, medinan_scholarly_lineage).
narrative_ontology:constraint_beneficiary(jurisprudential_method_kernel__maliki_reading, maliki_judicial_network).
narrative_ontology:constraint_victim(jurisprudential_method_kernel__maliki_reading, iraqi_hadith_transmitters).
narrative_ontology:constraint_victim(jurisprudential_method_kernel__maliki_reading, kufan_ra_y_jurists).
narrative_ontology:constraint_victim(jurisprudential_method_kernel__maliki_reading, shafii_isnad_methodologists).
narrative_ontology:constraint_vindicates(jurisprudential_method_kernel__maliki_reading, continuous_practice_as_legal_evidence).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The chain of Medina-based jurists, from Malik's teachers through his students, who decide which observed practices count as 'the practice of the people of Medina', transmit that corpus under their own authority, and teach it to incoming students. Their standing, teaching posts and influence over appointments flow from being the recognized custodians of this evidence. Leaving the tradition would mean leaving that custodianship, which almost none of them do.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__maliki_reading, medinan_scholarly_lineage, agenda_setter,
    organized, generational, arbitrage, regional).
narrative_ontology:stakeholder_secondary_role(jurisprudential_method_kernel__maliki_reading, medinan_scholarly_lineage, beneficiary).

% Qadis, muftis and court officials across the Maghreb, al-Andalus and West Africa who decide cases under Maliki doctrine. They do not define 'amal, but their jurisdiction rests on the school that does, and they hold the appointments, fees and public standing that follow. A judge here is bound by the school's established practice even where a hadith they consider sound points elsewhere; their professional survival depends on the school's institutional standing.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__maliki_reading, maliki_judicial_network, beneficiary,
    institutional, generational, arbitrage, continental).
narrative_ontology:stakeholder_secondary_role(jurisprudential_method_kernel__maliki_reading, maliki_judicial_network, agenda_setter).

% Scholars in Kufa, Basra and Baghdad who collect, verify and pass on reports of the Prophet's words and deeds with carefully audited chains of transmission. When their reports conflict with Medinan practice the Medinan criterion can set them aside, so their most careful work does not translate into equal legal weight. To be heard on equal terms they must move to Medina, attach themselves to a school that privileges hadith, or wait for the balance of institutional power to shift.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__maliki_reading, iraqi_hadith_transmitters, payer,
    moderate, biographical, constrained, regional).

% Iraqi jurists who resolve new cases by considered opinion and analogical extension, working in their own teaching circles and, in time, in Abbasid courts. The Medinan reading treats their method as departing from the practice that was actually preserved, so within Maliki jurisdiction their conclusions rank below Medinan custom. They are not trapped: they have their own institutions, salaries and students, but the authority they claim is rejected in the city that claims the Prophet.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__maliki_reading, kufan_ra_y_jurists, payer,
    organized, biographical, constrained, regional).

% Al-Shafi'i and the traditionist circle that argues the audited chain alone is a neutral arbiter and that local practice is human opinion wearing the Prophet's name. Within Maliki jurisdiction their evidentiary standard is discounted wherever 'amal is invoked, but their method is portable: it can be taught anywhere, it appeals to transmitters everywhere, and over time it wins courts far from Medina. Their exit is genuinely open, which is why the constraint costs them less than it costs the Iraqis.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__maliki_reading, shafii_isnad_methodologists, payer,
    organized, generational, mobile, continental).

% The residents whose inherited practice is the nominal evidence the doctrine cites. They do not decide which of their practices the jurists count as 'amal; the scholars select, record and ratify. If they dispute a ruling grounded in 'amal they argue as individuals against a consensus announced in their name. Their practical options are to comply, to move, or to press a claim that the scholars who speak for them would have to accept.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__maliki_reading, ordinary_medinan_residents, excluded,
    powerless, biographical, constrained, local).

% A scholar outside the tradition who reconstructs the sequence from observed Medinan practice to written Maliki doctrine, testing whether 'amal tracks Prophetic practice or later Umayyad-era legal development. Nothing flows to or from them through the constraint; their work can support or undermine the historical premise, but it does not alter how the doctrine operates.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__maliki_reading, modern_islamic_law_historian, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jurisprudential_method_kernel__maliki_reading, medinan_scholarly_lineage).
narrative_ontology:fixing_cost_class(jurisprudential_method_kernel__maliki_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a public, inspectable criterion for which reports and customs count as binding law, so that a community can settle conflicts without each claimant privately adjudicating authenticity; continuous community practice is checkable in a way that isolated reports are not.
% TRANSFER_FUNCTION: Moves interpretive authority, and the offices and perquisites that follow from it (qadi appointments, teaching posts, waqf patronage), toward the Medinan scholarly lineage and the Maliki judicial network, away from non-Medenian transmitters and jurists, by ranking lived Medinan practice above their competing evidentiary claims.
% ABSENT_VOICES: Ordinary Medinans, whose practice is cited but who never decide what counts as 'amal; women transmitters whose practice is not recorded in the formal corpus; and the Iraqi, Kufan and later Shafi'i jurists who are structurally discounted. They would contest the equation of the jurists' selection with the community's actual practice.
% DISAPPEARANCE_RATIONALE: If 'amal ceased to be a source, a large body of Maliki positive law on family, ritual and commercial matters would have to be re-derived from hadith and qiyas, the Maliki judicial hierarchy would lose a distinctive justification for its jurisdiction, and West African legal practice would face a source crisis; other schools' methods would expand into the space. The world would rearrange, though it would not collapse.
% FOUNDING_PROBLEM: How to know the Prophet's law when his words and practice reach later communities through competing, partial and unreliable channels, and which transmission deserves trust.
% FOUNDING_PROBLEM_CORROBORATION: The Medinan lineage attests both the problem and its solution from inside the beneficiary set. Al-Shafi'i, outside that set, attests that the problem is live but denies the Medinan solution; modern historians of Islamic law (Schacht's later-development thesis, Motzki's counter-evidence) attest the problem and dispute the premise that Medinan practice transmits Prophetic practice. No one outside the Maliki establishment attests that 'amal actually solves it.
narrative_ontology:disappearance_verdict(jurisprudential_method_kernel__maliki_reading, world_rearranges).
narrative_ontology:founding_problem_status(jurisprudential_method_kernel__maliki_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jurisprudential_method_kernel__maliki_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jurisprudential_method_kernel__maliki_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jurisprudential_method_kernel__maliki_reading, 0.41, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jurisprudential_method_kernel__maliki_reading_tests).
:- end_tests(jurisprudential_method_kernel__maliki_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type and metrics are authored independently. Structurally I judge the constraint tangled_rope: it does solve a genuine coordination problem (which transmission is trustworthy), but the same structure transfers interpretive authority to the Medinan lineage. Medium epsilon (0.41) reflects the expected medium epsilon on custom/practice: the criterion is not pure rent, but the asymmetry between the lineage that defines 'amal and the scholars whose evidence it outranks is substantial. Suppression is 0.38 because compliance is produced by scholarly authority, appointment and reputation rather than by force; accessibility collapse is low (0.30) because rival methods remained fully available and eventually dominated; resistance is 0.55 from the Shafi'i, Hanafi and Hanbali critics who contested exactly this privilege. Theater rises from 0.08 to 0.35 across the grid: in the formative period 'amal governed positive law, while in the modern period it is largely a scholastic inheritance maintained by teaching and commentary. The extractiveness series peaks at the medieval consolidation and declines afterwards, so it is non-monotonic by design rather than by noise. All three tracked metrics are authored on one shared time grid (0, 6, 12, 18, 24, 30, 36) so the engine never has to substitute a story-level scalar for a missing row.
 *
 * PERSPECTIVAL GAP:
 *   The same arrangement computes differently by seat. From the Medinan lineage's seat, 'amal is continuous transmission and a service to legal integrity, and any cost it imposes is the cost of correct method. From the Iraqi transmitter's seat, the same criterion is an evidentiary monopoly that discounts audited work for having been done outside one city. From the ordinary Medinan resident's seat, the doctrine speaks in their name while giving them no part in determining what their practice is. From the Maliki qadi's seat, it is inherited jurisdiction with real institutional perquisites. The engine should compute a beneficiary-side classification for the lineage and a target-side classification for the constrained transmitters; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the Medinan lineage (defines and transmits 'amal; arbitrage-grade exit because the field's rules are theirs) and the Maliki judicial network (institutional seat applying the doctrine). Targets: Iraqi transmitters and Kufan jurists, whose evidentiary claims are subordinated and whose exit is constrained within the Maliki domain. The Shafi'i methodologists are targets in this story yet sit nearer the symmetric point than the Iraqis because their exit is mobile: the isnad method travels better than any local-practice claim and eventually won wide institutional ground, so the constraint costs them less than it costs those tied to a locality. Ordinary Medinans are excluded: neither beneficiary nor victim in the recorded structure, but the named source of the evidence. No directionality overrides are authored, because the beneficiary/victim declarations plus exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   A pure snare classification would erase the genuine coordination the doctrine performs: someone must settle which of two conflicting reports binds, and continuous practice is a real, checkable answer. A pure rope classification would erase the asymmetry: the criterion is defined by one scholarly lineage, systematically discounts rivals, and has required institutional enforcement (appointments, teaching licenses, court jurisdiction) to persist. Tangled rope records both. The mandatrophy question is whether the founding function is dead while the institution persists: the Prophetic-continuity mandate is contested by historical criticism and reinterpreted within the school as continuous transmission, yet the doctrinal apparatus is still maintained and taught. If the modern phase is mostly maintenance without operative legal function, the contemporary seat approaches piton; the rising theater series terminating at 0.35 is the evidence for that drift, and drift_state records it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading of jurisprudential_method_kernel; what would change structurally if the same kernel were instantiated as the hanafi, shafii or hanbali reading?',
    'Compare this story against the sibling constraint files: same kernel and same founding problem, different evidentiary hierarchy, different beneficiary seat and different epsilon.',
    'If the sibling readings converge on the same beneficiary structure and epsilon, the kernel is not doing classificatory work and the decomposition should be revisited; if they diverge, the divergence measures how much of each classification is carried by the reading rather than the kernel.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer-frame record that this is the maliki_reading of a contested kernel and what a sibling reading would change.').

omega_variable(
    amal_historicity,
    'Does Medinan practice actually transmit Prophetic practice, or does it encode later Medinan and Umayyad-era legal development?',
    'Historical-critical comparison of Medinan practice reports against early hadith, pre-Islamic Arabian custom and Umayyad administrative practice; isnad-cum-matn analysis of the ''amal corpus.',
    'If the practice is a later construction, the foundational empirical axiom is undermined and the constraint''s costs are decoupled from its expressed function; if it is faithful transmission, part of the measured asymmetry is the price of a genuinely superior evidentiary channel.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(amal_historicity, empirical, 'Whether Medinan ''amal transmits Prophetic practice or later legal development.').

omega_variable(
    amal_independent_source_or_mutawatir_hadith,
    'Is ''amal an independent legal source, or a form of mass-transmitted hadith that the Shafi''i hierarchy can absorb?',
    'Examine later Maliki usul: if the school itself redescribes ''amal as mutawatir transmission, the independent-source axiom is effectively overridden internally and the disagreement with the text-based readings shrinks.',
    'If reducible to hadith, the Maliki reading loses its distinct structural premise and converges on the Shafi''i reading; if not, practice is a separate evidentiary category and the kernel decomposition stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(amal_independent_source_or_mutawatir_hadith, conceptual, 'Whether living practice is an independent source or mass-transmitted report.').

omega_variable(
    who_counts_as_the_people_of_medina,
    'Whose practice is ''the practice of the people of Medina'' when it is recorded: the whole population, or the selection made by the jurists?',
    'Compare the recorded ''amal corpus against the documented social history of Medina: women''s practice, clients'' practice, non-Arab residents'' practice.',
    'If the corpus records a juristic selection rather than the community''s practice, the beneficiary seat is the scholarly lineage rather than the community, and suppression is higher than measured.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(who_counts_as_the_people_of_medina, empirical, 'The referent of ''the people of Medina'' in the doctrine.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the suppression of non-Medenian claims structural (institutional barriers) or internalized (scholars themselves accepting Medinan primacy)?',
    'Track whether non-Medenian scholars trained in Medina continued to defer after leaving, or reverted once outside the institutional reach of the Medinan establishment.',
    'If internalized, effective suppression is higher than the structural measure suggests; if purely structural, the constraint collapses faster wherever the institution weakens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural vs internalized suppression of rival interpretive claims.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jurisprudential_method_kernel__maliki_reading, 0, 36).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(juri_tr_t0, jurisprudential_method_kernel__maliki_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(juri_tr_t6, jurisprudential_method_kernel__maliki_reading, theater_ratio, 6, 0.13).
narrative_ontology:measurement(juri_tr_t12, jurisprudential_method_kernel__maliki_reading, theater_ratio, 12, 0.19).
narrative_ontology:measurement(juri_tr_t18, jurisprudential_method_kernel__maliki_reading, theater_ratio, 18, 0.26).
narrative_ontology:measurement(juri_tr_t24, jurisprudential_method_kernel__maliki_reading, theater_ratio, 24, 0.31).
narrative_ontology:measurement(juri_tr_t30, jurisprudential_method_kernel__maliki_reading, theater_ratio, 30, 0.33).
narrative_ontology:measurement(juri_tr_t36, jurisprudential_method_kernel__maliki_reading, theater_ratio, 36, 0.35).

% Extraction over time
narrative_ontology:measurement(juri_be_t0, jurisprudential_method_kernel__maliki_reading, base_extractiveness, 0, 0.26).
narrative_ontology:measurement(juri_be_t6, jurisprudential_method_kernel__maliki_reading, base_extractiveness, 6, 0.32).
narrative_ontology:measurement(juri_be_t12, jurisprudential_method_kernel__maliki_reading, base_extractiveness, 12, 0.38).
narrative_ontology:measurement(juri_be_t18, jurisprudential_method_kernel__maliki_reading, base_extractiveness, 18, 0.44).
narrative_ontology:measurement(juri_be_t24, jurisprudential_method_kernel__maliki_reading, base_extractiveness, 24, 0.47).
narrative_ontology:measurement(juri_be_t30, jurisprudential_method_kernel__maliki_reading, base_extractiveness, 30, 0.44).
narrative_ontology:measurement(juri_be_t36, jurisprudential_method_kernel__maliki_reading, base_extractiveness, 36, 0.41).

% Suppression requirement over time
narrative_ontology:measurement(juri_su_t0, jurisprudential_method_kernel__maliki_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(juri_su_t6, jurisprudential_method_kernel__maliki_reading, suppression_requirement, 6, 0.34).
narrative_ontology:measurement(juri_su_t12, jurisprudential_method_kernel__maliki_reading, suppression_requirement, 12, 0.42).
narrative_ontology:measurement(juri_su_t18, jurisprudential_method_kernel__maliki_reading, suppression_requirement, 18, 0.48).
narrative_ontology:measurement(juri_su_t24, jurisprudential_method_kernel__maliki_reading, suppression_requirement, 24, 0.46).
narrative_ontology:measurement(juri_su_t30, jurisprudential_method_kernel__maliki_reading, suppression_requirement, 30, 0.41).
narrative_ontology:measurement(juri_su_t36, jurisprudential_method_kernel__maliki_reading, suppression_requirement, 36, 0.38).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jurisprudential_method_kernel__maliki_reading, information_standard).
narrative_ontology:affects_constraint(jurisprudential_method_kernel__maliki_reading, jurisprudential_method_kernel__hanafi_reading).
narrative_ontology:affects_constraint(jurisprudential_method_kernel__maliki_reading, jurisprudential_method_kernel__shafii_reading).
narrative_ontology:affects_constraint(jurisprudential_method_kernel__maliki_reading, jurisprudential_method_kernel__hanbali_reading).

% DUAL FORMULATION NOTE:
% jurisprudential_method_kernel decomposes into four readings: hanafi (reason extending divine intent), hanbali (literal text and Companion consensus), maliki (living Medinan practice), shafii (isnad-arbitrated four-tier hierarchy). Each is a separate constraint with its own epsilon because each ranks different evidence differently; they share the kernel (Qur'an and Hadith as the ultimate source) but not the method, the beneficiary structure or the cost profile. This file is the maliki reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
