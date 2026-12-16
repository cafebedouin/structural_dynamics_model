% ============================================================================
% CONSTRAINT STORY: hebrew_continuity__bridge_pidginized
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-18
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_continuity__bridge_pidginized, []).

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
 *   constraint_id: hebrew_continuity__bridge_pidginized
 *   human_readable: Hebrew as Diaspora Contact Medium (Bridge-Pidginized Reading of Hebrew Continuity)
 *   domain: sociolinguistics/language_revitalization
 *
 * SUMMARY:
 *   Across the Jewish diaspora, Hebrew works less as a mother tongue than as
 *   a shared contact medium. Communities whose everyday languages differ
 *   (Yiddish, Ladino, Judeo-Arabic, English, French, Russian) meet in a
 *   common textual and liturgical register, use Hebrew for study and
 *   correspondence, and conduct cross-community exchange in it. This story
 *   models the arrangement that sustains that bridge: a network of language
 *   academies, rabbinic authorities, federations, publishers, learners,
 *   reciters, and semi-speakers. The coordination is real: a shared code
 *   solves a genuine cross-vernacular problem. The arrangement is also
 *   asymmetric: the institutions that certify Hebrew collect tuition,
 *   donations, authority, and market share from the fluency labor of
 *   learners, reciters, and semi-speakers whose Hebrew is judged deficient by
 *   the standards those institutions set. The claimed type is tangled rope
 *   because both facts are true at once, and the metrics are authored
 *   independently of the claim.
 *
 * KEY AGENTS:
 *   - hebrew_language_academy: agenda setter (institutional/arbitrage) - certifies the standard
 *   - rabbinic_liturgical_authorities: agenda setter (institutional/constrained) - controls the liturgical register
 *   - jewish_education_federations: agenda setter and beneficiary (institutional/mobile) - funds and administers instruction
 *   - hebrew_instructional_publishers: beneficiary (organized/mobile) - sells the instructional apparatus
 *   - diaspora_hebrew_learners: target (moderate/constrained) - pays and is evaluated
 *   - marketplace_bridge_speakers: target (powerless/constrained) - supplies daily function without standing
 *   - liturgical_reciters: target (powerless/constrained) - carries the recited register
 *   - heritage_semi_speakers: target (moderate/identity_locked) - bears the identity cost
 *   - unaffiliated_hebrew_learners: excluded (moderate/mobile) - outside the institutions
 *   - sociolinguists_of_jewish_languages: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_continuity__bridge_pidginized, 0.48).
domain_priors:suppression_score(hebrew_continuity__bridge_pidginized, 0.42).
domain_priors:theater_ratio(hebrew_continuity__bridge_pidginized, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized, extractiveness, 0.48).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(hebrew_continuity__bridge_pidginized, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_continuity__bridge_pidginized, tangled_rope).
narrative_ontology:human_readable(hebrew_continuity__bridge_pidginized, "Hebrew as Diaspora Contact Medium (Bridge-Pidginized Reading of Hebrew Continuity)").
narrative_ontology:topic_domain(hebrew_continuity__bridge_pidginized, "sociolinguistics/language_revitalization").

domain_priors:requires_active_enforcement(hebrew_continuity__bridge_pidginized).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_continuity__bridge_pidginized, '966360b5-6eaf-49c9-ac57-95bc1eeafd13').
narrative_ontology:cs_kernel_codification('966360b5-6eaf-49c9-ac57-95bc1eeafd13', distributed).
narrative_ontology:cs_authority_grounding('966360b5-6eaf-49c9-ac57-95bc1eeafd13', practice).
narrative_ontology:cs_interpretation_layer_present('966360b5-6eaf-49c9-ac57-95bc1eeafd13').
narrative_ontology:cs_reading_relation('966360b5-6eaf-49c9-ac57-95bc1eeafd13', hebrew_continuity__liturgical_preservation, coexists_with).
narrative_ontology:cs_reading_relation('966360b5-6eaf-49c9-ac57-95bc1eeafd13', hebrew_continuity__native_generative, influences).
narrative_ontology:cs_axiom('966360b5-6eaf-49c9-ac57-95bc1eeafd13', foundational, contact_utility_occupies_kernel).
narrative_ontology:cs_axiom_status(contact_utility_occupies_kernel, holdable).
narrative_ontology:cs_axiom_grounding('966360b5-6eaf-49c9-ac57-95bc1eeafd13', contact_utility_occupies_kernel, empirically_contingent).
narrative_ontology:cs_axiom('966360b5-6eaf-49c9-ac57-95bc1eeafd13', secondary, nonnative_register_has_continuity_standing).
narrative_ontology:cs_axiom_status(nonnative_register_has_continuity_standing, holdable).
narrative_ontology:cs_axiom_grounding('966360b5-6eaf-49c9-ac57-95bc1eeafd13', nonnative_register_has_continuity_standing, deontological).
narrative_ontology:cs_reference_frame('966360b5-6eaf-49c9-ac57-95bc1eeafd13', shared_contact_register_continuity).
narrative_ontology:cs_drift_state('966360b5-6eaf-49c9-ac57-95bc1eeafd13', native_center_consolidation, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('966360b5-6eaf-49c9-ac57-95bc1eeafd13', '').
narrative_ontology:cs_kernel_id(hebrew_continuity__bridge_pidginized, hebrew_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized, hebrew_language_academy).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized, rabbinic_liturgical_authorities).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized, hebrew_instructional_publishers).
narrative_ontology:constraint_beneficiary(hebrew_continuity__bridge_pidginized, jewish_education_federations).
narrative_ontology:constraint_victim(hebrew_continuity__bridge_pidginized, diaspora_hebrew_learners).
narrative_ontology:constraint_victim(hebrew_continuity__bridge_pidginized, marketplace_bridge_speakers).
narrative_ontology:constraint_victim(hebrew_continuity__bridge_pidginized, liturgical_reciters).
narrative_ontology:constraint_victim(hebrew_continuity__bridge_pidginized, heritage_semi_speakers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets vocabulary, grammar, and usage standards and rules on what counts as correct Hebrew. Its decisions travel into schools, prayer-book publishing, and language policy. It holds the authority to certify registers it did not invent, and it can shift the standard without bearing the cost of the shift in classrooms or households.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized, hebrew_language_academy, agenda_setter,
    institutional, generational, arbitrage, national).

% Control the liturgical register: which texts are read aloud, in what pronunciation, and on what occasions. They define the recited Hebrew that many diaspora Jews encounter more often than conversational Hebrew, and their standing rests on preserving the text exactly. They adjudicate disputes over pronunciation and wording, and their rulings shape what counts as a legitimate reading.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized, rabbinic_liturgical_authorities, agenda_setter,
    institutional, generational, constrained, regional).

% Fund and administer Hebrew schooling, day schools, camps, and adult programs across the diaspora. They collect tuition, donations, and communal authority, and their continuity reports depend on enrollment and test scores. They decide which Hebrew pedagogy gets resources, and they can redirect money between programs far more easily than the learners in those programs can.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized, jewish_education_federations, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(hebrew_continuity__bridge_pidginized, jewish_education_federations, beneficiary).

% Produce prayer books, textbooks, graded readers, flashcards, and digital apps. They sell into every level of the market and can move between markets and registers as demand shifts. Their revenue depends on Hebrew being taught as a graded, cumulative skill, and they bear little of the cost of the standards they publish toward.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized, hebrew_instructional_publishers, beneficiary,
    organized, biographical, mobile, global).

% Pay tuition and spend years in classes, ulpan, and tutoring to acquire Hebrew. Their progress is measured against standards set elsewhere, often by native speakers, and many are told their Hebrew is inadequate even after substantial fluency. Leaving Hebrew study means leaving the communal institutions that organize adult Jewish education, so they stay, pay, and are evaluated.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized, diaspora_hebrew_learners, payer,
    moderate, biographical, constrained, national).

% Use Hebrew in shops, travel, work, and casual cross-community exchange where no shared vernacular exists. Their Hebrew is functional for the exchange at hand but is treated as broken or inauthentic when it is noticed at all. They have no seat in the bodies that set standards, and their usage sustains the language's daily function without receiving credit for it.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized, marketplace_bridge_speakers, payer,
    powerless, immediate, constrained, regional).

% Read Hebrew aloud from prayer books and scripture, often without full comprehension, in weekly services and life-cycle rituals. They carry the liturgical register across generations by repetition. Their competence is measured by correct recitation rather than understanding, and they are counted as ignorant by the standards of conversational fluency.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized, liturgical_reciters, payer,
    powerless, biographical, constrained, local).

% Grew up hearing Hebrew in homes, services, and schools and can understand and answer in fragments. Their Hebrew is tied to family and community identity, so leaving it would mean leaving part of who they are. They are neither counted as speakers nor served as learners, and their informal competence is treated as a deficiency rather than a resource.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized, heritage_semi_speakers, payer,
    moderate, biographical, identity_locked, national).

% Would like to learn Hebrew without joining the institutions that teach it, or use it for intellectual and cultural reasons rather than communal membership. They are not represented in the bodies that set curricula or standards, and the cost of entry includes institutional affiliation they may not want.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized, unaffiliated_hebrew_learners, excluded,
    moderate, biographical, mobile, national).

% Study Hebrew as one language in a multilingual Jewish ecology alongside Yiddish, Ladino, Judeo-Arabic, and local vernaculars. They document contact registers, code-switching, and intergenerational transmission, and their findings can either legitimize or dismiss the bridge registers depending on which measures they choose.
narrative_ontology:constraint_stakeholder(hebrew_continuity__bridge_pidginized, sociolinguists_of_jewish_languages, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hebrew_continuity__bridge_pidginized, jewish_education_federations).
narrative_ontology:fixing_cost_class(hebrew_continuity__bridge_pidginized, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared code across communities that do not share a vernacular: a common liturgical register, a common textual canon, and a common medium for study, correspondence, travel, and market exchange among Jews whose everyday languages differ.
% TRANSFER_FUNCTION: Moves time, tuition, fluency labor, and devotional attention from learners, reciters, and semi-speakers toward certifying institutions, publishers, and communal federations, which convert that labor into authority, revenue, and continuity claims.
% ABSENT_VOICES: Unaffiliated learners and Jews in places without Hebrew instruction are not seated in the institutions that define Hebrew standards, and the semi-speakers who use Hebrew informally in diaspora settings have no voice in authenticity decisions. They would object that the standard is set by institutions they cannot access.
% DISAPPEARANCE_RATIONALE: If Hebrew as a contact medium vanished overnight, cross-community liturgy, study, and correspondence would have to reorganize around vernaculars or translation; diaspora institutions built on Hebrew continuity would lose their central claim; publishers and federations would redirect their work; and learners, reciters, and semi-speakers would lose the shared register that connects them.
% FOUNDING_PROBLEM: Diaspora communities dispersed among mutually unintelligible vernaculars needed a shared medium to maintain a common textual tradition, conduct cross-community study and commerce, and mark membership across distance.
% FOUNDING_PROBLEM_CORROBORATION: Independent sociolinguistic surveys of Jewish language ecologies and learner testimony outside the Hebrew-instruction industry attest that the cross-community communication problem persists. The certifying institutions are beneficiaries of the arrangement, so their attestation is not counted as corroboration.
narrative_ontology:disappearance_verdict(hebrew_continuity__bridge_pidginized, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_continuity__bridge_pidginized, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_continuity__bridge_pidginized, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hebrew_continuity__bridge_pidginized, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_continuity__bridge_pidginized, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_continuity__bridge_pidginized_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(hebrew_continuity__bridge_pidginized, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(hebrew_continuity__bridge_pidginized_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.48) is moderate: the arrangement transfers substantial time, tuition, and attention, but it also delivers a working shared code. Suppression (0.42) is moderate and mostly institutional rather than coercive: no one is forced to speak Hebrew, but credentialing and stigma determine who counts. Accessibility collapse (0.3) is low because diaspora life is fully possible in vernaculars; Hebrew is rarely the only path. Resistance (0.5) reflects pushback from semi-speakers, learners, and reciters who use Hebrew on their own terms. Theater ratio (0.5) is moderate: much formal Hebrew education is ceremonial and credentialing, while the contact use it claims to produce happens elsewhere. The receipt seat is the federations because tuition, donations, and communal authority concentrate there, even though publishers and the academy also collect. The measurement series is authored on a single shared time grid so every metric has a value at every examined time point.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setting seats experience the arrangement as a difficult but genuine preservation and transmission project: they see standards, curricula, and continuity metrics. The payer seats experience the same arrangement as a hierarchy of authenticity: they supply the recitation, enrollment, and informal usage that keep Hebrew present, and receive evaluations of deficiency in return. Marketplace bridge speakers and reciters rarely meet the standards that define them, and heritage semi-speakers cannot leave without losing an identity.
 *
 * DIRECTIONALITY LOGIC:
 *   The academy, rabbinic authorities, federations, and publishers collect authority, revenue, or standing from the arrangement and control the standards: they sit toward the beneficiary end. Learners, bridge speakers, reciters, and semi-speakers bear the costs and have limited or identity-bound exits: they sit toward the target end. Heritage semi-speakers are the extreme case: their Hebrew is part of who they are, so exit would cost them an identity, which places them nearer the full-target end than their moderate power alone would suggest. Marketplace bridge speakers and reciters are far from the standard-setting seats despite carrying much of the language's actual use.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, a shared medium across vernaculars, is still live, so this is not a mandate that has outlived its function. The risk of misclassification runs the other way: reading the bridge as pure coordination would hide the authenticity hierarchy that converts continuity labor into institutional authority; reading it as pure extraction would hide that the shared register genuinely works across communities. Tangled rope holds both: the same structure coordinates and extracts. If the authenticity hierarchy were removed while the contact function remained, the arrangement would move toward rope; if the contact function atrophied while certification continued, it would move toward an atrophied institutional form.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is the bridge_pidginized reading of the hebrew_continuity kernel. Where do the sibling readings locate continuity, and what structural element changes if that location is adopted?',
    'Read the sibling constraints side by side: liturgical_preservation locates continuity in preserved recitation and textual transmission; native_generative locates it in native intuition and daily use. The disagreement is located at the custodian seat (which agents hold the authority to define Hebrew) and at the source of the cost (whether it falls on diaspora bridge users or on the institutions maintaining the standard).',
    'If continuity is located in native intuition, the bridge register becomes a learner continuum and the asymmetry runs from native institutions to diaspora aspirants rather than from certifying institutions to bridge users; the claimed type would shift accordingly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the hebrew_continuity kernel is located and what that changes structurally.').

omega_variable(
    bridge_register_stability,
    'Is the diaspora contact register a stable Hebrew variety in its own right, or a transitional learner interlanguage that converges on the native standard?',
    'Longitudinal sociolinguistic corpus of diaspora Hebrew use across generations, looking for stable norms (vocabulary, pronunciation, pragmatic conventions) that persist without native input.',
    'If stable, the bridge function is genuine coordination and the reading occupies the kernel independently; if transitional, the coordination is derivative and the asymmetry is mostly about aspiration and credentialing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(bridge_register_stability, empirical, 'Stable contact variety versus transitional interlanguage.').

omega_variable(
    authenticity_stigma_function,
    'Is the stigma attached to non-native Hebrew a quality-control function or the extraction mechanism itself?',
    'Compare outcomes for learners assessed by native standards against those assessed by functional-communication standards, and measure whether institutional resources follow the stigma.',
    'If stigma is the extraction mechanism, suppression is a structural property of the arrangement; if quality control, part of the measured cost is the price of maintaining intelligibility across communities.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authenticity_stigma_function, conceptual, 'Quality control versus authenticity extraction in the evaluation of non-native Hebrew.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression of bridge registers structural (institutional gatekeeping) or internalized (speakers'' own judgment that their Hebrew is not real)?',
    'Post-exit trajectory: observe heritage semi-speakers who leave formal Hebrew education; if their self-assessment and avoidance persist, suppression is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure and the payers carry it after leaving; if structural, reform of credentialing would relieve it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression of non-native Hebrew registers.').

omega_variable(
    instructional_yield_ambiguity,
    'Does the formal Hebrew instruction apparatus produce functional bridge speakers, or mainly ceremonial and credentialing competence?',
    'Track graduates of diaspora Hebrew programs over years, measuring spontaneous Hebrew use in cross-community settings against certificate attainment.',
    'If yield is mainly ceremonial, the theater ratio is higher than authored and the instructional side is closer to an atrophied institutional form; if graduates do use Hebrew as a bridge, the coordination function is stronger than the extraction story suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(instructional_yield_ambiguity, empirical, 'Functional versus ceremonial yield of Hebrew instruction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_continuity__bridge_pidginized, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t0, hebrew_continuity__bridge_pidginized, theater_ratio, 0, 0.38).
narrative_ontology:measurement(hebr_tr_t10, hebrew_continuity__bridge_pidginized, theater_ratio, 10, 0.43).
narrative_ontology:measurement(hebr_tr_t20, hebrew_continuity__bridge_pidginized, theater_ratio, 20, 0.47).
narrative_ontology:measurement(hebr_tr_t30, hebrew_continuity__bridge_pidginized, theater_ratio, 30, 0.5).

% Extraction over time
narrative_ontology:measurement(hebr_be_t0, hebrew_continuity__bridge_pidginized, base_extractiveness, 0, 0.36).
narrative_ontology:measurement(hebr_be_t10, hebrew_continuity__bridge_pidginized, base_extractiveness, 10, 0.42).
narrative_ontology:measurement(hebr_be_t20, hebrew_continuity__bridge_pidginized, base_extractiveness, 20, 0.46).
narrative_ontology:measurement(hebr_be_t30, hebrew_continuity__bridge_pidginized, base_extractiveness, 30, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(hebr_su_t0, hebrew_continuity__bridge_pidginized, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(hebr_su_t10, hebrew_continuity__bridge_pidginized, suppression_requirement, 10, 0.34).
narrative_ontology:measurement(hebr_su_t20, hebrew_continuity__bridge_pidginized, suppression_requirement, 20, 0.38).
narrative_ontology:measurement(hebr_su_t30, hebrew_continuity__bridge_pidginized, suppression_requirement, 30, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hebrew_continuity__bridge_pidginized, information_standard).
narrative_ontology:affects_constraint(hebrew_continuity__bridge_pidginized, hebrew_continuity__liturgical_preservation).
narrative_ontology:affects_constraint(hebrew_continuity__bridge_pidginized, hebrew_continuity__native_generative).

% DUAL FORMULATION NOTE:
% Hebrew continuity decomposes into three readings sharing one kernel but locating continuity differently: preserved recitation and textual transmission, native intuition and daily use, or contact utility across the diaspora. This story is the bridge_pidginized reading; its extractiveness is assessed over the standing arrangement of diaspora Hebrew institutions and contact practice as this reading sees it, not over the arrangement the native or liturgical readings would describe.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
