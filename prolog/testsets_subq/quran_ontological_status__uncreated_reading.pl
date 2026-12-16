% ============================================================================
% CONSTRAINT STORY: quran_ontological_status__uncreated_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_quran_ontological_status__uncreated_reading, []).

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
 *   constraint_id: quran_ontological_status__uncreated_reading
 *   human_readable: Qur'an as Uncreated Eternal Divine Speech (kalam Allah qadim)
 *   domain: theological/hermeneutic/political
 *
 * SUMMARY:
 *   The Qur'an's ontological status was the central doctrinal dispute of
 *   early Islamic theology: is God's speech an eternal attribute of His
 *   essence, or a created act? This constraint instantiates the uncreated
 *   reading (kalam Allah qadim): revelation is an ontic given coeternal with
 *   God, not a temporal artifact, and the text's authority is therefore
 *   independent of any created authority that might claim to adjudicate it.
 *   It is one of three declared readings of the quran_ontological_status
 *   kernel; the contest is not described inside this constraint (Rule 1), and
 *   the committer structure is routed to the omega variables below. The
 *   doctrine's coordination function is real (a shared unappealable referent
 *   for law, liturgy, and doctrine across empires) and so is its extraction
 *   (a credentialed custodian class whose interpretive monopoly is enforced
 *   by heresy proceedings, censorship, and state patronage). Claim and
 *   metrics are authored independently: the claim is tangled_rope, and the
 *   metrics describe a hybrid structure whose suppression spikes at specific
 *   enforcement junctures rather than holding constant.
 *
 * KEY AGENTS:
 *   - traditionalist_ulema: agenda setter (institutional/constrained) - administers the doctrine and holds interpretive custody
 *   - athari_scholarly_networks: beneficiary (organized/identity_locked) - strongest form of the doctrine; constituted by it
 *   - political_patrons_of_orthodoxy: beneficiary + agenda setter (institutional/arbitrage) - collects legitimacy from custodianship
 *   - lay_literalist_believers: beneficiary + payer (organized/constrained) - receives certainty, pays in submission of judgment
 *   - mutazili_rational_theologians: payer (moderate/constrained) - bears heresy charges and censorship
 *   - metaphorical_interpreters: payer (moderate/constrained) - bears accusations of unbelief and periodic persecution
 *   - textual_reform_movements: payer (moderate/constrained) - bears unbelief charges while claiming Muslim identity
 *   - historical_critical_quran_scholars: excluded (moderate/mobile) - no standing in the conversation the doctrine governs
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quran_ontological_status__uncreated_reading, 0.55).
domain_priors:suppression_score(quran_ontological_status__uncreated_reading, 0.6).
domain_priors:theater_ratio(quran_ontological_status__uncreated_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quran_ontological_status__uncreated_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(quran_ontological_status__uncreated_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(quran_ontological_status__uncreated_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quran_ontological_status__uncreated_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(quran_ontological_status__uncreated_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quran_ontological_status__uncreated_reading, tangled_rope).
narrative_ontology:human_readable(quran_ontological_status__uncreated_reading, "Qur'an as Uncreated Eternal Divine Speech (kalam Allah qadim)").
narrative_ontology:topic_domain(quran_ontological_status__uncreated_reading, "theological/hermeneutic/political").

domain_priors:requires_active_enforcement(quran_ontological_status__uncreated_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quran_ontological_status__uncreated_reading, 'c8ca382d-52ce-4ec1-8868-e92b100127f2').
narrative_ontology:cs_kernel_codification('c8ca382d-52ce-4ec1-8868-e92b100127f2', fixed_text).
narrative_ontology:cs_authority_grounding('c8ca382d-52ce-4ec1-8868-e92b100127f2', lineage).
narrative_ontology:cs_interpretation_layer_present('c8ca382d-52ce-4ec1-8868-e92b100127f2').
narrative_ontology:cs_reading_relation('c8ca382d-52ce-4ec1-8868-e92b100127f2', quran_ontological_status__created_reading, forecloses).
narrative_ontology:cs_reading_relation('c8ca382d-52ce-4ec1-8868-e92b100127f2', quran_ontological_status__state_enforced_creation_reading, influences).
narrative_ontology:cs_axiom('c8ca382d-52ce-4ec1-8868-e92b100127f2', foundational, divine_speech_is_essential_attribute).
narrative_ontology:cs_axiom_status(divine_speech_is_essential_attribute, holdable).
narrative_ontology:cs_axiom_grounding('c8ca382d-52ce-4ec1-8868-e92b100127f2', divine_speech_is_essential_attribute, theological).
narrative_ontology:cs_axiom('c8ca382d-52ce-4ec1-8868-e92b100127f2', secondary, quranic_authority_admits_no_contingent_reinterpretation).
narrative_ontology:cs_axiom_status(quranic_authority_admits_no_contingent_reinterpretation, holdable).
narrative_ontology:cs_axiom_grounding('c8ca382d-52ce-4ec1-8868-e92b100127f2', quranic_authority_admits_no_contingent_reinterpretation, deontological).
narrative_ontology:cs_reference_frame('c8ca382d-52ce-4ec1-8868-e92b100127f2', salaf_affirmation_of_uncreated_speech).
narrative_ontology:cs_drift_state('c8ca382d-52ce-4ec1-8868-e92b100127f2', contemporary_historicist_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('c8ca382d-52ce-4ec1-8868-e92b100127f2', '').
narrative_ontology:cs_kernel_id(quran_ontological_status__uncreated_reading, quran_ontological_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quran_ontological_status__uncreated_reading, traditionalist_ulema).
narrative_ontology:constraint_beneficiary(quran_ontological_status__uncreated_reading, athari_scholarly_networks).
narrative_ontology:constraint_beneficiary(quran_ontological_status__uncreated_reading, political_patrons_of_orthodoxy).
narrative_ontology:constraint_beneficiary(quran_ontological_status__uncreated_reading, lay_literalist_believers).
narrative_ontology:constraint_victim(quran_ontological_status__uncreated_reading, mutazili_rational_theologians).
narrative_ontology:constraint_victim(quran_ontological_status__uncreated_reading, metaphorical_interpreters).
narrative_ontology:constraint_victim(quran_ontological_status__uncreated_reading, textual_reform_movements).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(quran_ontological_status__uncreated_reading, lay_literalist_believers).
narrative_ontology:constraint_vindicates(quran_ontological_status__uncreated_reading, scriptural_authority_independent_of_temporal_power).
narrative_ontology:constraint_vindicates(quran_ontological_status__uncreated_reading, fixed_divine_meaning_thesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The credentialed custodians of the text and its authorized readings: muftis, qadis, madrasa teachers, and the scholarly families that staff the institutions the doctrine underwrites. Their standing rests on being able to say what the text means without conceding that the meaning is a human artifact. They administer the doctrine, pronounce on heresy, and control the endowments, courts, and schools that follow from it. Leaving it would cost them their office, their students, and in some jurisdictions their liberty.
narrative_ontology:constraint_stakeholder(quran_ontological_status__uncreated_reading, traditionalist_ulema, agenda_setter,
    institutional, generational, constrained, global).

% Hanbali and Salafi scholars who hold the strongest form of the doctrine: not merely that an eternal attribute underlies the text but that the recited and written Qur'an is uncreated. They are the sharpest beneficiaries, because the strong form leaves no created remainder for a rationalist hermeneutic to occupy. Their scholarship is constituted by the doctrine; one who abandoned it would lose not only employment but the self-understanding of the work.
narrative_ontology:constraint_stakeholder(quran_ontological_status__uncreated_reading, athari_scholarly_networks, beneficiary,
    organized, generational, identity_locked, global).

% Caliphs, sultans, and modern states that claim custodianship of the holy text. They fund the scholars, print and distribute the mushaf, enforce blasphemy and apostasy law, and draw legitimacy from being guardians of an unalterable revelation. Their relation to the doctrine is instrumental and mobile: the Abbasid state sponsored createdness and then reversed itself within a generation without ceasing to be a state, and modern states reposition around religious authority the same way.
narrative_ontology:constraint_stakeholder(quran_ontological_status__uncreated_reading, political_patrons_of_orthodoxy, beneficiary,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(quran_ontological_status__uncreated_reading, political_patrons_of_orthodoxy, agenda_setter).

% Ordinary adherents who receive from the doctrine a text whose meaning is not open to negotiation, and with it a stable framework for prayer, law, and communal identity. They gain certainty and belonging. They also pay: the doctrine forecloses public questions about the text's history that many believers privately hold, and it leaves them without independent standing to interpret in matters where the scholars speak for the text.
narrative_ontology:constraint_stakeholder(quran_ontological_status__uncreated_reading, lay_literalist_believers, beneficiary,
    organized, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(quran_ontological_status__uncreated_reading, lay_literalist_believers, payer).

% Theologians who hold that divine speech is a created act and that God's essence is beyond any temporal accompaniment. They bear the doctrine's costs directly: works censored or burned, teaching banned, persons liable to prosecution in several periods. The inquisition that once favored them was reversed within a generation, and the reversal fixed them as the paradigm of heresy for the tradition that followed.
narrative_ontology:constraint_stakeholder(quran_ontological_status__uncreated_reading, mutazili_rational_theologians, payer,
    moderate, biographical, constrained, regional).

% Exegetes who read the text allegorically or as a sign-system pointing beyond its literal sense: philosophers, esoteric Sufis, Isma'ili and other batini readers. They need the text's meaning to be elastic, and an uncreated fixed speech resists that. They face accusations of unbelief and periodic persecution; some were executed. Where they survive, they often profess the doctrine publicly while interpreting privately.
narrative_ontology:constraint_stakeholder(quran_ontological_status__uncreated_reading, metaphorical_interpreters, payer,
    moderate, biographical, constrained, regional).

% Modernists, Quranists, and egalitarian exegetes who argue that the text's authority can survive a historical account of its composition. They need the doctrine's grip loosened but remain inside the community it defines, so they bear charges of unbelief from the scholars while continuing to claim Muslim identity. Their cost is social and professional in most settings, bodily in some.
narrative_ontology:constraint_stakeholder(quran_ontological_status__uncreated_reading, textual_reform_movements, payer,
    moderate, biographical, constrained, national).

% Academic historians and philologists who treat the Qur'an as a contingent late antique artifact. They have the institutional freedom of secular universities but no standing in the community the doctrine governs: their conclusions are not admissible in the conversation about the text's status. They would object that the doctrine's premise is not discussable from inside, but they are kept outside by the terms of the conversation itself.
narrative_ontology:constraint_stakeholder(quran_ontological_status__uncreated_reading, historical_critical_quran_scholars, excluded,
    moderate, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(quran_ontological_status__uncreated_reading, traditionalist_ulema).
narrative_ontology:fixing_cost_class(quran_ontological_status__uncreated_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single unappealable referent for law, liturgy, and doctrine across generations and empires: if the text's authority is not contingent on any human author or interpreter, competing readers cannot dissolve the community's common standard. It also coordinates the transmission of prophetic authority, treating revelation as an ontic given to be received rather than a historical episode to be reconstructed.
% TRANSFER_FUNCTION: Moves interpretive authority over the sacred text, and the material perquisites that follow it (endowments, judicial posts, teaching positions, and the state's religious legitimacy), from a dispersed field of competing readers (rational theologians, allegorical exegetes, historians) to a credentialed custodian class and its political patrons.
% ABSENT_VOICES: The Mu'tazili theologian, the allegorical exegete, and the historical-critical scholar would all object that the doctrine fixes meaning by authority rather than by evidence; they are outside the conversation by its own terms, the first two historically by persecution and the third by institutional separation. Ordinary believers who privately hold historical questions about the text have no licensed outlet for them.
% DISAPPEARANCE_RATIONALE: If the doctrine vanished overnight, the authority structure of Islamic law, the madrasa economy, the legitimacy of states that claim custodianship of the mushaf, and the scholars' interpretive monopoly would all need to be reconstituted on a different basis. Ritual would shift too: the mushaf's unalterable status, the treatment of recitation as contact with the divine, and the legal force of the text would all become negotiable.
% FOUNDING_PROBLEM: The early community faced a crisis of authority: the text was copied, transmitted, and interpreted by humans, and if it were simply a created thing among other created things, the caliph or any other temporal power could claim the authority to adjudicate it. The doctrine was built to secure revelation's independence from temporal power: an uncreated text is answerable to no created authority.
% FOUNDING_PROBLEM_CORROBORATION: The traditionalist scholars attest that the problem is live: the text's transcendent status is still contested by historicism, and they read the inquisition as proof that createdness leads to state control of doctrine. Outside the beneficiary set, Mu'tazili and Shi'i theologians and secular historians of Islamic theology attest differently: they argue the matter was settled in the community's favor long ago and that the doctrine now underwrites a different arrangement, the scholarly-state alliance that followed the inquisition's failure. The status is thus attested mainly by parties with stakes in the answer.
narrative_ontology:disappearance_verdict(quran_ontological_status__uncreated_reading, world_rearranges).
narrative_ontology:founding_problem_status(quran_ontological_status__uncreated_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quran_ontological_status__uncreated_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quran_ontological_status__uncreated_reading, 'none', 1).
narrative_ontology:epsilon_provenance(quran_ontological_status__uncreated_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quran_ontological_status__uncreated_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(quran_ontological_status__uncreated_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(quran_ontological_status__uncreated_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.55): the doctrine imposes a real interpretive cost but also delivers a real coordinating benefit, and most governed agents receive more than they lose. Suppression is higher (0.60) because the doctrine's persistence in its strong form has depended on coercive enforcement at specific junctures (the inquisition and its reversal, post-Mongol heresy campaigns, modern blasphemy law), even though ordinary operation is by socialization rather than force. Theater ratio is moderate-low (0.38): creed formulations and public disputation have a performative dimension, but the doctrine does substantive work in grounding legal authority. The measurement series run on one shared schematic grid (0 = c. 700 CE, 1300 = c. 2000 CE); the suppression series tracks enforcement-capacity change rather than extraction alone, which is why it oscillates while extractiveness rises and plateaus.
 *
 * PERSPECTIVAL GAP:
 *   The payer seats and the beneficiary seats should compute differently: from the scholars' seat the doctrine is custody of a sacred given that protects the community from dissolution; from the Mu'tazili or allegorical seat the same structure is an enforced interpretive monopoly that decides in advance which readings are admissible. The state patron sits between, collecting legitimacy while being constrained by the class it funds. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The scholars and the Athari networks are beneficiaries: they collect authority and material perquisites, and their exit is constrained or identity-locked, so d sits toward the beneficiary end. Political patrons are beneficiaries with mobile, arbitrage-grade exit, which places them near the beneficiary end despite being constrained by the same scholars they fund. Mu'tazili theologians, allegorical exegetes, and reform movements are targets: they bear the costs (censorship, heresy charges, exclusion) with constrained exit, so d sits toward the target end. Lay believers are mixed: they receive certainty and belonging but pay in submission of judgment, so they sit near symmetric.
 *
 * MANDATROPHY ANALYSIS:
 *   Has the doctrine outlived the problem it was built to solve? The coordination function (a canonical referent no temporal power can unilaterally revise) is arguably still live, since any community organized around a text needs some account of why the text binds. The extraction is not separable from it: the same claim that secures the text against the caliph also secures the scholars' monopoly over its meaning. Reading it as pure coordination would mislabel that monopoly as a mere cost of unity; reading it as pure extraction would deny the genuine service it renders to ordinary believers, who do receive a stable sacred order. The hybrid classification keeps both facts in view and leaves the mandatrophy question to the engine's drift detection rather than settling it by authorial fiat.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the readings of the quran_ontological_status kernel located, and what would the sibling readings change structurally?',
    'Compare this story''s structural data with created_reading and state_enforced_creation_reading: the created reading inverts the beneficiary set (rational theologians gain, traditionalists pay) and relocates extractiveness from interpretive custody to state coercion; the state-enforced reading adds the inquisition apparatus as the primary extraction surface.',
    'If the disagreement is located in the ontological predicate alone, the readings differ in directionality but share an enforcement structure; if it is located in the enforcement structure, they are different constraints in kind rather than doctrinal variants.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the kernel disagreement is located and what the sibling readings would structurally change.').

omega_variable(
    uncreatedness_scope_attribute_or_instantiation,
    'Is uncreatedness predicated of the eternal attribute alone (Ash''ari and Maturidi formulations) or of the recited and written text as well (Athari formulations)?',
    'Close reading of creed formulations and of the Hanbali-Ash''ari polemics: whether recited letters and written copies are affirmed uncreated or explicitly declared created.',
    'If uncreatedness covers the recited and written text, no created remainder is left for a rationalist hermeneutic to occupy and custodial authority over physical copies and recitation is maximized; if it covers only the attribute, a created envelope remains (human recitation, ink, interpretation) where metaphorical and historical readings survive.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(uncreatedness_scope_attribute_or_instantiation, conceptual, 'Scope of uncreatedness: eternal attribute only, or the instantiated text too.').

omega_variable(
    ontic_status_naturalness,
    'Is the uncreated status of divine speech a mind-independent fact about God''s attributes, or a human theological construction that serves the authority structure maintaining it?',
    'Not empirically resolvable from inside the framework: compare the doctrine''s historical formation (the inquisition crisis, creed formulations) with its claimed eternal warrant; an answer depends on prior theological commitment.',
    'If it is a fact, the constraint behaves like a natural limit and the beneficiary structure is incidental; if it is a construction, the beneficiary structure is load-bearing and the constraint is a hybrid of coordination and extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ontic_status_naturalness, conceptual, 'Whether the doctrine is an ontic fact or a maintained construction.').

omega_variable(
    suppression_mechanism_internalized_or_structural,
    'Is the suppression this doctrine exercises structural (enforcement, censorship, legal penalty) or internalized (the believer''s fear of doubt, the felt impossibility of holding the text as a historical artifact)?',
    'Post-exit trajectories and survey evidence: whether believers who leave the doctrine''s institutional reach continue to experience the prohibition on doubt, and whether the felt constraint persists where legal enforcement is absent.',
    'If internalized, effective suppression is higher than the structural measure and the constraint would persist even if state enforcement were removed; if structural, removing enforcement would substantially relax it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_internalized_or_structural, empirical, 'Structural vs internalized suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quran_ontological_status__uncreated_reading, 0, 1300).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qura_tr_t0, quran_ontological_status__uncreated_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(qura_tr_t200, quran_ontological_status__uncreated_reading, theater_ratio, 200, 0.28).
narrative_ontology:measurement(qura_tr_t400, quran_ontological_status__uncreated_reading, theater_ratio, 400, 0.32).
narrative_ontology:measurement(qura_tr_t600, quran_ontological_status__uncreated_reading, theater_ratio, 600, 0.36).
narrative_ontology:measurement(qura_tr_t800, quran_ontological_status__uncreated_reading, theater_ratio, 800, 0.42).
narrative_ontology:measurement(qura_tr_t1000, quran_ontological_status__uncreated_reading, theater_ratio, 1000, 0.44).
narrative_ontology:measurement(qura_tr_t1150, quran_ontological_status__uncreated_reading, theater_ratio, 1150, 0.4).
narrative_ontology:measurement(qura_tr_t1300, quran_ontological_status__uncreated_reading, theater_ratio, 1300, 0.38).

% Extraction over time
narrative_ontology:measurement(qura_be_t0, quran_ontological_status__uncreated_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(qura_be_t200, quran_ontological_status__uncreated_reading, base_extractiveness, 200, 0.42).
narrative_ontology:measurement(qura_be_t400, quran_ontological_status__uncreated_reading, base_extractiveness, 400, 0.5).
narrative_ontology:measurement(qura_be_t600, quran_ontological_status__uncreated_reading, base_extractiveness, 600, 0.55).
narrative_ontology:measurement(qura_be_t800, quran_ontological_status__uncreated_reading, base_extractiveness, 800, 0.58).
narrative_ontology:measurement(qura_be_t1000, quran_ontological_status__uncreated_reading, base_extractiveness, 1000, 0.58).
narrative_ontology:measurement(qura_be_t1150, quran_ontological_status__uncreated_reading, base_extractiveness, 1150, 0.56).
narrative_ontology:measurement(qura_be_t1300, quran_ontological_status__uncreated_reading, base_extractiveness, 1300, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(qura_su_t0, quran_ontological_status__uncreated_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(qura_su_t200, quran_ontological_status__uncreated_reading, suppression_requirement, 200, 0.62).
narrative_ontology:measurement(qura_su_t400, quran_ontological_status__uncreated_reading, suppression_requirement, 400, 0.55).
narrative_ontology:measurement(qura_su_t600, quran_ontological_status__uncreated_reading, suppression_requirement, 600, 0.55).
narrative_ontology:measurement(qura_su_t800, quran_ontological_status__uncreated_reading, suppression_requirement, 800, 0.62).
narrative_ontology:measurement(qura_su_t1000, quran_ontological_status__uncreated_reading, suppression_requirement, 1000, 0.6).
narrative_ontology:measurement(qura_su_t1150, quran_ontological_status__uncreated_reading, suppression_requirement, 1150, 0.55).
narrative_ontology:measurement(qura_su_t1300, quran_ontological_status__uncreated_reading, suppression_requirement, 1300, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quran_ontological_status__uncreated_reading, identity_coordination).
narrative_ontology:affects_constraint(quran_ontological_status__uncreated_reading, quran_ontological_status__created_reading).
narrative_ontology:affects_constraint(quran_ontological_status__uncreated_reading, quran_ontological_status__state_enforced_creation_reading).

% DUAL FORMULATION NOTE:
% This constraint is one reading of the quran_ontological_status kernel. The kernel decomposes into three readings sharing one object (the Qur'an's ontic status) but differing in where authority over the text is located: an eternal attribute (uncreated_reading), a created act (created_reading), or a state-enforced doctrinal settlement (state_enforced_creation_reading). Extractiveness differs across them: the uncreated reading's extraction runs through interpretive custody, the created reading's through the state's coercive imposition of a minority doctrine, and the state-enforced reading's through the inquisition apparatus itself.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
