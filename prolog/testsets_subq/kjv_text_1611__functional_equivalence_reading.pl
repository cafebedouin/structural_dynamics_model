% ============================================================================
% CONSTRAINT STORY: kjv_text_1611__functional_equivalence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kjv_text_1611__functional_equivalence_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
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
 *   constraint_id: kjv_text_1611__functional_equivalence_reading
 *   human_readable: Plural English Translation Registers under KJV Literary Inheritance
 *   domain: religious/textual-criticism
 *
 * SUMMARY:
 *   The constraint is the norm that English scripture is read across a
 *   plurality of translations: the 1611 text is kept as a literary,
 *   liturgical, and historical inheritance, while modern versions carry
 *   clarity and manuscript fidelity. No single text holds gate-keeping power.
 *   Authority is instead distributed across translation committees and the
 *   publishers, seminaries, and denominations that place their products, and
 *   the reader without the ancient languages depends on all of them at once.
 *   The arrangement genuinely coordinates differentiated reading purposes,
 *   and it simultaneously transfers money and interpretive authority to the
 *   seats that produce and sell the texts.
 *
 * KEY AGENTS:
 *   - translation_committees: agenda-setter and beneficiary (organized/constrained) â fix the wording and gain standing
 *   - bible_publishers: beneficiary and administrator (institutional/mobile) â hold copyrights and take the revenue
 *   - lay_readers_without_ancient_languages: primary payer (powerless/constrained) â receive clarity and bear unverifiability
 *   - common_text_congregations: payer (organized/constrained) â bear the fragmentation of shared wording
 *   - readers_without_purchasing_power: payer (powerless/trapped) â receive the oldest text because it is the free one
 *   - kjv_literary_and_liturgical_readers: beneficiary (moderate/mobile) â use the 1611 text for cadence and liturgy
 *   - seminary_credentialing_bodies: beneficiary (institutional/mobile) â credential translators and place the products
 *   - biblical_scholars_and_textual_critics: analytical observer (analytical/analytical) â supply and contest the manuscript warrant
 *   - non_anglophone_readers: excluded (powerless/constrained) â no voice in the Anglophone translation economy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kjv_text_1611__functional_equivalence_reading, 0.36).
domain_priors:suppression_score(kjv_text_1611__functional_equivalence_reading, 0.22).
domain_priors:theater_ratio(kjv_text_1611__functional_equivalence_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kjv_text_1611__functional_equivalence_reading, extractiveness, 0.36).
narrative_ontology:constraint_metric(kjv_text_1611__functional_equivalence_reading, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(kjv_text_1611__functional_equivalence_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kjv_text_1611__functional_equivalence_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(kjv_text_1611__functional_equivalence_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kjv_text_1611__functional_equivalence_reading, tangled_rope).
narrative_ontology:human_readable(kjv_text_1611__functional_equivalence_reading, "Plural English Translation Registers under KJV Literary Inheritance").
narrative_ontology:topic_domain(kjv_text_1611__functional_equivalence_reading, "religious/textual-criticism").

domain_priors:requires_active_enforcement(kjv_text_1611__functional_equivalence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kjv_text_1611__functional_equivalence_reading, '1a76c6fa-cc71-4c77-8de0-74d9014fcbc4').
narrative_ontology:cs_kernel_codification('1a76c6fa-cc71-4c77-8de0-74d9014fcbc4', fixed_text).
narrative_ontology:cs_authority_grounding('1a76c6fa-cc71-4c77-8de0-74d9014fcbc4', distributed).
narrative_ontology:cs_reading_relation('1a76c6fa-cc71-4c77-8de0-74d9014fcbc4', kjv_text_1611__exclusive_inspiration_reading, forecloses).
narrative_ontology:cs_reading_relation('1a76c6fa-cc71-4c77-8de0-74d9014fcbc4', kjv_text_1611__revisable_translation_reading, coexists_with).
narrative_ontology:cs_axiom('1a76c6fa-cc71-4c77-8de0-74d9014fcbc4', foundational, plural_translation_registers_serve_distinct_reading_purposes).
narrative_ontology:cs_axiom_status(plural_translation_registers_serve_distinct_reading_purposes, holdable).
narrative_ontology:cs_axiom_grounding('1a76c6fa-cc71-4c77-8de0-74d9014fcbc4', plural_translation_registers_serve_distinct_reading_purposes, instrumental).
narrative_ontology:cs_axiom('1a76c6fa-cc71-4c77-8de0-74d9014fcbc4', foundational, kjv_authority_is_literary_and_historical_not_doctrinal).
narrative_ontology:cs_axiom_status(kjv_authority_is_literary_and_historical_not_doctrinal, holdable).
narrative_ontology:cs_axiom_grounding('1a76c6fa-cc71-4c77-8de0-74d9014fcbc4', kjv_authority_is_literary_and_historical_not_doctrinal, conventional).
narrative_ontology:cs_reference_frame('1a76c6fa-cc71-4c77-8de0-74d9014fcbc4', plural_translation_registers).
narrative_ontology:cs_drift_state('1a76c6fa-cc71-4c77-8de0-74d9014fcbc4', contemporary_market_segmented_translation_landscape, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('1a76c6fa-cc71-4c77-8de0-74d9014fcbc4', '').
narrative_ontology:cs_kernel_id(kjv_text_1611__functional_equivalence_reading, kjv_text_1611).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kjv_text_1611__functional_equivalence_reading, bible_publishers).
narrative_ontology:constraint_beneficiary(kjv_text_1611__functional_equivalence_reading, translation_committees).
narrative_ontology:constraint_beneficiary(kjv_text_1611__functional_equivalence_reading, seminary_credentialing_bodies).
narrative_ontology:constraint_beneficiary(kjv_text_1611__functional_equivalence_reading, kjv_literary_and_liturgical_readers).
narrative_ontology:constraint_victim(kjv_text_1611__functional_equivalence_reading, lay_readers_without_ancient_languages).
narrative_ontology:constraint_victim(kjv_text_1611__functional_equivalence_reading, common_text_congregations).
narrative_ontology:constraint_victim(kjv_text_1611__functional_equivalence_reading, readers_without_purchasing_power).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(kjv_text_1611__functional_equivalence_reading, lay_readers_without_ancient_languages).
narrative_ontology:constraint_vindicates(kjv_text_1611__functional_equivalence_reading, vernacular_intelligibility_principle).
narrative_ontology:constraint_vindicates(kjv_text_1611__functional_equivalence_reading, manuscript_evidence_primacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Credentialed scholars who fix the wording of each English translation and defend it in introductions, footnotes, and committee reports. Their decisions become the text millions hear read aloud, and their standing in seminaries and denominations rises or falls with how the translation is received. They can leave one committee, but not the enterprise: their training, employment, and reputation are bound up with producing new English scriptures.
narrative_ontology:constraint_stakeholder(kjv_text_1611__functional_equivalence_reading, translation_committees, agenda_setter,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(kjv_text_1611__functional_equivalence_reading, translation_committees, beneficiary).

% Hold the copyrights, print runs, and marketing channels for modern translations, and negotiate the licensing that determines who may quote, adapt, or distribute them. Revenue arrives through segmented markets: study Bibles, devotional editions, church bulk purchases, curriculum tie-ins. They could redeploy capital to other books, but the scriptural line is a durable profit center, so they have every reason to keep many titles alive at once.
narrative_ontology:constraint_stakeholder(kjv_text_1611__functional_equivalence_reading, bible_publishers, beneficiary,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(kjv_text_1611__functional_equivalence_reading, bible_publishers, agenda_setter).

% Train and certify the translators, pastors, and teachers who decide which translation is suited to pulpit, study, or counsel. Their authority grows with the number of translations needing expert placement and with the complexity of comparing them. They are not tied to any single text and can reorient curricula quickly if a version falls out of favor.
narrative_ontology:constraint_stakeholder(kjv_text_1611__functional_equivalence_reading, seminary_credentialing_bodies, beneficiary,
    institutional, generational, mobile, national).

% Read scripture in English because Greek and Hebrew are out of reach. They gain intelligibility, but every doctrinal or devotional claim they meet has already been shaped by a committee they will never encounter, and they cannot check the shaping. Leaving means learning the ancient languages, which few can do, or trusting a different authority.
narrative_ontology:constraint_stakeholder(kjv_text_1611__functional_equivalence_reading, lay_readers_without_ancient_languages, payer,
    powerless, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(kjv_text_1611__functional_equivalence_reading, lay_readers_without_ancient_languages, beneficiary).

% Recite, memorize, and catechize from wording shared across generations. As translations multiply, that wording fragments: the verse a grandparent memorized no longer matches the one a child learns, and citation across congregations becomes harder. Their exit is constrained because they cannot simply settle on one text without cutting themselves off from the wider church.
narrative_ontology:constraint_stakeholder(kjv_text_1611__functional_equivalence_reading, common_text_congregations, payer,
    organized, generational, constrained, national).

% Cannot buy the newest or most scholarly translations and rely on public-domain texts, donated copies, or whatever their denomination supplies. What is free is frequently the oldest English text, so the clarity benefit of the arrangement reaches them last. Their exit is blocked by cost rather than by doctrine.
narrative_ontology:constraint_stakeholder(kjv_text_1611__functional_equivalence_reading, readers_without_purchasing_power, payer,
    powerless, biographical, trapped, global).

% Read and hear the 1611 text for its cadence, its place in English letters, and its liturgical familiarity, without treating it as the only English scripture. They can move between the KJV for sound and a modern version for sense, and they lose little if any particular modern translation is withdrawn.
narrative_ontology:constraint_stakeholder(kjv_text_1611__functional_equivalence_reading, kjv_literary_and_liturgical_readers, beneficiary,
    moderate, biographical, mobile, global).

% Reconstruct the manuscript evidence and assess whether a given translation represents it faithfully. They are neither paid by the arrangement nor bound to any single text; their work supplies the warrant that committees cite, and their critiques can sink a translation's reception.
narrative_ontology:constraint_stakeholder(kjv_text_1611__functional_equivalence_reading, biblical_scholars_and_textual_critics, observer,
    analytical, generational, analytical, global).

% Read scripture in languages other than English and have no voice in which English translations are produced, funded, or debated, although English-language scholarship and licensing shape much of what reaches them. They would object that the KJV-versus-modern-versions conversation is an Anglophone one, but they are not in the room.
narrative_ontology:constraint_stakeholder(kjv_text_1611__functional_equivalence_reading, non_anglophone_readers, excluded,
    powerless, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kjv_text_1611__functional_equivalence_reading, bible_publishers).
narrative_ontology:fixing_cost_class(kjv_text_1611__functional_equivalence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Puts one ancient text into English in several registers at once, so that public recitation, private comprehension, memorization, and manuscript-faithful study each use the form that fits it, and so that readers can cross-check one rendering against another.
% TRANSFER_FUNCTION: Moves interpretive authority and money together: purchase price and licensing fees flow from congregations and individual readers to publishers, while the authority to say what the text means flows from readers to translation committees and the seminaries that credential them.
% ABSENT_VOICES: Readers who cannot afford modern translations and readers who do not read English are absent from the decisions that allocate translation labor and licensing, and catechetical communities that depend on one shared wording are absent from the rooms where translations are commissioned. Each would weigh the arrangement differently, and none sits at the table.
% DISAPPEARANCE_RATIONALE: If the plural arrangement vanished overnight and one English text were reimposed, catechesis would re-consolidate around a single wording, publishers would lose segmented markets, seminaries would lose the placement function, and readers now served by clarity-register translations would lose comprehension. Reading would continue either way, but the institutions, revenues, and devotional habits organized around plurality would reorganize.
narrative_ontology:disappearance_verdict(kjv_text_1611__functional_equivalence_reading, world_rearranges).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kjv_text_1611__functional_equivalence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kjv_text_1611__functional_equivalence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(kjv_text_1611__functional_equivalence_reading, 0.36, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kjv_text_1611__functional_equivalence_reading_tests).
:- end_tests(kjv_text_1611__functional_equivalence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate at 0.36: the arrangement delivers real comprehension gains but routes them through copyrighted products and committees the reader cannot audit. Suppression is low at 0.22: no one is punished for reading the 1611 text or any other version, though licensing restricts reproduction and adaptation. Theater is moderate at 0.35: introductions, margin notes, and branding perform more warrant than the marginal difference among many translations actually delivers. Accessibility collapse is low at 0.30 because alternatives are abundant inside this reading: a reader may switch translations, use a parallel edition, or learn the languages. Resistance is moderate at 0.30, from communities that want one shared text and from readers who distrust market segmentation. The claim (tangled rope) and the metrics are authored independently: the claim states the structure I believe true, the metrics state what I believe describable, and the engine computes its own verdict from them. Both tracked metrics sit on one shared grid (1611, 1769, 1881, 1952, 1993, 2011, 2026) so no metric is sampled on a union with a scalar substituted at unwritten points.
 *
 * PERSPECTIVAL GAP:
 *   From the publisher's seat the arrangement looks like a service: capital funds translation and distribution, and the market rewards clarity. From the lay reader's seat the same arrangement looks like a transfer of authority, since the reader pays and still cannot check. From the common-text congregation's seat it looks like a loss, because the shared wording that made memorization communal is dissolving. The engine computes these seats from power, exit, and role data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries carry low d: publishers, committees, credentialing bodies, and KJV literary readers are subsidized by revenue, status, or aesthetic access, and their exits are mobile or portable. Victims carry high d: lay readers without the ancient languages and readers without purchasing power have constrained or trapped exits and cannot verify what they receive; common-text congregations have organized power but constrained exit, so their d sits high yet below the trapped readers. Non-Anglophone readers are excluded rather than positioned, and the scholars occupy the analytical seat at near-symmetric d.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification matters because the coordinating surface is genuine: differentiated registers do solve real reading problems, and a pure-extraction label would misdescribe the comprehension gain. But the coordinating surface also carries the transfer, in copyright, credentialing, and unverifiable authority. Reading it as a plain coordination mechanism would hide the transfer; reading it as pure extraction would hide the coordination. The copyright omega records where the two could separate: if the extraction is publisher-side rather than inherent to pluralism, this story decomposes into a coordination story about pluralism plus a narrower extraction story about licensing.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the kjv_text_1611 kernel does this story model, and what would the sibling readings change structurally?',
    'Place all three readings'' stories side by side in the constraint family and compare their extractiveness, beneficiary and victim sets, and authority grounding.',
    'If the kernel is better modeled as one constraint with an observer axis, the separation between readings collapses and the family decomposition is wrong.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Committer structure: this story instantiates the functional_equivalence_reading of the kjv_text_1611 kernel; siblings are exclusive_inspiration_reading and revisable_translation_reading.').

omega_variable(
    copyright_rent_vs_mission_cost,
    'Do modern-translation copyrights take more from readers than the coordination benefit those translations deliver?',
    'Compare translation prices, license terms, and free-distribution programs against measured comprehension gains across reading levels.',
    'If rents dominate, the extractiveness is publisher-side rather than inherent to pluralism, and this story decomposes into a coordination story about pluralism plus a narrower extraction story about licensing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(copyright_rent_vs_mission_cost, empirical, 'Whether the extraction lives in pluralism itself or in the copyright layer around it.').

omega_variable(
    verification_relocation,
    'Does pluralism reduce unverifiability, or only relocate it from one text to many credentialed committees?',
    'Measure lay readers'' ability to check translation claims against interlinear and parallel resources, and test whether multiple witnesses improve or confuse verification.',
    'If unverifiability relocates rather than shrinks, the accessibility gain is smaller than the reading claims and the suppression figure is understated.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(verification_relocation, empirical, 'Whether many translations increase verifiability or only redistribute it.').

omega_variable(
    common_text_loss_weight,
    'Does losing a shared memorized text cost more than the clarity gain is worth?',
    'Compare catechetical retention and cross-generational recitation in single-text and multi-text communities.',
    'If common-text loss dominates, the coordination benefit is overstated and the common-text congregations are the primary seat rather than a residual one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(common_text_loss_weight, preference, 'How to weight communal recitation against individual comprehension.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kjv_text_1611__functional_equivalence_reading, 1611, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(kjv__tr_t1611, kjv_text_1611__functional_equivalence_reading, theater_ratio, 1611, 0.06).
narrative_ontology:measurement(kjv__tr_t1769, kjv_text_1611__functional_equivalence_reading, theater_ratio, 1769, 0.08).
narrative_ontology:measurement(kjv__tr_t1881, kjv_text_1611__functional_equivalence_reading, theater_ratio, 1881, 0.14).
narrative_ontology:measurement(kjv__tr_t1952, kjv_text_1611__functional_equivalence_reading, theater_ratio, 1952, 0.22).
narrative_ontology:measurement(kjv__tr_t1993, kjv_text_1611__functional_equivalence_reading, theater_ratio, 1993, 0.28).
narrative_ontology:measurement(kjv__tr_t2011, kjv_text_1611__functional_equivalence_reading, theater_ratio, 2011, 0.33).
narrative_ontology:measurement(kjv__tr_t2026, kjv_text_1611__functional_equivalence_reading, theater_ratio, 2026, 0.35).

% Extraction over time
narrative_ontology:measurement(kjv__be_t1611, kjv_text_1611__functional_equivalence_reading, base_extractiveness, 1611, 0.08).
narrative_ontology:measurement(kjv__be_t1769, kjv_text_1611__functional_equivalence_reading, base_extractiveness, 1769, 0.1).
narrative_ontology:measurement(kjv__be_t1881, kjv_text_1611__functional_equivalence_reading, base_extractiveness, 1881, 0.2).
narrative_ontology:measurement(kjv__be_t1952, kjv_text_1611__functional_equivalence_reading, base_extractiveness, 1952, 0.28).
narrative_ontology:measurement(kjv__be_t1993, kjv_text_1611__functional_equivalence_reading, base_extractiveness, 1993, 0.32).
narrative_ontology:measurement(kjv__be_t2011, kjv_text_1611__functional_equivalence_reading, base_extractiveness, 2011, 0.35).
narrative_ontology:measurement(kjv__be_t2026, kjv_text_1611__functional_equivalence_reading, base_extractiveness, 2026, 0.36).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(kjv_text_1611__functional_equivalence_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kjv_text_1611__functional_equivalence_reading, information_standard).
narrative_ontology:affects_constraint(kjv_text_1611__functional_equivalence_reading, kjv_text_1611__exclusive_inspiration_reading).
narrative_ontology:affects_constraint(kjv_text_1611__functional_equivalence_reading, kjv_text_1611__revisable_translation_reading).

% DUAL FORMULATION NOTE:
% The kjv_text_1611 kernel is decomposed into three readings because the label 'the KJV' covers structurally distinct commitments: an exclusive-inspiration claim (single gate-keeping text), a functional-equivalence claim (plural registers), and a revisable-translation claim (improvable text). Each has its own extractiveness, beneficiary set, and authority grounding; they are linked as a family rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
