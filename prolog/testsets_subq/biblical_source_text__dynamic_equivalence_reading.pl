% ============================================================================
% CONSTRAINT STORY: biblical_source_text__dynamic_equivalence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_biblical_source_text__dynamic_equivalence_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: biblical_source_text__dynamic_equivalence_reading
 *   human_readable: Dynamic-Equivalence Reading of the Biblical Source Text (Meaning-Based Translation Authority)
 *   domain: religious/textual_authority
 *
 * SUMMARY:
 *   This constraint is the dynamic-equivalence reading of the biblical source
 *   text: the position that a translation's fidelity is measured by the
 *   target audience's comprehension and response rather than by
 *   correspondence to source-language form, with structural fidelity
 *   subordinated to intelligibility and to the pastoral mission of making
 *   scripture available in every language. The reading is an institutional
 *   arrangement, not only a theory: agencies administer briefs and budgets,
 *   consultants review drafts, communities test them, and the resulting
 *   editions carry copyright and doctrinal approval. Its coordination
 *   function is genuine (an ancient multilingual text becomes usable by
 *   communities with no source-language access); its asymmetric side is
 *   equally structural (interpretive authority, textual granularity, and
 *   liturgical continuity move away from source-side custodians toward
 *   agencies and target audiences). Per the Îµ-invariance principle this is
 *   one reading of the kernel `biblical_source_text` with one Îµ; it does not
 *   describe the rival readings inside itself. The sibling readings are
 *   separate constraints with their own Îµ: a formal-equivalence reading
 *   would assess the same standing arrangement as suppressing source form,
 *   while a critical-reconstructive reading would assess it as translating a
 *   text whose basis is not yet settled.
 *
 * KEY AGENTS:
 *   - translation_agency_administrators: Agenda setter and institutional seat (institutional/constrained) â sets briefs, approves texts, controls funding and distribution
 *   - lay_readers: Primary beneficiary (moderate/constrained) â receives intelligible text, bounded by upstream choices
 *   - missionary_translators: Beneficiary and operational agenda setter (moderate/constrained) â performs the method, credentialed by the agency
 *   - oral_preference_communities: Trapped beneficiary (powerless/trapped) â no alternative text exists in their language
 *   - source_language_scholars: Target (moderate/constrained) â the textual granularity they study is transferred away from the published product
 *   - liturgical_heritage_communities: Target (organized/constrained) â inherited wording revised without their participation
 *   - local_church_leaders: Excluded seat (organized/constrained) â consulted in testing, absent from methodology and budget decisions
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(biblical_source_text__dynamic_equivalence_reading, 0.48).
domain_priors:suppression_score(biblical_source_text__dynamic_equivalence_reading, 0.55).
domain_priors:theater_ratio(biblical_source_text__dynamic_equivalence_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(biblical_source_text__dynamic_equivalence_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(biblical_source_text__dynamic_equivalence_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(biblical_source_text__dynamic_equivalence_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(biblical_source_text__dynamic_equivalence_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(biblical_source_text__dynamic_equivalence_reading, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(biblical_source_text__dynamic_equivalence_reading, tangled_rope).
narrative_ontology:human_readable(biblical_source_text__dynamic_equivalence_reading, "Dynamic-Equivalence Reading of the Biblical Source Text (Meaning-Based Translation Authority)").
narrative_ontology:topic_domain(biblical_source_text__dynamic_equivalence_reading, "religious/textual_authority").

domain_priors:requires_active_enforcement(biblical_source_text__dynamic_equivalence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(biblical_source_text__dynamic_equivalence_reading, 'd2aa84fb-a921-4755-b7d6-94850e97c2fb').
narrative_ontology:cs_kernel_codification('d2aa84fb-a921-4755-b7d6-94850e97c2fb', fixed_text).
narrative_ontology:cs_authority_grounding('d2aa84fb-a921-4755-b7d6-94850e97c2fb', practice).
narrative_ontology:cs_interpretation_layer_present('d2aa84fb-a921-4755-b7d6-94850e97c2fb').
narrative_ontology:cs_reading_relation('d2aa84fb-a921-4755-b7d6-94850e97c2fb', biblical_source_text__formal_equivalence_reading, influences).
narrative_ontology:cs_reading_relation('d2aa84fb-a921-4755-b7d6-94850e97c2fb', biblical_source_text__critical_reconstructive_reading, coexists_with).
narrative_ontology:cs_axiom('d2aa84fb-a921-4755-b7d6-94850e97c2fb', foundational, communicative_effect_is_the_measure_of_fidelity).
narrative_ontology:cs_axiom_status(communicative_effect_is_the_measure_of_fidelity, holdable).
narrative_ontology:cs_axiom_grounding('d2aa84fb-a921-4755-b7d6-94850e97c2fb', communicative_effect_is_the_measure_of_fidelity, instrumental).
narrative_ontology:cs_axiom('d2aa84fb-a921-4755-b7d6-94850e97c2fb', foundational, meaning_is_separable_from_source_form).
narrative_ontology:cs_axiom_status(meaning_is_separable_from_source_form, holdable).
narrative_ontology:cs_axiom_grounding('d2aa84fb-a921-4755-b7d6-94850e97c2fb', meaning_is_separable_from_source_form, empirically_contingent).
narrative_ontology:cs_reference_frame('d2aa84fb-a921-4755-b7d6-94850e97c2fb', communicative_intelligibility_primacy).
narrative_ontology:cs_drift_state('d2aa84fb-a921-4755-b7d6-94850e97c2fb', contemporary_cognitive_and_postcolonial_critique, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('d2aa84fb-a921-4755-b7d6-94850e97c2fb', '').
narrative_ontology:cs_kernel_id(biblical_source_text__dynamic_equivalence_reading, biblical_source_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(biblical_source_text__dynamic_equivalence_reading, lay_readers).
narrative_ontology:constraint_beneficiary(biblical_source_text__dynamic_equivalence_reading, missionary_translators).
narrative_ontology:constraint_beneficiary(biblical_source_text__dynamic_equivalence_reading, oral_preference_communities).
narrative_ontology:constraint_victim(biblical_source_text__dynamic_equivalence_reading, source_language_scholars).
narrative_ontology:constraint_victim(biblical_source_text__dynamic_equivalence_reading, liturgical_heritage_communities).
narrative_ontology:constraint_vindicates(biblical_source_text__dynamic_equivalence_reading, vernacular_scripture_access_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Set the translation brief, hire and approve translators and consultants, decide which manuscripts reach publication, and attach study notes and doctrinal review to editions. They raise funds from churches and foundations, hold distribution rights over many editions, and defend the method in ecumenical and academic settings. Abandoning the method would mean writing off funded projects and donor relationships; course correction is possible but slow and administratively costly.
narrative_ontology:constraint_stakeholder(biblical_source_text__dynamic_equivalence_reading, translation_agency_administrators, agenda_setter,
    institutional, generational, constrained, global).

% Encounter scripture in worship, devotional reading, and study groups in their own language and register. They receive a text they can follow without training in Hebrew, Aramaic, or Greek, and their understanding is bounded by choices made upstream. They can usually switch among several published editions, but not to editions that do not exist in their language.
narrative_ontology:constraint_stakeholder(biblical_source_text__dynamic_equivalence_reading, lay_readers, beneficiary,
    moderate, biographical, constrained, global).

% Do the exegesis, drafting, and community testing, and experience the method as service to a community and as a controlled procedure with review gates. Their professional standing, funding, and career path depend on agency approval of both method and product. Leaving for a different method means leaving the credentialing system that employs them.
narrative_ontology:constraint_stakeholder(biblical_source_text__dynamic_equivalence_reading, missionary_translators, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(biblical_source_text__dynamic_equivalence_reading, missionary_translators, agenda_setter).

% Have little or no scholarly access and often limited literacy; the meaning-based rendering is the only form in which they can hear the text at all. They receive it as their scripture, and their theological vocabulary is shaped by its word choices. There is no alternative text in their language to check it against.
narrative_ontology:constraint_stakeholder(biblical_source_text__dynamic_equivalence_reading, oral_preference_communities, beneficiary,
    powerless, immediate, trapped, local).

% Work from the Hebrew, Aramaic, and Greek text, tracking word-level patterns, rare forms, and syntactic structures that carry exegetical weight. The editions their students and congregations read compress or erase exactly those features, so their work must be re-explained from the source each time. They can publish critique and compare editions, but they cannot change the prevailing products.
narrative_ontology:constraint_stakeholder(biblical_source_text__dynamic_equivalence_reading, source_language_scholars, payer,
    moderate, biographical, constrained, global).

% Chant, recite, and memorize inherited textual forms whose rhythm and wording are tied to lectionaries and canticles. Revised meaning-based editions silently change the wording they have committed to memory, and the change is presented as an update rather than as a decision they took part in. Their exit is to keep older editions that become scarce, or to accept the new text.
narrative_ontology:constraint_stakeholder(biblical_source_text__dynamic_equivalence_reading, liturgical_heritage_communities, payer,
    organized, generational, constrained, national).

% Lead congregations in the regions where translations are produced. They are consulted during community testing but rarely sit on the boards that approve methodology or budgets, and they often object to particular vocabulary choices (terms for God, spirit, ancestors) decided upstream. Their power is local; their access to the commissioning conversation is limited.
narrative_ontology:constraint_stakeholder(biblical_source_text__dynamic_equivalence_reading, local_church_leaders, excluded,
    organized, generational, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(biblical_source_text__dynamic_equivalence_reading, translation_agency_administrators).
narrative_ontology:fixing_cost_class(biblical_source_text__dynamic_equivalence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Makes an ancient, multilingual text usable by communities with no access to its source languages: it pools linguistic labor, stabilizes a target-language register, and gives readers a shared text they can understand and discuss together.
% TRANSFER_FUNCTION: Moves interpretive authority and textual granularity from source-language specialists and liturgical custodians toward translation agencies and target-language audiences; donor money flows through agencies into translation and publication, and the product flows back to churches and readers.
% ABSENT_VOICES: Communities whose liturgical inheritance encodes the wording, and the scholars who track it, are consulted late or not at all; local church leaders who would object to specific God-language or ancestor terminology usually sit outside the boards that decide. Their objection appears in review notes, not in the decision.
% DISAPPEARANCE_RATIONALE: If the meaning-based norm and its institutional machinery vanished overnight, thousands of translation projects would reorganize, agencies would lose both their method and their fund-raising rationale, oral-preference communities would lose the only text they can hear, and seminaries would have to renegotiate how congregations read. The world rearranges around the accessibility gains and around the authority the arrangement carries.
% FOUNDING_PROBLEM: Missionary expansion into languages with no written scripture and no vernacular clergy: literal renderings produced texts ordinary hearers could not understand, and churches needed scripture in their own idiom quickly.
% FOUNDING_PROBLEM_CORROBORATION: Translation agencies attest the problem is live, citing remaining minority-language and oral-preference communities. Independent sociolinguistic work on comprehension, Global South theological educators, and source-language philologists attest that for many communities the problem is solved and the arrangement now persists through institutional expansion and methodological lock-in. No single body adjudicates the dispute.
narrative_ontology:disappearance_verdict(biblical_source_text__dynamic_equivalence_reading, world_rearranges).
narrative_ontology:founding_problem_status(biblical_source_text__dynamic_equivalence_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(biblical_source_text__dynamic_equivalence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(biblical_source_text__dynamic_equivalence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(biblical_source_text__dynamic_equivalence_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(biblical_source_text__dynamic_equivalence_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(biblical_source_text__dynamic_equivalence_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(biblical_source_text__dynamic_equivalence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   claimed_type is tangled_rope because the structure holds both a real coordination achievement and asymmetric transfer. The reading itself presents the practice as coordination: everyone gains when the text is understood. The metrics are authored independently of that claim and describe the hybrid as it operates: extractiveness 0.48 (moderate â source-side detail, liturgical continuity, and scholarly labor are transferred into target-side intelligibility); suppression 0.55 (publication gatekeeping, funding dependency, and the scarcity of alternative editions in many languages); theater 0.30 (quality attestations, committee review, and 'the original languages were consulted' procedures that do less than they appear); accessibility_collapse 0.42 (alternatives abound in major languages and are nearly absent in minority ones); resistance 0.48 (active philological and liturgical critique). The temporal series run on one shared grid (t = 0, 6, 12, 18, 24, 30) so every tracked metric is authored at every point: extraction accumulates as the apparatus becomes a market-dominant norm, and theater rises as methodological disputes are absorbed into procedural review.
 *
 * PERSPECTIVAL GAP:
 *   From the agencies' seat the arrangement is a coordination success they administer; from the source-language scholars' seat the same arrangement is an enforced vernacularization that discards what they can see in the text; from liturgical communities it is an unrequested revision of inherited wording; from oral-preference communities it is the only access there is. Same-level actors (lay readers, translators, scholars all at moderate power) diverge because their constraint-specific positions differ: translators hold operational authority but not ownership, scholars hold knowledge but not market reach, readers hold numbers but not decision rights. The engine computes these per-seat divergences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   lay_readers are beneficiaries (they receive intelligible text and are constrained rather than mobile, since editions are chosen upstream), so d sits near the beneficiary end. missionary_translators are beneficiaries whose careers are gated by the agency, so d is low but not zero. oral_preference_communities are beneficiaries with no alternative at all, which keeps d near the beneficiary end despite being powerless. source_language_scholars and liturgical_heritage_communities are targets whose relation to the text is overridden by the prevailing editions, so d is high. translation_agency_administrators are the structural beneficiary, but they are not free: they are bound to a methodology and donor base they did not select and cannot cheaply abandon, which is why the single override raises the institutional d from the derived beneficiary value (~0.15) to 0.30.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (vernacular intelligibility) is contested rather than dead: for many established-church contexts the accessibility problem is solved while the apparatus keeps expanding into further editions, study materials, and revision cycles; for minority-language and oral communities the problem remains live. The mismatch-only R5 consumer is the relevant check: a dead founding problem alongside a world_rearranges verdict would flag capture, whereas a contested status reports the dispute as it stands. Claiming tangled_rope rather than snare matters here: the coordination is real (readers genuinely gain), so what is measured is asymmetric transfer riding on a coordination function, not pure extraction wearing a coordination story. Claiming rope would be equally wrong: the transfer is concentrated and the alternatives are administratively foreclosed.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'What is the kernel `biblical_source_text` such that this is one reading of it, and where exactly do the sibling readings disagree?',
    'Compare the readings'' accounts of what the kernel IS: this reading takes it as the communicative event realizable in any language; formal_equivalence takes it as the source-language form; critical_reconstructive takes it as the recovered original. Adjudication would need a case where the three observably diverge (a passage whose reconstructed original is obscure, whose form is clear, and whose communicative intent is contested).',
    'If the kernel is the communicative event, this reading is the kernel''s primary authority and the others are auxiliary; if the kernel is the philological artifact, this reading is a downstream application subordinate to reconstruction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the three readings of biblical_source_text disagree.').

omega_variable(
    meaning_form_separability,
    'Is meaning actually separable from source-language form, or does form carry meaning that a meaning-based rendering cannot transfer?',
    'Cognitive-linguistic and oral-performance research plus comprehension testing: compare target-language readers'' inferences from a meaning-based rendering against the source text''s formal features (wordplay, acrostic, chiasm, legal formula).',
    'If form is meaning-bearing, the reading''s foundational axiom is substantially weakened and its measured extraction rises; if not, the loss of morphological precision is a real but bounded cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(meaning_form_separability, empirical, 'Whether the reading''s core premise (meaning over form) is empirically sound.').

omega_variable(
    audience_response_measurability,
    'Can ''equivalent response'' be measured without circularity, and who decides what response counts as equivalent?',
    'Independent comprehension and reception studies that do not rely on the translating agency''s own testing protocols; cross-edition comparison of reader inferences.',
    'If response cannot be measured independently, the fidelity criterion is administered entirely by the agencies, which pushes their directionality toward the target end and shifts the classification toward extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(audience_response_measurability, conceptual, 'Whether the fidelity criterion is independently measurable.').

omega_variable(
    mission_benefit_capture,
    'Do the gains of the meaning-based norm accrue to the readers and communities it serves, or to the agencies and publishing institutions that administer it?',
    'Audit of translation funding, copyright and distribution arrangements, and community participation in decision-making; comparison of pricing and control across agencies'' editions.',
    'If the gains are captured institutionally, the constraint sits nearer the extraction end and the receipt surface reads as a seat rather than diffuse reader benefit; if they reach readers, the coordination function dominates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mission_benefit_capture, empirical, 'Where the gains of the prevailing translation norm land.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(biblical_source_text__dynamic_equivalence_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bibl_tr_t0, biblical_source_text__dynamic_equivalence_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(bibl_tr_t6, biblical_source_text__dynamic_equivalence_reading, theater_ratio, 6, 0.15).
narrative_ontology:measurement(bibl_tr_t12, biblical_source_text__dynamic_equivalence_reading, theater_ratio, 12, 0.19).
narrative_ontology:measurement(bibl_tr_t18, biblical_source_text__dynamic_equivalence_reading, theater_ratio, 18, 0.23).
narrative_ontology:measurement(bibl_tr_t24, biblical_source_text__dynamic_equivalence_reading, theater_ratio, 24, 0.27).
narrative_ontology:measurement(bibl_tr_t30, biblical_source_text__dynamic_equivalence_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(bibl_be_t0, biblical_source_text__dynamic_equivalence_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(bibl_be_t6, biblical_source_text__dynamic_equivalence_reading, base_extractiveness, 6, 0.34).
narrative_ontology:measurement(bibl_be_t12, biblical_source_text__dynamic_equivalence_reading, base_extractiveness, 12, 0.39).
narrative_ontology:measurement(bibl_be_t18, biblical_source_text__dynamic_equivalence_reading, base_extractiveness, 18, 0.43).
narrative_ontology:measurement(bibl_be_t24, biblical_source_text__dynamic_equivalence_reading, base_extractiveness, 24, 0.46).
narrative_ontology:measurement(bibl_be_t30, biblical_source_text__dynamic_equivalence_reading, base_extractiveness, 30, 0.48).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(biblical_source_text__dynamic_equivalence_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(biblical_source_text__dynamic_equivalence_reading, information_standard).
narrative_ontology:affects_constraint(biblical_source_text__dynamic_equivalence_reading, biblical_source_text__formal_equivalence_reading).
narrative_ontology:affects_constraint(biblical_source_text__dynamic_equivalence_reading, biblical_source_text__critical_reconstructive_reading).

% DUAL FORMULATION NOTE:
% The kernel `biblical_source_text` decomposes into three structurally distinct constraints: this meaning-based reading (communicative event as kernel), the formal-equivalence reading (source form as kernel), and the critical-reconstructive reading (recovered original as kernel). They share a referent but not an Îµ: each assesses the standing arrangement of scriptural authority and translation by its own lights, so they are linked as a family rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(biblical_source_text__dynamic_equivalence_reading, institutional, 0.3).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
