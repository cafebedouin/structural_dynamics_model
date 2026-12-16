% ============================================================================
% CONSTRAINT STORY: hebrew_linguistic_life__liturgical_preservation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_linguistic_life__liturgical_preservation_reading, []).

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
 *   constraint_id: hebrew_linguistic_life__liturgical_preservation_reading
 *   human_readable: Secular Hebrew Vernacularization Regime (liturgical preservation reading)
 *   domain: sociolinguistics/religious_studies/nationalism
 *
 * SUMMARY:
 *   This story is the liturgical-preservation reading of the
 *   Hebrew-linguistic-life kernel: a language is alive when its sacred texts
 *   are continuously recited, studied, and transmitted in unbroken chain,
 *   regardless of vernacular use. The standing arrangement under contest is
 *   the secular-national Hebraization regime, the project that treated Hebrew
 *   as a language that had died and was revived as a spoken vernacular and
 *   that now administers the language through national institutions. The
 *   reading denies the death certificate, since the liturgical chain never
 *   broke, and reads the revival as appropriation: the sacred tongue's
 *   corpus, vocabulary, and prestige were moved into a secular vernacular,
 *   and the communities that carried the chain lost the authority to define
 *   the language. Extractiveness is authored for that standing arrangement as
 *   this reading sees it, not for the preservation chain the reading
 *   endorses. The sibling readings (native generational and marketplace
 *   pidgin) are separate constraints in the same kernel family, linked
 *   through network.affects_constraints.
 *
 * KEY AGENTS:
 *   - hebrew_language_academy: agenda setter (institutional/arbitrage) â administers the standards and the revival narrative
 *   - zionist_hebraist_pioneers: agenda setter (moderate/mobile) â built the school and dictionary apparatus before the state existed
 *   - british_mandate_administration: agenda setter (institutional/arbitrage) â made Hebrew an official language in 1922
 *   - hebrew_vernacular_speakers: beneficiary (organized/mobile) â collect the working language
 *   - religious_zionist_communities: beneficiary and payer (organized/mobile) â live in both registers
 *   - haredi_torah_communities: payer (organized/constrained) â lost custody of the language
 *   - liturgical_chain_specialists: payer (powerless/identity_locked) â carry the chain, bear the cost
 *   - sacred_tradition: payer, non-agent (powerless/trapped) â the corpus itself, harmed through its carriers
 *   - diaspora_liturgical_communities: excluded (organized/constrained) â kept the chain, had no seat
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_linguistic_life__liturgical_preservation_reading, 0.64).
domain_priors:suppression_score(hebrew_linguistic_life__liturgical_preservation_reading, 0.58).
domain_priors:theater_ratio(hebrew_linguistic_life__liturgical_preservation_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_linguistic_life__liturgical_preservation_reading, extractiveness, 0.64).
narrative_ontology:constraint_metric(hebrew_linguistic_life__liturgical_preservation_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(hebrew_linguistic_life__liturgical_preservation_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_linguistic_life__liturgical_preservation_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(hebrew_linguistic_life__liturgical_preservation_reading, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_linguistic_life__liturgical_preservation_reading, tangled_rope).
narrative_ontology:human_readable(hebrew_linguistic_life__liturgical_preservation_reading, "Secular Hebrew Vernacularization Regime (liturgical preservation reading)").
narrative_ontology:topic_domain(hebrew_linguistic_life__liturgical_preservation_reading, "sociolinguistics/religious_studies/nationalism").

domain_priors:requires_active_enforcement(hebrew_linguistic_life__liturgical_preservation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_linguistic_life__liturgical_preservation_reading, '98b1ccd0-066a-4aac-9c79-9b515be65120').
narrative_ontology:cs_kernel_codification('98b1ccd0-066a-4aac-9c79-9b515be65120', fixed_text).
narrative_ontology:cs_authority_grounding('98b1ccd0-066a-4aac-9c79-9b515be65120', lineage).
narrative_ontology:cs_interpretation_layer_present('98b1ccd0-066a-4aac-9c79-9b515be65120').
narrative_ontology:cs_reading_relation('98b1ccd0-066a-4aac-9c79-9b515be65120', hebrew_linguistic_life__native_generational_reading, forecloses).
narrative_ontology:cs_reading_relation('98b1ccd0-066a-4aac-9c79-9b515be65120', hebrew_linguistic_life__marketplace_pidgin_reading, coexists_with).
narrative_ontology:cs_axiom('98b1ccd0-066a-4aac-9c79-9b515be65120', foundational, sacred_transmission_constitutes_liveness).
narrative_ontology:cs_axiom_status(sacred_transmission_constitutes_liveness, holdable).
narrative_ontology:cs_axiom_grounding('98b1ccd0-066a-4aac-9c79-9b515be65120', sacred_transmission_constitutes_liveness, conventional).
narrative_ontology:cs_axiom('98b1ccd0-066a-4aac-9c79-9b515be65120', secondary, vernacularization_profanes_the_sacred_tongue).
narrative_ontology:cs_axiom_status(vernacularization_profanes_the_sacred_tongue, holdable).
narrative_ontology:cs_axiom_grounding('98b1ccd0-066a-4aac-9c79-9b515be65120', vernacularization_profanes_the_sacred_tongue, deontological).
narrative_ontology:cs_reference_frame('98b1ccd0-066a-4aac-9c79-9b515be65120', unbroken_liturgical_transmission).
narrative_ontology:cs_drift_state('98b1ccd0-066a-4aac-9c79-9b515be65120', post_revival_vernacular_hegemony, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('98b1ccd0-066a-4aac-9c79-9b515be65120', '').
narrative_ontology:cs_kernel_id(hebrew_linguistic_life__liturgical_preservation_reading, hebrew_linguistic_life).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_linguistic_life__liturgical_preservation_reading, hebrew_language_academy).
narrative_ontology:constraint_beneficiary(hebrew_linguistic_life__liturgical_preservation_reading, zionist_hebraist_pioneers).
narrative_ontology:constraint_beneficiary(hebrew_linguistic_life__liturgical_preservation_reading, hebrew_vernacular_speakers).
narrative_ontology:constraint_beneficiary(hebrew_linguistic_life__liturgical_preservation_reading, religious_zionist_communities).
narrative_ontology:constraint_victim(hebrew_linguistic_life__liturgical_preservation_reading, haredi_torah_communities).
narrative_ontology:constraint_victim(hebrew_linguistic_life__liturgical_preservation_reading, liturgical_chain_specialists).
narrative_ontology:constraint_victim(hebrew_linguistic_life__liturgical_preservation_reading, sacred_tradition).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(hebrew_linguistic_life__liturgical_preservation_reading, religious_zionist_communities).
narrative_ontology:constraint_vindicates(hebrew_linguistic_life__liturgical_preservation_reading, language_revival_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the standards of modern Hebrew: coinage, grammar, terminology, and the public narrative that Hebrew was a dead language brought back to life. It is funded by the national institutions and speaks with their authority, and it can adjust its doctrine as circumstances change. What flows to it is institutional standing and cultural authority; what it dispenses is the official account of what counts as Hebrew. It cannot control the speech of millions, whose usage drifts regardless of its rulings.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__liturgical_preservation_reading, hebrew_language_academy, agenda_setter,
    institutional, generational, arbitrage, national).

% Late nineteenth- and early twentieth-century activists who promoted Hebrew as a spoken language in schools and homes in Palestine, compiled dictionaries, and campaigned against the other Jewish vernaculars. At the start they had no state behind them; their leverage came from schools, journals, and organizational networks, and they could move between cities, languages, and communities. They built the institutions that later became the national language apparatus, and their successors inherited the authority to define the language.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__liturgical_preservation_reading, zionist_hebraist_pioneers, agenda_setter,
    moderate, biographical, mobile, regional).

% The governing authority in Palestine from 1917 to 1948. It recognized Hebrew as an official language in 1922 alongside Arabic and English, which gave the vernacular project standing in courts, schools, and public notices even though the administration's interest was orderly government rather than Hebrew itself. It could adjust its language policy to the demands of the communities it governed, and it departed before the question was settled.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__liturgical_preservation_reading, british_mandate_administration, agenda_setter,
    institutional, biographical, arbitrage, regional).

% The mass of people who grew up speaking Hebrew as an everyday language. They received a complete modern vernacular: school, work, law, media, and a national literature built out of the classical corpus. They do not run the language institutions, but they collect the practical and symbolic benefits of the vernacular regime. They can speak other languages, and many do, but their social life is organized in Hebrew.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__liturgical_preservation_reading, hebrew_vernacular_speakers, beneficiary,
    organized, biographical, mobile, national).

% Observant communities that joined the national project, combining liturgical practice with full participation in the Hebrew vernacular. They receive the language and the state, and they also carry the tension the reading names: the same tongue serves the synagogue and the street. Their movement between the two worlds is comparatively easy, which is what distinguishes them from communities that withdrew.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__liturgical_preservation_reading, religious_zionist_communities, beneficiary,
    organized, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(hebrew_linguistic_life__liturgical_preservation_reading, religious_zionist_communities, payer).

% Communities organized around yeshiva study and traditional observance, who hold that Hebrew's life is the continuing chain of sacred study. They lost the authority to define the language, were marginalized in the national economy and school system, and see the sacred tongue used for mundane and often anti-religious purposes. They can withdraw into their own neighborhoods, schools, and courts, but they cannot leave the society or the language, and their children must reckon with the vernacular.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__liturgical_preservation_reading, haredi_torah_communities, payer,
    organized, generational, constrained, national).

% Individuals whose daily work is recitation, copying, study, and memorization of the sacred texts: prayer leaders, scribes, yeshiva students, and scholars. Their labor keeps the chain continuous. They bear the costs of the vernacular regime concretely: their register is treated as archaic or ornamental, their institutions are underfunded, and the language they hold is used around them for purposes they consider profane. Their identity is constituted through the tradition's texts, so stepping outside it is not a real option for most of them.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__liturgical_preservation_reading, liturgical_chain_specialists, payer,
    powerless, biographical, identity_locked, local).

% The transmitted corpus and practice of Hebrew scripture, liturgy, and commentary, understood by this reading as the primary thing harmed: its tongue is secularized, its texts are nationalized as literature, and its authority over the language passes to institutions that do not hold it sacred. It is not an actor; it is harmed through its carriers, and it has no exit of its own.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__liturgical_preservation_reading, sacred_tradition, payer,
    powerless, civilizational, trapped, universal).
narrative_ontology:stakeholder_non_agent(hebrew_linguistic_life__liturgical_preservation_reading, sacred_tradition).

% Communities outside Palestine, from Baghdad and Aleppo to Vilnius and New York, that maintained the liturgical chain and produced the scholarly apparatus the revival drew on. They had no seat in deciding what the national language would be, and many were later absorbed into the Hebrew-speaking state or destroyed in the war. They would have objected to the secular definition of the language's life, but the decision was made where the political power was.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__liturgical_preservation_reading, diaspora_liturgical_communities, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hebrew_linguistic_life__liturgical_preservation_reading, hebrew_vernacular_speakers).
narrative_ontology:fixing_cost_class(hebrew_linguistic_life__liturgical_preservation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared everyday language to a modern polity: one medium for schooling, law, markets, and public life, with vocabulary and prestige drawn from a corpus that liturgical communities transmitted continuously.
% TRANSFER_FUNCTION: Moves the sacred tongue's vocabulary, prestige, and the authority to define it from the transmitting communities into a secular national vernacular. The communities supply the corpus; the national institutions receive the authority; the speakers receive the working language.
% ABSENT_VOICES: Diaspora liturgical communities, who kept the chain and the scholarly apparatus outside Palestine, had no seat in deciding what Hebrew would become; the women who actually taught Hebrew to the first vernacular children were celebrated as mothers of the revival but excluded from its institutions; Yiddish-speaking masses and Palestinian Arabic speakers were spoken for or displaced. The sacred tradition itself has no voice by construction, since it has no agent.
% DISAPPEARANCE_RATIONALE: If the vernacular regime vanished overnight, public life, education, and law would lose their common medium; the Hebrew-speaking public would shift to other languages within a generation; the national institutions that derive their authority from the language would lose their mandate; and the liturgical chain would continue in its own registers largely unchanged. The rearrangement would be total on the secular side and minimal on the liturgical side, which is exactly this reading's point.
% FOUNDING_PROBLEM: The project's own account: nineteenth-century Jews spoke many languages and shared no spoken tongue, and a nation seeking a modern secular life needed one language for school, work, and culture, with the classical corpus as the available national inheritance.
% FOUNDING_PROBLEM_CORROBORATION: The Hebrew Language Academy and the national institutions attest that the problem was real and is still live in immigrant absorption. Liturgical and Haredi authorities attest that there was no such problem, since the language was continuously alive as a sacred medium and everyday needs were served by other languages. Outside the benefiting parties, Jewish-language scholarship documents both the continuity of written and liturgical use and the genuine novelty of native vernacular acquisition, so it corroborates neither account in full.
narrative_ontology:disappearance_verdict(hebrew_linguistic_life__liturgical_preservation_reading, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_linguistic_life__liturgical_preservation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_linguistic_life__liturgical_preservation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hebrew_linguistic_life__liturgical_preservation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_linguistic_life__liturgical_preservation_reading, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_linguistic_life__liturgical_preservation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(hebrew_linguistic_life__liturgical_preservation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(hebrew_linguistic_life__liturgical_preservation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored from the reading's own lights and rises from 0.18 at the interval's start, when the vernacular project was marginal and the tradition still held authority over the language, to 0.64 at the end, when the vernacular is hegemonic and the sacred register is one style among others. Suppression is a separate structural fact and is not scaled by extraction: it tracks the coercive capacity behind the regime, from the Mandate's recognition of Hebrew in 1922 through the state's school system and mass Hebraization to the present legal settlement, peaking in the state-building decades and remaining substantial. Theater stays below 0.5 throughout because the vernacular function is real: people actually speak the language, so the performative share is the revival narrative and the Academy's prescriptivism rather than the whole arrangement. The claimed type is what I judge structurally true: the arrangement coordinates a genuine speech community and extracts asymmetrically from the tradition that supplied its corpus. The metrics were authored independently of that claim; if the engine computes a different seat classification, that divergence is the measurement this corpus exists to take.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the Academy's position the arrangement is a successful coordination project under administrative custody; from the Haredi and liturgical positions the same structure is expropriation, since the language they hold was taken into a secular public sphere and authority over it was transferred to institutions that do not hold it sacred. From the vernacular speakers' position it is ordinary life, with the sacred register available as heritage. The reading's claim is that the last view is the beneficiary's view and the first is the administrator's, while the tradition's own account is audible only from the second.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the vernacular speakers, the language institutions, the pioneer movement, and the observant communities that joined the national project: they receive a working language and the authority that comes with it, so their derived directionality sits toward the beneficiary end. Victims are the Haredi communities, the liturgical specialists, and the sacred tradition itself: they bear the cost in displaced authority, secular use of their register, and marginalization, and their exit is constrained or identity-locked, so their directionality sits toward the target end. The diaspora communities are excluded rather than coordinated or extracted from: they kept the chain but had no seat, and exclusion is a different structural relationship from victimhood. The sacred tradition is a non-agent and is excluded from the derivation; only its carriers feed directionality.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, as the project stated it (a nation without a spoken language), is contested and arguably dead: the vernacular is complete, and the institutions now maintain identity rather than create speakers. The arrangement persists because the identity function replaced the language-creation function. This reading's radical claim is that the problem was never real, since the language was alive the whole time, so the revival is a story told to justify appropriation. The classification should not collapse these claims into each other: the coordination function is genuine (a language really is spoken), the extraction is genuine (the tradition really did lose custody), and the same structure carries both, which is why the constraint is neither pure extraction nor pure coordination.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading of kernel hebrew_linguistic_life: which reading is it, and where exactly do the sibling readings disagree?',
    'Read the three authored readings side by side (liturgical_preservation_reading, native_generational_reading, marketplace_pidgin_reading). The disagreement is located in the criterion of aliveness, not in the historical record of Hebrew''s use, which all three can accept.',
    'If aliveness is treated as a single predicate, the readings are mutually exclusive verdicts and this reading forecloses the native-generational criterion; if aliveness is treated as multi-register, the readings are complementary dimensions and the foreclosure dissolves.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer-frame note: this story is the liturgical-preservation reading of the Hebrew-linguistic-life kernel.').

omega_variable(
    unbroken_chain_evidentiary_status,
    'Is the chain of Hebrew recitation, study, and transmission empirically unbroken across the exile, and does unbrokenness alone suffice for ''life''?',
    'Liturgical, manuscript, and responsa evidence of continuous Hebrew prayer and study in diaspora communities; comparison with other sacred-language cases (Latin, Ge''ez, Church Slavonic, Sanskrit) where vernacular speech lapsed but the liturgical register continued.',
    'If unbroken, the revival narrative''s death certificate is false and the arrangement''s extraction is appropriation rather than rescue; if the chain has gaps, the reading''s claim weakens and the native-generational reading gains force.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(unbroken_chain_evidentiary_status, empirical, 'Whether continuous liturgical transmission is an empirical fact and whether it suffices for aliveness.').

omega_variable(
    victim_agenthood,
    'Can a tradition be a victim, or is the victim set only the human communities that carry it?',
    'Decide whether harm to a transmitted practice counts only via its carriers. The victims list includes the non-agent sacred_tradition, which is excluded from directionality; if only agents can be victims, the list collapses to haredi_torah_communities and liturgical_chain_specialists.',
    'If only agents can be victims, the measured extraction falls and the story reads as a conflict between communities rather than as desecration; if the tradition itself is the victim, the extraction is registered against a non-agent seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_agenthood, conceptual, 'Whether the sacred tradition itself can occupy the victim seat.').

omega_variable(
    desecration_or_continuation,
    'Is vernacular use of the sacred tongue desecration, or a continuation the tradition itself has accommodated?',
    'Halakhic responsa on spoken Hebrew, and the observed practice of the communities that hold this reading, most of whom now use vernacular Hebrew daily while maintaining liturgical distinctness.',
    'If the tradition accommodated vernacular use, the reading''s extraction claim is about authority over the language rather than ritual purity, and extractiveness should be read as a dispute over custody; if not, the desecration reading stands at full weight.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desecration_or_continuation, preference, 'Whether vernacularization profanes the sacred tongue or merely extends its use.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_linguistic_life__liturgical_preservation_reading, 0, 145).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t0, hebrew_linguistic_life__liturgical_preservation_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(hebr_tr_t25, hebrew_linguistic_life__liturgical_preservation_reading, theater_ratio, 25, 0.42).
narrative_ontology:measurement(hebr_tr_t50, hebrew_linguistic_life__liturgical_preservation_reading, theater_ratio, 50, 0.46).
narrative_ontology:measurement(hebr_tr_t75, hebrew_linguistic_life__liturgical_preservation_reading, theater_ratio, 75, 0.48).
narrative_ontology:measurement(hebr_tr_t100, hebrew_linguistic_life__liturgical_preservation_reading, theater_ratio, 100, 0.44).
narrative_ontology:measurement(hebr_tr_t125, hebrew_linguistic_life__liturgical_preservation_reading, theater_ratio, 125, 0.4).
narrative_ontology:measurement(hebr_tr_t145, hebrew_linguistic_life__liturgical_preservation_reading, theater_ratio, 145, 0.38).

% Extraction over time
narrative_ontology:measurement(hebr_be_t0, hebrew_linguistic_life__liturgical_preservation_reading, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(hebr_be_t25, hebrew_linguistic_life__liturgical_preservation_reading, base_extractiveness, 25, 0.34).
narrative_ontology:measurement(hebr_be_t50, hebrew_linguistic_life__liturgical_preservation_reading, base_extractiveness, 50, 0.49).
narrative_ontology:measurement(hebr_be_t75, hebrew_linguistic_life__liturgical_preservation_reading, base_extractiveness, 75, 0.6).
narrative_ontology:measurement(hebr_be_t100, hebrew_linguistic_life__liturgical_preservation_reading, base_extractiveness, 100, 0.65).
narrative_ontology:measurement(hebr_be_t125, hebrew_linguistic_life__liturgical_preservation_reading, base_extractiveness, 125, 0.66).
narrative_ontology:measurement(hebr_be_t145, hebrew_linguistic_life__liturgical_preservation_reading, base_extractiveness, 145, 0.64).

% Suppression requirement over time
narrative_ontology:measurement(hebr_su_t0, hebrew_linguistic_life__liturgical_preservation_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(hebr_su_t25, hebrew_linguistic_life__liturgical_preservation_reading, suppression_requirement, 25, 0.42).
narrative_ontology:measurement(hebr_su_t50, hebrew_linguistic_life__liturgical_preservation_reading, suppression_requirement, 50, 0.56).
narrative_ontology:measurement(hebr_su_t75, hebrew_linguistic_life__liturgical_preservation_reading, suppression_requirement, 75, 0.68).
narrative_ontology:measurement(hebr_su_t100, hebrew_linguistic_life__liturgical_preservation_reading, suppression_requirement, 100, 0.64).
narrative_ontology:measurement(hebr_su_t125, hebrew_linguistic_life__liturgical_preservation_reading, suppression_requirement, 125, 0.6).
narrative_ontology:measurement(hebr_su_t145, hebrew_linguistic_life__liturgical_preservation_reading, suppression_requirement, 145, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hebrew_linguistic_life__liturgical_preservation_reading, identity_coordination).
narrative_ontology:affects_constraint(hebrew_linguistic_life__liturgical_preservation_reading, hebrew_linguistic_life__native_generational_reading).
narrative_ontology:affects_constraint(hebrew_linguistic_life__liturgical_preservation_reading, hebrew_linguistic_life__marketplace_pidgin_reading).

% DUAL FORMULATION NOTE:
% The hebrew_linguistic_life kernel is decomposed into three readings because the aliveness criterion differs structurally across them and extractiveness differs by reading over the same historical referent. This reading (liturgical preservation) treats the sacred transmission chain as the criterion; the native generational reading treats mother-tongue acquisition as the criterion; the marketplace pidgin reading treats inter-communal practical use as the criterion. The same facts about Hebrew's history are compatible with all three; the constraints differ in what they count as life.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
