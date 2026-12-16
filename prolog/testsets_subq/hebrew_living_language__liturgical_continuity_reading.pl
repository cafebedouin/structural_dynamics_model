% ============================================================================
% CONSTRAINT STORY: hebrew_living_language__liturgical_continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_living_language__liturgical_continuity_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: hebrew_living_language__liturgical_continuity_reading
 *   human_readable: Liturgical and Textual Continuity of Hebrew across the Diaspora
 *   domain: historical_linguistics/language_revitalization/commitment_systems
 *
 * SUMMARY:
 *   This story is one reading of the contested kernel hebrew_living_language:
 *   the claim that Hebrew remains a living language through unbroken
 *   liturgical recitation and textual study across the diaspora, rather than
 *   through native daily speech or written literary production. The
 *   constraint is a commitment system: a fixed canonical text plus an
 *   interpretive chain (Talmud, midrash, grammar, masoretic notation,
 *   responsa) whose authority is grounded in lineage. Participation is
 *   voluntary and extractiveness is low, because the coordination product, a
 *   shared text, calendar, and register, is non-rival, and there is no victim
 *   set. Metrics are authored for the standing arrangement this reading is
 *   about, assessed by this reading's own lights, not for an arrangement the
 *   reading would prefer.
 *
 * KEY AGENTS:
 *   - diaspora_congregations: primary beneficiary (organized/constrained) â carry and transmit the liturgy
 *   - liturgical_scholars_and_masoretes: beneficiary (moderate/mobile) â codify and transmit the text
 *   - manuscript_copyists: beneficiary (moderate/constrained) â material substrate of transmission
 *   - rabbinic_halakhic_authorities: agenda setter (institutional/constrained) â set and administer the canon
 *   - vernacular_daily_speakers: beneficiary (organized/mobile) â receive the liturgy without carrying interpretive labor
 *   - women_excluded_from_formal_text_study: excluded (powerless/constrained) â bear the practice without institutional access
 *   - historians_of_hebrew_language: analytical observer (analytical/analytical) â reconstruct actual use
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_living_language__liturgical_continuity_reading, 0.16).
domain_priors:suppression_score(hebrew_living_language__liturgical_continuity_reading, 0.18).
domain_priors:theater_ratio(hebrew_living_language__liturgical_continuity_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_living_language__liturgical_continuity_reading, extractiveness, 0.16).
narrative_ontology:constraint_metric(hebrew_living_language__liturgical_continuity_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(hebrew_living_language__liturgical_continuity_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_living_language__liturgical_continuity_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(hebrew_living_language__liturgical_continuity_reading, resistance, 0.25).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_living_language__liturgical_continuity_reading, rope).
narrative_ontology:human_readable(hebrew_living_language__liturgical_continuity_reading, "Liturgical and Textual Continuity of Hebrew across the Diaspora").
narrative_ontology:topic_domain(hebrew_living_language__liturgical_continuity_reading, "historical_linguistics/language_revitalization/commitment_systems").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_living_language__liturgical_continuity_reading, '1248e92a-1e14-42d6-8954-4e7500871dbb').
narrative_ontology:cs_kernel_codification('1248e92a-1e14-42d6-8954-4e7500871dbb', fixed_text).
narrative_ontology:cs_authority_grounding('1248e92a-1e14-42d6-8954-4e7500871dbb', lineage).
narrative_ontology:cs_interpretation_layer_present('1248e92a-1e14-42d6-8954-4e7500871dbb').
narrative_ontology:cs_reading_relation('1248e92a-1e14-42d6-8954-4e7500871dbb', hebrew_living_language__native_generation_reading, coexists_with).
narrative_ontology:cs_reading_relation('1248e92a-1e14-42d6-8954-4e7500871dbb', hebrew_living_language__literary_revival_reading, influences).
narrative_ontology:cs_axiom('1248e92a-1e14-42d6-8954-4e7500871dbb', foundational, liturgical_continuity_constitutes_living_use).
narrative_ontology:cs_axiom_status(liturgical_continuity_constitutes_living_use, holdable).
narrative_ontology:cs_axiom_grounding('1248e92a-1e14-42d6-8954-4e7500871dbb', liturgical_continuity_constitutes_living_use, conventional).
narrative_ontology:cs_axiom('1248e92a-1e14-42d6-8954-4e7500871dbb', secondary, recitation_preserves_semantic_comprehension).
narrative_ontology:cs_axiom_status(recitation_preserves_semantic_comprehension, holdable).
narrative_ontology:cs_axiom_grounding('1248e92a-1e14-42d6-8954-4e7500871dbb', recitation_preserves_semantic_comprehension, empirically_contingent).
narrative_ontology:cs_reference_frame('1248e92a-1e14-42d6-8954-4e7500871dbb', unbroken_chain_of_recitation_and_study).
narrative_ontology:cs_drift_state('1248e92a-1e14-42d6-8954-4e7500871dbb', contemporary_sociolinguistic_consensus, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('1248e92a-1e14-42d6-8954-4e7500871dbb', '').
narrative_ontology:cs_kernel_id(hebrew_living_language__liturgical_continuity_reading, hebrew_living_language).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_living_language__liturgical_continuity_reading, diaspora_congregations).
narrative_ontology:constraint_beneficiary(hebrew_living_language__liturgical_continuity_reading, liturgical_scholars_and_masoretes).
narrative_ontology:constraint_beneficiary(hebrew_living_language__liturgical_continuity_reading, manuscript_copyists).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(hebrew_living_language__liturgical_continuity_reading, vernacular_daily_speakers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Gather for prayer and study in dispersed communities, reciting a shared Hebrew and Aramaic liturgy across mutually unintelligible vernaculars. They carry the text through weekly and festival cycles, fund the institutions that teach it, and transmit pronunciation and melody to children. Leaving is possible but costly: it means leaving a calendar, a network, and an identity, not merely a language class.
narrative_ontology:constraint_stakeholder(hebrew_living_language__liturgical_continuity_reading, diaspora_congregations, beneficiary,
    organized, generational, constrained, global).

% Vocalize, comment on, grammatically codify, and legislate the Hebrew text and its recitation. Their labor is the transmission mechanism itself: masoretic notation, grammatical treatises, responsa on pronunciation and prayer. They draw standing and communal support from the institutions that need their expertise, and can move between centers of learning without leaving the system.
narrative_ontology:constraint_stakeholder(hebrew_living_language__liturgical_continuity_reading, liturgical_scholars_and_masoretes, beneficiary,
    moderate, generational, mobile, continental).

% Produce and correct the scrolls, codices, and prayer books that carry the corpus between communities. They are paid for their labor, bound to the accuracy norms of their commissioning community, and bear the cost of error as communal sanction. Their work is the material substrate of the continuity claim.
narrative_ontology:constraint_stakeholder(hebrew_living_language__liturgical_continuity_reading, manuscript_copyists, beneficiary,
    moderate, generational, constrained, regional).

% Set the liturgical canon, decide what may be recited and by whom, regulate the education of children and adults, and administer communal norms around Hebrew study. Their authority rests on the very text they interpret; they gain legitimacy from the continuity they administer, and their rulings determine which Hebrew survives and in what register.
narrative_ontology:constraint_stakeholder(hebrew_living_language__liturgical_continuity_reading, rabbinic_halakhic_authorities, agenda_setter,
    institutional, generational, constrained, global).

% Use Hebrew as a sacred and learned register while speaking Yiddish, Judeo-Arabic, Ladino, Aramaic, or Persian in the market and home. They receive the liturgical product without carrying the interpretive labor; the Hebrew they encounter is largely fixed text whose meaning is mediated by translation, sermon, and commentary. Their vernacular mobility means the liturgical system does not bind their daily speech.
narrative_ontology:constraint_stakeholder(hebrew_living_language__liturgical_continuity_reading, vernacular_daily_speakers, beneficiary,
    organized, biographical, mobile, global).

% Were barred from or limited in yeshiva study and public liturgical roles in most historical communities, while still reciting liturgy in domestic and synagogue settings and often transmitting the first Hebrew literacy children acquired. They would contest the description of textual study as a community-wide practice, and would argue that continuity was carried partly outside the institutions that record it.
narrative_ontology:constraint_stakeholder(hebrew_living_language__liturgical_continuity_reading, women_excluded_from_formal_text_study, excluded,
    powerless, biographical, constrained, local).

% Examine liturgy, Genizah fragments, responsa, and grammatical treatises to reconstruct how Hebrew was actually used and understood. They neither collect from nor pay the arrangement, but their periodization decides whether 'unbroken continuity' is a documented claim or a communal self-description.
narrative_ontology:constraint_stakeholder(hebrew_living_language__liturgical_continuity_reading, historians_of_hebrew_language, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hebrew_living_language__liturgical_continuity_reading, diffuse).
narrative_ontology:fixing_cost_class(hebrew_living_language__liturgical_continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared textual-liturgical corpus across communities that do not share a spoken language: a common canon, calendar, and recitational register that coordinate worship, education, legal interpretation, and communal identity without a central political authority.
% TRANSFER_FUNCTION: Moves textual competence, liturgical role, and interpretive authority from one generation to the next through recitation and study, and moves communal time, donations, and institutional funding into the synagogues, houses of study, and scribal workshops that sustain that transmission.
% ABSENT_VOICES: Women barred from formal yeshiva study and public liturgical roles; congregants who recite without comprehension and whose access to meaning runs through translation and sermon; Karaite and other communities with a different liturgical canon; and those who left observance. They sit outside the interpretive institutions that define the continuity, though often inside the household transmission that carries it.
% DISAPPEARANCE_RATIONALE: Liturgical Hebrew anchors the calendar, the prayer book, communal education, and the interpretive chain that produces halakhic literature. Were it to vanish overnight, worship would have to be rebuilt in vernacular forms, the shared text across diaspora communities would fragment, and the transmission institutions would lose their object. The vernacular and the liturgical register would reorganize around translation rather than continuity.
% FOUNDING_PROBLEM: How to preserve a textual-legal religious tradition after the loss of its central cult, its political center, and its land-based ritual, among communities dispersed across mutually unintelligible languages.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting institutions by documentary evidence (Cairo Genizah correspondence, prayer-book manuscripts, responsa, communal records), by comparative liturgical scholarship on Sephardic, Ashkenazic, and Yemenite rite divergence, and by the Karaite tradition, which shares the textual-recitation problem while rejecting rabbinic authority. The rabbinic authorities attest the problem is live; historians of Hebrew attest that its solution is ongoing rather than settled.
narrative_ontology:disappearance_verdict(hebrew_living_language__liturgical_continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_living_language__liturgical_continuity_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_living_language__liturgical_continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hebrew_living_language__liturgical_continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_living_language__liturgical_continuity_reading, 0.16, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_living_language__liturgical_continuity_reading_tests).
:- end_tests(hebrew_living_language__liturgical_continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.16) and rises only mildly across the interval: the arrangement moves time, status, and communal resources toward transmission institutions, but the product is non-rival and no group is excluded from its benefit by design. Suppression is low (0.18) because participation is voluntary in the structural sense, though communal norms are real. Theater ratio is low (0.22) with a gradual rise: recitation is functional text transmission, but liturgical elaboration, piyyut, and ceremonial accretion add a performative layer that grows over time. Accessibility collapse is moderate (0.35) because vernacular alternatives persisted alongside, and resistance (0.25) comes from assimilation, vernacular pressure, and reforming movements. Measurements run on a single shared grid (years 70, 400, 700, 1000, 1300, 1600, 1780) so each metric is authored at every examined time point.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setting seat the arrangement looks like stewardship of a chain of transmission; from the congregational seat it looks like the inherited form of communal life; from the excluded seat it looks like a scholarship whose records omit most of its actual carriers; from the observer seat it looks like a contested periodization. The engine computes these per-seat differences from the structural data, and the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary seats (congregations, scholars and masoretes, copyists) receive the coordination product and the standing that comes with carrying it, so they sit toward the beneficiary end of directionality. The agenda-setting seat (rabbinic authorities) both administers the canon and depends on it for legitimacy, so its position is nearer symmetric than fully beneficiary. Vernacular daily speakers are beneficiaries with high exit mobility: the arrangement does not bind their daily speech. No victim set is declared for this reading, so no seat is authored at the full-target end; the excluded seat is an absence in the conversation, not a payer.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy is not declared: the founding problem, transmission of a textual tradition across diaspora, remains live. The classification question this reading answers is whether liturgical Hebrew is an atrophied form maintained theatrically or a functioning coordination. The authored profile (low extraction, low theater ratio, moderate accessibility collapse) describes a working transmission system with modest ceremonial accretion. If the recitation-comprehension omega resolved toward recitation preserving sound but not meaning, the theater ratio would rise and the inertial path would become live; that is left as an open measurement rather than asserted.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_liturgical_continuity,
    'This constraint is the liturgical_continuity_reading of the kernel hebrew_living_language. The sibling readings locate ''living'' in different structural elements (daily native generativity; written literary production). Which criterion does the documentary record support?',
    'Assess the same record against all three criteria: liturgical texts and recitation manuals, Genizah correspondence, grammatical treatises and responsa on comprehension, and the late nineteenth- and twentieth-century speech record.',
    'If recitation and study transmit comprehension and new composition, this reading''s low-extraction profile holds. If recitation preserves phonology and fixed text without comprehension, the continuity claim degrades toward curated symbol preservation and the reading''s extraction estimate rises for participants who mistake recitation for understanding.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_liturgical_continuity, conceptual, 'The kernel is contested: this reading locates Hebrew''s vitality in unbroken recitation and study.').

omega_variable(
    recitation_comprehension_gap,
    'Does unbroken liturgical recitation transmit semantic comprehension, or only phonological and textual fidelity?',
    'Compare comprehension across periods using responsa, prayer books with embedded translations, evidence of vernacular sermon mediation, and records of who could read Hebrew with understanding.',
    'If comprehension is limited, ''living language'' here means ritual-linguistic continuity rather than semantic vitality, and the extraction borne by congregants (time and participation without access to meaning) is higher than the authored scalar suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(recitation_comprehension_gap, empirical, 'Whether recitation carries meaning or only sound and text.').

omega_variable(
    voluntary_participation_vs_communal_norm,
    'Is participation voluntary, or sustained by communal norm and sanction?',
    'Compare communities with and without formal coercive powers, and examine exit records such as conversions, migrations, and reforming movements.',
    'If norms rather than voluntary participation sustain the practice, suppression is higher than authored, and a victim set would have to be declared, moving the constraint off this reading''s no-victim profile.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(voluntary_participation_vs_communal_norm, empirical, 'Whether the low suppression reading is structural or a self-description.').

omega_variable(
    cs_framing_text_vs_community_practice,
    'Is the commitment system''s kernel the fixed liturgical text, or the community''s practice of reciting it?',
    'Test whether interpretation is driven by textual constraints (masoretic rules, canon) or by communal practice (local rite divergence among Sephardic, Ashkenazic, and Yemenite traditions).',
    'If the kernel is practice rather than text, authority grounding shifts from lineage to practice and the commitment-system pattern classification changes, while the low extraction estimate is unaffected.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cs_framing_text_vs_community_practice, conceptual, 'Two coherent framings of the same commitment system.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_living_language__liturgical_continuity_reading, 70, 1780).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t70, hebrew_living_language__liturgical_continuity_reading, theater_ratio, 70, 0.08).
narrative_ontology:measurement(hebr_tr_t400, hebrew_living_language__liturgical_continuity_reading, theater_ratio, 400, 0.1).
narrative_ontology:measurement(hebr_tr_t700, hebrew_living_language__liturgical_continuity_reading, theater_ratio, 700, 0.13).
narrative_ontology:measurement(hebr_tr_t1000, hebrew_living_language__liturgical_continuity_reading, theater_ratio, 1000, 0.16).
narrative_ontology:measurement(hebr_tr_t1300, hebrew_living_language__liturgical_continuity_reading, theater_ratio, 1300, 0.19).
narrative_ontology:measurement(hebr_tr_t1600, hebrew_living_language__liturgical_continuity_reading, theater_ratio, 1600, 0.21).
narrative_ontology:measurement(hebr_tr_t1780, hebrew_living_language__liturgical_continuity_reading, theater_ratio, 1780, 0.22).

% Extraction over time
narrative_ontology:measurement(hebr_be_t70, hebrew_living_language__liturgical_continuity_reading, base_extractiveness, 70, 0.11).
narrative_ontology:measurement(hebr_be_t400, hebrew_living_language__liturgical_continuity_reading, base_extractiveness, 400, 0.12).
narrative_ontology:measurement(hebr_be_t700, hebrew_living_language__liturgical_continuity_reading, base_extractiveness, 700, 0.13).
narrative_ontology:measurement(hebr_be_t1000, hebrew_living_language__liturgical_continuity_reading, base_extractiveness, 1000, 0.14).
narrative_ontology:measurement(hebr_be_t1300, hebrew_living_language__liturgical_continuity_reading, base_extractiveness, 1300, 0.15).
narrative_ontology:measurement(hebr_be_t1600, hebrew_living_language__liturgical_continuity_reading, base_extractiveness, 1600, 0.16).
narrative_ontology:measurement(hebr_be_t1780, hebrew_living_language__liturgical_continuity_reading, base_extractiveness, 1780, 0.16).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(hebrew_living_language__liturgical_continuity_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hebrew_living_language__liturgical_continuity_reading, identity_coordination).
narrative_ontology:affects_constraint(hebrew_living_language__liturgical_continuity_reading, hebrew_living_language__native_generation_reading).
narrative_ontology:affects_constraint(hebrew_living_language__liturgical_continuity_reading, hebrew_living_language__literary_revival_reading).

% DUAL FORMULATION NOTE:
% The kernel hebrew_living_language decomposes into three readings with distinct extraction profiles: this liturgical-continuity reading (low extraction, no victim set, voluntary participation), the native-generation reading (vitality requires generative daily speech), and the literary-revival reading (vitality through written Haskalah production). They differ in the criterion of 'living', not merely in emphasis, so each is a separate constraint with its own stakeholders and metrics; extraction must not be averaged across them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
