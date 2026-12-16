% ============================================================================
% CONSTRAINT STORY: hebrew_vitality__hybrid_continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_vitality__hybrid_continuity_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: hebrew_vitality__hybrid_continuity_reading
 *   human_readable: Hebrew Vitality as Layered Continuity: Liturgical Substrate plus Vernacular Reconstruction
 *   domain: sociolinguistics/language_revitalization/jewish_studies
 *
 * SUMMARY:
 *   Hybrid-continuity reading of the Hebrew-vitality kernel: liturgical and
 *   textual preservation kept a substrate alive for two millennia but could
 *   not by itself produce a living vernacular, and the vernacular revival
 *   required both that substrate and deliberate reconstruction (schools,
 *   lexicography, press, a standardizing academy, a state). The reading is
 *   analytical rather than actionable: it resolves the contest between the
 *   liturgical account (ritual preservation IS vitality) and the native
 *   account (only native generation IS vitality) by reframing vitality as a
 *   layered process. Its epsilon is low because it imposes little on anyone;
 *   its operative force is explanatory. Claim and metrics are authored
 *   independently: the claimed type is rope (a genuine coordination problem
 *   in the historiography solved with minimal coercive overhead), while the
 *   metrics record the modest institutional stake the account has
 *   accumulated.
 *
 * KEY AGENTS:
 *   - hebrew_speech_community: primary beneficiary (organized/constrained) - receives the living language the arrangement sustains
 *   - liturgical_hebrew_custodians: substrate administrator (institutional/constrained) - maintains the register the vernacular inherits
 *   - maskilim_and_zionist_revivalists: reconstruction architects (organized/mobile) - converted the medium into a vernacular
 *   - hebrew_language_academy_and_education_system: standardizing authority (institutional/mobile) - decides what counts as legitimate Hebrew
 *   - haredi_communities: dual-positioned seat (organized/constrained) - pays for refusing secular frameworks while holding the sacred register
 *   - yiddish_speaking_communities: excluded (moderate/trapped) - displaced by Hebrewization, absent from the vitality conversation
 *   - judeo_arabic_speaking_immigrants: excluded (moderate/constrained) - languages marginalized by the same process that nationalized Hebrew
 *   - language_revitalization_scholars: analytical observer (analytical/analytical) - sees the full structure without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_vitality__hybrid_continuity_reading, 0.18).
domain_priors:suppression_score(hebrew_vitality__hybrid_continuity_reading, 0.1).
domain_priors:theater_ratio(hebrew_vitality__hybrid_continuity_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_vitality__hybrid_continuity_reading, extractiveness, 0.18).
narrative_ontology:constraint_metric(hebrew_vitality__hybrid_continuity_reading, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(hebrew_vitality__hybrid_continuity_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_vitality__hybrid_continuity_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(hebrew_vitality__hybrid_continuity_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_vitality__hybrid_continuity_reading, rope).
narrative_ontology:human_readable(hebrew_vitality__hybrid_continuity_reading, "Hebrew Vitality as Layered Continuity: Liturgical Substrate plus Vernacular Reconstruction").
narrative_ontology:topic_domain(hebrew_vitality__hybrid_continuity_reading, "sociolinguistics/language_revitalization/jewish_studies").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_vitality__hybrid_continuity_reading, 'bad575f6-0f53-4f3f-a755-a9a2b2b055a2').
narrative_ontology:cs_kernel_codification('bad575f6-0f53-4f3f-a755-a9a2b2b055a2', fixed_text).
narrative_ontology:cs_authority_grounding('bad575f6-0f53-4f3f-a755-a9a2b2b055a2', distributed).
narrative_ontology:cs_reading_relation('bad575f6-0f53-4f3f-a755-a9a2b2b055a2', hebrew_vitality__liturgical_reading, influences).
narrative_ontology:cs_reading_relation('bad575f6-0f53-4f3f-a755-a9a2b2b055a2', hebrew_vitality__native_daily_reading, coexists_with).
narrative_ontology:cs_axiom('bad575f6-0f53-4f3f-a755-a9a2b2b055a2', foundational, liturgical_continuity_necessary_not_sufficient).
narrative_ontology:cs_axiom_status(liturgical_continuity_necessary_not_sufficient, holdable).
narrative_ontology:cs_axiom_grounding('bad575f6-0f53-4f3f-a755-a9a2b2b055a2', liturgical_continuity_necessary_not_sufficient, empirically_contingent).
narrative_ontology:cs_axiom('bad575f6-0f53-4f3f-a755-a9a2b2b055a2', secondary, vernacular_vitality_requires_substrate_and_reconstruction).
narrative_ontology:cs_axiom_status(vernacular_vitality_requires_substrate_and_reconstruction, holdable).
narrative_ontology:cs_axiom_grounding('bad575f6-0f53-4f3f-a755-a9a2b2b055a2', vernacular_vitality_requires_substrate_and_reconstruction, instrumental).
narrative_ontology:cs_reference_frame('bad575f6-0f53-4f3f-a755-a9a2b2b055a2', layered_continuity_framework).
narrative_ontology:cs_drift_state('bad575f6-0f53-4f3f-a755-a9a2b2b055a2', contemporary_sociolinguistics, gap(repudiation_pressure, minor, false)).
narrative_ontology:cs_created_at('bad575f6-0f53-4f3f-a755-a9a2b2b055a2', '').
narrative_ontology:cs_kernel_id(hebrew_vitality__hybrid_continuity_reading, hebrew_vitality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_vitality__hybrid_continuity_reading, hebrew_speech_community).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(hebrew_vitality__hybrid_continuity_reading, haredi_communities).
narrative_ontology:constraint_victim(hebrew_vitality__hybrid_continuity_reading, haredi_communities).
narrative_ontology:constraint_vindicates(hebrew_vitality__hybrid_continuity_reading, liturgical_substrate_continuity).
narrative_ontology:constraint_vindicates(hebrew_vitality__hybrid_continuity_reading, vernacular_reconstruction_necessity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Speaks Modern Hebrew as a first language, mostly in Israel. Receives a fully modernized language that inherits vocabulary and style from the liturgical and rabbinic corpus, and carries the ordinary costs of literacy, register diglossia between spoken and written Hebrew, and service in Hebrew-medium institutions. Exit is not a live option: a speaker can add another language but cannot leave this one.
narrative_ontology:constraint_stakeholder(hebrew_vitality__hybrid_continuity_reading, hebrew_speech_community, beneficiary,
    organized, generational, constrained, national).

% Rabbinic academies, synagogues, and seminaries that maintain the classical, rabbinic, and prayer registers on which the vernacular draws. They control access to the corpus (who studies, who leads prayer, which texts are canonical), and their institutional continuity was historically the carrier of Hebrew literacy. Their relation to the register is bound up with office and observance, so exit would mean leaving the community, not merely the language.
narrative_ontology:constraint_stakeholder(hebrew_vitality__hybrid_continuity_reading, liturgical_hebrew_custodians, agenda_setter,
    institutional, civilizational, constrained, global).

% Haskalah writers and early Zionist language activists who turned a scholarly and liturgical medium into a spoken vernacular through dictionaries, textbooks, journals, Hebrew schools, and campaigns for Hebrew in the household and the public square. As individuals they could and often did leave for German, Yiddish, or Russian, while demanding Hebrew of others.
narrative_ontology:constraint_stakeholder(hebrew_vitality__hybrid_continuity_reading, maskilim_and_zionist_revivalists, agenda_setter,
    organized, generational, mobile, regional).

% The Va'ad HaLashon and its successor the Academy of the Hebrew Language, together with the Hebrew school system. They standardize pronunciation, coin terminology, and decide which registers count as legitimate Hebrew, and they translate any account of the language's origins into curricula. They can revise what counts as correct Hebrew without consulting the communities whose usage differs.
narrative_ontology:constraint_stakeholder(hebrew_vitality__hybrid_continuity_reading, hebrew_language_academy_and_education_system, agenda_setter,
    institutional, generational, mobile, national).

% Speak Hebrew daily while treating it as a holy tongue unfit for ordinary speech, maintaining distinct pronunciations and registers. They bear economic and social costs for refusing the secular state's educational and military frameworks, and they hold a liturgical register that the secular vernacular treats as archaic. They cannot easily leave either the language or the community.
narrative_ontology:constraint_stakeholder(hebrew_vitality__hybrid_continuity_reading, haredi_communities, payer,
    organized, civilizational, constrained, national).
narrative_ontology:stakeholder_secondary_role(hebrew_vitality__hybrid_continuity_reading, haredi_communities, beneficiary).

% Speakers of the language Hebrewization displaced in Palestine and Israel, through school bans, stigma, and the demographic catastrophe of the Shoah; descendants have mostly shifted to Hebrew or English. They would object that the continuity narrative treats Hebrew's vitality as a benign achievement, and they are not party to the conversation between the liturgical and native accounts.
narrative_ontology:constraint_stakeholder(hebrew_vitality__hybrid_continuity_reading, yiddish_speaking_communities, excluded,
    moderate, biographical, trapped, regional).

% Arrived in Israel from Arabic-speaking lands and were absorbed into Hebrew-medium institutions while their own spoken languages were treated as backward under the state's melting-pot ideology. Their languages were marginalized in the same process that made Hebrew national, and they are not parties to the question of what counts as Hebrew vitality.
narrative_ontology:constraint_stakeholder(hebrew_vitality__hybrid_continuity_reading, judeo_arabic_speaking_immigrants, excluded,
    moderate, biographical, constrained, regional).

% Comparative sociolinguists, Hebrew linguists, and historians of the Jewish languages who test the layered account against other cases (Aramaic, Coptic, Ge'ez, Church Slavonic, Sanskrit, Cornish, Hawaiian) and against the documentary record. They neither collect from the arrangement nor pay its costs; their stake is explanatory adequacy, and their exit is to a rival account.
narrative_ontology:constraint_stakeholder(hebrew_vitality__hybrid_continuity_reading, language_revitalization_scholars, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hebrew_vitality__hybrid_continuity_reading, diffuse).
narrative_ontology:fixing_cost_class(hebrew_vitality__hybrid_continuity_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a single account of what made Hebrew a living language that integrates two bodies of evidence historians otherwise hold apart: two millennia of continuous liturgical and textual use, and a sharp late-modern rupture into native vernacular. It lets scholars, educators, and communities coordinate on one explanation instead of two incommensurable ones (the 'dead language revived' story and the 'unbroken chain' story).
% TRANSFER_FUNCTION: Moves explanatory authority and legitimacy rather than material resources: from the vernacular-revival narrative to a layered account; recognition to the liturgical custodians, whose preservation is counted as a necessary enabler; and interpretive labor onto the scholarly community. Little money, work, or status changes hands.
% ABSENT_VOICES: Yiddish-heritage communities and Judeo-Arabic-speaking immigrants, whose languages were displaced by Hebrewization, would object that the continuity/revival synthesis treats Hebrew's vitality as a benign achievement and leaves the coercion of monolingualism outside the frame; they are seated as excluded, not as parties. Women's relation to the liturgical register, which both sibling readings leave unmarked, is likewise absent.
% DISAPPEARANCE_RATIONALE: If this reading vanished overnight, the Hebrew speech community, the liturgical institutions, the Academy, and the vernacular apparatus would continue exactly as before; only the scholarly debate would revert to its binary form. The arrangement the reading describes does not depend on the reading's existence, which is what a low-extraction analytical constraint looks like.
% FOUNDING_PROBLEM: Hebrew historiography held two incompatible accounts: Hebrew died as a spoken language and was revived by ideology and settlement, or Hebrew never died and modern speech is a late phase of continuous use. Neither explained both the long liturgical record and the sharp discontinuity in native generation. The hybrid reading was built to explain both with one layered account.
% FOUNDING_PROBLEM_CORROBORATION: Scholars outside the reading's own advocates attest each empirical premise: continuity historians and linguists document the unbroken written and liturgical corpus, and revival historians document the deliberate vernacularization of the late nineteenth and early twentieth centuries. No one outside the reading attests the specific weighting (necessary enabler, insufficient cause), which remains the reading's own synthesis.
narrative_ontology:disappearance_verdict(hebrew_vitality__hybrid_continuity_reading, world_unchanged).
narrative_ontology:founding_problem_status(hebrew_vitality__hybrid_continuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_vitality__hybrid_continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hebrew_vitality__hybrid_continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_vitality__hybrid_continuity_reading, 0.18, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_vitality__hybrid_continuity_reading_tests).
:- end_tests(hebrew_vitality__hybrid_continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.18 at the interval's end): the account moves no material resources, and what it moves is explanatory authority. Suppression is very low (0.10) because no one is coerced into accepting it and the sibling readings remain available. Accessibility collapse is moderate-low (0.35): once the layered account is understood the binary accounts are harder to hold naively, but they are not closed off. Resistance is moderate (0.45): both siblings resist the reframing - the liturgical reading because it demotes ritual continuity to an enabler, the native reading because it makes a 'dead' register a necessary cause. Theater is 0.30: a share of the account's activity is ceremonial (anniversary narratives of the 'miracle of Hebrew'), decreasing over the interval as institutional stake increases. All temporal series share one grid (0, 6, 12, 18, 24, 30) so no metric is sampled at a point another lacks.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. The speech community sits near the beneficiary end, with constrained exit keeping d from reaching zero. The liturgical custodians are institutional and constrained: their register is recognized but subordinated, so their d sits near the symmetric middle. The revivalists and the Academy are mobile agenda setters, closer to the beneficiary end. The excluded communities have no beneficiary or victim declaration at all: their directionality is whatever the canonical fallback yields, and that is exactly the gap omega displaced_languages_boundary records. The Haredi seat is genuinely dual - it holds the substrate but pays for the vernacular state - so its secondary role should not be collapsed into either side.
 *
 * DIRECTIONALITY LOGIC:
 *   Only the speech community is declared a beneficiary, because the arrangement's demonstrable subsidy is a living language and nothing in this reading's operation targets anyone. No victims are declared: the reading is an account, not an imposition, and the communities displaced during Hebrewization are seated as excluded rather than as payers. That seating is a judgment, not a discovery: if the reconstruction component is inseparable from the coercive monolingualism that suppressed Yiddish and Judeo-Arabic, those seats should move to payer, their d should rise toward the target end, and aggregate chi should rise with it. Omega displaced_languages_boundary names this open question instead of settling it.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading guards against two opposite mandatrophic errors. Treating the liturgical arrangement as a living language mistakes theater for vitality: a preserved register is not a speech community. Treating the revival as creation ex nihilo mistakes coordination for miracle: Hebrew had a corpus, a style, and a literate public. Requiring both substrate and reconstruction blocks classification as pure rope (the vernacular did need deliberate institutional enforcement) and as pure snare (the substrate and the vernacular genuinely coordinate a speech community). What remains unresolved is whether the reconstruction's coercive side belongs inside the constraint or outside it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (hybrid_continuity_reading) of the kernel hebrew_vitality; where exactly does the disagreement with the sibling readings (liturgical_reading, native_daily_reading) lie?',
    'Compare the three readings'' axioms: the liturgical reading locates vitality in ritual continuity, the native reading in intergenerational native use, and this reading in the layered combination. Resolution would come from comparative cases where one register persisted while the other was built.',
    'If the disagreement is merely terminological (what ''vitality'' names), the kernel is a single constraint with observer-dependent description; if it is structural, the three readings are three constraints with different epsilon values, and this reading''s low epsilon is a fact about the synthesis rather than about the arrangement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the disagreement between sibling readings of the Hebrew vitality kernel.').

omega_variable(
    liturgical_necessity_counterfactual,
    'Was the liturgical-textual substrate causally necessary for vernacular revival, or merely concomitant?',
    'Comparative evidence from languages with strong liturgical preservation but no vernacular revival (Church Slavonic, Ge''ez, Coptic, the Arabic diglossia) and from vernacular revivals with weak liturgical substrates (Cornish, Hawaiian, Maori).',
    'If the substrate is not necessary, this reading collapses into the native_daily reading and its epsilon should move toward that sibling''s; if the substrate is necessary but clearly insufficient, the hybrid account is vindicated as coordination rather than as reframing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(liturgical_necessity_counterfactual, empirical, 'Whether liturgical preservation was causally necessary for Hebrew''s vernacular revival.').

omega_variable(
    benignity_of_the_continuity_account,
    'Does the layered-continuity account have beneficiaries at all, or does it serve no one''s interests (as the manifest expected: no clear beneficiary/victim structure)?',
    'Trace who cites the account: state curricula, liturgical institutions, academic programs, language-revitalization advocates. Evidence that it is institutionalized as a legitimating narrative would establish a beneficiary structure the manifest did not anticipate.',
    'If the account is institutionalized to legitimize the vernacular state or the liturgical establishment, epsilon is understated and the claimed rope should be reassessed toward a hybrid type; if it circulates only as disinterested scholarship, the rope claim stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(benignity_of_the_continuity_account, empirical, 'Whether the continuity synthesis is genuinely non-extractive or quietly legitimating.').

omega_variable(
    displaced_languages_boundary,
    'Are the speakers of Yiddish and Judeo-Arabic displaced by Hebrewization part of this constraint''s victims, or external context?',
    'Examine whether the hybrid reading''s reconstruction component is separable from the coercive monolingualism that suppressed those languages, using archival work on school bans, the language war of the 1920s-30s, and immigrant absorption policy.',
    'If inseparable, the arrangement is closer to a tangled rope or snare with declared victims and higher epsilon; if separable, the low-epsilon rope reading is accurate and the displaced communities stay as excluded voices only.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(displaced_languages_boundary, conceptual, 'Whether Hebrew vernacularization''s displaced languages fall inside this constraint''s extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_vitality__hybrid_continuity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebrew_vitality_hybrid_tr_t0, hebrew_vitality__hybrid_continuity_reading, theater_ratio, 0, 0.45).
narrative_ontology:measurement_basis(hebrew_vitality_hybrid_tr_t0, observed).
narrative_ontology:measurement(hebrew_vitality_hybrid_tr_t6, hebrew_vitality__hybrid_continuity_reading, theater_ratio, 6, 0.42).
narrative_ontology:measurement_basis(hebrew_vitality_hybrid_tr_t6, observed).
narrative_ontology:measurement(hebrew_vitality_hybrid_tr_t12, hebrew_vitality__hybrid_continuity_reading, theater_ratio, 12, 0.38).
narrative_ontology:measurement_basis(hebrew_vitality_hybrid_tr_t12, observed).
narrative_ontology:measurement(hebrew_vitality_hybrid_tr_t18, hebrew_vitality__hybrid_continuity_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement_basis(hebrew_vitality_hybrid_tr_t18, observed).
narrative_ontology:measurement(hebrew_vitality_hybrid_tr_t24, hebrew_vitality__hybrid_continuity_reading, theater_ratio, 24, 0.32).
narrative_ontology:measurement_basis(hebrew_vitality_hybrid_tr_t24, observed).
narrative_ontology:measurement(hebrew_vitality_hybrid_tr_t30, hebrew_vitality__hybrid_continuity_reading, theater_ratio, 30, 0.3).
narrative_ontology:measurement_basis(hebrew_vitality_hybrid_tr_t30, observed).

% Extraction over time
narrative_ontology:measurement(hebrew_vitality_hybrid_be_t0, hebrew_vitality__hybrid_continuity_reading, base_extractiveness, 0, 0.08).
narrative_ontology:measurement_basis(hebrew_vitality_hybrid_be_t0, observed).
narrative_ontology:measurement(hebrew_vitality_hybrid_be_t6, hebrew_vitality__hybrid_continuity_reading, base_extractiveness, 6, 0.11).
narrative_ontology:measurement_basis(hebrew_vitality_hybrid_be_t6, observed).
narrative_ontology:measurement(hebrew_vitality_hybrid_be_t12, hebrew_vitality__hybrid_continuity_reading, base_extractiveness, 12, 0.14).
narrative_ontology:measurement_basis(hebrew_vitality_hybrid_be_t12, observed).
narrative_ontology:measurement(hebrew_vitality_hybrid_be_t18, hebrew_vitality__hybrid_continuity_reading, base_extractiveness, 18, 0.16).
narrative_ontology:measurement_basis(hebrew_vitality_hybrid_be_t18, observed).
narrative_ontology:measurement(hebrew_vitality_hybrid_be_t24, hebrew_vitality__hybrid_continuity_reading, base_extractiveness, 24, 0.17).
narrative_ontology:measurement_basis(hebrew_vitality_hybrid_be_t24, observed).
narrative_ontology:measurement(hebrew_vitality_hybrid_be_t30, hebrew_vitality__hybrid_continuity_reading, base_extractiveness, 30, 0.18).
narrative_ontology:measurement_basis(hebrew_vitality_hybrid_be_t30, observed).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(hebrew_vitality__hybrid_continuity_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hebrew_vitality__hybrid_continuity_reading, identity_coordination).
narrative_ontology:affects_constraint(hebrew_vitality__hybrid_continuity_reading, hebrew_vitality__liturgical_reading).
narrative_ontology:affects_constraint(hebrew_vitality__hybrid_continuity_reading, hebrew_vitality__native_daily_reading).

% DUAL FORMULATION NOTE:
% The Hebrew-vitality kernel is decomposed into three readings rather than one constraint because epsilon changes with the observable: judged by ritual continuity the arrangement is nearly non-extractive, judged by vernacular generational transmission it is extractive, judged by the layered account it is low-epsilon coordination. Per the epsilon-invariance principle these are separate constraints sharing a kernel, linked here so contamination in one propagates to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
