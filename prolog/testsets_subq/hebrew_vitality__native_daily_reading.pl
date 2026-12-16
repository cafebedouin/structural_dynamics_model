% ============================================================================
% CONSTRAINT STORY: hebrew_vitality__native_daily_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_vitality__native_daily_reading, []).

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
 *   constraint_id: hebrew_vitality__native_daily_reading
 *   human_readable: Hebrew Vitality Standard: Native Daily Generation over Liturgical Preservation
 *   domain: sociolinguistics/language_revitalization/jewish_studies
 *
 * SUMMARY:
 *   Hebrew was for centuries a written and recited language with no native
 *   vernacular base, sustained by liturgy, study and correspondence. The
 *   vernacular project of the late nineteenth and twentieth centuries
 *   redefined its vitality: a language lives only when children acquire it as
 *   a first language for ordinary purposes, and ritual recitation, however
 *   continuous, preserves rather than generates. That standard was
 *   institutionalized in the Hebrew school network, the Language Council and
 *   later the statutory academy, and in the state's absorption apparatus; it
 *   organized a population speaking dozens of languages into one speech
 *   community and, in doing so, declassified the liturgical register that had
 *   carried the language for two millennia. This story assesses the standing
 *   arrangement by its own criterion, native generation, and finds that it
 *   coordinates a real communication good while imposing concentrated costs
 *   on the communities whose Hebrew was exclusively sacred and whose
 *   vernaculars were displaced.
 *
 * KEY AGENTS:
 *   - hebrew_language_academy: administers the vitality standard (institutional/constrained)
 *   - zionist_state_building_institutions: collects the legitimacy of a unified language (institutional/mobile)
 *   - native_hebrew_speakers: satisfies the criterion by birth (organized/constrained)
 *   - traditional_liturgical_communities: bears the desacralization cost (moderate/constrained)
 *   - yiddish_preserving_haredi_communities: refuses vernacular Hebrew on identity grounds (organized/identity_locked)
 *   - judeo_arabic_speaking_communities: lost its vernaculars in the absorption decades (moderate/constrained)
 *   - language_revitalization_scholars: analytical observers (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_vitality__native_daily_reading, 0.47).
domain_priors:suppression_score(hebrew_vitality__native_daily_reading, 0.55).
domain_priors:theater_ratio(hebrew_vitality__native_daily_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_vitality__native_daily_reading, extractiveness, 0.47).
narrative_ontology:constraint_metric(hebrew_vitality__native_daily_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(hebrew_vitality__native_daily_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_vitality__native_daily_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(hebrew_vitality__native_daily_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_vitality__native_daily_reading, tangled_rope).
narrative_ontology:human_readable(hebrew_vitality__native_daily_reading, "Hebrew Vitality Standard: Native Daily Generation over Liturgical Preservation").
narrative_ontology:topic_domain(hebrew_vitality__native_daily_reading, "sociolinguistics/language_revitalization/jewish_studies").

domain_priors:requires_active_enforcement(hebrew_vitality__native_daily_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_vitality__native_daily_reading, '5498cf4b-19c9-4ebc-a826-7eba2b24d652').
narrative_ontology:cs_kernel_codification('5498cf4b-19c9-4ebc-a826-7eba2b24d652', fixed_text).
narrative_ontology:cs_authority_grounding('5498cf4b-19c9-4ebc-a826-7eba2b24d652', practice).
narrative_ontology:cs_interpretation_layer_present('5498cf4b-19c9-4ebc-a826-7eba2b24d652').
narrative_ontology:cs_reading_relation('5498cf4b-19c9-4ebc-a826-7eba2b24d652', hebrew_vitality__liturgical_reading, forecloses).
narrative_ontology:cs_reading_relation('5498cf4b-19c9-4ebc-a826-7eba2b24d652', hebrew_vitality__hybrid_continuity_reading, coexists_with).
narrative_ontology:cs_axiom('5498cf4b-19c9-4ebc-a826-7eba2b24d652', foundational, native_transmission_is_the_vitality_criterion).
narrative_ontology:cs_axiom_status(native_transmission_is_the_vitality_criterion, holdable).
narrative_ontology:cs_axiom_grounding('5498cf4b-19c9-4ebc-a826-7eba2b24d652', native_transmission_is_the_vitality_criterion, conventional).
narrative_ontology:cs_axiom('5498cf4b-19c9-4ebc-a826-7eba2b24d652', foundational, liturgical_recitation_generates_no_new_speakers).
narrative_ontology:cs_axiom_status(liturgical_recitation_generates_no_new_speakers, holdable).
narrative_ontology:cs_axiom_grounding('5498cf4b-19c9-4ebc-a826-7eba2b24d652', liturgical_recitation_generates_no_new_speakers, empirically_contingent).
narrative_ontology:cs_reference_frame('5498cf4b-19c9-4ebc-a826-7eba2b24d652', native_vernacular_transmission_standard).
narrative_ontology:cs_drift_state('5498cf4b-19c9-4ebc-a826-7eba2b24d652', contemporary_multilingual_israel, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('5498cf4b-19c9-4ebc-a826-7eba2b24d652', '').
narrative_ontology:cs_kernel_id(hebrew_vitality__native_daily_reading, hebrew_vitality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_vitality__native_daily_reading, zionist_state_building_institutions).
narrative_ontology:constraint_beneficiary(hebrew_vitality__native_daily_reading, native_hebrew_speakers).
narrative_ontology:constraint_victim(hebrew_vitality__native_daily_reading, traditional_liturgical_communities).
narrative_ontology:constraint_victim(hebrew_vitality__native_daily_reading, yiddish_preserving_haredi_communities).
narrative_ontology:constraint_victim(hebrew_vitality__native_daily_reading, judeo_arabic_speaking_communities).
narrative_ontology:constraint_vindicates(hebrew_vitality__native_daily_reading, vernacular_primacy_hypothesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The statutory language academy (descended from the Language Council founded in 1890, established by law in 1953) coins terms, publishes dictionaries and grammar decisions, and certifies what counts as correct Hebrew. It treats native speech as the measure of a living language and the prayer register as a historical corpus to be mined for vocabulary. Its authority rests on state law and professional expertise, and its rulings are followed unevenly by speakers, publishers and schools.
narrative_ontology:constraint_stakeholder(hebrew_vitality__native_daily_reading, hebrew_language_academy, agenda_setter,
    institutional, generational, constrained, national).

% The pre-state yishuv organizations and later the Israeli state's education and absorption apparatus, which adopted Hebrew as the medium of instruction and administration and financed the school network, ulpan and the academy. They gathered a population speaking dozens of languages into one speech community, which supplied a unified administration, a national literature and a basis for legitimacy. The consolidation shows in the institutions themselves: they are the seat equipped by the national-language project, and they can change policy in ways the other seats cannot.
narrative_ontology:constraint_stakeholder(hebrew_vitality__native_daily_reading, zionist_state_building_institutions, beneficiary,
    institutional, generational, mobile, national).

% The first generation raised speaking Hebrew at home and in school, and their descendants, today the majority Jewish population of Israel. They hold a fully modern vernacular with literature, slang and a native canon, and their ordinary speech is what satisfies the vitality criterion. They also carry maintenance costs: literacy in the classical texts is uneven, English dominates higher education and professional life, and they are bound to the language for work, family and citizenship.
narrative_ontology:constraint_stakeholder(hebrew_vitality__native_daily_reading, native_hebrew_speakers, beneficiary,
    organized, biographical, constrained, national).

% Observant Jewish communities in Jerusalem and the diaspora for whom Hebrew was for centuries exclusively the language of prayer, study and correspondence, recited daily but not spoken as a vernacular. Their liturgical register became the vernacular of a secular state, used in traffic signs, courts and the army. They still pray in the same words, but the words are no longer theirs alone, and their claim to be the living custodians of the language is not what the vitality criterion recognizes. They can leave neither the text nor the state's use of it.
narrative_ontology:constraint_stakeholder(hebrew_vitality__native_daily_reading, traditional_liturgical_communities, payer,
    moderate, generational, constrained, global).

% Hasidic and other haredi communities (for example the Edah HaCharedit in Jerusalem) that keep Yiddish as everyday vernacular and treat Hebrew as a sanctified tongue not to be used for ordinary speech. They raise native speakers in another language while conducting a rich religious life in Hebrew texts, which is the sharpest practical objection to the claim that a language lives only when it is spoken natively for daily purposes. Their language choice is constitutive of who they are, so shifting to Hebrew would not be a change of convenience but a change of identity.
narrative_ontology:constraint_stakeholder(hebrew_vitality__native_daily_reading, yiddish_preserving_haredi_communities, payer,
    organized, generational, identity_locked, national).

% Jewish communities from the Middle East and North Africa who arrived speaking Arabic, Kurdish, Judeo-Persian, Ladino and other languages. In the absorption decades their languages carried low prestige, were discouraged in schools and transit camps, and were rarely transmitted, so the second generation shifted to Hebrew within one or two generations. They gained access to the national language and its economy and lost vernaculars with their own literatures. The shift is now largely irreversible.
narrative_ontology:constraint_stakeholder(hebrew_vitality__native_daily_reading, judeo_arabic_speaking_communities, payer,
    moderate, biographical, constrained, national).

% Linguists and sociolinguists working within frameworks on reversing language shift, and historians of the revival who question the 'miracle' narrative. They compare Hebrew to other revived or revitalized languages and produce the evidence any account would use. They have no stake in the outcome of language policy beyond the accuracy of the account.
narrative_ontology:constraint_stakeholder(hebrew_vitality__native_daily_reading, language_revitalization_scholars, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hebrew_vitality__native_daily_reading, zionist_state_building_institutions).
narrative_ontology:fixing_cost_class(hebrew_vitality__native_daily_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared everyday language for a population that arrived speaking dozens of languages, and through the classical register a common textual heritage, enabling schooling, labor markets, administration, literature and civic participation in one code.
% TRANSFER_FUNCTION: Moves cultural authority and communicative capacity from liturgical and diaspora-language communities to state institutions and native speakers: the costs of language shift are paid by the communities that lost their vernaculars, while the gains of a unified speech community are collected by the state and by native speakers.
% ABSENT_VOICES: Judeo-Arabic and Yiddish speakers whose vernaculars were displaced, and observant communities for whom the secular use of Hebrew is a desecration, are weakly represented in the bodies that define vitality; they speak in scholarly literature, in haredi institutions and in liturgical settings rather than in the academy's proceedings.
% DISAPPEARANCE_RATIONALE: The language would keep being spoken, but the arrangements that depend on the criterion would reorganize: the academy's statutory authority, the school system's allocation of Hebrew primacy, the classification of haredi Yiddish as non-vitality, and the funding of ulpan and language education. Liturgical communities would gain standing as bearers rather than preservers of the language.
% FOUNDING_PROBLEM: A dispersed people speaking many languages had no shared vernacular, while the common written register was accessible mainly to a religious elite; daily life, schooling and a modern economy needed a spoken language that could be acquired natively.
% FOUNDING_PROBLEM_CORROBORATION: The state and the academy attest the problem is live-but-managed, citing maintenance and English pressure; observant and diaspora communities attest it was never merely vernacular; historians and sociolinguists outside the benefiting institutions split on whether revival is complete. No party outside the Hebrew-speaking institutions attests that the original problem is simply solved.
narrative_ontology:disappearance_verdict(hebrew_vitality__native_daily_reading, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_vitality__native_daily_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_vitality__native_daily_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hebrew_vitality__native_daily_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_vitality__native_daily_reading, 0.47, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_vitality__native_daily_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(hebrew_vitality__native_daily_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(hebrew_vitality__native_daily_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.47) because the coordination function is real (a shared vernacular across an immigrant society) while the costs are concentrated: desacralization for observant communities, one-to-two-generation language loss for Judeo-Arabic and Yiddish speakers. Suppression (0.55) is higher than the final extraction figure because the coercive language apparatus peaked in the absorption decades (measurement at T=84) and has since declined without disappearing. Theater (0.34) is driven by the certification apparatus: academy decisions, national book events, ulpan as a symbol, and vitality statistics that count native speakers while classical literacy recedes. Accessibility collapse (0.52) is middling because alternatives (Yiddish, Arabic, English, liturgical-only Hebrew) remain possible but costly, and resistance (0.45) comes from haredi refusal of vernacular Hebrew and from scholars who contest the revival narrative. Boltzmann coordination type was authored as identity_coordination because the vitality criterion functions primarily as boundary maintenance for a national collective; information_standard was considered but the constraint is about who counts as a bearer of the language, not about encoding conventions. The claimed type is authored independently of these scores.
 *
 * PERSPECTIVAL GAP:
 *   From the state and academy seats the standard is a description of linguistic health that institutions merely serve, and liturgical communities are beneficiaries of a language that was preserved for them. From the observant seats the same standard is an imposed redefinition: their Hebrew was never silent or dead, it was recited daily for two millennia, and the native criterion recasts them as custodians rather than owners. From the native speakers' seat the standard is nearly invisible, since it names what their childhood already was. The engine computes these seats separately; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: state-building institutions collect legitimacy and administrative capacity from a unified language; native speakers collect a full vernacular. Victims: observant communities bear the desacralization cost, Yiddish-preserving haredi communities bear a status cost because their vernacular is classified as non-vitality, and Judeo-Arabic speakers bore the language-loss cost. Exit options do the differentiation: haredi communities are identity-locked, so their directionality sits nearer the target end, while the state institutions are mobile and sit near the beneficiary end. No directionality overrides were authored because the beneficiary/victim declarations plus exit options already separate these seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was to create and sustain a Hebrew vernacular. It is largely fulfilled within Israel, which is why the genealogy status is contested rather than live: the certifying institutions continue to operate and their disappearance would rearrange status and funding even though the language would keep being spoken. Tangled rope rather than snare is claimed because the coordination output is genuine and alternatives were not wholly suppressed (haredi Yiddish and Arabic persist); tangled rope rather than rope because the costs are concentrated on identifiable communities and are held in place by statutory institutions. If the desacralization cost proves small or voluntary, the constraint moves toward rope; if the vernacular proves to have been impossible without the liturgical substrate, the distinction between life and preservation collapses and the extraction attributed to the native criterion is overstated.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'This constraint is one reading of the hebrew_vitality kernel: does Hebrew''s vitality consist in native daily generation, in unbroken liturgical use, or in the liturgical substrate as necessary enabler? The language data alone do not settle which reading the kernel supports.',
    'Apply a single accepted vitality metric (UNESCO''s intergenerational transmission factors or Fishman''s graded scale) to the vernacular and liturgical populations separately, specifying in advance which population''s transmission counts.',
    'If liturgical continuity counts as vitality, the beneficiary/victim structure inverts: observant communities become the bearers of the language''s life and the state vernacular project the party that displaced them.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Kernel under-determination between native, liturgical and hybrid readings of Hebrew vitality.').

omega_variable(
    liturgical_substrate_as_enabler,
    'Was vernacular revival possible only because of the liturgical substrate (a shared written register and the oral familiarity of prayer), making native generation a continuation rather than a break?',
    'Comparative evidence from other revived vernaculars, reconstruction of the first native cohort''s linguistic input, and the education system''s documented reliance on classical texts.',
    'If the substrate was necessary, the distinction between life and preservation is a distinction without a difference, favoring the hybrid reading and lowering the extraction attributed to native-only standards.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(liturgical_substrate_as_enabler, empirical, 'Whether liturgy served as a necessary enabler of the vernacular.').

omega_variable(
    desacralization_cost_imposed_or_chosen,
    'How large is the loss borne by observant communities from the secularization of Hebrew, and is it imposed on them or incurred voluntarily by adherents who participate in the Hebrew-speaking economy?',
    'Attitudinal and ethnographic data, documented rabbinic positions on vernacular Hebrew, and measured language shift within those communities.',
    'A large imposed cost pushes extractiveness toward snare-level extraction; a small or voluntary one lowers it toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(desacralization_cost_imposed_or_chosen, empirical, 'Magnitude and attributability of the desacralization cost.').

omega_variable(
    criterion_demographic_inversion,
    'If the fastest-growing native-Hebrew-speaking population is the community that fuses liturgy with daily life, does the native-generation criterion still distinguish vitality from ritual preservation?',
    'Sectoral demographic projections and household language surveys cross-tabulated with religious observance.',
    'If the criterion can no longer separate the categories, the reading''s foundational distinction erodes and the arrangement drifts toward a formal standard without function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(criterion_demographic_inversion, empirical, 'Whether native-speaker demographics still track the secular-vernacular criterion.').

omega_variable(
    natural_fact_or_constructed_standard,
    'Is native transmission a natural law of language ecology, in which case the arrangement is a description no one could change, or a constructed standard serving particular institutions?',
    'Evidence on languages that persist without native speakers (Latin, Sanskrit, Ge''ez as liturgical cases) and on languages that die despite native speakers (declining transmission ratios).',
    'If it is a natural law, the constraint is a mountain and the beneficiaries are incidental; if constructed, the extraction attributed to it is real and the beneficiaries are structural.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(natural_fact_or_constructed_standard, conceptual, 'Natural-law versus constructed-standard framing of the vitality criterion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_vitality__native_daily_reading, 0, 140).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t0, hebrew_vitality__native_daily_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(hebr_tr_t28, hebrew_vitality__native_daily_reading, theater_ratio, 28, 0.15).
narrative_ontology:measurement(hebr_tr_t56, hebrew_vitality__native_daily_reading, theater_ratio, 56, 0.21).
narrative_ontology:measurement(hebr_tr_t84, hebrew_vitality__native_daily_reading, theater_ratio, 84, 0.27).
narrative_ontology:measurement(hebr_tr_t112, hebrew_vitality__native_daily_reading, theater_ratio, 112, 0.31).
narrative_ontology:measurement(hebr_tr_t140, hebrew_vitality__native_daily_reading, theater_ratio, 140, 0.34).

% Extraction over time
narrative_ontology:measurement(hebr_be_t0, hebrew_vitality__native_daily_reading, base_extractiveness, 0, 0.25).
narrative_ontology:measurement(hebr_be_t28, hebrew_vitality__native_daily_reading, base_extractiveness, 28, 0.33).
narrative_ontology:measurement(hebr_be_t56, hebrew_vitality__native_daily_reading, base_extractiveness, 56, 0.42).
narrative_ontology:measurement(hebr_be_t84, hebrew_vitality__native_daily_reading, base_extractiveness, 84, 0.51).
narrative_ontology:measurement(hebr_be_t112, hebrew_vitality__native_daily_reading, base_extractiveness, 112, 0.49).
narrative_ontology:measurement(hebr_be_t140, hebrew_vitality__native_daily_reading, base_extractiveness, 140, 0.47).

% Suppression requirement over time
narrative_ontology:measurement(hebr_su_t0, hebrew_vitality__native_daily_reading, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(hebr_su_t28, hebrew_vitality__native_daily_reading, suppression_requirement, 28, 0.3).
narrative_ontology:measurement(hebr_su_t56, hebrew_vitality__native_daily_reading, suppression_requirement, 56, 0.48).
narrative_ontology:measurement(hebr_su_t84, hebrew_vitality__native_daily_reading, suppression_requirement, 84, 0.68).
narrative_ontology:measurement(hebr_su_t112, hebrew_vitality__native_daily_reading, suppression_requirement, 112, 0.6).
narrative_ontology:measurement(hebr_su_t140, hebrew_vitality__native_daily_reading, suppression_requirement, 140, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hebrew_vitality__native_daily_reading, identity_coordination).
narrative_ontology:affects_constraint(hebrew_vitality__native_daily_reading, hebrew_vitality__liturgical_reading).
narrative_ontology:affects_constraint(hebrew_vitality__native_daily_reading, hebrew_vitality__hybrid_continuity_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the hebrew_vitality constraint family. The family decomposes the colloquial label 'Hebrew vitality' into structurally distinct claims, each with its own extractiveness and its own beneficiary/victim structure. The native reading influences the other two because it is the institutionally established standard they must either argue against or accommodate.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
