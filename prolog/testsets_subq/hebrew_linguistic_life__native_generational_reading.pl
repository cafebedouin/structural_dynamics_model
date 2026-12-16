% ============================================================================
% CONSTRAINT STORY: hebrew_linguistic_life__native_generational_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_linguistic_life__native_generational_reading, []).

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
 *   constraint_id: hebrew_linguistic_life__native_generational_reading
 *   human_readable: Native Generational Criterion of Hebrew Linguistic Life
 *   domain: sociolinguistics/religious_studies/nationalism_studies
 *
 * SUMMARY:
 *   This is one reading - native_generational_reading - of the contested
 *   kernel hebrew_linguistic_life. It holds that a language is alive only
 *   when children acquire it as a mother tongue and use it for all daily
 *   functions, including secular mundane speech. On this reading Hebrew was
 *   not alive between the end of the ancient vernacular and the beginnings of
 *   the revival, whatever was preserved in liturgy and literature; the
 *   revival is therefore a genuine revival rather than a continuation, and
 *   the same criterion that measures it also measures what was given up: the
 *   diaspora vernaculars whose children were moved into Hebrew. The
 *   constraint is the standing arrangement this reading describes and which
 *   the Yishuv and the State of Israel enforced: Hebrew-medium schooling, the
 *   language establishment, the absorption apparatus, and a monolingual
 *   public sphere. KEY AGENTS (by structural relationship):
 *   hebrew_language_establishment - agenda setter
 *   (institutional/constrained), administers the criterion and collects
 *   authority from it; yiddish_speaking_communities - primary payer
 *   (organized/constrained), the largest displaced vernacular;
 *   ladino_speaking_communities - payer (moderate/constrained);
 *   mizrahi_arabic_speaking_immigrants - payer (moderate/constrained);
 *   haredi_yiddish_maintaining_communities - payer and standing
 *   counterexample (organized/identity_locked);
 *   first_native_hebrew_generation - beneficiary and payer (moderate/mobile);
 *   native_hebrew_speaking_public - beneficiary (organized/mobile);
 *   immigrant_grandparents - payer (powerless/trapped);
 *   palestinian_arabic_speaking_citizens - excluded (moderate/constrained);
 *   language_vitality_researchers - analytical observer
 *   (analytical/analytical).
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_linguistic_life__native_generational_reading, 0.55).
domain_priors:suppression_score(hebrew_linguistic_life__native_generational_reading, 0.45).
domain_priors:theater_ratio(hebrew_linguistic_life__native_generational_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_linguistic_life__native_generational_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(hebrew_linguistic_life__native_generational_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(hebrew_linguistic_life__native_generational_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_linguistic_life__native_generational_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(hebrew_linguistic_life__native_generational_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_linguistic_life__native_generational_reading, tangled_rope).
narrative_ontology:human_readable(hebrew_linguistic_life__native_generational_reading, "Native Generational Criterion of Hebrew Linguistic Life").
narrative_ontology:topic_domain(hebrew_linguistic_life__native_generational_reading, "sociolinguistics/religious_studies/nationalism_studies").

domain_priors:requires_active_enforcement(hebrew_linguistic_life__native_generational_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_linguistic_life__native_generational_reading, 'dc482711-07e3-48f4-b0b5-b52296fc54f9').
narrative_ontology:cs_kernel_codification('dc482711-07e3-48f4-b0b5-b52296fc54f9', formalized).
narrative_ontology:cs_authority_grounding('dc482711-07e3-48f4-b0b5-b52296fc54f9', practice).
narrative_ontology:cs_interpretation_layer_present('dc482711-07e3-48f4-b0b5-b52296fc54f9').
narrative_ontology:cs_reading_relation('dc482711-07e3-48f4-b0b5-b52296fc54f9', hebrew_linguistic_life__liturgical_preservation_reading, forecloses).
narrative_ontology:cs_reading_relation('dc482711-07e3-48f4-b0b5-b52296fc54f9', hebrew_linguistic_life__marketplace_pidgin_reading, influences).
narrative_ontology:cs_axiom('dc482711-07e3-48f4-b0b5-b52296fc54f9', foundational, mother_tongue_transmission_is_criterion).
narrative_ontology:cs_axiom_status(mother_tongue_transmission_is_criterion, holdable).
narrative_ontology:cs_axiom_grounding('dc482711-07e3-48f4-b0b5-b52296fc54f9', mother_tongue_transmission_is_criterion, empirically_contingent).
narrative_ontology:cs_axiom('dc482711-07e3-48f4-b0b5-b52296fc54f9', foundational, domain_completeness_including_secular_required).
narrative_ontology:cs_axiom_status(domain_completeness_including_secular_required, holdable).
narrative_ontology:cs_axiom_grounding('dc482711-07e3-48f4-b0b5-b52296fc54f9', domain_completeness_including_secular_required, instrumental).
narrative_ontology:cs_axiom('dc482711-07e3-48f4-b0b5-b52296fc54f9', secondary, diaspora_vernaculars_yield_the_home_domain).
narrative_ontology:cs_axiom_status(diaspora_vernaculars_yield_the_home_domain, overridden).
narrative_ontology:cs_axiom_grounding('dc482711-07e3-48f4-b0b5-b52296fc54f9', diaspora_vernaculars_yield_the_home_domain, conventional).
narrative_ontology:cs_reference_frame('dc482711-07e3-48f4-b0b5-b52296fc54f9', continuous_mother_tongue_transmission).
narrative_ontology:cs_drift_state('dc482711-07e3-48f4-b0b5-b52296fc54f9', contemporary_multilingual_israel, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('dc482711-07e3-48f4-b0b5-b52296fc54f9', '').
narrative_ontology:cs_kernel_id(hebrew_linguistic_life__native_generational_reading, hebrew_linguistic_life).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_linguistic_life__native_generational_reading, hebrew_language_establishment).
narrative_ontology:constraint_beneficiary(hebrew_linguistic_life__native_generational_reading, first_native_hebrew_generation).
narrative_ontology:constraint_beneficiary(hebrew_linguistic_life__native_generational_reading, native_hebrew_speaking_public).
narrative_ontology:constraint_victim(hebrew_linguistic_life__native_generational_reading, yiddish_speaking_communities).
narrative_ontology:constraint_victim(hebrew_linguistic_life__native_generational_reading, ladino_speaking_communities).
narrative_ontology:constraint_victim(hebrew_linguistic_life__native_generational_reading, mizrahi_arabic_speaking_immigrants).
narrative_ontology:constraint_victim(hebrew_linguistic_life__native_generational_reading, haredi_yiddish_maintaining_communities).
narrative_ontology:constraint_victim(hebrew_linguistic_life__native_generational_reading, immigrant_grandparents).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(hebrew_linguistic_life__native_generational_reading, first_native_hebrew_generation).
narrative_ontology:constraint_vindicates(hebrew_linguistic_life__native_generational_reading, intergenerational_transmission_as_vitality_criterion).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The teachers, teacher seminaries, the Hebrew Language Committee and later the Academy, the ulpan network, and the publishing apparatus that administer the criterion. It decides what counts as correct Hebrew, who is admitted to Hebrew schooling, and which home languages are treated as problems to be solved. Its authority and budgets depend on Hebrew's continuing success as a vernacular, so it is bound to the criterion it administers: to abandon it would be to abandon its own mandate.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__native_generational_reading, hebrew_language_establishment, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(hebrew_linguistic_life__native_generational_reading, hebrew_language_establishment, beneficiary).

% The largest Jewish vernacular community of the immigrant waves, with its own press, theatre, schools, and political parties. In the Yishuv and the new state its language was excluded from state schooling, stigmatized as diasporic, and its institutions denied public standing; its speakers had to shift to Hebrew to take part in public life. It pays in the everyday sense: its language stopped being passed to children. Exit into Hebrew was available but cost the thing the community was.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__native_generational_reading, yiddish_speaking_communities, payer,
    organized, biographical, constrained, national).

% Sephardic immigrants whose language had neither a state nor a school system behind it. They were absorbed into Hebrew-speaking institutions that treated Ladino as a folkloric remnant, and their children moved to Hebrew within a generation. The cost is an entire literary and oral tradition losing its speakers, with few institutions left to carry it.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__native_generational_reading, ladino_speaking_communities, payer,
    moderate, biographical, constrained, national).

% Jews from Arab and North African countries who arrived speaking Arabic or Judeo-Arabic as a mother tongue. Absorption institutions, transit camps, and Hebrew schooling devalued their language while Hebrew was held up as the language of the new person; Arabic was at the same time the language of the state's adversaries and of a large minority inside it. Their shift to Hebrew was faster than that of the veteran Yiddish-speaking public, and the earlier language became a stigma to shed rather than an inheritance to keep.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__native_generational_reading, mizrahi_arabic_speaking_immigrants, payer,
    moderate, biographical, constrained, national).

% Ultra-Orthodox communities for whom Yiddish is the language of the home, the yeshiva, and the study house. They resisted the criterion from the inside: their children do not pass the test the revivalists set for a living language, and many regard mundane Hebrew use with religious suspicion. They bore stigma and exclusion from state institutions, and their continued transmission of Yiddish is the standing counterexample to the criterion's exclusivity. To leave Yiddish would be to leave the community.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__native_generational_reading, haredi_yiddish_maintaining_communities, payer,
    organized, generational, identity_locked, national).

% The children for whom Hebrew became a mother tongue, including those raised in kibbutz children's houses and in immigrant families where the parents spoke something else. They received a complete vernacular and the status of being the new Hebrew. They also paid: many could not speak with their grandparents or parents in the parents' language, and the ancestral languages were not available to them as adults. Their Hebrew is mobile - it goes anywhere - which is exactly what the criterion promised.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__native_generational_reading, first_native_hebrew_generation, beneficiary,
    moderate, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(hebrew_linguistic_life__native_generational_reading, first_native_hebrew_generation, payer).

% The broad Hebrew-speaking population that inherits the consolidated vernacular: markets, courts, schools, the army, and media all run in one language, and strangers from dozens of origin languages can coordinate without translators. It receives the lasting common good of the language shift without having administered it. Its daily life is also where the criterion's limits show: English in universities and technology, Arabic in a fifth of the population's homes, Yiddish in Haredi neighbourhoods.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__native_generational_reading, native_hebrew_speaking_public, beneficiary,
    organized, biographical, mobile, national).

% The elderly who arrived speaking Yiddish, Ladino, or Arabic and found that their language had no place in the public life of the state their children now inhabited. Many could not hold a conversation with their grandchildren, who answered in Hebrew, and their authority inside the family was diminished by their inability to navigate schools, clinics, and offices. There is no exit within their lifetime: the world their language belonged to is gone.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__native_generational_reading, immigrant_grandparents, payer,
    powerless, biographical, trapped, local).

% Arabic-speaking citizens of the state, whose language was officially recognized at its founding and given 'special status' in the 2018 Nation-State Law. They are not part of the Hebrew vitality project - their daily functions run in Arabic - but they are inside the territory where the criterion governs the public sphere, and they would have something to say about what 'all daily functions' in one language means for a state with two. They are not in the conversation that the criterion frames.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__native_generational_reading, palestinian_arabic_speaking_citizens, excluded,
    moderate, generational, constrained, national).

% Sociolinguists and historians of Hebrew, Yiddish, and Ladino who assess vitality by criteria such as intergenerational transmission, domain coverage, and speaker numbers, and who document both the revival and the language loss that accompanied it. They can compare the Hebrew case with other revivals and with standard vitality frameworks. They neither collect from the arrangement nor are they trapped by it.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__native_generational_reading, language_vitality_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hebrew_linguistic_life__native_generational_reading, native_hebrew_speaking_public).
narrative_ontology:fixing_cost_class(hebrew_linguistic_life__native_generational_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A polity of immigrants from dozens of language backgrounds needs one shared medium for every daily function - markets, courts, schools, workplaces, the army - so that strangers can coordinate without translators and children can inherit a complete language rather than a fragmentary second-language competence.
% TRANSFER_FUNCTION: Moves linguistic inheritance, communicative labour, and public standing from the diaspora vernaculars (Yiddish, Ladino, Arabic) to the Hebrew vernacular public and its institutions: the child's first language, the prestige attached to it, the public sphere, and the budgets and authority of the language establishment.
% ABSENT_VOICES: Those who lost the argument and are no longer in the room: the Yiddish and Ladino speakers of the European communities, largely destroyed before they could object; elderly immigrants who could not speak with their grandchildren; Haredi communities whose transmitted Yiddish is the standing counterexample; and the Arabic-speaking minority, structurally outside the Hebrew public sphere.
% DISAPPEARANCE_RATIONALE: If the native-generational criterion disappeared overnight, the apparatus built on it would reorganize: state schooling could no longer claim Hebrew-only as a pedagogical mandate, Yiddish and Ladino would regain standing as legitimate Jewish languages rather than folkloric remnants, the ulpan and the Academy would lose their justification, and the state's claim to a single national language would lose its theoretical basis. The language would keep being spoken - which is why this is rearrangement and not collapse - but the institutions and legitimacies built on the criterion would rearrange.
% FOUNDING_PROBLEM: Hebrew had no native speakers for roughly seventeen centuries; the Jewish communities of Palestine were multilingual, and the Zionist movement needed a common vernacular to constitute a polity with a unified public sphere rather than a federation of language communities.
% FOUNDING_PROBLEM_CORROBORATION: The founding problem is attested from outside the benefiting parties by the demographic and literary record: Hebrew was a liturgical and literary language with no community of child learners, while Yiddish, Ladino, and Arabic were the spoken tongues of the communities that moved to Palestine. Whether it is still live is disputed: the language establishment attests that Hebrew's vitality still needs institutional defence against English and against the Haredi and Arab sectors; sociolinguists outside the establishment attest that Hebrew's intergenerational transmission is now robust and the founding problem is dead, leaving the apparatus as an instrument of monolingual norm enforcement.
narrative_ontology:disappearance_verdict(hebrew_linguistic_life__native_generational_reading, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_linguistic_life__native_generational_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_linguistic_life__native_generational_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hebrew_linguistic_life__native_generational_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_linguistic_life__native_generational_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_linguistic_life__native_generational_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(hebrew_linguistic_life__native_generational_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(hebrew_linguistic_life__native_generational_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. I claim tangled_rope because the arrangement has a genuine coordination function - a complete shared vernacular covering every daily domain - and asymmetric extraction through the same structure: the Yiddish, Ladino, and Arabic-speaking communities paid for the Hebrew commons with their languages, under institutional pressure rather than only by free choice. Extraction is 0.55 at the interval end: high enough that the losers' loss is real and not compensated within their lifetimes, not so high as to make the arrangement pure extraction, since the coordination good is real and is inherited even by the losers' descendants. Suppression is 0.45 at the end, peaking at 0.72 around 1948: the coercion was administrative and social - exclusion from state schooling, stigma, pressure on the press and theatre, absorption-camp devaluation - and it was never total: Haredi Yiddish persisted, Arabic persisted, English thrives. Theater is 0.35: the claim that Israel speaks one language was always partly performative while daily reality was and is multilingual. All three series share one time grid (1880, 1910, 1935, 1948, 1975, 2020) so every metric is authored at every point; base_properties values are the values at the interval end. Because the foundational premise (native transmission predicts maintenance) is largely supported by the empirical record, the reading's axioms are holdable; the corollary that the diaspora vernaculars had to yield in the home is the one part of the tradition that has been substantially repudiated, so it is marked overridden.
 *
 * PERSPECTIVAL GAP:
 *   From the establishment's seat the arrangement is the rescue of a language from death and the creation of a commons; from the Yiddish or Ladino speaker's seat it is a dispossession carried out by neighbours; from the Haredi seat it is a desecration - the holy tongue made mundane - and an exclusion; from the grandparent's seat it is a wall in the family. The sharpest gap runs through a single family: the grandchild is a mobile beneficiary and the grandparent a trapped payer of the same constraint. The engine computes these per-seat differences from power and exit; the story only declares the structural facts that feed them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the establishment (collects authority, posts, and budgets), the native-speaking public, and the first native generation (collect the vernacular); they sit toward the beneficiary end. Targets are the Yiddish, Ladino, and Mizrahi communities, the grandparents (trapped), and the Haredi maintainers, who are identity-locked and therefore sit nearest the full-target end. No directionality override is declared: the derivation from beneficiary/victim declarations plus exit options already produces the right ordering, and the mixed position of the first native generation - beneficiary and child of the dispossessed - is carried in its situation text and in an omega rather than forced into the arithmetic.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two errors. Reading the revival as pure coordination would erase the coerced abandonment of the diaspora vernaculars; reading it as pure extraction would erase a commons that even the losers' descendants now inherit. Tangled rope keeps both because the same structure that coordinates - one medium for all daily functions - is the structure that extracts: the child's tongue is a scarce resource and someone's language must yield in the home. The counterfactual separating the cases: had the vernacular been built on multilingual schooling with Yiddish or Arabic and Hebrew coexisting, the coordination would have been roughly as good and the extraction much lower - which is what the persistence of Haredi Yiddish and of Arabic suggests. Where the mandate has outlived its function is narrower than the whole constraint: Hebrew-only enforcement in domains where Hebrew's position is not in doubt is the atrophied, performative part.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (native_generational_reading) of the kernel hebrew_linguistic_life. Where is the disagreement with the sibling readings located structurally?',
    'Compare the readings'' criteria for what bears a language''s life: the child''s home (this reading), the study house (liturgical_preservation_reading), the market (marketplace_pidgin_reading).',
    'Read liturgically, the dormancy period is not death and the extraction from Yiddish speakers loses its main justification; read as a pidgin, the revival is one instance of a lingua franca and native acquisition is not decisive. The epsilon here is authored over the standing arrangement under contest, not over the siblings'' arrangements.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement across readings.').

omega_variable(
    dormancy_vs_life,
    'Was Hebrew dead from the end of the ancient vernacular to 1880, or alive in continuous liturgical and literary transmission?',
    'The empirical record is not in dispute - there were no communities of child learners - only the criterion is. The question resolves only by adopting a criterion, which is the kernel contest itself.',
    'If liturgical preservation counts as life, this reading''s core premise is false and the revival is a change of function rather than a revival; if it does not, the revival is a genuine discontinuity and its coercive cost is the price of creating something that did not exist.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dormancy_vs_life, conceptual, 'Whether centuries of liturgical transmission count as linguistic life.').

omega_variable(
    coercion_vs_modernization,
    'Was the abandonment of Yiddish, Ladino, and Arabic in Israel primarily coerced by institutions, or primarily a voluntary shift driven by mobility, modernity, and the desire to enter a new public sphere?',
    'Compare shift rates across communities under different institutional pressure - Haredi communities that resisted kept Yiddish while Mizrahi immigrants under absorption pressure shifted within a generation - together with school records, press restrictions, and testimony.',
    'If mainly voluntary, extraction is lower and the arrangement sits nearer rope; if mainly coerced, it sits nearer snare. The claimed tangled_rope asserts both a real coordination function and real extraction, which is where I believe the evidence lands either way.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coercion_vs_modernization, empirical, 'Whether the language shift was coerced or voluntary.').

omega_variable(
    victim_set_boundary,
    'Does the victim set include only the speakers of the displaced vernaculars, or also the first native Hebrew generation who lost access to their families'' languages?',
    'Post-hoc family communication accounts, language attitudes among second and third generations, and the reclaiming movements (Yiddish, Ladino, Arabic) among descendants.',
    'If the first native generation counts as victims, the beneficiary/victim boundary cuts through families and the mixed character of the arrangement is stronger; if not, the victim set is the diaspora-language communities and the descendants are simply beneficiaries.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_boundary, preference, 'Boundary of the victim set across generations.').

omega_variable(
    suppression_mechanism,
    'Is the suppression measured here structural (school exclusion, press restrictions, public-sphere barriers) or internalized (speakers ashamed of their own language, parents choosing Hebrew for their children)?',
    'Compare communities under the same structural pressure but with different internal attitudes (Haredi retention versus secular Yiddish abandonment), and check whether shift continued after structural barriers relaxed.',
    'If internalized, effective suppression is greater than the structural measure suggests, and the constraint''s persistence would be less dependent on active enforcement than requires_active_enforcement implies.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression of the diaspora vernaculars.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_linguistic_life__native_generational_reading, 1880, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t1880, hebrew_linguistic_life__native_generational_reading, theater_ratio, 1880, 0.15).
narrative_ontology:measurement(hebr_tr_t1910, hebrew_linguistic_life__native_generational_reading, theater_ratio, 1910, 0.5).
narrative_ontology:measurement(hebr_tr_t1935, hebrew_linguistic_life__native_generational_reading, theater_ratio, 1935, 0.45).
narrative_ontology:measurement(hebr_tr_t1948, hebrew_linguistic_life__native_generational_reading, theater_ratio, 1948, 0.4).
narrative_ontology:measurement(hebr_tr_t1975, hebrew_linguistic_life__native_generational_reading, theater_ratio, 1975, 0.3).
narrative_ontology:measurement(hebr_tr_t2020, hebrew_linguistic_life__native_generational_reading, theater_ratio, 2020, 0.35).

% Extraction over time
narrative_ontology:measurement(hebr_be_t1880, hebrew_linguistic_life__native_generational_reading, base_extractiveness, 1880, 0.15).
narrative_ontology:measurement(hebr_be_t1910, hebrew_linguistic_life__native_generational_reading, base_extractiveness, 1910, 0.3).
narrative_ontology:measurement(hebr_be_t1935, hebrew_linguistic_life__native_generational_reading, base_extractiveness, 1935, 0.52).
narrative_ontology:measurement(hebr_be_t1948, hebrew_linguistic_life__native_generational_reading, base_extractiveness, 1948, 0.66).
narrative_ontology:measurement(hebr_be_t1975, hebrew_linguistic_life__native_generational_reading, base_extractiveness, 1975, 0.6).
narrative_ontology:measurement(hebr_be_t2020, hebrew_linguistic_life__native_generational_reading, base_extractiveness, 2020, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(hebr_su_t1880, hebrew_linguistic_life__native_generational_reading, suppression_requirement, 1880, 0.1).
narrative_ontology:measurement(hebr_su_t1910, hebrew_linguistic_life__native_generational_reading, suppression_requirement, 1910, 0.35).
narrative_ontology:measurement(hebr_su_t1935, hebrew_linguistic_life__native_generational_reading, suppression_requirement, 1935, 0.6).
narrative_ontology:measurement(hebr_su_t1948, hebrew_linguistic_life__native_generational_reading, suppression_requirement, 1948, 0.72).
narrative_ontology:measurement(hebr_su_t1975, hebrew_linguistic_life__native_generational_reading, suppression_requirement, 1975, 0.55).
narrative_ontology:measurement(hebr_su_t2020, hebrew_linguistic_life__native_generational_reading, suppression_requirement, 2020, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hebrew_linguistic_life__native_generational_reading, identity_coordination).
narrative_ontology:affects_constraint(hebrew_linguistic_life__native_generational_reading, hebrew_linguistic_life__liturgical_preservation_reading).
narrative_ontology:affects_constraint(hebrew_linguistic_life__native_generational_reading, hebrew_linguistic_life__marketplace_pidgin_reading).

% DUAL FORMULATION NOTE:
% The three stories are readings of one kernel (hebrew_linguistic_life), linked as a family. They share a referent - the Hebrew language's status - but differ in what they take to bear its life: native transmission (this story), liturgical transmission, or inter-communal use. Their epsilon values differ because the extraction each reading attributes to the standing arrangement differs: this reading assigns substantial extraction to the revival's displacement of the diaspora vernaculars, the liturgical reading assigns little because it treats the vernacular shift as a change of domain rather than a rescue, and the pidgin reading assigns little because it treats use as sufficient regardless of who speaks.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
