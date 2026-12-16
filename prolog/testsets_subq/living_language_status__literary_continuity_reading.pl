% ============================================================================
% CONSTRAINT STORY: living_language_status__literary_continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_living_language_status__literary_continuity_reading, []).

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
 *   constraint_id: living_language_status__literary_continuity_reading
 *   human_readable: Literary Continuity Criterion of Living-Language Status
 *   domain: sociolinguistics/religious-studies/nationalism-studies
 *
 * SUMMARY:
 *   Hebrew in the late eighteenth century was a written language with a large
 *   liturgical and scholarly corpus and no community of native speakers. The
 *   maskilic periodicals that began with Ha-Me'assef in 1783, and the prose
 *   and poetry that followed through the nineteenth century, established a
 *   different test of the language's condition: a language is living while it
 *   remains a productive medium for new literary and intellectual work,
 *   whatever the state of everyday speech. The criterion was administered by
 *   editors, critics, and authors who decided what counted as good new
 *   Hebrew, and it was sustained by subscription networks, printing houses,
 *   and a small reading public. It gave a dispersed community a single modern
 *   register and gave its literate class the authority to certify the
 *   language's vitality. It did not require that anyone speak the language,
 *   and most Jews did not read it.
 *
 * KEY AGENTS:
 *   - maskilim_editors: Agenda setter and beneficiary (organized/constrained) â administer the vitality criterion through periodicals and criticism and collect cultural authority
 *   - hebrew_literary_authors: Beneficiary and payer (moderate/constrained) â produce new work, gain standing, bear the precariousness of a thin market
 *   - illiterate_non_literary_speakers: Primary target (powerless/trapped) â daily speakers whose use the criterion does not register
 *   - rabbinical_authorities: Institutional target (institutional/constrained) â lose gatekeeping authority over Hebrew education and print
 *   - women_excluded_from_hebrew_letters: Excluded (powerless/trapped) â barred from the educational path to Hebrew literacy
 *   - comparative_language_scholars: Analytical observer (analytical/analytical) â evaluate vitality criteria across languages
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(living_language_status__literary_continuity_reading, 0.4).
domain_priors:suppression_score(living_language_status__literary_continuity_reading, 0.3).
domain_priors:theater_ratio(living_language_status__literary_continuity_reading, 0.2).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(living_language_status__literary_continuity_reading, extractiveness, 0.4).
narrative_ontology:constraint_metric(living_language_status__literary_continuity_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(living_language_status__literary_continuity_reading, theater_ratio, 0.2).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(living_language_status__literary_continuity_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(living_language_status__literary_continuity_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(living_language_status__literary_continuity_reading, tangled_rope).
narrative_ontology:human_readable(living_language_status__literary_continuity_reading, "Literary Continuity Criterion of Living-Language Status").
narrative_ontology:topic_domain(living_language_status__literary_continuity_reading, "sociolinguistics/religious-studies/nationalism-studies").

domain_priors:requires_active_enforcement(living_language_status__literary_continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(living_language_status__literary_continuity_reading, '72dd8a3f-ebea-4f5d-970f-209cec343c1f').
narrative_ontology:cs_kernel_codification('72dd8a3f-ebea-4f5d-970f-209cec343c1f', distributed).
narrative_ontology:cs_authority_grounding('72dd8a3f-ebea-4f5d-970f-209cec343c1f', practice).
narrative_ontology:cs_interpretation_layer_present('72dd8a3f-ebea-4f5d-970f-209cec343c1f').
narrative_ontology:cs_reading_relation('72dd8a3f-ebea-4f5d-970f-209cec343c1f', living_language_status__liturgical_preservation_reading, influences).
narrative_ontology:cs_reading_relation('72dd8a3f-ebea-4f5d-970f-209cec343c1f', living_language_status__native_generation_reading, forecloses).
narrative_ontology:cs_axiom('72dd8a3f-ebea-4f5d-970f-209cec343c1f', foundational, literary_medium_sufficiency).
narrative_ontology:cs_axiom_status(literary_medium_sufficiency, holdable).
narrative_ontology:cs_axiom_grounding('72dd8a3f-ebea-4f5d-970f-209cec343c1f', literary_medium_sufficiency, conventional).
narrative_ontology:cs_axiom('72dd8a3f-ebea-4f5d-970f-209cec343c1f', secondary, demographic_speech_criterion_rejected).
narrative_ontology:cs_axiom_status(demographic_speech_criterion_rejected, holdable).
narrative_ontology:cs_axiom_grounding('72dd8a3f-ebea-4f5d-970f-209cec343c1f', demographic_speech_criterion_rejected, instrumental).
narrative_ontology:cs_reference_frame('72dd8a3f-ebea-4f5d-970f-209cec343c1f', literary_republic_of_letters).
narrative_ontology:cs_drift_state('72dd8a3f-ebea-4f5d-970f-209cec343c1f', contemporary, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('72dd8a3f-ebea-4f5d-970f-209cec343c1f', '').
narrative_ontology:cs_kernel_id(living_language_status__literary_continuity_reading, living_language_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(living_language_status__literary_continuity_reading, maskilim_editors).
narrative_ontology:constraint_beneficiary(living_language_status__literary_continuity_reading, hebrew_literary_authors).
narrative_ontology:constraint_victim(living_language_status__literary_continuity_reading, illiterate_non_literary_speakers).
narrative_ontology:constraint_victim(living_language_status__literary_continuity_reading, rabbinical_authorities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(living_language_status__literary_continuity_reading, hebrew_literary_authors).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Edit and publish the Hebrew periodicals and almanacs, judge which new Hebrew counts as good prose, and certify in print that the language is living. Subscription income, communal approval, and the authority to speak for the language flow to them. Exit is constrained: dropping the criterion means dropping the literary career and the maskilic project, while returning to rabbinic study is closed by conviction and assimilation would cost them the Hebrew project entirely.
narrative_ontology:constraint_stakeholder(living_language_status__literary_continuity_reading, maskilim_editors, agenda_setter,
    organized, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(living_language_status__literary_continuity_reading, maskilim_editors, beneficiary).

% Write the prose, poetry, and scholarship that the criterion counts as vitality. They gain standing as writers and a share of the small reading public's attention, but they depend on editors, subscribers, and printers, and most cannot live from Hebrew letters alone. Their exit is constrained: they can write in Yiddish or German for a larger market, but doing so forfeits the status that Hebrew confers.
narrative_ontology:constraint_stakeholder(living_language_status__literary_continuity_reading, hebrew_literary_authors, beneficiary,
    moderate, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(living_language_status__literary_continuity_reading, hebrew_literary_authors, payer).

% Speak the everyday vernacular, pray in Hebrew without reading modern Hebrew, and send their children to traditional schools. The vitality criterion does not register their language use, and the print and educational resources that follow the criterion go to a literate minority they are not part of. They are trapped by illiteracy: entering the literary sphere would take years of schooling the community does not provide them.
narrative_ontology:constraint_stakeholder(living_language_status__literary_continuity_reading, illiterate_non_literary_speakers, payer,
    powerless, biographical, trapped, local).

% Control traditional education, printing approvals, and communal courts. The literary criterion moves the power to certify Hebrew's condition from them to secular editors and authors, and it licenses genres and reading practices they would otherwise ban. Their exit is constrained: they can ban books and issue rulings, but they cannot stop the print market without losing the community's print capacity.
narrative_ontology:constraint_stakeholder(living_language_status__literary_continuity_reading, rabbinical_authorities, payer,
    institutional, generational, constrained, continental).

% Are barred from the schools and study houses where Hebrew literacy is produced and from the maskilic societies that publish; their literacy is in Yiddish and the vernacular. The criterion registers almost nothing of their language use. Exit is unavailable: the educational path into Hebrew letters is closed to them by institutions the editors do not open.
narrative_ontology:constraint_stakeholder(living_language_status__literary_continuity_reading, women_excluded_from_hebrew_letters, excluded,
    powerless, biographical, trapped, local).

% Analyze vitality criteria across languages, comparing literary-only languages such as Latin, Church Slavonic, and literary Chinese with speech communities that have no literary production. They neither collect from nor pay into the arrangement, and they can revise the framework of analysis without changing their own material situation.
narrative_ontology:constraint_stakeholder(living_language_status__literary_continuity_reading, comparative_language_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(living_language_status__literary_continuity_reading, maskilim_editors).
narrative_ontology:fixing_cost_class(living_language_status__literary_continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Fixes a shared criterion of linguistic vitality and a common literary register, so that dispersed writers can recognize one another's work as belonging to one continuing language, and so that print, subscription, and schooling can be organized around a single medium of modern expression.
% TRANSFER_FUNCTION: Moves cultural authority and the power to certify a language's status from religious to literary institutions, and channels print, subscription, and educational resources toward literary production; the vitality credential flows from the non-reading majority to a small literate public.
% ABSENT_VOICES: The non-reading and vernacular-speaking majority, women barred from Hebrew education, and the rabbinic authorities whose criterion of preservation is displaced are not seated where vitality is defined. The first would ask why their daily speech counts for nothing, the second why their literacy is not literacy, the third why continuity of study is not life.
% DISAPPEARANCE_RATIONALE: Hebrew literary institutions, curricula, periodicals, and the authority of editors and critics are built on this criterion. If it vanished, resources and status would reallocate to whichever criterion replaced it, and the canon and the idea of a Hebrew republic of letters would have to be rebuilt on a different foundation.
% FOUNDING_PROBLEM: Eighteenth-century Hebrew had a large liturgical and scholarly corpus but almost no contemporary secular prose or reading public. The maskilim needed a way to claim that the language could carry modern thought without a population of native speakers, since none existed.
% FOUNDING_PROBLEM_CORROBORATION: The maskilim and their literary heirs attest the problem as live, but they are beneficiaries and their testimony is interested. From outside the beneficiary set: traditional rabbinic authorities attest that the problem was misdescribed, since Hebrew was never not living while it was studied and recited; historians of Hebrew literature document both the genuine innovation and its narrow readership; and sociolinguists of language shift attest that literary production alone does not sustain a speech community. No attestation from the non-reading majority survives in their own voice.
narrative_ontology:disappearance_verdict(living_language_status__literary_continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(living_language_status__literary_continuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(living_language_status__literary_continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(living_language_status__literary_continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(living_language_status__literary_continuity_reading, 0.4, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(living_language_status__literary_continuity_reading_tests).
:- end_tests(living_language_status__literary_continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The constraint is claimed as a tangled rope because it does two things at once: it solved a genuine coordination problem (a dispersed literary community with a shared modern register, a canon, and a way to recognize new work) and it transferred authority and resources to a small literate class while defining the majority's language use out of the vitality account. Extractiveness is moderate (0.40) rather than high because the material extraction is thin: the constraint moves status and scarce print resources, not rents on a mass market. Suppression is low-moderate (0.30) because enforcement is editorial rather than coercive: gatekeeping, subscription, and canon formation. Accessibility collapse (0.45) and resistance (0.40) reflect that vernacular and liturgical alternatives stayed available and in active use; the literary criterion never monopolized the language. Theater ratio is moderate (0.20): real literary output coexisted with a vitality claim that outran the readership. The temporal series runs on one shared time grid. Extraction rises as the apparatus institutionalizes (editors, schools, a literary market), while the theater ratio peaks around 1820, when periodicals repeatedly collapsed and the vitality claim did its heaviest ideological work with its thinnest readership, then declines as the literary sphere became genuinely productive.
 *
 * PERSPECTIVAL GAP:
 *   From the editors' seat the criterion is a coordination achievement: it created modern Hebrew prose, a canon, and a public. From the seat of the non-reading majority the same criterion is an exclusion that spends communal resources on a medium they cannot use. From the rabbinic seat it is a transfer of gatekeeping authority. The engine computes these seat-level divergences from role, power, and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   maskilim_editors are the structural beneficiaries: they administer the criterion and collect its cultural authority, so their d sits toward the beneficiary end, damped further by their organized power and constrained exit. hebrew_literary_authors sit nearer the symmetric point: they gain standing from the criterion and bear the precariousness of a thin market, with constrained exit. illiterate_non_literary_speakers are full targets: they pay through the reallocation of education and print and are trapped by illiteracy. rabbinical_authorities are targets of the authority transfer with constrained exit, so their d is high but below the trapped seats. women_excluded_from_hebrew_letters are targets with no exit at all and sit nearest the full-target end.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the literary criterion still does the work it was created for. It was created for a language with no native speakers and a thin secular literature. After vernacularization it is no longer load-bearing for Hebrew itself, though it remains load-bearing for other literary-only languages and for diaspora and heritage communities. The founding-problem status is authored as contested rather than dead: the institutions built on the criterion still function and still certify vitality, but the problem they were built for has been transformed rather than solved. I do not assert a resolved mandate.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_criterion_under_determination,
    'Is a language living because it is a productive literary medium, because its sacred texts are continuously recited, or because it is transmitted as a mother tongue?',
    'Hold the referent fixed (Hebrew of the Haskalah period) and compare what each criterion predicts about resource allocation, status certification, and who counts as a speaker; test against languages that are literary-only, liturgical-only, or speech-only.',
    'If the native-transmission criterion is correct, this reading''s beneficiary set collapses to a professional literary class and its low-extraction claim is false for the great majority of speakers; if the literary criterion is correct, the excluded majority are beneficiaries of a preservation they do not read.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_criterion_under_determination, conceptual, 'Kernel under-determination: which criterion of vitality the community is actually using.').

omega_variable(
    literary_vitality_vs_speech_vitality,
    'Does sustained literary production track a language''s continued existence, or can a language be highly productive in print while its everyday speaker base disappears?',
    'Longitudinal comparison of languages with active literary output and collapsing speech communities against languages with robust speech and suppressed literary output; for Hebrew, compare the nineteenth-century literary sphere''s readership against contemporary speech data.',
    'If literary vitality is decoupled from speech vitality, the criterion measures elite vitality rather than language vitality and the constraint moves toward snare; if they are coupled, the criterion is a genuine coordination mechanism and the tangled-rope classification holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(literary_vitality_vs_speech_vitality, empirical, 'Whether literary productivity measures language vitality or elite vitality.').

omega_variable(
    readership_scale,
    'How large was the Hebrew reading public in the Haskalah period, and can a literary sphere of a few hundred readers support the claim that the language is living?',
    'Subscription lists, print runs, library and estate inventories, and citation networks of the periodicals, compared against contemporaneous Yiddish print runs.',
    'A very small readership would justify a much higher theater ratio and strengthen the reading that the vitality claim is a credential for cultural authority rather than a description of use; a sizable readership would support the coordination reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(readership_scale, empirical, 'Scale of the reading public relative to the vitality claim.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(living_language_status__literary_continuity_reading, 1783, 1920).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(livi_tr_t1783, living_language_status__literary_continuity_reading, theater_ratio, 1783, 0.15).
narrative_ontology:measurement(livi_tr_t1800, living_language_status__literary_continuity_reading, theater_ratio, 1800, 0.22).
narrative_ontology:measurement(livi_tr_t1820, living_language_status__literary_continuity_reading, theater_ratio, 1820, 0.3).
narrative_ontology:measurement(livi_tr_t1850, living_language_status__literary_continuity_reading, theater_ratio, 1850, 0.28).
narrative_ontology:measurement(livi_tr_t1881, living_language_status__literary_continuity_reading, theater_ratio, 1881, 0.25).
narrative_ontology:measurement(livi_tr_t1905, living_language_status__literary_continuity_reading, theater_ratio, 1905, 0.22).
narrative_ontology:measurement(livi_tr_t1920, living_language_status__literary_continuity_reading, theater_ratio, 1920, 0.2).

% Extraction over time
narrative_ontology:measurement(livi_be_t1783, living_language_status__literary_continuity_reading, base_extractiveness, 1783, 0.28).
narrative_ontology:measurement(livi_be_t1800, living_language_status__literary_continuity_reading, base_extractiveness, 1800, 0.3).
narrative_ontology:measurement(livi_be_t1820, living_language_status__literary_continuity_reading, base_extractiveness, 1820, 0.32).
narrative_ontology:measurement(livi_be_t1850, living_language_status__literary_continuity_reading, base_extractiveness, 1850, 0.34).
narrative_ontology:measurement(livi_be_t1881, living_language_status__literary_continuity_reading, base_extractiveness, 1881, 0.37).
narrative_ontology:measurement(livi_be_t1905, living_language_status__literary_continuity_reading, base_extractiveness, 1905, 0.39).
narrative_ontology:measurement(livi_be_t1920, living_language_status__literary_continuity_reading, base_extractiveness, 1920, 0.4).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(living_language_status__literary_continuity_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(living_language_status__literary_continuity_reading, identity_coordination).
narrative_ontology:affects_constraint(living_language_status__literary_continuity_reading, living_language_status__liturgical_preservation_reading).
narrative_ontology:affects_constraint(living_language_status__literary_continuity_reading, living_language_status__native_generation_reading).

% DUAL FORMULATION NOTE:
% One reading of the living_language_status kernel; the sibling readings are separate constraint stories linked here. They share the referent but differ in the criterion of vitality, so each carries its own extractiveness.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
