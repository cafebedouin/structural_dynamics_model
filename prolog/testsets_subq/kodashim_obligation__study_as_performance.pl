% ============================================================================
% CONSTRAINT STORY: kodashim_obligation__study_as_performance
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kodashim_obligation__study_as_performance, []).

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
 *   constraint_id: kodashim_obligation__study_as_performance
 *   human_readable: Study of Sacrificial Law as Performance of the Cosmic Function
 *   domain: religious/legal/textual
 *
 * SUMMARY:
 *   Kodashim, the order of the Mishnah and Talmud that treats the sacrificial
 *   cult, is still studied long after the Temple that performed it is gone.
 *   This reading holds that the study is not a report about a dead
 *   institution but the continuation of its function: whoever occupies
 *   himself with the law of the offering has performed the offering, and the
 *   Temple's physical absence does not impair the law's efficacy. The reading
 *   is one of three declared readings of the kodashim_obligation kernel (with
 *   study_as_archive and study_as_preparation); it shares the text and the
 *   practice with them but not the constraint, since the readings assign
 *   different epsilon, different beneficiaries, and different structural
 *   dependence on restoration. The parties are the study houses and their
 *   interpretive authorities, the diaspora congregations who fund and recite,
 *   the women barred from the central study seat, the restoration movements
 *   whose claim this reading renders unnecessary, and the academic observers.
 *
 * KEY AGENTS:
 *   - rabbinic_interpretive_authorities: Agenda setter and beneficiary (institutional/constrained) â administer the curriculum and receive jurisdiction from the performance framing
 *   - study_house_communities: Primary beneficiary and secondary payer (moderate/constrained) â receive merit and community; bear time and income costs
 *   - diaspora_congregations: Beneficiary and secondary payer (organized/mobile) â recite and fund, with real exit
 *   - women_excluded_from_beit_midrash: Excluded voice (moderate/constrained) â would contest who performs and for whom
 *   - temple_restoration_advocates: Excluded voice (organized/constrained) â deny that study substitutes for the rite
 *   - academic_students_of_judaism: Analytical observer (analytical/analytical) â describe the practice without settling its truth
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kodashim_obligation__study_as_performance, 0.18).
domain_priors:suppression_score(kodashim_obligation__study_as_performance, 0.2).
domain_priors:theater_ratio(kodashim_obligation__study_as_performance, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kodashim_obligation__study_as_performance, extractiveness, 0.18).
narrative_ontology:constraint_metric(kodashim_obligation__study_as_performance, suppression_requirement, 0.2).
narrative_ontology:constraint_metric(kodashim_obligation__study_as_performance, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kodashim_obligation__study_as_performance, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(kodashim_obligation__study_as_performance, resistance, 0.15).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kodashim_obligation__study_as_performance, rope).
narrative_ontology:human_readable(kodashim_obligation__study_as_performance, "Study of Sacrificial Law as Performance of the Cosmic Function").
narrative_ontology:topic_domain(kodashim_obligation__study_as_performance, "religious/legal/textual").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kodashim_obligation__study_as_performance, 'ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4').
narrative_ontology:cs_kernel_codification('ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4', fixed_text).
narrative_ontology:cs_authority_grounding('ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4', lineage).
narrative_ontology:cs_interpretation_layer_present('ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4').
narrative_ontology:cs_reading_relation('ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4', kodashim_obligation__study_as_archive, forecloses).
narrative_ontology:cs_reading_relation('ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4', kodashim_obligation__study_as_preparation, influences).
narrative_ontology:cs_axiom('ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4', foundational, study_is_the_performance_not_a_memorial).
narrative_ontology:cs_axiom_status(study_is_the_performance_not_a_memorial, holdable).
narrative_ontology:cs_axiom_grounding('ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4', study_is_the_performance_not_a_memorial, deontological).
narrative_ontology:cs_axiom('ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4', foundational, temple_absence_does_not_condition_efficacy).
narrative_ontology:cs_axiom_status(temple_absence_does_not_condition_efficacy, holdable).
narrative_ontology:cs_axiom_grounding('ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4', temple_absence_does_not_condition_efficacy, theological).
narrative_ontology:cs_axiom('ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4', secondary, temple_restoration_is_not_required_for_efficacy).
narrative_ontology:cs_axiom_status(temple_restoration_is_not_required_for_efficacy, holdable).
narrative_ontology:cs_axiom_grounding('ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4', temple_restoration_is_not_required_for_efficacy, theological).
narrative_ontology:cs_reference_frame('ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4', study_as_continuous_avodah).
narrative_ontology:cs_drift_state('ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4', contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('ebd33e3d-4ae4-4b53-84e8-c0849ae0dfd4', '').
narrative_ontology:cs_kernel_id(kodashim_obligation__study_as_performance, kodashim_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kodashim_obligation__study_as_performance, study_house_communities).
narrative_ontology:constraint_beneficiary(kodashim_obligation__study_as_performance, rabbinic_interpretive_authorities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(kodashim_obligation__study_as_performance, diaspora_congregations).
narrative_ontology:constraint_victim(kodashim_obligation__study_as_performance, study_house_communities).
narrative_ontology:constraint_victim(kodashim_obligation__study_as_performance, diaspora_congregations).
narrative_ontology:constraint_vindicates(kodashim_obligation__study_as_performance, cosmic_sacrificial_order).
narrative_ontology:constraint_vindicates(kodashim_obligation__study_as_performance, study_as_avodah).
narrative_ontology:constraint_vindicates(kodashim_obligation__study_as_performance, temple_independence_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Decide what counts as study, which texts enter the curriculum, and when study satisfies the obligation of sacrifice. The framing that study is itself the performance extends their jurisdiction over liturgy, education, and communal discipline. They can reinterpret the doctrine, but they cannot abandon it without losing the authority it carries.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_performance, rabbinic_interpretive_authorities, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(kodashim_obligation__study_as_performance, rabbinic_interpretive_authorities, beneficiary).

% Spend years reasoning through the laws of the offerings in the study hall. They receive the merit the reading claims, a community of learning, and a share in the continuity of the tradition; they give their time, often their income, and much of their lives. Leaving would mean leaving a whole social world, not just a subject.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_performance, study_house_communities, beneficiary,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(kodashim_obligation__study_as_performance, study_house_communities, payer).

% Recite the sacrificial order in daily prayer and the Avodah on Yom Kippur, and fund the study houses that maintain the practice. They receive consolation, liturgical continuity, and a share in the merit claimed; they give donations and deference. They can join another congregation or drop the practice, which makes their support a choice rather than an obligation.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_performance, diaspora_congregations, beneficiary,
    organized, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(kodashim_obligation__study_as_performance, diaspora_congregations, payer).

% In the traditional institutions that carry this practice, women study in separate frameworks or not at all. They would have something to say about who performs the function and for whom it is performed; they are not seated in the institution that defines the performance.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_performance, women_excluded_from_beit_midrash, excluded,
    moderate, biographical, constrained, global).

% Hold that the sacrificial law is binding but cannot be carried out until the Temple is rebuilt, and work toward rebuilding it. This reading's premise that the Temple's absence is irrelevant leaves their claim without a seat in the performance; they in turn treat the performance claim as a substitute for what they regard as the real rite.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_performance, temple_restoration_advocates, excluded,
    organized, generational, constrained, national).

% Read the same texts as historical and literary documents, date the sources that make study stand in for sacrifice, and compare the practice with other traditions that moved ritual into text. They neither collect the merit nor bear the obligation, and they can describe the performance claim without having to settle whether it is true.
narrative_ontology:constraint_stakeholder(kodashim_obligation__study_as_performance, academic_students_of_judaism, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kodashim_obligation__study_as_performance, rabbinic_interpretive_authorities).
narrative_ontology:fixing_cost_class(kodashim_obligation__study_as_performance, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared canon, calendar, and curriculum for a dispersed community without a cult site, so that the sacrificial order stays a common object of interpretation, liturgy, and identity across communities that cannot gather at one altar.
% TRANSFER_FUNCTION: Moves study time, donations, and interpretive deference from households and congregations into study houses and rabbinic institutions; moves merit, liturgical texts, consolation, and legal guidance back to the community, with authority accumulating in the interpretive class.
% ABSENT_VOICES: Women outside the central study seat; secular and historical-critical readers who treat the practice as heritage; Temple-restoration advocates who deny that study can stand in for the rite; and the offered animals, whose standpoint the sacrificial frame never consults. Each would contest part of the performance claim; none is seated where the claim is defined.
% DISAPPEARANCE_RATIONALE: Curricula, yeshiva institutions, the daily recitation of the offerings, the Yom Kippur Avodah, and the authority that ties them together would all reorganize. Congregations would need another practice of continuity, and the jurisdiction that rides on this framing would contract sharply.
% FOUNDING_PROBLEM: How to keep the covenant and its cultic order alive after the Temple's destruction without declaring the sacrificial law obsolete.
% FOUNDING_PROBLEM_CORROBORATION: The sources that originate the claim (Menachot 110a; Leviticus Rabbah) come from the benefiting class and cannot corroborate it alone. Outside that class: the liturgy itself, which has recited the offerings daily and the Avodah on Yom Kippur for centuries, shows communities acting on the sufficiency claim; historians of late-antique Judaism document the rabbinic transposition of the cult into study and prayer; and the restoration movements, by denying sufficiency, attest that the claim is doing structural work.
narrative_ontology:disappearance_verdict(kodashim_obligation__study_as_performance, world_rearranges).
narrative_ontology:founding_problem_status(kodashim_obligation__study_as_performance, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kodashim_obligation__study_as_performance, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kodashim_obligation__study_as_performance, 'none', 1).
narrative_ontology:epsilon_provenance(kodashim_obligation__study_as_performance, 0.18, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kodashim_obligation__study_as_performance_tests).
:- end_tests(kodashim_obligation__study_as_performance_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.18) because the transfers the practice organizes are voluntary study time and donations that return as liturgy, education, and community; no captive class pays a rent. Suppression is low (0.20): no one is coerced into Kodashim study, although the interpretive authorities control the curriculum. Theater is moderate (0.30): recitation of the offerings is performative by design, and the share of activity that is liturgical recitation rather than legal study has grown; at 0.30 the reading's own claim that recitation IS performance still carries most of the activity. Accessibility collapse is 0.35: leaving means leaving a community, but exits exist (secular Jewish life, other movements, academic study). Resistance is 0.15: the practice is rarely resisted; the strongest opposition is interpretive, from the archive and preparation readings. The time series runs on one shared grid from the destruction (70) to the present (2025): extraction rises with institutionalization and yeshiva funding, peaks in the post-war reconstruction, and declines slightly as academic and secular frames take over the public description of the practice.
 *
 * PERSPECTIVAL GAP:
 *   From the study-house seat the practice is an obligation that completes what the Temple began; from the rabbinic seat it is the same act plus the jurisdiction it carries; from the excluded seat it is a gate that defines who performs; from the restoration seat it is a rival claim to the real rite; from the academic seat it is a late-antique transposition of ritual into text. The engine computes these seats separately. The authored claim (rope) is the author's structural judgment that the coordinating function dominates, not a verdict the seats must share.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: study_house_communities (receive merit, learning, and community at the cost of time and income) and rabbinic_interpretive_authorities (receive jurisdiction and curriculum control). No victim group is declared. The strongest candidate, women barred from the central study seat, is recorded as an excluded voice because the gender gate belongs to the study house generally rather than to the sacrificial-law practice specifically; if that judgment is wrong the story moves toward tangled_rope (omega gender_gate_separate_constraint). Diaspora congregations are beneficiaries and secondary payers: they receive liturgy and continuity and give donations and deference, with mobile exit.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the practice is a live act or a maintained shell. The archive reading would classify it as a piton (theatrical maintenance of a dead rite); the preparation reading as a scaffold (transitional until restoration); this reading as a rope (live coordination with light institutional extraction). The metrics that separate them are theater_ratio (0.30, not above 0.5) and extractiveness (0.18, not above 0.5). The mandate is not judged dead: the practice still organizes real institutions and real community life, and the reading's claim is not refuted merely by the Temple's absence.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the readings of kodashim_obligation actually sit?',
    'Compare the three readings'' structural data: the archive reading assigns no cosmic function and no obligation; the preparation reading assigns obligation but conditions efficacy on the Temple''s restoration; this reading assigns obligation and full efficacy without the Temple.',
    'If the disagreement is only about the Temple''s necessity, archive and preparation collapse into variants of one constraint; if it is about the kind of act the study is, the three readings are three constraints with three different epsilon values, as authored here.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading (study_as_performance) of the kernel kodashim_obligation; the location of the disagreement among readings is an open question.').

omega_variable(
    cosmic_order_or_institution_as_beneficiary,
    'Is the beneficiary of this constraint the cosmic order itself, as the reading holds, or the human institutions that administer the performance?',
    'Compare communities where the practice is funded and authoritative with communities where it is lay and voluntaristic; if extraction tracks institutional authority rather than ritual labor, the human institutions are the real beneficiary seat.',
    'If the cosmic order is the beneficiary, extraction is zero by construction and the constraint is a pure rope; if the institutions capture, the same practice is a low-extraction tangled rope, and the reading''s zero-extraction claim is a cover story.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cosmic_order_or_institution_as_beneficiary, conceptual, 'Whether the reading''s declared beneficiary is the cosmic order or the institutions that carry the practice.').

omega_variable(
    temple_absence_compensation_or_independence,
    'Is the claim that the Temple''s absence is irrelevant a doctrinal truth or a compensation structure for the loss?',
    'Liturgical-historical comparison: does the performative claim intensify when restoration expectation rises (compensation) or when it falls (independence)?',
    'If compensation, the founding problem is better described as dead and the practice is identity-maintenance with a live theater component, moving the story toward the archive reading and toward piton.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(temple_absence_compensation_or_independence, empirical, 'Whether performative study is an independent act or a compensation for the lost rite.').

omega_variable(
    gender_gate_separate_constraint,
    'Is the exclusion of women from the central study seat a separate constraint or part of this one?',
    'Apply the epsilon-invariance test: measure the performative reading''s extraction for women and for men; if epsilon changes with the seat, it is a different constraint.',
    'If it is part of this constraint, the no-victim claim is false and the type moves to tangled_rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gender_gate_separate_constraint, conceptual, 'Whether the study house''s gender gate belongs to this constraint''s structure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kodashim_obligation__study_as_performance, 70, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(koda_tr_t70, kodashim_obligation__study_as_performance, theater_ratio, 70, 0.08).
narrative_ontology:measurement(koda_tr_t500, kodashim_obligation__study_as_performance, theater_ratio, 500, 0.14).
narrative_ontology:measurement(koda_tr_t1000, kodashim_obligation__study_as_performance, theater_ratio, 1000, 0.2).
narrative_ontology:measurement(koda_tr_t1500, kodashim_obligation__study_as_performance, theater_ratio, 1500, 0.24).
narrative_ontology:measurement(koda_tr_t1800, kodashim_obligation__study_as_performance, theater_ratio, 1800, 0.24).
narrative_ontology:measurement(koda_tr_t1945, kodashim_obligation__study_as_performance, theater_ratio, 1945, 0.28).
narrative_ontology:measurement(koda_tr_t1975, kodashim_obligation__study_as_performance, theater_ratio, 1975, 0.32).
narrative_ontology:measurement(koda_tr_t2025, kodashim_obligation__study_as_performance, theater_ratio, 2025, 0.3).

% Extraction over time
narrative_ontology:measurement(koda_be_t70, kodashim_obligation__study_as_performance, base_extractiveness, 70, 0.04).
narrative_ontology:measurement(koda_be_t500, kodashim_obligation__study_as_performance, base_extractiveness, 500, 0.1).
narrative_ontology:measurement(koda_be_t1000, kodashim_obligation__study_as_performance, base_extractiveness, 1000, 0.13).
narrative_ontology:measurement(koda_be_t1500, kodashim_obligation__study_as_performance, base_extractiveness, 1500, 0.15).
narrative_ontology:measurement(koda_be_t1800, kodashim_obligation__study_as_performance, base_extractiveness, 1800, 0.2).
narrative_ontology:measurement(koda_be_t1945, kodashim_obligation__study_as_performance, base_extractiveness, 1945, 0.24).
narrative_ontology:measurement(koda_be_t1975, kodashim_obligation__study_as_performance, base_extractiveness, 1975, 0.21).
narrative_ontology:measurement(koda_be_t2025, kodashim_obligation__study_as_performance, base_extractiveness, 2025, 0.18).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(kodashim_obligation__study_as_performance, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kodashim_obligation__study_as_performance, identity_coordination).
narrative_ontology:affects_constraint(kodashim_obligation__study_as_performance, kodashim_obligation__study_as_archive).
narrative_ontology:affects_constraint(kodashim_obligation__study_as_performance, kodashim_obligation__study_as_preparation).

% DUAL FORMULATION NOTE:
% The kernel 'Kodashim obligation' decomposes into three readings with different epsilon and different Temple-dependence: archive (heritage and identity, no obligation, Temple irrelevant), performance (this story: study enacts the cosmic function; the reading assigns zero extraction, the author measures light institutional extraction; Temple irrelevant), preparation (binding but unperformable; Temple restoration structurally necessary). They share a text and a practice but not a constraint; the family is linked so contamination analysis can propagate between them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
