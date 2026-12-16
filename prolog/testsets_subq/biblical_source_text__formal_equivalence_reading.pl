% ============================================================================
% CONSTRAINT STORY: biblical_source_text__formal_equivalence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_biblical_source_text__formal_equivalence_reading, []).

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
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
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
 *   constraint_id: biblical_source_text__formal_equivalence_reading
 *   human_readable: Formal-Equivalence Translation Standard (source-structure fidelity)
 *   domain: religious/biblical-studies/translation-theory
 *
 * SUMMARY:
 *   This constraint is the translation standard that treats correspondence to
 *   the source language's structure as the primary criterion of fidelity and
 *   assigns intelligibility to the reader and the teaching community as a
 *   subordinate responsibility. It is one reading of the kernel
 *   biblical_source_text: where the dynamic-equivalence reading locates
 *   responsibility for meaning in the translator's grasp of the target
 *   language, and the critical-reconstructive reading insists the textual
 *   basis be settled before either structure or meaning is privileged, this
 *   reading holds the text's own form to be what the community is accountable
 *   to, with comprehension delivered downstream by catechesis and preaching.
 *   The arrangement genuinely coordinates: it gives a multi-lingual community
 *   a shared, publicly checkable object and a defense against the
 *   translator's silent theological substitution. It is also asymmetric: the
 *   access cost falls on readers who lack the languages, and interpretive
 *   authority accrues to those who have them. The interval 0-40 stands in for
 *   roughly four decades of late-twentieth to early-twenty-first century
 *   practice; time points are relative, not dated.
 *
 * KEY AGENTS:
 *   - translation_committees: agenda setter (institutional/constrained) â fix the priority ordering and administer the standard
 *   - hermeneutically_conservative_communities: beneficiary (organized/constrained) â receive textual stability; their recognition legitimates the standard
 *   - credentialed_exegetes: beneficiary (powerful/mobile) â hold the source-language training the standard makes necessary
 *   - non_specialist_lay_readers: payer (moderate/constrained) â carry the comprehension gap as a learning task
 *   - vernacular_language_congregations: payer (powerless/trapped) â bear the bridging cost without the presumed teaching infrastructure
 *   - mother_tongue_translators: excluded (moderate/constrained) â know where constructions fail but are not seated where priorities are fixed
 *   - textual_criticism_scholars: observer (institutional/analytical) â reconstruct the source text the fidelity claim depends on
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(biblical_source_text__formal_equivalence_reading, 0.62).
domain_priors:suppression_score(biblical_source_text__formal_equivalence_reading, 0.48).
domain_priors:theater_ratio(biblical_source_text__formal_equivalence_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(biblical_source_text__formal_equivalence_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(biblical_source_text__formal_equivalence_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(biblical_source_text__formal_equivalence_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(biblical_source_text__formal_equivalence_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(biblical_source_text__formal_equivalence_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(biblical_source_text__formal_equivalence_reading, tangled_rope).
narrative_ontology:human_readable(biblical_source_text__formal_equivalence_reading, "Formal-Equivalence Translation Standard (source-structure fidelity)").
narrative_ontology:topic_domain(biblical_source_text__formal_equivalence_reading, "religious/biblical-studies/translation-theory").

domain_priors:requires_active_enforcement(biblical_source_text__formal_equivalence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(biblical_source_text__formal_equivalence_reading, 'b93d7e12-53a6-45d4-97cf-6d8f14bd1561').
narrative_ontology:cs_kernel_codification('b93d7e12-53a6-45d4-97cf-6d8f14bd1561', fixed_text).
narrative_ontology:cs_authority_grounding('b93d7e12-53a6-45d4-97cf-6d8f14bd1561', lineage).
narrative_ontology:cs_interpretation_layer_present('b93d7e12-53a6-45d4-97cf-6d8f14bd1561').
narrative_ontology:cs_reading_relation('b93d7e12-53a6-45d4-97cf-6d8f14bd1561', biblical_source_text__dynamic_equivalence_reading, coexists_with).
narrative_ontology:cs_reading_relation('b93d7e12-53a6-45d4-97cf-6d8f14bd1561', biblical_source_text__critical_reconstructive_reading, influences).
narrative_ontology:cs_axiom('b93d7e12-53a6-45d4-97cf-6d8f14bd1561', foundational, structural_fidelity_governs_translation).
narrative_ontology:cs_axiom_status(structural_fidelity_governs_translation, holdable).
narrative_ontology:cs_axiom_grounding('b93d7e12-53a6-45d4-97cf-6d8f14bd1561', structural_fidelity_governs_translation, deontological).
narrative_ontology:cs_axiom('b93d7e12-53a6-45d4-97cf-6d8f14bd1561', foundational, comprehension_belongs_to_teaching_office).
narrative_ontology:cs_axiom_status(comprehension_belongs_to_teaching_office, holdable).
narrative_ontology:cs_axiom_grounding('b93d7e12-53a6-45d4-97cf-6d8f14bd1561', comprehension_belongs_to_teaching_office, theological).
narrative_ontology:cs_reference_frame('b93d7e12-53a6-45d4-97cf-6d8f14bd1561', source_structure_transparency).
narrative_ontology:cs_drift_state('b93d7e12-53a6-45d4-97cf-6d8f14bd1561', pluralized_vernacular_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('b93d7e12-53a6-45d4-97cf-6d8f14bd1561', '').
narrative_ontology:cs_kernel_id(biblical_source_text__formal_equivalence_reading, biblical_source_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(biblical_source_text__formal_equivalence_reading, hermeneutically_conservative_communities).
narrative_ontology:constraint_beneficiary(biblical_source_text__formal_equivalence_reading, credentialed_exegetes).
narrative_ontology:constraint_victim(biblical_source_text__formal_equivalence_reading, non_specialist_lay_readers).
narrative_ontology:constraint_victim(biblical_source_text__formal_equivalence_reading, vernacular_language_congregations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Drafts and approves the formal-equivalence editions. Sets the priority ordering that makes correspondence to source grammar the test of fidelity, chooses which source edition to follow, and writes the prefaces and marginal notes that place intelligibility work downstream of the text. Its members are accountable to sponsoring churches and societies; abandoning the structure-first policy would mean renegotiating the mandate that authorizes them, so exit from the policy is costly even though individual members could leave.
narrative_ontology:constraint_stakeholder(biblical_source_text__formal_equivalence_reading, translation_committees, agenda_setter,
    institutional, generational, constrained, global).

% Receive a text whose wording is tied to the received source, which lets them treat continuity across generations and across vernacular editions as a mark of faithfulness. They do not run the committees, but the committees' standing depends on their recognition. Moving to a more readable edition would mean giving up the textual stability their doctrinal continuity rests on, so they stay with the authorized text.
narrative_ontology:constraint_stakeholder(biblical_source_text__formal_equivalence_reading, hermeneutically_conservative_communities, beneficiary,
    organized, generational, constrained, national).

% Hold the Greek and Hebrew training that the structure-first standard makes socially necessary. The comprehension gap becomes demand for their mediation in preaching, commentary, curriculum, and certification. They do not set policy, but they staff the teaching office that absorbs the reader's burden. Their skills travel to other translation projects and academic work, so they are mobile relative to the arrangement.
narrative_ontology:constraint_stakeholder(biblical_source_text__formal_equivalence_reading, credentialed_exegetes, beneficiary,
    powerful, biographical, mobile, national).

% Read or hear the text in the vernacular and are asked to carry the comprehension gap as a learning task: attend catechesis, ask the pastor, consult notes. They can privately pick up a more readable edition, but the liturgical and doctrinal text remains the structure-first one. Their difficulty is framed as their responsibility rather than the translator's.
narrative_ontology:constraint_stakeholder(biblical_source_text__formal_equivalence_reading, non_specialist_lay_readers, payer,
    moderate, biographical, constrained, local).

% Worship in languages where the formal-equivalence edition is often the only authorized text and where trained clergy are scarce. They bear the bridging cost without the teaching infrastructure the standard's division of labor presumes. Their alternatives are limited to unauthorized translations, oral retelling, or no access at all, because the translation pipeline is controlled elsewhere.
narrative_ontology:constraint_stakeholder(biblical_source_text__formal_equivalence_reading, vernacular_language_congregations, payer,
    powerless, biographical, trapped, regional).

% Translate and check drafts in the receptor language, and know where a construction is unintelligible to ordinary hearers. They are not seated where the priority ordering is fixed, because the credentialing that admits a voice runs through Greek and Hebrew rather than through translation practice. They would argue for receptor-language comprehension testing with real authority over drafting decisions.
narrative_ontology:constraint_stakeholder(biblical_source_text__formal_equivalence_reading, mother_tongue_translators, excluded,
    moderate, biographical, constrained, regional).

% Reconstruct and revise the source text the formal-equivalence edition depends on. They see that the edition presents a settled text where they see a revisable reconstruction with contested variant readings. They neither collect from nor pay the arrangement, but their work fixes the object the fidelity claim is fidelity to.
narrative_ontology:constraint_stakeholder(biblical_source_text__formal_equivalence_reading, textual_criticism_scholars, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(biblical_source_text__formal_equivalence_reading, credentialed_exegetes).
narrative_ontology:fixing_cost_class(biblical_source_text__formal_equivalence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the problem of a shared authoritative text for a community that reads in many languages and across generations: it fixes a publicly checkable correspondence between vernacular editions and the source, so that a doctrine, a liturgy, and a legal reading can be the same object for a Greek-reading cleric and a vernacular congregation, and so that a translator cannot silently substitute their own theology into the text.
% TRANSFER_FUNCTION: Moves interpretive labor and the authority that travels with it. Comprehension is transferred from the translator's rendering to the teaching office (seminaries, clergy, catechists), while the educational cost is transferred onto readers and local congregations. Legitimacy flows upward to credentialed source-language specialists; the cost of bridging flows downward.
% ABSENT_VOICES: mother_tongue_translators, who judge intelligibility from inside the receptor language, are excluded from the bodies that decide the priority ordering. Also absent are ordinary readers in oral or low-literacy settings, particularly in vernacular_language_congregations, who bear the comprehension gap without a seat. They would argue that teaching capacity, not reader diligence, is the limiting resource.
% DISAPPEARANCE_RATIONALE: If the structure-first standard vanished overnight, translation committees would reorder their priorities, seminaries would lose a central justification for source-language credentialing, conservative communities would lose the textual stability their continuity rests on, and vernacular congregations would receive materially more readable texts within a generation. The lay readership's burden would fall first and fastest; the credentialed mediation economy would be the last thing to adjust.
narrative_ontology:disappearance_verdict(biblical_source_text__formal_equivalence_reading, world_rearranges).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(biblical_source_text__formal_equivalence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(biblical_source_text__formal_equivalence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(biblical_source_text__formal_equivalence_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(biblical_source_text__formal_equivalence_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(biblical_source_text__formal_equivalence_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(biblical_source_text__formal_equivalence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claim. Extractiveness 0.62 and suppression 0.48 describe an arrangement that is more than coordination and less than pure extraction: compliance is secured by institutional credentialing and liturgical habit rather than force, and readable alternatives are widely available, which is why accessibility_collapse is middling (0.45) rather than high. Resistance 0.52 reflects active pressure from functional-equivalence practice and majority-world church leaders. Theater 0.32 reflects the gap between the standard's claim to reproduce source form and the archaizing or harmonizing renderings that do not in fact track source grammar more closely. The measurement series share one grid (0, 8, 16, 24, 32, 40): extractiveness and enforcement capacity fall slowly as vernacular translations and free source-language tools spread, while theater rises as the fidelity rhetoric does proportionally more work. suppression_requirement is tracked because enforcement capacity is exactly what changed over the interval: the credentialing monopoly on the source languages weakened. The final point of each series equals the story-level scalar.
 *
 * PERSPECTIVAL GAP:
 *   The committee seat experiences the standard as a service rendered to a community it answers to; the credentialed interpreter seat experiences it as the condition of a necessary ministry; the lay and vernacular seats experience the same standard as a comprehension tax that is theirs to pay. The engine derives this divergence from power, exit options, and the declared positions rather than from the claim. The structurally interesting asymmetry is that the payer seats are numerous and diffuse while the beneficiary seats are few, credentialed, and concentrated, which keeps the arrangement stable despite the larger aggregate cost. Coalition power among payers is weak: vernacular congregations are dispersed across languages and institutions, and lay readers have private exit into other editions rather than collective leverage.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are the hermeneutically conservative communities (who collect something real: continuity and textual stability) and credentialed exegetes (who collect interpretive authority and professional demand). Declared victims are lay readers and vernacular congregations, who bear the bridging cost. Exit options separate the two beneficiary seats: communities have constrained exit because abandoning the text means abandoning a doctrinal identity, while exegetes are mobile because their skills travel to other translation projects. Among payers, vernacular congregations are trapped by language and pipeline control, while individual lay readers are constrained but can privately read another edition. Directionality is derived from these declarations; no override is authored because role, power, and exit already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, the unaccountable translator, is attested as real by both the benefiting tradition and its critics. Its status is contested: defenders hold it live, while functional-equivalence practitioners and majority-world translators hold that it is solved by other means and that comprehension is the binding problem. The arrangement is not a piton on the cost-asymmetry test: a concentrated beneficiary set (credentialed exegetes) and an organized beneficiary set (conservative communities) still capture real gains, and although the administrators could change the policy, the cost to them exceeds what they bear. The theatrical element in the fidelity rhetoric is a symptom, not the classification. The tangled-rope claim records that coordination and asymmetric transfer run through the same structure: the very stability that protects the text against translator capture also concentrates access.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_position,
    'This file is the formal_equivalence_reading of the kernel biblical_source_text, a single persisting commitment that sibling readings construe differently. Which structural elements change if the dynamic_equivalence_reading or the critical_reconstructive_reading is adopted instead?',
    'Side-by-side comparison of the sibling constraint files on the same kernel: compare directionality declarations, victim sets, and the locus where responsibility for intelligibility is placed.',
    'Under the dynamic_equivalence_reading the translator becomes the bearer of intelligibility and the beneficiary set shifts toward translation agencies and non-specialist readers; under the critical_reconstructive_reading the textual basis is bracketed first and the beneficiary set shifts toward text-critical scholarship. If the comparison shows the same partition of costs, the readings are not structurally distinct and the decomposition is mistaken.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_position, conceptual, 'Committer-axis uncertainty: one reading of a contested kernel, with the structural delta to its siblings unresolved.').

omega_variable(
    source_text_instability,
    'The edition presents a single source text, but that text is a critical reconstruction subject to revision. How much of the claimed structural fidelity is fidelity to an extant document rather than to a scholarly hypothesis?',
    'Track the revision rate between successive critical editions, and count how many structure-preserving choices in the translation hang on contested variant readings; compare editions that print a received text.',
    'If a substantial share of fidelity-preserving choices rest on contested reconstructions, the authority the standard claims to transfer to the source actually transfers to textual critics, adding them to the beneficiary set and weakening the reading''s central premise.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(source_text_instability, empirical, 'Whether the object of structural fidelity is a text or a reconstruction.').

omega_variable(
    intelligibility_capacity,
    'Is the comprehension gap inherent to structural fidelity, or is it an artifact of teaching capacity? Can a well-catechized community actually close the gap the standard assigns to it?',
    'Compare comprehension outcomes across congregations with strong and weak teaching programs using structure-first texts, and across communities using meaning-first texts with equivalent teaching.',
    'If teaching reliably closes the gap, base extractiveness is low and the arrangement is near a genuine coordination mechanism; if it does not, the deficit is structural and the payer seats'' effective burden is high regardless of how the standard is framed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intelligibility_capacity, empirical, 'Whether the assigned intelligibility labor can be discharged by the community.').

omega_variable(
    beneficiary_structure_ambiguity,
    'Where do the arrangement''s gains actually land: with the conservative communities whose authority rests on textual stability, with the credentialed interpreters who mediate the text, or with the committees and publishers who control editions?',
    'Trace material and status flows: sales and licensing, appointment to translation committees, seminary career paths, and the distribution of authority when doctrinal disputes turn on translation.',
    'If gains concentrate with committees or exegetes rather than with communities, the beneficiary declaration understates capture and the seat named in gain_flow is the capturer; if communities capture the stability they receive, the arrangement is closer to coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_structure_ambiguity, empirical, 'Which seat receives what the arrangement produces.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(biblical_source_text__formal_equivalence_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bibl_tr_t0, biblical_source_text__formal_equivalence_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(bibl_tr_t8, biblical_source_text__formal_equivalence_reading, theater_ratio, 8, 0.23).
narrative_ontology:measurement(bibl_tr_t16, biblical_source_text__formal_equivalence_reading, theater_ratio, 16, 0.26).
narrative_ontology:measurement(bibl_tr_t24, biblical_source_text__formal_equivalence_reading, theater_ratio, 24, 0.28).
narrative_ontology:measurement(bibl_tr_t32, biblical_source_text__formal_equivalence_reading, theater_ratio, 32, 0.3).
narrative_ontology:measurement(bibl_tr_t40, biblical_source_text__formal_equivalence_reading, theater_ratio, 40, 0.32).

% Extraction over time
narrative_ontology:measurement(bibl_be_t0, biblical_source_text__formal_equivalence_reading, base_extractiveness, 0, 0.7).
narrative_ontology:measurement(bibl_be_t8, biblical_source_text__formal_equivalence_reading, base_extractiveness, 8, 0.68).
narrative_ontology:measurement(bibl_be_t16, biblical_source_text__formal_equivalence_reading, base_extractiveness, 16, 0.66).
narrative_ontology:measurement(bibl_be_t24, biblical_source_text__formal_equivalence_reading, base_extractiveness, 24, 0.64).
narrative_ontology:measurement(bibl_be_t32, biblical_source_text__formal_equivalence_reading, base_extractiveness, 32, 0.63).
narrative_ontology:measurement(bibl_be_t40, biblical_source_text__formal_equivalence_reading, base_extractiveness, 40, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(bibl_su_t0, biblical_source_text__formal_equivalence_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(bibl_su_t8, biblical_source_text__formal_equivalence_reading, suppression_requirement, 8, 0.54).
narrative_ontology:measurement(bibl_su_t16, biblical_source_text__formal_equivalence_reading, suppression_requirement, 16, 0.52).
narrative_ontology:measurement(bibl_su_t24, biblical_source_text__formal_equivalence_reading, suppression_requirement, 24, 0.5).
narrative_ontology:measurement(bibl_su_t32, biblical_source_text__formal_equivalence_reading, suppression_requirement, 32, 0.49).
narrative_ontology:measurement(bibl_su_t40, biblical_source_text__formal_equivalence_reading, suppression_requirement, 40, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(biblical_source_text__formal_equivalence_reading, identity_coordination).
narrative_ontology:affects_constraint(biblical_source_text__formal_equivalence_reading, biblical_source_text__dynamic_equivalence_reading).
narrative_ontology:affects_constraint(biblical_source_text__formal_equivalence_reading, biblical_source_text__critical_reconstructive_reading).

% DUAL FORMULATION NOTE:
% Constraint family on the kernel biblical_source_text. This reading is the historically default structure-first standard; the dynamic-equivalence reading is formulated partly in response to it, and the critical-reconstructive reading supplies the textual basis it presupposes. The readings differ in epsilon because they place responsibility for meaning differently, not because they view one arrangement from different angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
