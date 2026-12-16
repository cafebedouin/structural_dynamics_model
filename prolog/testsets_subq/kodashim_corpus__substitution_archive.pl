% ============================================================================
% CONSTRAINT STORY: kodashim_corpus__substitution_archive
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kodashim_corpus__substitution_archive, []).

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
 *   constraint_id: kodashim_corpus__substitution_archive
 *   human_readable: Kodashim as Memorial Archive of the Superseded Sacrificial Order
 *   domain: religious/rabbinic_judaism
 *
 * SUMMARY:
 *   Kodashim, the order of the Mishnah and Talmud that treats sacrifice, the
 *   Temple service, and the related rules of diet and sanctity, was compiled
 *   after the physical service had ended. This reading treats the order as a
 *   memorial archive: it preserves in precise detail a practice that prayer
 *   and Torah study had already replaced, and it presents that preservation
 *   as continuity rather than as a record of supersession. The constraint is
 *   the arrangement, not the text alone: academies administer the archive,
 *   teach that study and prayer are the accepted form of the service, and
 *   hold the authority to say what the corpus is for. Those who seek to
 *   perform the service, and those who point out that sacrifice is performed
 *   elsewhere today, are outside that conversation. This reading is one of
 *   three declared readings of the same kernel; this story authors only the
 *   substitution_archive reading, with the contest routed to omega variables
 *   and to the kernel_context note.
 *
 * KEY AGENTS:
 *   - rabbinic_academies: primary beneficiary and agenda setter (institutional/mobile) - administers the archive and holds interpretive authority
 *   - synagogue_congregations: beneficiary (organized/constrained) - receives the portable liturgy produced by the substitution
 *   - kohanic_lineages: payer (moderate/identity_locked) - retains status but is barred from the function
 *   - sacrificial_restoration_aspirants: payer (powerless/identity_locked) - seeks the practice and is told it is obsolete
 *   - living_sacrifice_communities: excluded (moderate/mobile) - maintains practice outside the framework
 *   - state_rabbinate: secondary agenda setter (institutional/mobile) - enforces the restriction where the service could physically be performed
 *   - academic_scholars_of_rabbinics: analytical observer (analytical/analytical) - studies the corpus as documentary material
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kodashim_corpus__substitution_archive, 0.47).
domain_priors:suppression_score(kodashim_corpus__substitution_archive, 0.41).
domain_priors:theater_ratio(kodashim_corpus__substitution_archive, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kodashim_corpus__substitution_archive, extractiveness, 0.47).
narrative_ontology:constraint_metric(kodashim_corpus__substitution_archive, suppression_requirement, 0.41).
narrative_ontology:constraint_metric(kodashim_corpus__substitution_archive, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kodashim_corpus__substitution_archive, accessibility_collapse, 0.33).
narrative_ontology:constraint_metric(kodashim_corpus__substitution_archive, resistance, 0.44).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kodashim_corpus__substitution_archive, tangled_rope).
narrative_ontology:human_readable(kodashim_corpus__substitution_archive, "Kodashim as Memorial Archive of the Superseded Sacrificial Order").
narrative_ontology:topic_domain(kodashim_corpus__substitution_archive, "religious/rabbinic_judaism").

domain_priors:requires_active_enforcement(kodashim_corpus__substitution_archive).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kodashim_corpus__substitution_archive, '7408c595-9129-4733-a6cd-75360ad4e6a5').
narrative_ontology:cs_kernel_codification('7408c595-9129-4733-a6cd-75360ad4e6a5', fixed_text).
narrative_ontology:cs_authority_grounding('7408c595-9129-4733-a6cd-75360ad4e6a5', lineage).
narrative_ontology:cs_interpretation_layer_present('7408c595-9129-4733-a6cd-75360ad4e6a5').
narrative_ontology:cs_reading_relation('7408c595-9129-4733-a6cd-75360ad4e6a5', kodashim_corpus__study_as_exercise, coexists_with).
narrative_ontology:cs_reading_relation('7408c595-9129-4733-a6cd-75360ad4e6a5', kodashim_corpus__performance_only, influences).
narrative_ontology:cs_axiom('7408c595-9129-4733-a6cd-75360ad4e6a5', foundational, substitution_is_authorized_completion_of_sacrificial_service).
narrative_ontology:cs_axiom_status(substitution_is_authorized_completion_of_sacrificial_service, holdable).
narrative_ontology:cs_axiom_grounding('7408c595-9129-4733-a6cd-75360ad4e6a5', substitution_is_authorized_completion_of_sacrificial_service, theological).
narrative_ontology:cs_axiom('7408c595-9129-4733-a6cd-75360ad4e6a5', foundational, kodashim_documents_supersession_rather_than_occupation).
narrative_ontology:cs_axiom_status(kodashim_documents_supersession_rather_than_occupation, holdable).
narrative_ontology:cs_axiom_grounding('7408c595-9129-4733-a6cd-75360ad4e6a5', kodashim_documents_supersession_rather_than_occupation, conventional).
narrative_ontology:cs_reference_frame('7408c595-9129-4733-a6cd-75360ad4e6a5', archive_of_superseded_service).
narrative_ontology:cs_drift_state('7408c595-9129-4733-a6cd-75360ad4e6a5', contemporary_restoration_discourse, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('7408c595-9129-4733-a6cd-75360ad4e6a5', '').
narrative_ontology:cs_kernel_id(kodashim_corpus__substitution_archive, kodashim_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kodashim_corpus__substitution_archive, rabbinic_academies).
narrative_ontology:constraint_beneficiary(kodashim_corpus__substitution_archive, synagogue_congregations).
narrative_ontology:constraint_victim(kodashim_corpus__substitution_archive, kohanic_lineages).
narrative_ontology:constraint_victim(kodashim_corpus__substitution_archive, sacrificial_restoration_aspirants).
narrative_ontology:constraint_vindicates(kodashim_corpus__substitution_archive, prayer_as_temple_service_substitute).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Curate, teach, and rule on the order of sacrificial law. They hold the interpretive keys to what the corpus means and administer the network of schools, seminaries, and courts whose standing depends on that meaning. They teach that prayer and study are the accepted form of the service while the Temple is absent, rule on whether the sacred precinct may be ascended, on priestly eligibility, and on what enters the curriculum. The continuity claim is theirs: the corpus is presented as a living inheritance rather than a record of abolished practice, and the authority to say which it is sits with them.
narrative_ontology:constraint_stakeholder(kodashim_corpus__substitution_archive, rabbinic_academies, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(kodashim_corpus__substitution_archive, rabbinic_academies, beneficiary).

% Recite a liturgy built from the vocabulary of the sacrifices, keep a calendar and life-cycle that the corpus supplies, and receive a portable religious life that needs no Temple, no functioning priesthood, and no pilgrimage. They are told this is the continuation of the service, and most experience it as such. Leaving would mean abandoning communal membership and the practices that organize their year; the indirect costs matter little to them individually because the denied alternative is not one they seek.
narrative_ontology:constraint_stakeholder(kodashim_corpus__substitution_archive, synagogue_congregations, beneficiary,
    organized, biographical, constrained, global).

% Descendants of the priestly line, they keep ritual status and honor (first aliyot, the priestly blessing, redemption of the firstborn) but no temple function. They are barred from the service the corpus describes in detail, are told that the service is suspended by circumstance rather than abolished, and are often told that attempting it now would itself be a transgression. Their status is conferred by birth and recited publicly, so it cannot be set aside. Many accept the arrangement and experience the restriction as mourning rather than injury; some experience it as a standing denial of the function the tradition assigns them.
narrative_ontology:constraint_stakeholder(kodashim_corpus__substitution_archive, kohanic_lineages, payer,
    moderate, civilizational, identity_locked, global).

% Study the order in order to practice it, or advocate for rebuilding an altar and a service at the sacred precinct. They are told by the academies that the aspiration is premature without the Messiah, or forbidden because of the impurity of the site, and by the state that ascending there is illegal. Their numbers are small and their influence over curriculum, liturgy, or rulings is nil. They carry the cost of the arrangement: their reading of the corpus as instruction is treated as an error, their practice has no legal route, and the form of worship they seek is described to them as obsolete.
narrative_ontology:constraint_stakeholder(kodashim_corpus__substitution_archive, sacrificial_restoration_aspirants, payer,
    powerless, civilizational, identity_locked, national).

% Communities outside the rabbinic framework, such as the Samaritan community that still performs a Passover sacrifice at its sanctuary on Gerizim, demonstrate that the practice can be executed without the Jerusalem Temple, a functioning Israelite priesthood, or the academies' permission. They are not parties to the conversation about what the corpus means, but their continued practice is a standing counterexample to the claim that the service is simply impossible in the present age. If heard, they would say that the discontinuation is a choice maintained by institutions rather than a necessity imposed by circumstances.
narrative_ontology:constraint_stakeholder(kodashim_corpus__substitution_archive, living_sacrifice_communities, excluded,
    moderate, generational, mobile, regional).

% Exercises statutory religious authority in the one country where the physical site of the service exists. It issues and administers rulings that restrict ascent to the sacred precinct, certifies who is a rabbi or a kohen, and coordinates with police who remove those who attempt to bring offerings. It does not own the corpus, but it controls public enforcement of the claim that the service cannot be performed now, and it shares with the academies an interest in that claim not being openly put to the test.
narrative_ontology:constraint_stakeholder(kodashim_corpus__substitution_archive, state_rabbinate, agenda_setter,
    institutional, generational, mobile, national).

% Study the corpus as documentary, legal-historical, and literary material, without a stake in whether it is live or memorial. They weigh testimony from all sides, reconstruct when and how the sacrificial service ceased, and publish analyses that shape how outsiders understand the substitution. They can alter interpretation beyond the academies but cannot change how the corpus is administered or taught.
narrative_ontology:constraint_stakeholder(kodashim_corpus__substitution_archive, academic_scholars_of_rabbinics, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kodashim_corpus__substitution_archive, rabbinic_academies).
narrative_ontology:fixing_cost_class(kodashim_corpus__substitution_archive, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves the legal, liturgical, and narrative content of the sacrificial order after the loss of its physical operation, providing a shared framework in which a dispersed community maintains a single ritual identity, a calendar, a body of expertise, and a form of worship that needs no Temple, no priesthood in service, and no pilgrimage.
% TRANSFER_FUNCTION: Moves religious authority and material support (communal funding, institutional prestige, and the interpretive mandate) from the wider community and the priestly line to the academies of study, in exchange for maintaining the tradition's continuity and supplying a portable form of worship.
% ABSENT_VOICES: Those who seek actual sacrificial practice, and communities outside the rabbinic framework that still sacrifice, are not in the conversation that defines the corpus. Their objection would be that the archive presents a choice as a necessity and treats a discontinued practice as an abolished one.
% DISAPPEARANCE_RATIONALE: Kodashim supplies the vocabulary of the liturgy, the training of the rabbinic elite, and the legitimacy of the substitution. If it vanished overnight, the academies would lose their central curriculum, the liturgy its scriptural and legal referent, and the community would have to confront directly whether the service is to be restored rather than deferring the question through the archive's memorial form.
% FOUNDING_PROBLEM: After the destruction of the Temple, the community faced the loss of its central service, the displacement of the priestly class, and the threat of dissolution of the legal tradition that had described that service.
% FOUNDING_PROBLEM_CORROBORATION: The academies attest that the problem is solved by prayer and study. Restoration aspirants and non-rabbinic sacrificing communities attest that it remains live. Academic historians of the period corroborate that the substitution was a historical process of institutional consolidation rather than an immediate theological closure, which supports neither attestation fully.
narrative_ontology:disappearance_verdict(kodashim_corpus__substitution_archive, world_rearranges).
narrative_ontology:founding_problem_status(kodashim_corpus__substitution_archive, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kodashim_corpus__substitution_archive, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kodashim_corpus__substitution_archive, 'none', 1).
narrative_ontology:epsilon_provenance(kodashim_corpus__substitution_archive, 0.47, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kodashim_corpus__substitution_archive_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(kodashim_corpus__substitution_archive, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(kodashim_corpus__substitution_archive_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.47): the arrangement moves real benefits (authority, communal funding, interpretive monopoly) to the study institutions while imposing real costs on those whose function is denied, but it also delivers a genuine coordinating product, so it is not pure extraction. Suppression is moderate (0.41): enforcement is mostly normative and curricular, backed at the contemporary endpoint by statutory religious authority and police, not by violence. Theater is moderate (0.38): the commemorative activity is honestly commemorative, but the presentation of the archive as a living service is partly performance. Accessibility collapse is low-moderate (0.33) because exits exist: study-only readings, secular exit, and non-rabbinic practice. Resistance is 0.44: real but minority restoration aspiration. All three temporal series share one six-point grid across the interval; suppression dips after emancipation and rises again with statutory rabbinic authority at the end.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge structurally. The academies sit where the continuity claim pays: they administer the corpus and their standing rises with its authority. The congregations sit near symmetric: they receive a workable liturgy and pay only indirectly. The kohanic lineages sit where identity is locked and function is withheld, so the same arrangement that honors them in synagogue honors them by excluding them from service. Restoration aspirants sit at the far target end: the arrangement's legitimacy depends on their aspiration being read as error. The engine computes this divergence from the declared roles, powers, and exits; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the academies (institutional, mobile, collecting authority and support) and the congregations (organized, constrained, receiving the liturgical product). Victims are the priestly lineages (moderate power, identity-locked, denied function) and restoration aspirants (powerless, identity-locked, denied legitimacy). Excluded are communities that still sacrifice: they are outside the constraint, not targeted by it, and their existence is an argument rather than a cost. Scholars are the analytical seat. Note that the state rabbinate and the academies share a power atom while occupying different situations; the derivation keys on power and exit, so it will treat them alike, and the difference is carried by the situation text rather than by an override.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's founding problem, the loss of the central service, may be dead in the sense that the substitution has fully stabilized communal life, while the archive continues to present itself as the guardian of a live service. That mismatch is exactly what this reading's classification is meant to expose: if the founding problem were treated as dead while the arrangement still insisted on a world that would rearrange itself, the R5 mismatch consumer would flag capture. The tangled structure keeps both facts visible: a real coordination function (a portable, literate, dispersed tradition) and a real asymmetric cost borne by those whose practice is denied. Mislabeling it as pure coordination would hide the denial; mislabeling it as pure extraction would hide the genuine product.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_dependence,
    'Which reading of the kodashim_corpus kernel is correct: memorial archive of a superseded service, occupied kernel of ongoing study, or husk awaiting messianic restoration?',
    'Compare the three sibling constraints under a shared metric basis and weigh the historical-legal record of whether the rabbinic tradition treats the order as prescriptive, descriptive, or performative.',
    'The extractiveness and the type of the administered arrangement shift with the reading: archive readings show the academies'' authority resting on continuity claims, exercise readings show them coordinating genuine ongoing practice, and restoration readings show them as provisional.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_dependence, conceptual, 'This story is one reading of a contested kernel; the classification depends on which reading is adopted.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the denial of sacrificial practice enforced structurally (rabbinic rulings, state law, police) or internalized (those affected accept that the practice is impossible or forbidden)?',
    'Post-restriction trajectory: measure whether demand for the practice persists when external enforcement is relaxed, and survey kohanic and lay assent separately from state enforcement.',
    'If internalized, the effective suppression is higher than the structural measure suggests because the constraint is carried by those it affects; if structural, removing the rulings would materially change behavior.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized denial of the sacrificial service.').

omega_variable(
    priestly_cost_ambiguity,
    'Do the kohanic lineages bear a cost from the substitution, or do they receive honor and status they would not otherwise have?',
    'Compare priestly self-descriptions across communities with different levels of ritual-function availability, and examine whether honor without function is experienced as compensation or as denial.',
    'If they are beneficiaries of honor rather than victims of denial, the declared victim set narrows to restoration aspirants and the asymmetric component weakens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(priestly_cost_ambiguity, empirical, 'Whether honor without function is a benefit or a cost.').

omega_variable(
    living_practice_counterexample,
    'Does the continued performance of sacrifice by communities outside the framework show that the discontinuation is an institutional choice rather than a structural necessity?',
    'Examine whether comparable sacrificial practice is maintained without a central Temple or an established priesthood, and assess how much of the rabbinic prohibition rests on impurity rules and political constraint versus theological supersession.',
    'If the practice is executable, the coordination justification for the archive weakens and the extractive component of the substitution claim grows; if the conditions are not comparable, the counterexample carries little weight.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(living_practice_counterexample, conceptual, 'Weight of living sacrificial practice as evidence against the necessity of the archive.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kodashim_corpus__substitution_archive, 0, 2000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(koda_tr_t0, kodashim_corpus__substitution_archive, theater_ratio, 0, 0.24).
narrative_ontology:measurement(koda_tr_t400, kodashim_corpus__substitution_archive, theater_ratio, 400, 0.27).
narrative_ontology:measurement(koda_tr_t800, kodashim_corpus__substitution_archive, theater_ratio, 800, 0.3).
narrative_ontology:measurement(koda_tr_t1200, kodashim_corpus__substitution_archive, theater_ratio, 1200, 0.33).
narrative_ontology:measurement(koda_tr_t1600, kodashim_corpus__substitution_archive, theater_ratio, 1600, 0.35).
narrative_ontology:measurement(koda_tr_t2000, kodashim_corpus__substitution_archive, theater_ratio, 2000, 0.38).

% Extraction over time
narrative_ontology:measurement(koda_be_t0, kodashim_corpus__substitution_archive, base_extractiveness, 0, 0.33).
narrative_ontology:measurement(koda_be_t400, kodashim_corpus__substitution_archive, base_extractiveness, 400, 0.36).
narrative_ontology:measurement(koda_be_t800, kodashim_corpus__substitution_archive, base_extractiveness, 800, 0.4).
narrative_ontology:measurement(koda_be_t1200, kodashim_corpus__substitution_archive, base_extractiveness, 1200, 0.43).
narrative_ontology:measurement(koda_be_t1600, kodashim_corpus__substitution_archive, base_extractiveness, 1600, 0.44).
narrative_ontology:measurement(koda_be_t2000, kodashim_corpus__substitution_archive, base_extractiveness, 2000, 0.47).

% Suppression requirement over time
narrative_ontology:measurement(koda_su_t0, kodashim_corpus__substitution_archive, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(koda_su_t400, kodashim_corpus__substitution_archive, suppression_requirement, 400, 0.33).
narrative_ontology:measurement(koda_su_t800, kodashim_corpus__substitution_archive, suppression_requirement, 800, 0.37).
narrative_ontology:measurement(koda_su_t1200, kodashim_corpus__substitution_archive, suppression_requirement, 1200, 0.4).
narrative_ontology:measurement(koda_su_t1600, kodashim_corpus__substitution_archive, suppression_requirement, 1600, 0.35).
narrative_ontology:measurement(koda_su_t2000, kodashim_corpus__substitution_archive, suppression_requirement, 2000, 0.41).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kodashim_corpus__substitution_archive, identity_coordination).
narrative_ontology:affects_constraint(kodashim_corpus__substitution_archive, kodashim_corpus__study_as_exercise).
narrative_ontology:affects_constraint(kodashim_corpus__substitution_archive, kodashim_corpus__performance_only).

% DUAL FORMULATION NOTE:
% Kodashim is decomposed per the epsilon-invariance principle because the label covers structurally distinct claims about what the corpus is. Each reading has its own epsilon, its own beneficiary and victim structure, and its own type. The substitution_archive reading treats the corpus as a record whose authority accrues to study institutions; the study_as_exercise reading treats it as the medium of ongoing performance; the performance_only reading treats it as a suspended blueprint. They share a text and a community but not a constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
