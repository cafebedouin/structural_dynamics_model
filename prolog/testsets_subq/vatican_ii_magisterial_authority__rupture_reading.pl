% ============================================================================
% CONSTRAINT STORY: vatican_ii_magisterial_authority__rupture_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vatican_ii_magisterial_authority__rupture_reading, []).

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
    constraint_indexing:directionality_override/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:stakeholder_non_agent/2,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
 *   constraint_id: vatican_ii_magisterial_authority__rupture_reading
 *   human_readable: Post-Conciliar Magisterial Settlement
 *   domain: religious/institutional/hermeneutics
 *
 * SUMMARY:
 *   The Second Vatican Council's magisterial authority is a persisting
 *   commitment that admits rival readings; this story instantiates one of
 *   them. Under the rupture reading, the conciliar corpus encodes a new
 *   ecclesiology rather than a development of the pre-conciliar one:
 *   religious freedom reverses the doctrine that error has no rights, the
 *   liturgy is re-founded rather than translated, and the episcopate and
 *   laity are reconstituted on new grounds. The constraint is the
 *   post-conciliar settlement that administers this corpus while officially
 *   presenting it as continuous with what preceded it. The claim and the
 *   metrics are independent authored facts: the settlement is claimed as a
 *   tangled rope because it does coordinate a real function and does
 *   concentrate costs, while the metrics record how much cost lands on those
 *   who name the discontinuity.
 *
 * KEY AGENTS:
 *   - post_conciliar_magisterium: agenda setter (institutional/constrained) - administers the settlement, adjudicates the council's meaning, receives assent
 *   - episcopal_conferences: beneficiary (organized/constrained) - gained governance weight from collegiality
 *   - conciliar_theological_establishment: beneficiary (organized/mobile) - professional standing made by the new theology
 *   - traditionalist_communities: payer (organized/identity_locked) - disciplined for naming the rupture
 *   - ordinary_catholic_laity: payer and secondary beneficiary (powerless/constrained) - received the changes without consultation
 *   - censured_post_conciliar_theologians: payer (moderate/constrained) - disciplined for exceeding the settlement's authorization
 *   - pre_conciliar_magisterial_corpus: excluded non-agent (powerless/analytical) - superseded in practice, never formally repudiated
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vatican_ii_magisterial_authority__rupture_reading, 0.68).
domain_priors:suppression_score(vatican_ii_magisterial_authority__rupture_reading, 0.7).
domain_priors:theater_ratio(vatican_ii_magisterial_authority__rupture_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__rupture_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__rupture_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__rupture_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__rupture_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(vatican_ii_magisterial_authority__rupture_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vatican_ii_magisterial_authority__rupture_reading, tangled_rope).
narrative_ontology:human_readable(vatican_ii_magisterial_authority__rupture_reading, "Post-Conciliar Magisterial Settlement").
narrative_ontology:topic_domain(vatican_ii_magisterial_authority__rupture_reading, "religious/institutional/hermeneutics").

domain_priors:requires_active_enforcement(vatican_ii_magisterial_authority__rupture_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vatican_ii_magisterial_authority__rupture_reading, '18cec6f4-c137-4a97-9fef-ffab6f809620').
narrative_ontology:cs_kernel_codification('18cec6f4-c137-4a97-9fef-ffab6f809620', fixed_text).
narrative_ontology:cs_authority_grounding('18cec6f4-c137-4a97-9fef-ffab6f809620', extraction).
narrative_ontology:cs_interpretation_layer_present('18cec6f4-c137-4a97-9fef-ffab6f809620').
narrative_ontology:cs_reading_relation('18cec6f4-c137-4a97-9fef-ffab6f809620', vatican_ii_magisterial_authority__continuity_reading, coexists_with).
narrative_ontology:cs_reading_relation('18cec6f4-c137-4a97-9fef-ffab6f809620', vatican_ii_magisterial_authority__composite_overdetermination_reading, coexists_with).
narrative_ontology:cs_axiom('18cec6f4-c137-4a97-9fef-ffab6f809620', foundational, conciliar_texts_encode_a_new_ecclesiology).
narrative_ontology:cs_axiom_status(conciliar_texts_encode_a_new_ecclesiology, holdable).
narrative_ontology:cs_axiom_grounding('18cec6f4-c137-4a97-9fef-ffab6f809620', conciliar_texts_encode_a_new_ecclesiology, empirically_contingent).
narrative_ontology:cs_axiom('18cec6f4-c137-4a97-9fef-ffab6f809620', foundational, dh_contradicts_error_has_no_rights).
narrative_ontology:cs_axiom_status(dh_contradicts_error_has_no_rights, holdable).
narrative_ontology:cs_axiom_grounding('18cec6f4-c137-4a97-9fef-ffab6f809620', dh_contradicts_error_has_no_rights, empirically_contingent).
narrative_ontology:cs_axiom('18cec6f4-c137-4a97-9fef-ffab6f809620', secondary, council_is_pastoral_not_doctrinally_binding).
narrative_ontology:cs_axiom_status(council_is_pastoral_not_doctrinally_binding, overridden).
narrative_ontology:cs_axiom_grounding('18cec6f4-c137-4a97-9fef-ffab6f809620', council_is_pastoral_not_doctrinally_binding, conventional).
narrative_ontology:cs_reference_frame('18cec6f4-c137-4a97-9fef-ffab6f809620', conciliar_magisterium_as_normative_break).
narrative_ontology:cs_drift_state('18cec6f4-c137-4a97-9fef-ffab6f809620', contemporary, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('18cec6f4-c137-4a97-9fef-ffab6f809620', '').
narrative_ontology:cs_kernel_id(vatican_ii_magisterial_authority__rupture_reading, vatican_ii_magisterial_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vatican_ii_magisterial_authority__rupture_reading, post_conciliar_magisterium).
narrative_ontology:constraint_beneficiary(vatican_ii_magisterial_authority__rupture_reading, episcopal_conferences).
narrative_ontology:constraint_beneficiary(vatican_ii_magisterial_authority__rupture_reading, conciliar_theological_establishment).
narrative_ontology:constraint_victim(vatican_ii_magisterial_authority__rupture_reading, traditionalist_communities).
narrative_ontology:constraint_victim(vatican_ii_magisterial_authority__rupture_reading, ordinary_catholic_laity).
narrative_ontology:constraint_victim(vatican_ii_magisterial_authority__rupture_reading, censured_post_conciliar_theologians).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(vatican_ii_magisterial_authority__rupture_reading, ordinary_catholic_laity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the conciliar settlement: it approves rites and translations, appoints bishops, grants or withdraws teaching mandates, and adjudicates what the council meant. It presents the council as continuous with what preceded it while continuing to implement the changes the council authorized. Assent and interpretive authority flow to it; what binds it is that it cannot admit the discontinuity without undermining the office by which it holds them.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__rupture_reading, post_conciliar_magisterium, agenda_setter,
    institutional, generational, constrained, global).

% National bodies of bishops that gained standing and legislative weight when collegiality was implemented. They exercise a share of doctrinal and liturgical governance that the pre-conciliar structure gave them only in council with the pope. Their standing rests on the council's authority, so they defend the settlement, and their relation to Rome is one of negotiated dependence.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__rupture_reading, episcopal_conferences, beneficiary,
    organized, generational, constrained, national).

% The periti of the council and their successors in pontifical universities, seminaries, and theological commissions. Their professional standing was made by the new theology: historical criticism, ecumenism, and a theology of the world entered Catholic academia. They can carry their expertise into secular universities, which gives them independence, but their distinctive authority is bound to the settlement they interpret.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__rupture_reading, conciliar_theological_establishment, beneficiary,
    organized, biographical, mobile, global).

% Clergy and laity attached to the pre-conciliar Mass and teaching, organized around the Society of Saint Pius X and allied groups. They receive disciplinary measures: suspensions, excommunications in some cases, restrictions on the old rite, removal of faculties. They cannot leave the Church without ceasing to be who they believe themselves to be, so walking away would cost them their identity rather than only their community.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__rupture_reading, traditionalist_communities, payer,
    organized, generational, identity_locked, global).

% Parish Catholics who received the reformed liturgy, the new catechism, and revised moral and biblical teaching without being consulted. Many gained intelligibility and participation, and many lost a devotional world and a settled moral vocabulary they had experienced as anchors. Leaving would cost them the sacraments and often family and community standing; staying means living inside changes they did not choose.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__rupture_reading, ordinary_catholic_laity, payer,
    powerless, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_magisterial_authority__rupture_reading, ordinary_catholic_laity, beneficiary).

% Theologians whose work was judged to exceed what the settlement would authorize, and who were censured, removed from teaching posts, or denied mandates. They bear the costs of the boundary that keeps the settlement stable. Their expertise is portable in principle, but their subject and audience bind them to the Church that disciplines them; the same machinery disciplines traditionalist clergy for the opposite complaint.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__rupture_reading, censured_post_conciliar_theologians, payer,
    moderate, biographical, constrained, national).

% The body of prior magisterial teaching (the Syllabus of Errors, the anti-modernist documents, the pre-conciliar liturgical and canonical settlement) that the council superseded in practice without formal repudiation. Listed as a non-agent: it would object if it could speak, but it has no seat in the conversation and is cited selectively by all parties to the dispute.
narrative_ontology:constraint_stakeholder(vatican_ii_magisterial_authority__rupture_reading, pre_conciliar_magisterial_corpus, excluded,
    powerless, civilizational, analytical, universal).
narrative_ontology:stakeholder_non_agent(vatican_ii_magisterial_authority__rupture_reading, pre_conciliar_magisterial_corpus).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single authoritative adjudication of doctrine, worship, and membership for a global communion, so that a shared creed and sacramental practice do not fragment into mutually incompatible churches with no common tribunal of meaning.
% TRANSFER_FUNCTION: Moves religious assent and interpretive authority from the governed (laity, ordinary clergy, traditionalist communities, censured theologians) to the governing center and the institutions administering the settlement, and redistributes institutional standing from pre-conciliar doctrinal and liturgical forms to post-conciliar ones.
% ABSENT_VOICES: Traditionalist communities and the pre-conciliar magisterial corpus would object that the discontinuity is real and unacknowledged. Traditionalists are in the Church but not in the conversation: they are addressed as objects of discipline rather than as interlocutors, and their theological arguments are treated as disobedience. The laity, who bear the liturgical changes, are consulted through no binding process.
% DISAPPEARANCE_RATIONALE: The post-conciliar order is calibrated to the council's authority: reformed liturgy, episcopal conferences, revised canon law, ecumenical agreements, clerical formation, the theological academy. If that authority vanished overnight the pre-conciliar forms would not simply return; the communion would fracture among competing claimants, and each parish, institute, and conference would have to renegotiate its relation to a contested magisterium.
% FOUNDING_PROBLEM: How can a Church claiming immutable custody of revelation remain credible and intelligible in a world of historical consciousness, religious pluralism, and democratic politics, without dissolving the authority that makes it one communion?
% FOUNDING_PROBLEM_CORROBORATION: The magisterium attests the problem was real and is being addressed (Gaudium et Spes, the 2005 continuity address, the synodal programs). Outside the benefiting parties: historians of the council attest the modern-world problem was genuine and that the council's answer was discontinuous in content and style; traditionalist communities attest the problem was misdiagnosed and the cure dissolved what it was meant to preserve; sociologists of religion attest the council did accommodate modernity. No party outside the settlement's beneficiaries can adjudicate the status, which is itself part of the structure.
narrative_ontology:disappearance_verdict(vatican_ii_magisterial_authority__rupture_reading, world_rearranges).
narrative_ontology:founding_problem_status(vatican_ii_magisterial_authority__rupture_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vatican_ii_magisterial_authority__rupture_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vatican_ii_magisterial_authority__rupture_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vatican_ii_magisterial_authority__rupture_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vatican_ii_magisterial_authority__rupture_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vatican_ii_magisterial_authority__rupture_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vatican_ii_magisterial_authority__rupture_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.68: the settlement demands assent to a corpus whose novelty is officially denied, and the demand is enforced. Suppression is 0.70: the enforcement record runs from the restrictions on the old rite in the 1970s through the 1988 excommunications to the 2021 restrictions, and the same machinery disciplines post-conciliar dissenters; suppression is a raw structural property here, not scaled by any context dimension. Theater is 0.45: the continuity discourse grew after 1988 while the conciliar liturgical and canonical forms were retained, so a substantial share of magisterial activity is interpretive maintenance rather than adjudication of the corpus's actual content. Accessibility collapse is 0.62: exits exist (traditionalist societies, sedevacantism, Eastern Catholicism, Protestantism, secularism) but each costs identity or family standing. Resistance is 0.58: traditionalist and reform-of-the-reform resistance is organized and persistent, and the magisterial center itself resists the rupture account. The measurement series run on one shared grid (1962, 1965, 1975, 1988, 2007, 2021, 2025) so every metric is authored at every examined point; the suppression series is cyclical rather than monotone, tracing tightenings in 1988 and 2021 and a relaxation in 2007. That oscillation is part of how the settlement maintains itself through intermittent enforcement rather than noise, and the final point of each series matches the story-level scalar.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter seat and the payer seats should compute differently from the same structural data. From the magisterial seat the settlement is a coordination achievement: a communion held through a contested transition with real governance burdens. From the traditionalist seat the same structure is a demand to assent to a contradiction while being excluded for noticing it. From the laity's seat it is a mixture of intelligibility gains and unchosen losses. The engine computes per-seat types from the power and exit data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiaries (post_conciliar_magisterium, episcopal_conferences, conciliar_theological_establishment) sit near the beneficiary end: the settlement subsidizes them with standing, jurisdiction, and professional authority, and their exit is cheap enough that they stay by preference. The declared victims (traditionalist_communities, ordinary_catholic_laity, censured_post_conciliar_theologians) sit toward the target end: they bear discipline, unchosen change, and constrained exit, with traditionalists identity-locked and therefore nearest the full-target end. One override is authored: the powerless atom is set to 0.55 because the laity are genuinely dual-positioned - they received real goods (intelligibility, participation, a less fearful moral atmosphere) alongside real losses - so the derivation from victim status alone would overstate their target directionality. The non-agent corpus is excluded from directionality by its agent flag.
 *
 * MANDATROPHY ANALYSIS:
 *   The council's mandate was to reconcile the Church with the modern world while preserving unity. Classifying the settlement as a tangled rope rather than a pure snare turns on the coordination function being real: a global communion needs a tribunal of doctrine, and the beneficiaries perform actual teaching and governance rather than merely parasitizing it. Classifying it as a tangled rope rather than a rope turns on the asymmetry: the costs of the settlement's ambiguity land on those who name it, and enforcement is active in both directions. Whether the mandate has outlived its function is genuinely contested, so mandatrophy_resolved is not declared and the R5 status is authored as contested; the mismatch test (dead problem plus world rearranges) therefore does not fire.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the readings of vatican_ii_magisterial_authority located: in the determinacy of the conciliar texts, in their continuity with prior magisterium, or in the implementation?',
    'Comparative textual analysis of the conciliar corpus against prior magisterial documents, together with archival study of the drafting records and official relationes, and the record of post-conciliar implementation.',
    'If discontinuity is located in the texts themselves, this rupture reading is vindicated; if only in the implementation, the composite reading describes the corpus better; if the texts are continuous and the implementation was not, the continuity reading gains.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This is the rupture reading of the vatican_ii_magisterial_authority kernel; siblings are the continuity and composite overdetermination readings.').

omega_variable(
    dh_syllabus_contradiction,
    'Do Dignitatis Humanae and the Syllabus of Errors, with Leo XIII''s teaching on the state''s duties toward error, make contradictory claims, or do they address different propositions?',
    'Proposition-by-proposition comparison of the condemned theses with the affirmed ones, and assessment of the thesis/hypothesis distinction advanced by defenders of continuity.',
    'If contradictory, the rupture reading''s central axiom holds and the settlement''s denial suppresses its own content; if not, the continuity reading''s developmental account gains and the authored cost is lower than measured.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dh_syllabus_contradiction, empirical, 'Whether religious freedom reverses prior teaching or refines it.').

omega_variable(
    magisterial_self_adjudication,
    'Can the magisterium adjudicate the meaning of its own prior teaching without circularity?',
    'Analysis of how post-conciliar acts cite pre-conciliar ones, and of whether any independent tribunal of doctrinal coherence exists inside the communion.',
    'If it cannot, the denial of rupture is structurally self-interested and the cost is higher than authored; if it can, the continuity reading is institutionally privileged and the suppression is defensible governance.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(magisterial_self_adjudication, conceptual, 'Whether the authority that is party to the dispute can also be its judge.').

omega_variable(
    traditionalist_identity_lock,
    'Is traditionalist attachment identity-locked or merely constrained by liturgical access?',
    'Observation of traditionalist behavior across the 2007-2021 period of wider access to the old rite: whether the sense of exile persisted when access was granted.',
    'If identity-locked, directionality is near the full-target end and the suppression is more consequential; if merely constrained, the cost is lower and the seat is more mobile than authored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(traditionalist_identity_lock, empirical, 'Whether traditionalists could leave if the old rite were freely available.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vatican_ii_magisterial_authority__rupture_reading, 1962, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vati_tr_t1962, vatican_ii_magisterial_authority__rupture_reading, theater_ratio, 1962, 0.12).
narrative_ontology:measurement(vati_tr_t1965, vatican_ii_magisterial_authority__rupture_reading, theater_ratio, 1965, 0.18).
narrative_ontology:measurement(vati_tr_t1975, vatican_ii_magisterial_authority__rupture_reading, theater_ratio, 1975, 0.26).
narrative_ontology:measurement(vati_tr_t1988, vatican_ii_magisterial_authority__rupture_reading, theater_ratio, 1988, 0.34).
narrative_ontology:measurement(vati_tr_t2007, vatican_ii_magisterial_authority__rupture_reading, theater_ratio, 2007, 0.42).
narrative_ontology:measurement(vati_tr_t2021, vatican_ii_magisterial_authority__rupture_reading, theater_ratio, 2021, 0.44).
narrative_ontology:measurement(vati_tr_t2025, vatican_ii_magisterial_authority__rupture_reading, theater_ratio, 2025, 0.45).

% Extraction over time
narrative_ontology:measurement(vati_be_t1962, vatican_ii_magisterial_authority__rupture_reading, base_extractiveness, 1962, 0.35).
narrative_ontology:measurement(vati_be_t1965, vatican_ii_magisterial_authority__rupture_reading, base_extractiveness, 1965, 0.48).
narrative_ontology:measurement(vati_be_t1975, vatican_ii_magisterial_authority__rupture_reading, base_extractiveness, 1975, 0.6).
narrative_ontology:measurement(vati_be_t1988, vatican_ii_magisterial_authority__rupture_reading, base_extractiveness, 1988, 0.72).
narrative_ontology:measurement(vati_be_t2007, vatican_ii_magisterial_authority__rupture_reading, base_extractiveness, 2007, 0.62).
narrative_ontology:measurement(vati_be_t2021, vatican_ii_magisterial_authority__rupture_reading, base_extractiveness, 2021, 0.7).
narrative_ontology:measurement(vati_be_t2025, vatican_ii_magisterial_authority__rupture_reading, base_extractiveness, 2025, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(vati_su_t1962, vatican_ii_magisterial_authority__rupture_reading, suppression_requirement, 1962, 0.4).
narrative_ontology:measurement(vati_su_t1965, vatican_ii_magisterial_authority__rupture_reading, suppression_requirement, 1965, 0.32).
narrative_ontology:measurement(vati_su_t1975, vatican_ii_magisterial_authority__rupture_reading, suppression_requirement, 1975, 0.58).
narrative_ontology:measurement(vati_su_t1988, vatican_ii_magisterial_authority__rupture_reading, suppression_requirement, 1988, 0.78).
narrative_ontology:measurement(vati_su_t2007, vatican_ii_magisterial_authority__rupture_reading, suppression_requirement, 2007, 0.45).
narrative_ontology:measurement(vati_su_t2021, vatican_ii_magisterial_authority__rupture_reading, suppression_requirement, 2021, 0.72).
narrative_ontology:measurement(vati_su_t2025, vatican_ii_magisterial_authority__rupture_reading, suppression_requirement, 2025, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vatican_ii_magisterial_authority__rupture_reading, identity_coordination).
narrative_ontology:affects_constraint(vatican_ii_magisterial_authority__rupture_reading, vatican_ii_magisterial_authority__continuity_reading).
narrative_ontology:affects_constraint(vatican_ii_magisterial_authority__rupture_reading, vatican_ii_magisterial_authority__composite_overdetermination_reading).

% DUAL FORMULATION NOTE:
% This constraint belongs to the vatican_ii_magisterial_authority kernel family: it is the rupture reading, alongside the continuity reading and the composite overdetermination reading. Each reading instantiates a separate constraint with its own epsilon over the same standing arrangement; the family edges record membership in one kernel, not one-directional influence between the readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(vatican_ii_magisterial_authority__rupture_reading, powerless, 0.55).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
