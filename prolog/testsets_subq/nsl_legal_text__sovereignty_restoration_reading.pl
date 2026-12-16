% ============================================================================
% CONSTRAINT STORY: nsl_legal_text__sovereignty_restoration_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_nsl_legal_text__sovereignty_restoration_reading, []).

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
 *   constraint_id: nsl_legal_text__sovereignty_restoration_reading
 *   human_readable: Hong Kong National Security Law: Sovereignty Restoration Reading
 *   domain: constitutional_law/political_sociology/international_relations
 *
 * SUMMARY:
 *   The Hong Kong National Security Law was enacted by the NPC Standing
 *   Committee on 30 June 2020 and placed in Annex III of the Basic Law,
 *   taking effect without passage by the local legislature. It defines four
 *   offence categories (secession, subversion, terrorism, collusion with
 *   foreign forces), carries penalties up to life imprisonment, reverses the
 *   bail presumption, lets the Chief Executive designate the judges, creates
 *   a central-government Office for Safeguarding National Security with
 *   mainland-process powers, and gives the Standing Committee final
 *   interpretation; a second local ordinance under Article 23 followed in
 *   2024. This file is one reading of the kernel nsl_legal_text: the
 *   sovereignty-restoration reading, which holds that the 2019 unrest
 *   threatened constitutional order, that the Article 23 obligation was
 *   unfulfilled, and that the law is a legitimate sovereign security
 *   instrument that restored order. Sibling readings are separate constraints
 *   linked in network.affects_constraints and are not described here. The
 *   claimed type and the metrics are authored independently: the reading's
 *   self-description is coordination, while the metrics record real, targeted
 *   coercion against a political opposition.
 *
 * KEY AGENTS:
 *   - central_people_government: primary agenda setter and beneficiary (institutional / arbitrage) - enacted the law and holds final interpretation
 *   - pro_democracy_activists: primary target (powerless / constrained) - prosecuted, imprisoned, or silenced
 *   - independent_media: target (moderate / trapped) - outlets closed, publishers arrested
 *   - designated_national_security_judges: enforcer (organized / constrained) - adjudicate under Standing Committee interpretation
 *   - international_observers: analytical observer (institutional / analytical) - assess from outside without changing the law
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(nsl_legal_text__sovereignty_restoration_reading, 0.42).
domain_priors:suppression_score(nsl_legal_text__sovereignty_restoration_reading, 0.58).
domain_priors:theater_ratio(nsl_legal_text__sovereignty_restoration_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(nsl_legal_text__sovereignty_restoration_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(nsl_legal_text__sovereignty_restoration_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(nsl_legal_text__sovereignty_restoration_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(nsl_legal_text__sovereignty_restoration_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(nsl_legal_text__sovereignty_restoration_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(nsl_legal_text__sovereignty_restoration_reading, tangled_rope).
narrative_ontology:human_readable(nsl_legal_text__sovereignty_restoration_reading, "Hong Kong National Security Law: Sovereignty Restoration Reading").
narrative_ontology:topic_domain(nsl_legal_text__sovereignty_restoration_reading, "constitutional_law/political_sociology/international_relations").

domain_priors:requires_active_enforcement(nsl_legal_text__sovereignty_restoration_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(nsl_legal_text__sovereignty_restoration_reading, '7a07a4b6-9b7b-43c7-b73e-9e5c7b7d9ba9').
narrative_ontology:cs_kernel_codification('7a07a4b6-9b7b-43c7-b73e-9e5c7b7d9ba9', formalized).
narrative_ontology:cs_authority_grounding('7a07a4b6-9b7b-43c7-b73e-9e5c7b7d9ba9', lineage).
narrative_ontology:cs_interpretation_layer_present('7a07a4b6-9b7b-43c7-b73e-9e5c7b7d9ba9').
narrative_ontology:cs_reading_relation('7a07a4b6-9b7b-43c7-b73e-9e5c7b7d9ba9', nsl_legal_text__democratic_enclosure_reading, coexists_with).
narrative_ontology:cs_reading_relation('7a07a4b6-9b7b-43c7-b73e-9e5c7b7d9ba9', nsl_legal_text__jurisdictional_capture_reading, influences).
narrative_ontology:cs_axiom('7a07a4b6-9b7b-43c7-b73e-9e5c7b7d9ba9', foundational, inherent_sovereign_security_prerogative).
narrative_ontology:cs_axiom_status(inherent_sovereign_security_prerogative, holdable).
narrative_ontology:cs_axiom_grounding('7a07a4b6-9b7b-43c7-b73e-9e5c7b7d9ba9', inherent_sovereign_security_prerogative, conventional).
narrative_ontology:cs_axiom('7a07a4b6-9b7b-43c7-b73e-9e5c7b7d9ba9', secondary, bounded_target_set_preserves_general_liberties).
narrative_ontology:cs_axiom_status(bounded_target_set_preserves_general_liberties, holdable).
narrative_ontology:cs_axiom_grounding('7a07a4b6-9b7b-43c7-b73e-9e5c7b7d9ba9', bounded_target_set_preserves_general_liberties, empirically_contingent).
narrative_ontology:cs_reference_frame('7a07a4b6-9b7b-43c7-b73e-9e5c7b7d9ba9', basic_law_security_obligation).
narrative_ontology:cs_drift_state('7a07a4b6-9b7b-43c7-b73e-9e5c7b7d9ba9', post_2019_restoration, gap(revival_pressure, substantial, true)).
narrative_ontology:cs_created_at('7a07a4b6-9b7b-43c7-b73e-9e5c7b7d9ba9', '').
narrative_ontology:cs_kernel_id(nsl_legal_text__sovereignty_restoration_reading, nsl_legal_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(nsl_legal_text__sovereignty_restoration_reading, central_people_government).
narrative_ontology:constraint_victim(nsl_legal_text__sovereignty_restoration_reading, pro_democracy_activists).
narrative_ontology:constraint_victim(nsl_legal_text__sovereignty_restoration_reading, opposition_politicians).
narrative_ontology:constraint_victim(nsl_legal_text__sovereignty_restoration_reading, independent_media).
narrative_ontology:constraint_victim(nsl_legal_text__sovereignty_restoration_reading, exiled_activists).
narrative_ontology:constraint_vindicates(nsl_legal_text__sovereignty_restoration_reading, sovereign_national_security_prerogative).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The NPC Standing Committee enacted the law and placed it in Basic Law Annex III, so it took effect in Hong Kong without passage by the local legislature. It holds final interpretive authority, can apply the law extraterritorially, and oversees both the local and the central security apparatus. It gains the consolidation of the sovereignty claim and the removal of an organized opposition, while bearing international criticism and sanctions.
narrative_ontology:constraint_stakeholder(nsl_legal_text__sovereignty_restoration_reading, central_people_government, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(nsl_legal_text__sovereignty_restoration_reading, central_people_government, beneficiary).

% Administers the law locally: the Chief Executive designates the national security judges, reports on security matters to the central authorities, and directs the police and prosecutors. It presents the law as restoring order and gains governability, but its discretion is bounded by the Standing Committee's interpretation power and it carries the implementation burden and the diplomatic cost.
narrative_ontology:constraint_stakeholder(nsl_legal_text__sovereignty_restoration_reading, hksar_government, agenda_setter,
    institutional, generational, constrained, national).

% A central-government office staffed by mainland officials that operates in Hong Kong outside local jurisdiction. It can investigate, detain, and in specified circumstances take a case into mainland process, so it chooses between legal forums. Its presence is a standing limit on the reach of the local courts.
narrative_ontology:constraint_stakeholder(nsl_legal_text__sovereignty_restoration_reading, office_for_safeguarding_national_security, agenda_setter,
    institutional, generational, arbitrage, national).

% Investigates, arrests, searches, freezes assets, and opposes bail under the law, taking direction from both the local government and the central authorities. The department gained powers and resources; officers face foreign sanctions and accusations that they police politics, and individuals can leave the force even though the institution persists.
narrative_ontology:constraint_stakeholder(nsl_legal_text__sovereignty_restoration_reading, national_security_police, agenda_setter,
    organized, biographical, mobile, national).

% Selected by the Chief Executive to hear security cases. They apply common law procedure to a statute whose meaning the Standing Committee can reinterpret mid-case; the bail presumption runs against the accused and juries are dispensed with in some proceedings. Their rulings carry the authority of the legal order while their room to rule against the statutory framework is narrow.
narrative_ontology:constraint_stakeholder(nsl_legal_text__sovereignty_restoration_reading, designated_national_security_judges, agenda_setter,
    organized, biographical, constrained, national).

% Participants in the 2019 movement and later gatherings. They face arrest, denied bail, long pre-trial detention, conviction, and exclusion from public employment and education; many have stopped public activity, some are imprisoned, and some have left. They bear surveillance, prosecution, and the loss of political voice, and their options are obedience, exile, or custody.
narrative_ontology:constraint_stakeholder(nsl_legal_text__sovereignty_restoration_reading, pro_democracy_activists, payer,
    powerless, biographical, constrained, local).

% Elected and civic opposition figures, many charged in mass cases including the 2021 primary organizers. They lose the ability to contest elections, are disqualified, imprisoned, or pushed out of politics, and their parties and networks are dissolved or defunded. Their exit is constrained: continue and risk prosecution, resign, or leave the territory.
narrative_ontology:constraint_stakeholder(nsl_legal_text__sovereignty_restoration_reading, opposition_politicians, payer,
    moderate, biographical, constrained, national).

% News organizations that criticized the authorities. Outlets have been closed, assets frozen, and publishers and editors arrested under the law; remaining outlets self-censor. Their physical and financial base sits inside the territory, so exit means closure, relocation, or compliance.
narrative_ontology:constraint_stakeholder(nsl_legal_text__sovereignty_restoration_reading, independent_media, payer,
    moderate, biographical, trapped, national).

% Activists and former legislators abroad who left before or after prosecution. They face arrest warrants, bounties, and extraterritorial application if they return or travel, and their families in Hong Kong can be pressured. They escaped custody but not the law's reach, and they lose the domestic constituency they organized.
narrative_ontology:constraint_stakeholder(nsl_legal_text__sovereignty_restoration_reading, exiled_activists, payer,
    moderate, biographical, constrained, global).

% Foreign governments, UN experts, and NGOs that assess the law from outside. They issue reports and statements, impose or debate sanctions, and take testimony from exiles, but they cannot alter the law or the prosecutions. Their assessments split between treating the law as a normal security statute and treating it as a rights violation.
narrative_ontology:constraint_stakeholder(nsl_legal_text__sovereignty_restoration_reading, international_observers, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(nsl_legal_text__sovereignty_restoration_reading, central_people_government).
narrative_ontology:fixing_cost_class(nsl_legal_text__sovereignty_restoration_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a statutory definition of national security offences (secession, subversion, terrorism, collusion with foreign forces) and a procedure for investigating, prosecuting, and adjudicating them in Hong Kong, addressing the security gap left by the unfulfilled Basic Law Article 23 obligation and by the 2019 breakdown of public order.
% TRANSFER_FUNCTION: Moves coercive and adjudicative authority toward the central authorities and the HKSAR security apparatus (national security police, the central office, designated judges, Standing Committee interpretation), and moves liberty, property, and public voice away from prosecuted activists, politicians, and media organizations toward the state.
% ABSENT_VOICES: The prosecuted and imprisoned activists, the closed media organizations, and the exiled dissidents would object most directly; they are absent from the domestic policy process by the design of the constraint itself (custody, closure, exile). Their positions enter only through court proceedings, overseas advocacy, and UN and NGO reporting.
% DISAPPEARANCE_RATIONALE: If the law vanished overnight, the security apparatus built on it (the national security police, the central office, the designated-judge system, the prosecutions and bail denials) would lose its legal basis; imprisoned defendants would have grounds for release; the HKSAR would return to an unresolved Article 23 obligation; and Beijing would lose its principal legal instrument in the territory. Both the governing apparatus and the opposition reorganize around its presence or absence.
% FOUNDING_PROBLEM: The 2019 unrest (mass protests, the storming of LegCo and government buildings, arson, legislative paralysis) together with the standing gap in Basic Law Article 23 security legislation; the National Security Law was enacted to restore public order and deter foreign interference.
% FOUNDING_PROBLEM_CORROBORATION: The HKSAR and central authorities attest the problem is live, citing continued overseas activism, sanctions, and soft resistance. Outside the benefiting parties, pro-democracy lawyers, UN human rights experts, and foreign governments attest that the 2019 unrest ended in 2020 and that the remaining prosecutions concern political speech and association rather than violence. No source outside the benefiting parties attests that the 2019 security problem persists in its original form.
narrative_ontology:disappearance_verdict(nsl_legal_text__sovereignty_restoration_reading, world_rearranges).
narrative_ontology:founding_problem_status(nsl_legal_text__sovereignty_restoration_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(nsl_legal_text__sovereignty_restoration_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(nsl_legal_text__sovereignty_restoration_reading, 'none', 1).
narrative_ontology:epsilon_provenance(nsl_legal_text__sovereignty_restoration_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(nsl_legal_text__sovereignty_restoration_reading_tests).
:- end_tests(nsl_legal_text__sovereignty_restoration_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42) because the penalties are severe but the target set is a political opposition rather than the general population, and most people meet the law indirectly. Suppression is 0.58: reversed bail, executive-designated judges, press closures, and extraterritorial warrants are real coercive machinery even when the reading treats them as proportionate. Theater is low (0.22): prosecutions end in real imprisonment, though the bounties on exiles are mostly symbolic. Accessibility collapse (0.62) reflects that constitutional challenge is effectively unavailable while the Standing Committee holds final interpretation; resistance (0.45) reflects continued criticism, sanctions, and exile advocacy. The measurements share one grid: t=0 is the June 2020 enactment, t=30 the corpus present, roughly five units per year; each metric is authored at every point so the series do not inject end-state values into earlier rows.
 *
 * PERSPECTIVAL GAP:
 *   From the central-government seat the arrangement reads as the restoration of an interrupted constitutional order: an unfulfilled Article 23 obligation discharged, street violence ended, and a small set of actors held accountable through ordinary criminal process. From the defendant seats the same structure reads as a political-legal trap: the bail presumption is reversed, the judges are designated by the executive, final interpretation belongs to the legislature's standing committee, and the conduct charged is speech, association, and publishing. From the judges' seat it reads as constrained professional duty: common law procedure applied to a statute whose meaning can be reassigned mid-case. The engine computes these seat differences from power and exit; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The central people's government sits nearest the beneficiary end: it authored the law, holds final interpretation, and can choose forums and enforcement levels, so its effective cost is low. The four payer seats sit near the target end: activists and media are constrained or trapped with prosecution, closure, and custody as their horizon; exiled activists escaped custody but face warrants and bounties, so their exit is constrained rather than free; opposition politicians lose office and voice. The HKSAR government, police, central office, and judges are enforcers whose directionality follows their position relative to the central authorities rather than any declared benefit: the central office can arbitrate between forums, while the judges are bound by an interpretation they cannot overrule.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the law's founding function (restoring order after 2019) still answers a live problem or has outlived it while the machinery continues. This reading holds the mandate live, since security threats persist and the Article 23 obligation is ongoing. The R5 interview is authored contested: no source outside the benefiting parties attests that the 2019 problem persists in its original form, while the beneficiary set attests continued threats. The classification does not settle this: a genuine coordination function and an extractive target set coexist in the same structure, which is why the claim is tangled_rope rather than pure rope or pure snare. If the mandate is dead and the apparatus continues to prosecute speech, the structure drifts toward snare; if the security function is genuine and enforcement bounded, the coordination half dominates.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_disagreement_location,
    'Where does the disagreement between this reading and its siblings actually sit: in the evaluation of one structure, or in the structure itself (who bears cost, who benefits, how much extraction)?',
    'Author each reading as its own epsilon-invariant constraint and compare beneficiary sets, victim sets, and extractiveness structurally; if the sets coincide and only the normative evaluation differs, the dispute is an observer-axis disagreement rather than a difference between constraints.',
    'If structural, per-reading classification is correct and the family is genuinely three constraints; if purely evaluative, the kernel has one structure with an observer dispute, and treating the readings as separate constraints would over-fragment the family.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_disagreement_location, conceptual, 'Committer-axis location of the kernel contest between the sovereignty-restoration, democratic-enclosure, and jurisdictional-capture readings.').

omega_variable(
    founding_crisis_characterization,
    'Was the 2019 unrest a threat to constitutional order requiring security legislation, or a democratic mobilization whose space the law then closed?',
    'Independent historical assessment of 2019 violence levels, public support, and demands; comparison with the government''s characterization and with findings in national security and ordinary criminal cases.',
    'If predominantly peaceful and rights-claiming, the coordination function is largely cover and extractiveness rises toward the enclosure reading; if sustained violence and institutional challenge, the coordination function is genuine and moderate extractiveness holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(founding_crisis_characterization, empirical, 'Whether the 2019 unrest was a security threat or democratic mobilization.').

omega_variable(
    target_scope_boundary,
    'Does enforcement remain bounded to a political-opposition target set, or does it chill the general population and ordinary civil society?',
    'Prosecution statistics disaggregated by conduct; survey evidence on self-censorship and emigration; comparison of national security charges with ordinary charges for similar conduct.',
    'If general chilling, extractiveness rises toward the enclosure reading and the axiom that a bounded target set preserves general liberties is refuted; if bounded, this reading''s moderate extractiveness is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(target_scope_boundary, empirical, 'Whether the target set is bounded to political opposition.').

omega_variable(
    sovereignty_attribute_vs_specific_construction,
    'Is the law an ordinary exercise of a sovereign security prerogative shared by common law states, or a structurally distinct arrangement (no local enactment, mainland-run office, Standing Committee final interpretation, executive-designated judges, reversed bail) whose features are not comparable?',
    'Comparative legal analysis of UK, US, Australian, and Singaporean security statutes against the NSL''s institutional features, especially bail, jury, and interpretation provisions.',
    'If structurally distinct, the inherent-prerogative axiom does normative rather than descriptive work and the arrangement is a specific institutional construct with higher extraction; if comparable, the axiom supports lower extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereignty_attribute_vs_specific_construction, conceptual, 'Whether the NSL instantiates a general sovereign prerogative or a specific institutional form.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(nsl_legal_text__sovereignty_restoration_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nsl__tr_t0, nsl_legal_text__sovereignty_restoration_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(nsl__tr_t5, nsl_legal_text__sovereignty_restoration_reading, theater_ratio, 5, 0.15).
narrative_ontology:measurement(nsl__tr_t10, nsl_legal_text__sovereignty_restoration_reading, theater_ratio, 10, 0.17).
narrative_ontology:measurement(nsl__tr_t15, nsl_legal_text__sovereignty_restoration_reading, theater_ratio, 15, 0.19).
narrative_ontology:measurement(nsl__tr_t20, nsl_legal_text__sovereignty_restoration_reading, theater_ratio, 20, 0.21).
narrative_ontology:measurement(nsl__tr_t25, nsl_legal_text__sovereignty_restoration_reading, theater_ratio, 25, 0.22).
narrative_ontology:measurement(nsl__tr_t30, nsl_legal_text__sovereignty_restoration_reading, theater_ratio, 30, 0.22).

% Extraction over time
narrative_ontology:measurement(nsl__be_t0, nsl_legal_text__sovereignty_restoration_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(nsl__be_t5, nsl_legal_text__sovereignty_restoration_reading, base_extractiveness, 5, 0.34).
narrative_ontology:measurement(nsl__be_t10, nsl_legal_text__sovereignty_restoration_reading, base_extractiveness, 10, 0.37).
narrative_ontology:measurement(nsl__be_t15, nsl_legal_text__sovereignty_restoration_reading, base_extractiveness, 15, 0.4).
narrative_ontology:measurement(nsl__be_t20, nsl_legal_text__sovereignty_restoration_reading, base_extractiveness, 20, 0.42).
narrative_ontology:measurement(nsl__be_t25, nsl_legal_text__sovereignty_restoration_reading, base_extractiveness, 25, 0.42).
narrative_ontology:measurement(nsl__be_t30, nsl_legal_text__sovereignty_restoration_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(nsl__su_t0, nsl_legal_text__sovereignty_restoration_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(nsl__su_t5, nsl_legal_text__sovereignty_restoration_reading, suppression_requirement, 5, 0.47).
narrative_ontology:measurement(nsl__su_t10, nsl_legal_text__sovereignty_restoration_reading, suppression_requirement, 10, 0.51).
narrative_ontology:measurement(nsl__su_t15, nsl_legal_text__sovereignty_restoration_reading, suppression_requirement, 15, 0.54).
narrative_ontology:measurement(nsl__su_t20, nsl_legal_text__sovereignty_restoration_reading, suppression_requirement, 20, 0.57).
narrative_ontology:measurement(nsl__su_t25, nsl_legal_text__sovereignty_restoration_reading, suppression_requirement, 25, 0.58).
narrative_ontology:measurement(nsl__su_t30, nsl_legal_text__sovereignty_restoration_reading, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(nsl_legal_text__sovereignty_restoration_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(nsl_legal_text__sovereignty_restoration_reading, nsl_legal_text__democratic_enclosure_reading).
narrative_ontology:affects_constraint(nsl_legal_text__sovereignty_restoration_reading, nsl_legal_text__jurisdictional_capture_reading).

% DUAL FORMULATION NOTE:
% This constraint is a member of the NSL constraint family, which decomposes the single legal text into three epsilon-invariant readings: sovereignty restoration (this file), democratic enclosure, and jurisdictional capture. Each reading shares the kernel text but authors its own beneficiary/victim structure and extractiveness over the same referent; all three are linked here.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
