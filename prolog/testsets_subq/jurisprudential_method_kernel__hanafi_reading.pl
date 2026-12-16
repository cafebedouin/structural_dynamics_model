% ============================================================================
% CONSTRAINT STORY: jurisprudential_method_kernel__hanafi_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jurisprudential_method_kernel__hanafi_reading, []).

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
 *   constraint_id: jurisprudential_method_kernel__hanafi_reading
 *   human_readable: Hanafi Jurisprudential Method: Qiyas and Istihsan as Legitimate Extension of Divine Intent
 *   domain: religious/legal/institutional
 *
 * SUMMARY:
 *   The Hanafi reading of the jurisprudential-method kernel holds that
 *   revealed texts are the material of the law but that trained reason is a
 *   legitimate instrument for extending them: qiyas identifies the ratio of a
 *   textually settled case and carries it to a novel one, and istihsan
 *   permits a jurist to set aside a strict analogy where it would produce an
 *   inequitable or absurd result. The reading was elaborated in the Iraqi
 *   teaching circles of the eighth century, installed in the Abbasid
 *   judiciary, and consolidated as one of the schools whose doctrine governed
 *   courts, commerce, and family life across the central Islamic lands. Its
 *   structural profile is that of a genuine coordination mechanism with
 *   asymmetric distribution: it settles novel cases consistently and supplies
 *   flexible commercial instruments, while interpretive authority and its
 *   material fruits concentrate in a trained scholarly class and the state
 *   that appoints it. The metrics describe that operation; the claimed type
 *   states what the structure is believed to be, independently of what any
 *   seat experiences.
 *
 * KEY AGENTS:
 *   - - hanafi_jurists: primary agenda setter (organized/constrained) â elaborate the method, hold judgeships and endowments
 *   - - appointed_qadis: agenda setter (moderate/identity_locked) â apply the method in court, office fused with the school
 *   - - abbasid_court_administration: beneficiary and patron (institutional/mobile) â supplies enforcement, receives legitimacy
 *   - - merchants_and_contracting_parties: beneficiary (moderate/mobile) â need flexible, enforceable instruments
 *   - - hadith_transmissionists: target (organized/constrained) â bear exclusion from legal authority
 *   - - lay_muslims: target and served (powerless/constrained) â receive the legal order, fund it, cannot inspect it
 *   - - non_muslim_subjects: excluded (powerless/constrained) â within jurisdiction, outside the interpretive community
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jurisprudential_method_kernel__hanafi_reading, 0.58).
domain_priors:suppression_score(jurisprudential_method_kernel__hanafi_reading, 0.48).
domain_priors:theater_ratio(jurisprudential_method_kernel__hanafi_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jurisprudential_method_kernel__hanafi_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(jurisprudential_method_kernel__hanafi_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(jurisprudential_method_kernel__hanafi_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jurisprudential_method_kernel__hanafi_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(jurisprudential_method_kernel__hanafi_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jurisprudential_method_kernel__hanafi_reading, tangled_rope).
narrative_ontology:human_readable(jurisprudential_method_kernel__hanafi_reading, "Hanafi Jurisprudential Method: Qiyas and Istihsan as Legitimate Extension of Divine Intent").
narrative_ontology:topic_domain(jurisprudential_method_kernel__hanafi_reading, "religious/legal/institutional").

domain_priors:requires_active_enforcement(jurisprudential_method_kernel__hanafi_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jurisprudential_method_kernel__hanafi_reading, '64e1405f-448d-41f1-b681-99fd742cd490').
narrative_ontology:cs_kernel_codification('64e1405f-448d-41f1-b681-99fd742cd490', fixed_text).
narrative_ontology:cs_authority_grounding('64e1405f-448d-41f1-b681-99fd742cd490', expertise).
narrative_ontology:cs_interpretation_layer_present('64e1405f-448d-41f1-b681-99fd742cd490').
narrative_ontology:cs_reading_relation('64e1405f-448d-41f1-b681-99fd742cd490', jurisprudential_method_kernel__maliki_reading, coexists_with).
narrative_ontology:cs_reading_relation('64e1405f-448d-41f1-b681-99fd742cd490', jurisprudential_method_kernel__shafii_reading, influences).
narrative_ontology:cs_reading_relation('64e1405f-448d-41f1-b681-99fd742cd490', jurisprudential_method_kernel__hanbali_reading, coexists_with).
narrative_ontology:cs_axiom('64e1405f-448d-41f1-b681-99fd742cd490', foundational, reason_extends_revealed_intent).
narrative_ontology:cs_axiom_status(reason_extends_revealed_intent, holdable).
narrative_ontology:cs_axiom_grounding('64e1405f-448d-41f1-b681-99fd742cd490', reason_extends_revealed_intent, theological).
narrative_ontology:cs_axiom('64e1405f-448d-41f1-b681-99fd742cd490', secondary, istihsan_prefers_equity_over_strict_qiyas).
narrative_ontology:cs_axiom_status(istihsan_prefers_equity_over_strict_qiyas, holdable).
narrative_ontology:cs_axiom_grounding('64e1405f-448d-41f1-b681-99fd742cd490', istihsan_prefers_equity_over_strict_qiyas, instrumental).
narrative_ontology:cs_reference_frame('64e1405f-448d-41f1-b681-99fd742cd490', transmitted_reasoned_fiqh).
narrative_ontology:cs_drift_state('64e1405f-448d-41f1-b681-99fd742cd490', modern_codification_and_hadith_revival, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('64e1405f-448d-41f1-b681-99fd742cd490', '').
narrative_ontology:cs_kernel_id(jurisprudential_method_kernel__hanafi_reading, jurisprudential_method_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jurisprudential_method_kernel__hanafi_reading, hanafi_jurists).
narrative_ontology:constraint_beneficiary(jurisprudential_method_kernel__hanafi_reading, abbasid_court_administration).
narrative_ontology:constraint_beneficiary(jurisprudential_method_kernel__hanafi_reading, merchants_and_contracting_parties).
narrative_ontology:constraint_victim(jurisprudential_method_kernel__hanafi_reading, hadith_transmissionists).
narrative_ontology:constraint_victim(jurisprudential_method_kernel__hanafi_reading, lay_muslims).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(jurisprudential_method_kernel__hanafi_reading, lay_muslims).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The trained scholars of the school: they elaborate doctrine, teach students, issue opinions, and fill most judicial posts in the Abbasid east. Authoritative standing, stipends, endowed income, and appointment power flow to them from administering the method. Leaving means abandoning the credential that makes their reasoning legally effective, though individual jurists can shift allegiance.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__hanafi_reading, hanafi_jurists, agenda_setter,
    organized, generational, constrained, continental).

% Judges appointed by the court to decide cases under the school's doctrine. Their office, income, and professional identity are fused with the school whose doctrine they apply; switching school or leaving the post means losing standing and livelihood. Litigants meet the method through them, case by case.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__hanafi_reading, appointed_qadis, agenda_setter,
    moderate, biographical, identity_locked, regional).

% The imperial court appoints chief judges, funds jurists through stipends and endowments, and receives in return a legal order that legitimates its rule and settles disputes across the empire. It can patronize a rival school if it chooses, so its dependence on any one school is partial; legitimacy and administrative capacity flow to it from the school's authority.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__hanafi_reading, abbasid_court_administration, beneficiary,
    institutional, generational, mobile, continental).
narrative_ontology:stakeholder_secondary_role(jurisprudential_method_kernel__hanafi_reading, abbasid_court_administration, agenda_setter).

% Traders, artisans, and property holders who need enforceable agreements, flexible instruments (partnership, deferred sale, hire), and predictable courts. The method's willingness to reason from commercial purpose rather than strict verbal form serves them directly. They can move trade to another region or another school's court if a forum becomes unworkable, which keeps their dependence partial.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__hanafi_reading, merchants_and_contracting_parties, beneficiary,
    moderate, biographical, mobile, regional).

% Circles of scholars whose authority rests on transmitting Prophetic reports. They see the rationalist method as subordinating sound transmission to juristic judgment, and they bear exclusion from judgeships and from the definition of legal authority. Their exit is constrained: leaving the field means abandoning their claim to define the law, and that claim is what the method displaces.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__hanafi_reading, hadith_transmissionists, payer,
    organized, generational, constrained, continental).

% Ordinary believers and litigants who receive a settled legal order, authoritative rulings, and communal identity, and who fund the juristic class through endowments, fees, and state revenue. They cannot inspect the reasoning that binds them and cannot enter the assemblies that produce it; exiting the law means exiting the community.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__hanafi_reading, lay_muslims, payer,
    powerless, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(jurisprudential_method_kernel__hanafi_reading, lay_muslims, beneficiary).

% Protected non-Muslim communities under the polity's jurisdiction. They transact with Muslims, appear in courts on some matters, and pay the poll tax, but have no standing in the elaboration of the law that governs those interactions. Their own communal authorities handle internal affairs; the method's reach over them is decided without them.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__hanafi_reading, non_muslim_subjects, excluded,
    powerless, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jurisprudential_method_kernel__hanafi_reading, hanafi_jurists).
narrative_ontology:fixing_cost_class(jurisprudential_method_kernel__hanafi_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles what the law is for cases the revealed texts do not directly address: by fixing a shared procedure (text, then analogy, then equitable preference within limits), jurists working separately reach rulings that courts and contracting parties can treat as compatible.
% TRANSFER_FUNCTION: Moves interpretive authority and its material fruits (judicial office, stipends, endowments, fees, prestige) from the community of text-holders to a trained juristic class; moves legal certainty and enforceable instruments to litigants and merchants; moves the cost of error and of submission to the untrained laity.
% ABSENT_VOICES: non_muslim_subjects are governed on many matters but stand outside the interpretive community and have no voice in it. Hadith transmissionists are present but institutionally outvoted; their claim to exclusive authenticity enters the record mostly as refutation. The untrained laity, women among them, are present as subjects of the law but absent from the assemblies that elaborate it.
% DISAPPEARANCE_RATIONALE: Without the method, novel cases would fall to literal text (many left uncovered) or to ruler discretion. The juristic class would lose its function, courts their legitimacy, and commerce the flexible instruments istihsan authorizes. A different authority (state codification or a literalist consensus) would fill the space, so arrangements would visibly reorganize rather than persist.
% FOUNDING_PROBLEM: Finite revealed texts do not directly address most concrete cases (new contracts, technologies, and social forms), yet the law claims to be authoritative and comprehensive.
% FOUNDING_PROBLEM_CORROBORATION: Attested inside the benefiting set by the jurists themselves, and outside it by historians of Islamic law, by modern codification projects (the Ottoman Mecelle presupposed the need to compile Hanafi doctrine), and by critics, textualists and secular scholars alike, who concede the extension problem while disputing the method. No party claims the problem is solved.
narrative_ontology:disappearance_verdict(jurisprudential_method_kernel__hanafi_reading, world_rearranges).
narrative_ontology:founding_problem_status(jurisprudential_method_kernel__hanafi_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jurisprudential_method_kernel__hanafi_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jurisprudential_method_kernel__hanafi_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jurisprudential_method_kernel__hanafi_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jurisprudential_method_kernel__hanafi_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jurisprudential_method_kernel__hanafi_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jurisprudential_method_kernel__hanafi_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58: the coordination output is real (compatible rulings, workable commercial forms), so Îµ is not near 1, but a large share of what the arrangement moves is interpretive authority and revenue toward a class that does not bear the cost of its errors. Suppression is 0.48: persistence does not require violence, but exclusion from judgeships and from the definition of legal authority is coercive and backed by the court apparatus. Theater is 0.28: the dialectical apparatus (jadal, formal construction of ratios) has a real display function while most reasoning is functional. Accessibility collapse is 0.40 and resistance 0.55: rival methods remained thinkable and partially prevailed in prestige (the transmissionist revival), so alternatives neither vanished nor won. The temporal series shares one grid (700, 750, 800, 850, 900, 950, 1000 CE) and every metric is authored at every point on it. Suppression rises steeply as the school enters judgeships, peaks after the mihna, dips slightly when accommodation with transmissionist legitimacy became necessary, and hardens again with taqlid consolidation. Final values match the base properties.
 *
 * PERSPECTIVAL GAP:
 *   From the jurist's seat the method is disciplined service: bounded by text, consensus, and consistency, with the jurist answerable to peers and to God. From the transmissionist's seat the same reasoning is an unbounded license in which juristic preference displaces the Prophet's words. From the qadi's seat it is a working toolkit whose authority he applies and depends on. From the lay litigant's seat it is an opaque power that settles her affairs. The engine computes these seats from power and exit; the divergence is expected and is not adjudicated by the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit toward the beneficiary end. Jurists collect authority and revenue; the court collects legitimacy and administrative capacity; merchants collect predictable instruments. They differ by exit: the court is mobile (it can patronize another school), merchants are mobile (forum choice), while jurists are constrained because their credential is school-bound, which raises their d above the other two. Victims sit toward the target end: transmissionists are organized but constrained and lose definitional authority; the laity have no exit from the law's authority at all. The qadi seat is genuinely dual (administers and is bound) and is left to the fallback rather than forced into either array.
 *
 * MANDATROPHY ANALYSIS:
 *   The R5 test is the mismatch of founding-problem status against disappearance verdict. Here founding_problem_status is live and disappearance_verdict is world_rearranges: a matched pair, so no capture or zombie flag is raised. The question whether the school's institutional monopoly has outlived the method is a different question and is carried by the omega on method versus institution. Had the founding problem been judged dead while courts still depended on the method, the mismatch would have flagged a persisting arrangement whose justification had evaporated.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Is this constraint the only defensible reading of jurisprudential_method_kernel, or do the sibling readings fix different structural elements of the same kernel?',
    'Compare what each reading locates as the kernel: the Hanafi reading places reason inside the derivation (qiyas and istihsan extend revealed intent); the Hanbali reading places reason outside it (text plus Companion consensus, analogy and preference as innovation); the Maliki reading adds Medinan practice; the Shafi''i reading fixes a hierarchy ending in qiyas. The disagreement is located at whether juristic reason is a source or a corruption.',
    'If reason is outside the kernel, this reading''s Îµ counts legitimate extension as extraction and should fall; if reason is inside, the textualist readings under-count extraction. The classification of this constraint is conditional on that choice.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'One reading of a contested kernel: hanafi_reading of jurisprudential_method_kernel.').

omega_variable(
    istihsan_discipline_vs_arbitrary_preference,
    'Is istihsan a constrained equitable device, or juristic preference with no discipline that functions as a license?',
    'Reconstruct the stated limits on istihsan (consistency across cases, textual grounding, peer review of rulings) and test whether its outcomes diverge from strict qiyas systematically toward equity or erratically toward the jurist''s convenience.',
    'If arbitrary, extractiveness and theater_ratio are understated: the method''s flexibility would be pure rent and the coordination story cover. If disciplined, the flexibility is part of the coordination service.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(istihsan_discipline_vs_arbitrary_preference, conceptual, 'Whether equitable preference is principled or arbitrary.').

omega_variable(
    illa_knowability,
    'Can the ratio legis (''illa) of a revealed ruling be identified with confidence, or only probabilistically?',
    'Comparative study of Hanafi ''illa constructions across generations: whether later jurists reproduce the earlier ratios, or revise them when outcomes change, would show whether the ratio is discovered or retrofitted.',
    'If only probabilistic or retrofitted, analogical extension carries error cost onto those governed, raising effective extraction and lowering the coordination value.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(illa_knowability, empirical, 'Epistemic status of the ratio legis.').

omega_variable(
    state_patronage_vs_method_merit,
    'Did the school''s position rest on the coordination quality of its method or on Abbasid appointment power?',
    'Compare periods of court favor with periods of disfavor (the mihna and its aftermath) and observe whether litigants and merchants continued to use the school''s instruments when the state''s backing shifted.',
    'If patronage dominates, the court administration''s directionality should be closer to the capturing seat than the beneficiary seat, and extraction attributed to the method is partly state rent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(state_patronage_vs_method_merit, empirical, 'Causal role of state patronage.').

omega_variable(
    method_vs_institutional_monopoly,
    'Is the extraction located in the reasoning method itself or in the school''s institutional monopoly over licensing and judging (taqlid)?',
    'Compare a court applying the method without school monopoly (multiple competing schools, open ijtihad) against the consolidated madhhab system on the same case types.',
    'If the extraction is institutional rather than methodological, this constraint should be decomposed into a method story and a monopoly story with separate Îµ values, linked as a family.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(method_vs_institutional_monopoly, conceptual, 'Whether costs attach to the method or to the institution that administers it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jurisprudential_method_kernel__hanafi_reading, 700, 1000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(juri_tr_t700, jurisprudential_method_kernel__hanafi_reading, theater_ratio, 700, 0.08).
narrative_ontology:measurement(juri_tr_t750, jurisprudential_method_kernel__hanafi_reading, theater_ratio, 750, 0.11).
narrative_ontology:measurement(juri_tr_t800, jurisprudential_method_kernel__hanafi_reading, theater_ratio, 800, 0.15).
narrative_ontology:measurement(juri_tr_t850, jurisprudential_method_kernel__hanafi_reading, theater_ratio, 850, 0.19).
narrative_ontology:measurement(juri_tr_t900, jurisprudential_method_kernel__hanafi_reading, theater_ratio, 900, 0.22).
narrative_ontology:measurement(juri_tr_t950, jurisprudential_method_kernel__hanafi_reading, theater_ratio, 950, 0.25).
narrative_ontology:measurement(juri_tr_t1000, jurisprudential_method_kernel__hanafi_reading, theater_ratio, 1000, 0.28).

% Extraction over time
narrative_ontology:measurement(juri_be_t700, jurisprudential_method_kernel__hanafi_reading, base_extractiveness, 700, 0.34).
narrative_ontology:measurement(juri_be_t750, jurisprudential_method_kernel__hanafi_reading, base_extractiveness, 750, 0.4).
narrative_ontology:measurement(juri_be_t800, jurisprudential_method_kernel__hanafi_reading, base_extractiveness, 800, 0.47).
narrative_ontology:measurement(juri_be_t850, jurisprudential_method_kernel__hanafi_reading, base_extractiveness, 850, 0.51).
narrative_ontology:measurement(juri_be_t900, jurisprudential_method_kernel__hanafi_reading, base_extractiveness, 900, 0.53).
narrative_ontology:measurement(juri_be_t950, jurisprudential_method_kernel__hanafi_reading, base_extractiveness, 950, 0.56).
narrative_ontology:measurement(juri_be_t1000, jurisprudential_method_kernel__hanafi_reading, base_extractiveness, 1000, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(juri_su_t700, jurisprudential_method_kernel__hanafi_reading, suppression_requirement, 700, 0.08).
narrative_ontology:measurement(juri_su_t750, jurisprudential_method_kernel__hanafi_reading, suppression_requirement, 750, 0.15).
narrative_ontology:measurement(juri_su_t800, jurisprudential_method_kernel__hanafi_reading, suppression_requirement, 800, 0.3).
narrative_ontology:measurement(juri_su_t850, jurisprudential_method_kernel__hanafi_reading, suppression_requirement, 850, 0.42).
narrative_ontology:measurement(juri_su_t900, jurisprudential_method_kernel__hanafi_reading, suppression_requirement, 900, 0.4).
narrative_ontology:measurement(juri_su_t950, jurisprudential_method_kernel__hanafi_reading, suppression_requirement, 950, 0.44).
narrative_ontology:measurement(juri_su_t1000, jurisprudential_method_kernel__hanafi_reading, suppression_requirement, 1000, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jurisprudential_method_kernel__hanafi_reading, information_standard).
narrative_ontology:affects_constraint(jurisprudential_method_kernel__hanafi_reading, jurisprudential_method_kernel__maliki_reading).
narrative_ontology:affects_constraint(jurisprudential_method_kernel__hanafi_reading, jurisprudential_method_kernel__shafii_reading).
narrative_ontology:affects_constraint(jurisprudential_method_kernel__hanafi_reading, jurisprudential_method_kernel__hanbali_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of jurisprudential_method_kernel: the colloquial label 'Islamic legal method' covers structurally distinct claims about which sources bind and whether reason extends them. This story is the hanafi_reading (revelation filtered through qiyas and istihsan). Siblings: maliki (Medinan living tradition as a source), shafii (strict hierarchy, hadith as arbiter), hanbali (literal text plus Companion consensus, reason as innovation). Their Îµ values differ because the authority each assigns to juristic judgment differs; they are linked rather than merged so no single story has to average over incompatible Îµ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
