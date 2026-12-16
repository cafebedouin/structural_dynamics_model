% ============================================================================
% CONSTRAINT STORY: marriage_authority_kernel__christian_canonical_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_authority_kernel__christian_canonical_reading, []).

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
 *   constraint_id: marriage_authority_kernel__christian_canonical_reading
 *   human_readable: Christian Canonical Marriage Authority as Codified in the Indian Christian Marriage Act 1872
 *   domain: comparative_law/constitutional_pluralism/religious_governance
 *
 * SUMMARY:
 *   Christian marriage in India is governed by a colonial codification of
 *   canon law: the Indian Christian Marriage Act 1872 (notice, consent,
 *   solemnization, registration) and the Indian Divorce Act 1869 (dissolution
 *   and nullity), with ecclesiastical tribunals continuing to adjudicate
 *   annulment under canon law without civil effect. This reading holds that
 *   authority over Christian family law derives from canonical law as
 *   codified by these statutes, that the church is the competent interpreter
 *   of the marital bond, and that restrictive, fault-based dissolution
 *   expresses the sacrament's indissolubility. The reading's own account
 *   treats the arrangement as coordination: valid marriage, community
 *   recognition, sacramental discipline, adjudicable disputes. The authored
 *   metrics describe its operation as both coordination and burden, because
 *   the same structure that registers marriages also binds spouses to a slow
 *   fault-based exit and to ecclesiastical jurisdiction. The gender-equity
 *   delta is moderate: the pre-2001 asymmetry was struck down in Ammini E.J.
 *   v. Union of India (1995) and equalized by statute (2001), while the fault
 *   requirement, separation periods, cost and tribunal process remain.
 *
 * KEY AGENTS:
 *   - christian_clergy_solemnizers: primary beneficiary and agenda setter (institutional/mobile) - hold the solemnization monopoly and the marriage register
 *   - diocesan_marriage_tribunals: beneficiary and adjudicator (institutional/mobile) - hold annulment jurisdiction without civil effect
 *   - indian_legislature: agenda setter (institutional/constrained) - sets the statutory terms and has deferred uniform reform
 *   - indian_judiciary: agenda setter and observer (institutional/constrained) - runs the civil process and reviews the framework's constitutionality
 *   - christian_wives_seeking_separation: primary target (powerless/constrained) - bears the waiting, cost and judgment
 *   - estranged_christian_couples: target (moderate/constrained) - bears fault-based dissolution and dual-track process
 *   - christian_womens_advocacy_groups: excluded voice (organized/constrained) - objections treated as internal dissent
 *   - interfaith_couples_and_civil_marriage_seekers: excluded alternative (moderate/mobile) - routed to the heavier civil procedure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_authority_kernel__christian_canonical_reading, 0.55).
domain_priors:suppression_score(marriage_authority_kernel__christian_canonical_reading, 0.5).
domain_priors:theater_ratio(marriage_authority_kernel__christian_canonical_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_authority_kernel__christian_canonical_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(marriage_authority_kernel__christian_canonical_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(marriage_authority_kernel__christian_canonical_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_authority_kernel__christian_canonical_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(marriage_authority_kernel__christian_canonical_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_authority_kernel__christian_canonical_reading, tangled_rope).
narrative_ontology:human_readable(marriage_authority_kernel__christian_canonical_reading, "Christian Canonical Marriage Authority as Codified in the Indian Christian Marriage Act 1872").
narrative_ontology:topic_domain(marriage_authority_kernel__christian_canonical_reading, "comparative_law/constitutional_pluralism/religious_governance").

domain_priors:requires_active_enforcement(marriage_authority_kernel__christian_canonical_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_authority_kernel__christian_canonical_reading, '454cc57e-fb89-4754-8c19-2472cdf99d4a').
narrative_ontology:cs_kernel_codification('454cc57e-fb89-4754-8c19-2472cdf99d4a', fixed_text).
narrative_ontology:cs_authority_grounding('454cc57e-fb89-4754-8c19-2472cdf99d4a', lineage).
narrative_ontology:cs_interpretation_layer_present('454cc57e-fb89-4754-8c19-2472cdf99d4a').
narrative_ontology:cs_reading_relation('454cc57e-fb89-4754-8c19-2472cdf99d4a', marriage_authority_kernel__hindu_codified_reading, coexists_with).
narrative_ontology:cs_reading_relation('454cc57e-fb89-4754-8c19-2472cdf99d4a', marriage_authority_kernel__muslim_shariat_reading, coexists_with).
narrative_ontology:cs_reading_relation('454cc57e-fb89-4754-8c19-2472cdf99d4a', marriage_authority_kernel__parsi_communal_reading, coexists_with).
narrative_ontology:cs_reading_relation('454cc57e-fb89-4754-8c19-2472cdf99d4a', marriage_authority_kernel__secular_civil_reading, influences).
narrative_ontology:cs_axiom('454cc57e-fb89-4754-8c19-2472cdf99d4a', foundational, marriage_is_sacramental_and_canonically_governed).
narrative_ontology:cs_axiom_status(marriage_is_sacramental_and_canonically_governed, holdable).
narrative_ontology:cs_axiom_grounding('454cc57e-fb89-4754-8c19-2472cdf99d4a', marriage_is_sacramental_and_canonically_governed, theological).
narrative_ontology:cs_axiom('454cc57e-fb89-4754-8c19-2472cdf99d4a', foundational, ecclesial_tribunals_hold_annulment_competence).
narrative_ontology:cs_axiom_status(ecclesial_tribunals_hold_annulment_competence, holdable).
narrative_ontology:cs_axiom_grounding('454cc57e-fb89-4754-8c19-2472cdf99d4a', ecclesial_tribunals_hold_annulment_competence, conventional).
narrative_ontology:cs_axiom('454cc57e-fb89-4754-8c19-2472cdf99d4a', secondary, gender_asymmetric_dissolution_grounds).
narrative_ontology:cs_axiom_status(gender_asymmetric_dissolution_grounds, overridden).
narrative_ontology:cs_axiom_grounding('454cc57e-fb89-4754-8c19-2472cdf99d4a', gender_asymmetric_dissolution_grounds, theological).
narrative_ontology:cs_reference_frame('454cc57e-fb89-4754-8c19-2472cdf99d4a', sacramental_marriage_under_ecclesial_jurisdiction).
narrative_ontology:cs_drift_state('454cc57e-fb89-4754-8c19-2472cdf99d4a', contemporary_constitutional_order, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('454cc57e-fb89-4754-8c19-2472cdf99d4a', '').
narrative_ontology:cs_kernel_id(marriage_authority_kernel__christian_canonical_reading, marriage_authority_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__christian_canonical_reading, christian_clergy_solemnizers).
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__christian_canonical_reading, diocesan_marriage_tribunals).
narrative_ontology:constraint_victim(marriage_authority_kernel__christian_canonical_reading, christian_wives_seeking_separation).
narrative_ontology:constraint_victim(marriage_authority_kernel__christian_canonical_reading, estranged_christian_couples).
narrative_ontology:constraint_vindicates(marriage_authority_kernel__christian_canonical_reading, indissolubility_of_sacramental_marriage).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Parish priests and ministers publish the marriage notice, take the parties' declarations, solemnize the marriage, issue the certificate and maintain the register that gives the marriage its legal record. They are paid for the service and decide, with their denominations, who may marry in the church and on what conditions. The office is recognized by the state registry system; individual clergy can leave or be moved, but the office persists across generations.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__christian_canonical_reading, christian_clergy_solemnizers, agenda_setter,
    institutional, generational, mobile, national).

% Ecclesiastical courts hear annulment petitions under canon law, weighing grounds such as defective consent, and their decrees determine whether a person may marry again in the church. In India their decrees carry no civil effect, so a person may be annulled in the church and still married in law, or civilly divorced and still bound sacramentally. The tribunals charge fees and take years, and they hold jurisdiction over the community's marital status even though the state does not recognize it.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__christian_canonical_reading, diocesan_marriage_tribunals, agenda_setter,
    institutional, generational, mobile, national).

% Parliament enacted the 1872 marriage Act and the 1869 divorce Act, equalized divorce grounds in 2001, and has repeatedly deferred any uniform civil code. It decides the terms on which the church's authority is legally recognized or restricted, and faces organized religious and community opposition whenever it touches personal law.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__christian_canonical_reading, indian_legislature, agenda_setter,
    institutional, generational, constrained, national).

% High Courts and the Supreme Court hear matrimonial causes under the Acts and review whether the religious framework is constitutional. In Ammini E.J. v. Union of India (1995) the Court invalidated the gender-discriminatory divorce grounds, and in John Vallamattom v. Union of India (2003) it invalidated section 118 of the 1872 Act. Judges run the civil process with its fault findings and waiting periods while also being the body that has changed it most.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__christian_canonical_reading, indian_judiciary, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(marriage_authority_kernel__christian_canonical_reading, indian_judiciary, observer).

% Women who want to leave a broken or violent Christian marriage must prove a fault ground, live through the statutory separation period, pay for a contested proceeding, and withstand family and church pressure to reconcile. Their earnings and property position is usually weaker than their husband's, the annulment route is slow and costly, and the community's judgment follows them after the decree. They bear the arrangement's costs most directly.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__christian_canonical_reading, christian_wives_seeking_separation, payer,
    powerless, biographical, constrained, national).

% Spouses in irretrievably broken marriages who do not want to allege fault against each other find that dissolution waits on a separation period and a judicial finding, and that the church process runs on a separate track with a separate verdict. Both carry the waiting, the expense and the moral adjudication, though not in equal shares.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__christian_canonical_reading, estranged_christian_couples, payer,
    moderate, biographical, constrained, national).

% Church women's associations, feminist theologians and legal-aid groups argue that fault-based dissolution and ecclesiastical jurisdiction fall hardest on the weaker spouse. Their objections are treated as theological dissent inside the community, and they were largely absent from the tribunals' process even though their litigation produced the statutory changes.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__christian_canonical_reading, christian_womens_advocacy_groups, excluded,
    organized, biographical, constrained, national).

% Couples who marry across traditions, or who want a ceremony without church mediation, must use the civil marriage Act, which requires a public notice period, invites objections, and puts the burden of appearing before a registrar on the parties. They stand outside the Christian framework, but its existence shapes their option set: because marital status is organized through religious personal law, the civil route is the only non-religious one and it is procedurally heavier.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__christian_canonical_reading, interfaith_couples_and_civil_marriage_seekers, excluded,
    moderate, biographical, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_authority_kernel__christian_canonical_reading, diffuse).
narrative_ontology:fixing_cost_class(marriage_authority_kernel__christian_canonical_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a legally recognized, registered marriage status for Christian communities (validity, legitimacy of children, inheritance, record) and a shared sacramental discipline that coordinates community expectations about who is married, who may remarry, and how marital disputes are adjudicated.
% TRANSFER_FUNCTION: Moves marital jurisdiction, solemnization fees and social authority to clergy and ecclesiastical tribunals; moves the costs of dissolution (fault proof, statutory waiting periods, tribunal proceedings, moral adjudication) onto spouses, and historically onto wives more than husbands.
% ABSENT_VOICES: Wives in abusive marriages, couples who want a civil marriage without church mediation, interfaith couples, LGBTQ Christians and Dalit Christians would object; they are absent from the ecclesiastical tribunal's conversation, though some have reached the civil courts through litigation.
% DISAPPEARANCE_RATIONALE: If the Christian personal law vanished overnight, solemnization and registration would move to a civil registry within a year, the ecclesiastical tribunals would continue as purely voluntary bodies with no state-backed register, and the civil divorce process would lose its fault-based grounds; the community's sacramental discipline would reorganize as an internal religious matter rather than a legal status.
% FOUNDING_PROBLEM: In a colonial order with no general civil registration, Christian marriages needed a legally valid, recorded status and a community-recognized sacramental discipline; the 1872 and 1869 Acts supplied the first and the church supplied the second.
% FOUNDING_PROBLEM_CORROBORATION: The ecclesiastical seats attest that the sacramental discipline is still live; the civil courts (Ammini E.J. v. Union of India, 1995; John Vallamattom v. Union of India, 2003), women's advocacy groups and the Law Commission's uniform-civil-code work attest that the legal-status function has passed to the state and the residual function is voluntary religious discipline. No seat outside the benefiting parties attests that the canonical authority is still needed for the legal function.
narrative_ontology:disappearance_verdict(marriage_authority_kernel__christian_canonical_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_authority_kernel__christian_canonical_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_authority_kernel__christian_canonical_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_authority_kernel__christian_canonical_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_authority_kernel__christian_canonical_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_authority_kernel__christian_canonical_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_authority_kernel__christian_canonical_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_authority_kernel__christian_canonical_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored at the interval end (t=152 corresponds to 2024; t=0 is the 1872 enactment, so the grid is 1872, 1897, 1922, 1947, 1972, 1997, 2024). Extractiveness is 0.55: the arrangement still supplies a genuine legal-marriage service, but dissolution is fault-based, separation periods remain, and the ecclesiastical process continues; the referent is the standing codified arrangement, not the reading's preferred fully canonical order. Suppression is 0.50: there is no physical coercion, but economic dependence, community judgment and procedural delay hold spouses in place. Theater is 0.40: the tribunals' work has no civil effect and ceremonial forms coexist with registry administration, though the sacramental function is real to believers. Accessibility collapse is 0.45 because the civil marriage Act is a live alternative, and resistance is 0.50 because spouses, advocacy groups and courts have repeatedly litigated. On the shared grid, extractiveness stays high through the colonial and early post-colonial period and declines after 1995 and 2001; theater rises as the church loses civil jurisdiction; enforcement requirement declines as state process replaces church discipline. On the receipt surface, gain_flow is authored as diffuse after checking every seat: jurisdiction and fees divide between the clergy and the tribunals, the state saves administrative cost, and a resisting spouse keeps the marriage, so no single seat captures the gain. Fixing cost is prohibitive for the authority kernel: piecemeal statutory and judicial fixes have been cheap in retrospect, but removing canonical authority from family law has been blocked for decades.
 *
 * PERSPECTIVAL GAP:
 *   From the clergy and tribunal seats the arrangement is a service: marriages are made valid, disputes are heard, and the community's moral order is maintained. From the wife's seat the same machinery is a set of obstacles: proof requirements, waiting, cost and judgment. From the legislature's seat it is a settlement costly to disturb; from the court's seat it is a body of text to be tested against the Constitution. These divergences are carried by the seat data (power, exit, role) and are computed by the engine, not asserted here.
 *
 * DIRECTIONALITY LOGIC:
 *   The clergy and the tribunals appear in the beneficiary declaration because they hold jurisdiction, collect fees and gain standing from the arrangement; their directionality should sit near the beneficiary end. Wives seeking separation and estranged couples appear in the victim declaration because they carry the waiting, cost and adjudication; their directionality should sit near the target end, with the wife's seat nearer the full-target end because her exit is more constrained and her resources thinner. The legislature and the judiciary are neither declared beneficiaries nor victims, and the excluded groups are outside the arrangement's conversation, so those seats take the engine's structural derivation. No directionality override is authored: the derivation from the declarations plus exit options already distinguishes the seats, and an override keyed to a power atom would apply to every institutional agent at once, including the clergy who benefit.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was twofold: give Christian marriages legal validity and record, and maintain a sacramental discipline. The first is now done largely by the state registry and the civil divorce courts, and the second is voluntary for believers, which is why the founding problem is authored as contested rather than live. The classification as tangled rope keeps both halves in view: read only from the church's coordination story it would look like pure coordination, and read only from the wife's seat it would look like pure extraction. Because the founding problem is contested, the genealogy check yields no zombie flag; the arrangement is not a dead mandate maintained by inertia alone, since the tribunals and clergy still exercise a real, if non-civil, jurisdiction. If sacramental authority were ever fully separated from the legal status of marriage, theater would rise and the seats would drift toward a piton; that has not happened.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading of the marriage_authority_kernel: what would a sibling reading change structurally, and where is the disagreement located?',
    'Compare this reading against the other readings of the same kernel on the same standing arrangement; the disagreement is located at the authority_grounding element (canonical lineage versus codified custom versus statutory civil rights) and at the beneficiary structure (which seats hold marital jurisdiction).',
    'If authority is located in a different element, the beneficiary set shifts from ecclesiastical seats to civil courts or communal bodies, and extractiveness must be re-authored for the same referent under the other reading''s lights.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer-structure record: this story instantiates the christian_canonical_reading of the marriage_authority_kernel.').

omega_variable(
    canonical_vs_statutory_source_of_burden,
    'Is the burden borne by spouses attributable to canonical doctrine or to the colonial statutory codification that froze it?',
    'Compare the same canon administered under different civil frameworks (for example Catholic annulment practice in Italy or the Philippines against the Indian statutes) and identify which burdens (fault, separation periods, gender asymmetry) persist independently of the Indian statute.',
    'If the burdens are statutory artifacts rather than canonical requirements, the reading''s authority claim is separable from the burden and the constraint decomposes into a coordination-dominant solemnization story and an extraction-dominant dissolution story.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(canonical_vs_statutory_source_of_burden, empirical, 'Whether the measured burden is doctrinal or a codification artifact.').

omega_variable(
    solemnization_dissolution_decomposition,
    'Does the invariance principle require decomposing this reading into a solemnization constraint (coordination-dominant) and a dissolution and annulment constraint (burden-dominant)?',
    'Author extractiveness separately for the registration and solemnization function and for the divorce and annulment function; a wide divergence means two constraints rather than one.',
    'If decomposed, the solemnization story would likely classify as rope or administrative coordination, and the dissolution story as snare or tangled rope, with different beneficiary sets (registry clergy versus tribunals and courts).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(solemnization_dissolution_decomposition, conceptual, 'Whether marriage-making and marriage-ending authority are one constraint or two.').

omega_variable(
    gender_equity_trajectory,
    'Has the reading''s gender equity improved substantially since 1995-2001, or is formal equality offset by the persistence of fault, separation periods and ecclesiastical process?',
    'Track outcomes before and after the 2001 amendment: time to dissolution, cost, share of contested petitions, share of annulment petitions refused, and post-decree economic position of wives.',
    'If the formal equality is offset in practice, the moderate gender-equity characterisation understates the gendered burden and the wife seat''s effective position moves nearer the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gender_equity_trajectory, empirical, 'Whether formal equality translated into experienced equity.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression bearing on spouses structural (separation periods, fault proof, tribunal fees, economic dependence) or internalized (sacramental guilt, family shame, belief that suffering preserves the bond)?',
    'Post-exit trajectory and interviews with separated Christians: if pressure persists after a civil decree, or if spouses remain after the legal barriers are removed, the mechanism is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure and statutory reform alone will not relieve the constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression in Christian marital discipline.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_authority_kernel__christian_canonical_reading, 0, 152).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_authority_kernel__christian_canonical_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(marr_tr_t25, marriage_authority_kernel__christian_canonical_reading, theater_ratio, 25, 0.12).
narrative_ontology:measurement(marr_tr_t50, marriage_authority_kernel__christian_canonical_reading, theater_ratio, 50, 0.18).
narrative_ontology:measurement(marr_tr_t75, marriage_authority_kernel__christian_canonical_reading, theater_ratio, 75, 0.25).
narrative_ontology:measurement(marr_tr_t100, marriage_authority_kernel__christian_canonical_reading, theater_ratio, 100, 0.3).
narrative_ontology:measurement(marr_tr_t125, marriage_authority_kernel__christian_canonical_reading, theater_ratio, 125, 0.35).
narrative_ontology:measurement(marr_tr_t152, marriage_authority_kernel__christian_canonical_reading, theater_ratio, 152, 0.4).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_authority_kernel__christian_canonical_reading, base_extractiveness, 0, 0.7).
narrative_ontology:measurement(marr_be_t25, marriage_authority_kernel__christian_canonical_reading, base_extractiveness, 25, 0.72).
narrative_ontology:measurement(marr_be_t50, marriage_authority_kernel__christian_canonical_reading, base_extractiveness, 50, 0.7).
narrative_ontology:measurement(marr_be_t75, marriage_authority_kernel__christian_canonical_reading, base_extractiveness, 75, 0.68).
narrative_ontology:measurement(marr_be_t100, marriage_authority_kernel__christian_canonical_reading, base_extractiveness, 100, 0.68).
narrative_ontology:measurement(marr_be_t125, marriage_authority_kernel__christian_canonical_reading, base_extractiveness, 125, 0.6).
narrative_ontology:measurement(marr_be_t152, marriage_authority_kernel__christian_canonical_reading, base_extractiveness, 152, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t0, marriage_authority_kernel__christian_canonical_reading, suppression_requirement, 0, 0.75).
narrative_ontology:measurement(marr_su_t25, marriage_authority_kernel__christian_canonical_reading, suppression_requirement, 25, 0.75).
narrative_ontology:measurement(marr_su_t50, marriage_authority_kernel__christian_canonical_reading, suppression_requirement, 50, 0.7).
narrative_ontology:measurement(marr_su_t75, marriage_authority_kernel__christian_canonical_reading, suppression_requirement, 75, 0.65).
narrative_ontology:measurement(marr_su_t100, marriage_authority_kernel__christian_canonical_reading, suppression_requirement, 100, 0.6).
narrative_ontology:measurement(marr_su_t125, marriage_authority_kernel__christian_canonical_reading, suppression_requirement, 125, 0.55).
narrative_ontology:measurement(marr_su_t152, marriage_authority_kernel__christian_canonical_reading, suppression_requirement, 152, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_authority_kernel__christian_canonical_reading, identity_coordination).
narrative_ontology:affects_constraint(marriage_authority_kernel__christian_canonical_reading, marriage_authority_kernel__hindu_codified_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__christian_canonical_reading, marriage_authority_kernel__muslim_shariat_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__christian_canonical_reading, marriage_authority_kernel__parsi_communal_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__christian_canonical_reading, marriage_authority_kernel__secular_civil_reading).

% DUAL FORMULATION NOTE:
% The marriage_authority_kernel decomposes into five readings of one contested commitment about who holds authority over marriage and its dissolution. Each reading authors its own extractiveness for the same standing arrangement because each assesses legitimacy differently. This story is the Christian canonical reading, which holds that authority derives from canonical law as codified in the Indian Christian Marriage Act 1872 and the Indian Divorce Act 1869.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
