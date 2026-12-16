% ============================================================================
% CONSTRAINT STORY: constitutional_interpretive_authority__parliamentary_supremacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_interpretive_authority__parliamentary_supremacy_reading, []).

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
 *   constraint_id: constitutional_interpretive_authority__parliamentary_supremacy_reading
 *   human_readable: Parliamentary Supremacy over Constitutional Interpretation
 *   domain: constitutional_law/political_theory/jurisprudence
 *
 * SUMMARY:
 *   This story is one reading of the constitutional-interpretive-authority
 *   kernel: the parliamentary-supremacy reading. It holds that the elected
 *   legislature is the final interpreter of the constitution and that courts
 *   have no authority to void parliamentary acts. It is the Westminster
 *   reading, paradigmatically the United Kingdom's Diceyan settlement,
 *   defended on the ground that coercion is legitimated by electoral mandate
 *   rather than by rights-grounding: the body that makes the law is the body
 *   that says what it means. It is not the judicial-supremacy reading and not
 *   the coordinate-construction reading; those are separate constraints
 *   linked by network edges. Its epsilon referent is the standing arrangement
 *   of legislative finality, assessed by this reading's own lights; the
 *   metrics describe what the arrangement does, not what the reading wishes
 *   it did.
 *
 * KEY AGENTS:
 *   - parliamentary_majority: agenda-setter and primary beneficiary (institutional/constrained) - holds final interpretive authority and collects its discretion
 *   - executive_ministry: beneficiary (organized/constrained) - drafts and administers the statutes that cannot be voided
 *   - senior_judiciary: primary payer (institutional/identity_locked) - interprets but cannot displace parliamentary acts; its authority is subordinated
 *   - rights_litigants: payer (moderate/constrained) - can petition and litigate but cannot appeal past the legislature
 *   - unprotected_minorities: payer (powerless/trapped) - bear generational costs of absent counter-majoritarian review
 *   - electorate: beneficiary and secondary payer (organized/constrained) - receives self-government and bears majoritarian outcomes
 *   - human_rights_treaty_bodies: excluded (institutional/constrained) - their views cannot void an Act
 *   - constitutional_scholars: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_interpretive_authority__parliamentary_supremacy_reading, 0.48).
domain_priors:suppression_score(constitutional_interpretive_authority__parliamentary_supremacy_reading, 0.52).
domain_priors:theater_ratio(constitutional_interpretive_authority__parliamentary_supremacy_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_interpretive_authority__parliamentary_supremacy_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(constitutional_interpretive_authority__parliamentary_supremacy_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(constitutional_interpretive_authority__parliamentary_supremacy_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_interpretive_authority__parliamentary_supremacy_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(constitutional_interpretive_authority__parliamentary_supremacy_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_interpretive_authority__parliamentary_supremacy_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_interpretive_authority__parliamentary_supremacy_reading, "Parliamentary Supremacy over Constitutional Interpretation").
narrative_ontology:topic_domain(constitutional_interpretive_authority__parliamentary_supremacy_reading, "constitutional_law/political_theory/jurisprudence").

domain_priors:requires_active_enforcement(constitutional_interpretive_authority__parliamentary_supremacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_interpretive_authority__parliamentary_supremacy_reading, '46bd645d-3737-4b6e-b0f9-76b709160789').
narrative_ontology:cs_kernel_codification('46bd645d-3737-4b6e-b0f9-76b709160789', distributed).
narrative_ontology:cs_authority_grounding('46bd645d-3737-4b6e-b0f9-76b709160789', practice).
narrative_ontology:cs_interpretation_layer_present('46bd645d-3737-4b6e-b0f9-76b709160789').
narrative_ontology:cs_reading_relation('46bd645d-3737-4b6e-b0f9-76b709160789', constitutional_interpretive_authority__judicial_supremacy_reading, forecloses).
narrative_ontology:cs_reading_relation('46bd645d-3737-4b6e-b0f9-76b709160789', constitutional_interpretive_authority__coordinate_construction_reading, influences).
narrative_ontology:cs_axiom('46bd645d-3737-4b6e-b0f9-76b709160789', foundational, legislative_finality_over_constitutional_meaning).
narrative_ontology:cs_axiom_status(legislative_finality_over_constitutional_meaning, holdable).
narrative_ontology:cs_axiom_grounding('46bd645d-3737-4b6e-b0f9-76b709160789', legislative_finality_over_constitutional_meaning, conventional).
narrative_ontology:cs_axiom('46bd645d-3737-4b6e-b0f9-76b709160789', foundational, electoral_mandate_legitimates_coercion).
narrative_ontology:cs_axiom_status(electoral_mandate_legitimates_coercion, holdable).
narrative_ontology:cs_axiom_grounding('46bd645d-3737-4b6e-b0f9-76b709160789', electoral_mandate_legitimates_coercion, deontological).
narrative_ontology:cs_reference_frame('46bd645d-3737-4b6e-b0f9-76b709160789', diceyan_parliamentary_sovereignty).
narrative_ontology:cs_drift_state('46bd645d-3737-4b6e-b0f9-76b709160789', contemporary_multilayered_constitutionalism, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('46bd645d-3737-4b6e-b0f9-76b709160789', '').
narrative_ontology:cs_kernel_id(constitutional_interpretive_authority__parliamentary_supremacy_reading, constitutional_interpretive_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_interpretive_authority__parliamentary_supremacy_reading, parliamentary_majority).
narrative_ontology:constraint_beneficiary(constitutional_interpretive_authority__parliamentary_supremacy_reading, executive_ministry).
narrative_ontology:constraint_beneficiary(constitutional_interpretive_authority__parliamentary_supremacy_reading, electorate).
narrative_ontology:constraint_victim(constitutional_interpretive_authority__parliamentary_supremacy_reading, senior_judiciary).
narrative_ontology:constraint_victim(constitutional_interpretive_authority__parliamentary_supremacy_reading, rights_litigants).
narrative_ontology:constraint_victim(constitutional_interpretive_authority__parliamentary_supremacy_reading, unprotected_minorities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(constitutional_interpretive_authority__parliamentary_supremacy_reading, electorate).
narrative_ontology:constraint_vindicates(constitutional_interpretive_authority__parliamentary_supremacy_reading, parliamentary_sovereignty_doctrine).
narrative_ontology:constraint_vindicates(constitutional_interpretive_authority__parliamentary_supremacy_reading, democratic_mandate_legitimation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The governing coalition in the legislature. When a constitutional question arises it decides what the statute means, can reverse a court's interpretation by legislating again, and can limit the courts' jurisdiction. It collects the practical benefit of final authority: its program survives legal challenge. Its restraint is electoral and internal (party discipline, constitutional convention) rather than judicial; it can be removed at an election but holds final interpretive power for the term.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__parliamentary_supremacy_reading, parliamentary_majority, agenda_setter,
    institutional, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(constitutional_interpretive_authority__parliamentary_supremacy_reading, parliamentary_majority, beneficiary).

% Drafts and administers the statutes whose meaning the legislature finalizes. It gains from finality because its legislative program cannot be voided by a court, and it loses office if it loses the assembly's confidence. It is not the final authority itself, but it reliably captures the authority's output while it holds a majority.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__parliamentary_supremacy_reading, executive_ministry, beneficiary,
    organized, biographical, constrained, national).

% Votes for the legislators who exercise final authority and can remove them. It receives the claimed benefit of self-government through its representatives, and it also bears the consequences of majoritarian decisions it cannot appeal to a court; minorities within the electorate bear them most sharply. Its exit is the ballot, which changes the personnel but not the arrangement.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__parliamentary_supremacy_reading, electorate, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(constitutional_interpretive_authority__parliamentary_supremacy_reading, electorate, payer).

% Interprets and applies statutes but cannot displace a valid Act of the legislature. It is professionally bound to apply law it may read as unconstitutional, and its institutional authority is subordinated to the body it interprets. Exit would mean abandoning the legal order it is constituted to serve; its professional identity is fused with that order, so it absorbs the subordination as an internal tension rather than leaving.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__parliamentary_supremacy_reading, senior_judiciary, payer,
    institutional, generational, identity_locked, national).

% Bring claims that a statute violates constitutional rights. Under this reading the claim can succeed only if the legislature itself acts; courts may interpret the statute, criticize it, or issue non-binding declarations, but cannot void the Act. They bear the cost of a finality they cannot appeal, with exit limited to voting, petitioning, and re-litigating the same statute.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__parliamentary_supremacy_reading, rights_litigants, payer,
    moderate, biographical, constrained, national).

% Groups whose protections would depend on a counter-majoritarian check this arrangement does not provide. They can vote, organize, and litigate, but no institution can invalidate the statute that burdens them; the costs run across generations while the benefit of finality is collected by the majority of the moment. Their exit options are effectively closed because leaving the jurisdiction is not feasible for most members.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__parliamentary_supremacy_reading, unprotected_minorities, payer,
    powerless, generational, trapped, national).

% Monitor and adjudicate rights claims under international instruments. Their findings can be cited, can embarrass a legislature, and can inform litigation, but they cannot void an Act. They stand outside the final authority they would contest, and their scope is global while the authority they address is national.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__parliamentary_supremacy_reading, human_rights_treaty_bodies, excluded,
    institutional, generational, constrained, global).

% Analyze the allocation of interpretive authority across the readings of the kernel. They neither collect nor pay; their positions shape the terms of the dispute but not its outcome, and their time horizon is that of the doctrine's development rather than the electoral cycle.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__parliamentary_supremacy_reading, constitutional_scholars, observer,
    analytical, generational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(constitutional_interpretive_authority__parliamentary_supremacy_reading, parliamentary_majority).
narrative_ontology:fixing_cost_class(constitutional_interpretive_authority__parliamentary_supremacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles who has the final word on constitutional meaning: a single, electorally accountable body whose decisions are authoritative, so that legal obligations are determinate and the losers of a constitutional dispute have both a forum to contest and a path to legislate. It prevents inter-branch regress and gives statutory rights a stable basis.
% TRANSFER_FUNCTION: Moves interpretive authority from the courts to the elected legislature (and, within it, to the governing majority), and through that move transfers the residual risk of unconstitutional legislation from the enacting majority to those without legislative power: litigants, minorities, and the judiciary whose judgments can be overridden.
% ABSENT_VOICES: Those who cannot be heard in the final forum: unprotected minorities and rights litigants (present only as petitioners, not as deciders), the judiciary (structurally excluded from final authority), and international human rights bodies (their views non-binding). They would argue that a majoritarian final interpreter cannot protect counter-majoritarian rights; they are absent because the arrangement's finality consists precisely in their exclusion.
% DISAPPEARANCE_RATIONALE: If legislative finality vanished overnight, constitutional litigation would move to the courts, statutes would become subject to judicial invalidation, and the political program of any majority would be conditional on judicial approval. The legislature's interpretive work would become advisory, the judiciary's authority would expand, and the constitutional settlement (conventions, ouster clauses, sovereignty reassertions) would reorganize around judicial supremacy or coordinate construction.
% FOUNDING_PROBLEM: In the settlement of constitutional conflict, who has the final word when the meaning of the constitution is contested? The historical problem was arbitrary rule: an unaccountable sovereign whose interpretation could not be challenged. Parliamentary supremacy's answer is that the representative assembly, not the Crown or the courts, holds the final word.
% FOUNDING_PROBLEM_CORROBORATION: Constitutional historians and comparative constitutional lawyers outside the benefiting parties attest the settlement's origin in the seventeenth-century conflict between Crown and Parliament. Whether the founding problem is still live is disputed: the parliamentary majority attests that it is (democratic accountability still requires legislative finality); judges, human rights bodies, and rights claimants attest that the problem has shifted to majoritarian abuse, for which the original solution provides no check. No consensus exists outside the beneficiary set.
narrative_ontology:disappearance_verdict(constitutional_interpretive_authority__parliamentary_supremacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(constitutional_interpretive_authority__parliamentary_supremacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_interpretive_authority__parliamentary_supremacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_interpretive_authority__parliamentary_supremacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_interpretive_authority__parliamentary_supremacy_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_interpretive_authority__parliamentary_supremacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(constitutional_interpretive_authority__parliamentary_supremacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(constitutional_interpretive_authority__parliamentary_supremacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed tangled_rope: the arrangement does real coordination work (a final answer, determinate obligations, a forum for losers, a path from litigation to legislation) while concentrating interpretive discretion on the governing majority and the costs on those who cannot legislate. Extractiveness 0.48 reflects binding interpretation without appeal, mediated by elections and by the fact that most statutes are routine coordination. Suppression 0.52 reflects maintenance by ouster clauses, jurisdiction limits, and the courts' own conventions of deference rather than by force. Theater 0.38: the electoral-mandate justification is partly performative, since a governing majority is often elected by a minority of voters while the mandate is claimed for the whole assembly, and declarations of incompatibility substitute visible complaint for actual relief. Accessibility collapse 0.55: alternatives (judicial review, international fora, political challenge) are impaired within the jurisdiction but not eliminated. Resistance 0.5: judges, rights claimants, and international bodies push back, though the judiciary also internalizes the doctrine. All three tracked metrics share one time grid (1972, 1986, 1990, 1998, 2017, 2024) so no metric is missing at any point; the end values match the authored base properties.
 *
 * PERSPECTIVAL GAP:
 *   From the parliamentary majority's seat the arrangement is genuine coordination it administers: a democratic settlement that keeps constitutional meaning answerable to the electorate rather than to an unelected court. From the judiciary's seat the same structure is a standing subordination of professional judgment, absorbed as an identity tension rather than an exit. From the litigant's seat it is a coercion without appeal; from the minority's seat, a generational exposure. The engine computes these seat-level classifications from power, exit options, and the declared roles; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where the arrangement's discretion actually lands: parliamentary_majority (holds final interpretation), executive_ministry (captures the policy finality), electorate (receives the claimed self-government benefit while bearing majoritarian outcomes, hence its secondary payer role). Victims are declared where the costs land: senior_judiciary (authority subordinated; identity_locked because its professional identity is constituted by the legal order it serves), rights_litigants (constrained exit: vote, petition, re-litigate), unprotected_minorities (trapped: generational exposure, no feasible jurisdiction change). No directionality overrides are authored: the seats differ in role and exit options, which the derivation reads, and a per-power-atom override would flatten exactly the institutional asymmetry (legislature and judiciary share the institutional atom but hold opposite roles) that the story is about. Gain flow is authored as parliamentary_majority because the interpretive discretion and the policy finality accrue to the governing coalition, not diffusely.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of legislative finality was to displace arbitrary royal and unaccountable authority with representative decision: the problem was an interpreter who could not be corrected by the people. If the contemporary problem is better described as majoritarian abuse than as sovereign arbitrariness, the mandate may have outlived its function while the arrangement persists through institutional inertia and the majority's interest in retaining discretion. The classification as tangled_rope rather than rope records that the coordination story and the asymmetric benefit run through the same structure; it is not a pure snare because the settlement problem the arrangement solves (who closes the argument) is real and any alternative must solve it too. The R5 status is authored as contested rather than dead precisely because the founding problem's persistence is disputed, not because the arrangement is benign.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_parliamentary_supremacy,
    'Is the parliamentary-supremacy reading structurally distinct from its siblings, or a seat rotation of the same arrangement?',
    'Compare this constraint''s extractiveness, beneficiary set, and victim set against the judicial_supremacy_reading and coordinate_construction_reading constraints; if only the beneficiary set rotates (legislature vs judiciary) while extractiveness is stable, the readings are framings of one arrangement, whereas a changing extractiveness establishes distinct constraints.',
    'If the readings are seat rotations, the kernel decomposes into fewer constraints than it has readings; if extractiveness differs across readings, all three stand as separate constraints linked by network edges.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_parliamentary_supremacy, conceptual, 'Committer-axis uncertainty: whether the kernel''s readings differ structurally or only in who holds final authority.').

omega_variable(
    electoral_mandate_grounding,
    'Does an electoral mandate legitimate the coercion of final legislative interpretation, or does it merely relocate unaccountable discretion to the majority of the moment?',
    'Normative analysis of democratic legitimacy joined to empirical evidence on whether legislative finality tracks majority preferences, or executive and party control, in practice.',
    'If the mandate is genuine legitimation, the coercion is coordination with legitimate authority and the extraction is the price of self-government; if it is a cover story, the arrangement is majoritarian capture dressed as democracy and the extraction rises.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(electoral_mandate_grounding, preference, 'Whether electoral authorization suffices as a legitimacy ground, or whether rights-grounding is required in addition.').

omega_variable(
    ouster_clause_efficacy,
    'Do statutory ouster clauses actually bind the courts, or do they merely relocate the interpretive contest?',
    'Track post-2024 litigation on ouster clauses and the Rwanda-era statutes: whether courts treat jurisdictional limits as conclusive or find residual review grounds.',
    'If ouster clauses fail to bind, the authored suppression overstates the constraint''s practical force and the arrangement is closer to coordinate construction than to parliamentary finality.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ouster_clause_efficacy, empirical, 'Whether the enforcement machinery of legislative finality actually closes the judicial exit.').

omega_variable(
    counterfactual_rights_protection,
    'Would judicial supremacy in fact protect minorities and rights claimants better than legislative finality?',
    'Comparative evidence across jurisdictions with strong judicial review versus Westminster systems, measuring rights outcomes for minorities rather than the mere existence of review.',
    'If judicial review does not improve rights outcomes, the extraction this story attributes to legislative finality is overstated and part of it belongs to any final interpreter; if it does, the victim structure is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(counterfactual_rights_protection, empirical, 'Whether the counter-majoritarian alternative would actually reduce the costs borne by the victim seats.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_interpretive_authority__parliamentary_supremacy_reading, 1972, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t1972, constitutional_interpretive_authority__parliamentary_supremacy_reading, theater_ratio, 1972, 0.18).
narrative_ontology:measurement(cons_tr_t1986, constitutional_interpretive_authority__parliamentary_supremacy_reading, theater_ratio, 1986, 0.22).
narrative_ontology:measurement(cons_tr_t1990, constitutional_interpretive_authority__parliamentary_supremacy_reading, theater_ratio, 1990, 0.25).
narrative_ontology:measurement(cons_tr_t1998, constitutional_interpretive_authority__parliamentary_supremacy_reading, theater_ratio, 1998, 0.29).
narrative_ontology:measurement(cons_tr_t2017, constitutional_interpretive_authority__parliamentary_supremacy_reading, theater_ratio, 2017, 0.33).
narrative_ontology:measurement(cons_tr_t2024, constitutional_interpretive_authority__parliamentary_supremacy_reading, theater_ratio, 2024, 0.38).

% Extraction over time
narrative_ontology:measurement(cons_be_t1972, constitutional_interpretive_authority__parliamentary_supremacy_reading, base_extractiveness, 1972, 0.38).
narrative_ontology:measurement(cons_be_t1986, constitutional_interpretive_authority__parliamentary_supremacy_reading, base_extractiveness, 1986, 0.41).
narrative_ontology:measurement(cons_be_t1990, constitutional_interpretive_authority__parliamentary_supremacy_reading, base_extractiveness, 1990, 0.44).
narrative_ontology:measurement(cons_be_t1998, constitutional_interpretive_authority__parliamentary_supremacy_reading, base_extractiveness, 1998, 0.42).
narrative_ontology:measurement(cons_be_t2017, constitutional_interpretive_authority__parliamentary_supremacy_reading, base_extractiveness, 2017, 0.46).
narrative_ontology:measurement(cons_be_t2024, constitutional_interpretive_authority__parliamentary_supremacy_reading, base_extractiveness, 2024, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t1972, constitutional_interpretive_authority__parliamentary_supremacy_reading, suppression_requirement, 1972, 0.3).
narrative_ontology:measurement(cons_su_t1986, constitutional_interpretive_authority__parliamentary_supremacy_reading, suppression_requirement, 1986, 0.34).
narrative_ontology:measurement(cons_su_t1990, constitutional_interpretive_authority__parliamentary_supremacy_reading, suppression_requirement, 1990, 0.42).
narrative_ontology:measurement(cons_su_t1998, constitutional_interpretive_authority__parliamentary_supremacy_reading, suppression_requirement, 1998, 0.4).
narrative_ontology:measurement(cons_su_t2017, constitutional_interpretive_authority__parliamentary_supremacy_reading, suppression_requirement, 2017, 0.46).
narrative_ontology:measurement(cons_su_t2024, constitutional_interpretive_authority__parliamentary_supremacy_reading, suppression_requirement, 2024, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_interpretive_authority__parliamentary_supremacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(constitutional_interpretive_authority__parliamentary_supremacy_reading, constitutional_interpretive_authority__judicial_supremacy_reading).
narrative_ontology:affects_constraint(constitutional_interpretive_authority__parliamentary_supremacy_reading, constitutional_interpretive_authority__coordinate_construction_reading).

% DUAL FORMULATION NOTE:
% The kernel constitutional_interpretive_authority decomposes into three readings (parliamentary supremacy, judicial supremacy, coordinate construction), authored as separate constraints because the location of final interpretive authority changes the beneficiary set, the victim set, and the extractiveness of the arrangement; a single story parameterized by 'who is final' would violate epsilon-invariance. This story is the parliamentary reading and links to its siblings through affects_constraints.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
