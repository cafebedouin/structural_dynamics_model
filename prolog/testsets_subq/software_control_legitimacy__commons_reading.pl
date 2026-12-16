% ============================================================================
% CONSTRAINT STORY: software_control_legitimacy__commons_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_software_control_legitimacy__commons_reading, []).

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
 *   constraint_id: software_control_legitimacy__commons_reading
 *   human_readable: Commons Governance of Software Control
 *   domain: software engineering / political economy of technology / intellectual property
 *
 * SUMMARY:
 *   Software control is treated as a commons governance question: the
 *   legitimacy of licenses, contribution rules, trademarks, and security
 *   procedures rests on whether affected communities can negotiate and revise
 *   the terms under which shared digital infrastructure is maintained and
 *   used. Neither unilateral freedom nor unilateral property is accepted as a
 *   sufficient ground. The arrangement is a professionalized commons in which
 *   steward institutions administer formal rules, maintainers carry much of
 *   the labor, platform vendors capture much of the commercial value, and
 *   many users never enter the governance conversation. The reading treats
 *   the commons as a real coordination achievement and as a site where
 *   authority and cost are unevenly distributed.
 *
 * KEY AGENTS:
 *   - commons_governance_council: administers license, trademark, and contribution policy and depends on corporate and community participation
 *   - project_maintainers: bear maintenance, review, and security labor and are tied to their projects by identity
 *   - stakeholder_communities: contribute to and receive shared infrastructure while participating unevenly in governance
 *   - large_platform_vendors: commercialize commons software, employ contributors, and shape foundation priorities
 *   - users_without_governance_voice: bear terms set elsewhere with little technical or legal standing
 *   - free_software_maximalists: press for absolute user freedom and experience commons compromise as a cost
 *   - proprietary_rights_holders: hold exclusive rights yet remain subject to commons license, trademark, and disclosure obligations
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(software_control_legitimacy__commons_reading, 0.6).
domain_priors:suppression_score(software_control_legitimacy__commons_reading, 0.54).
domain_priors:theater_ratio(software_control_legitimacy__commons_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(software_control_legitimacy__commons_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(software_control_legitimacy__commons_reading, suppression_requirement, 0.54).
narrative_ontology:constraint_metric(software_control_legitimacy__commons_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(software_control_legitimacy__commons_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(software_control_legitimacy__commons_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(software_control_legitimacy__commons_reading, tangled_rope).
narrative_ontology:human_readable(software_control_legitimacy__commons_reading, "Commons Governance of Software Control").
narrative_ontology:topic_domain(software_control_legitimacy__commons_reading, "software engineering / political economy of technology / intellectual property").

domain_priors:requires_active_enforcement(software_control_legitimacy__commons_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(software_control_legitimacy__commons_reading, 'fd50ae95-75dd-4efb-9496-9db4e8a9a545').
narrative_ontology:cs_kernel_codification('fd50ae95-75dd-4efb-9496-9db4e8a9a545', formalized).
narrative_ontology:cs_authority_grounding('fd50ae95-75dd-4efb-9496-9db4e8a9a545', distributed).
narrative_ontology:cs_reading_relation('fd50ae95-75dd-4efb-9496-9db4e8a9a545', software_control_legitimacy__freedom_imperative_reading, influences).
narrative_ontology:cs_reading_relation('fd50ae95-75dd-4efb-9496-9db4e8a9a545', software_control_legitimacy__pragmatic_openness_reading, coexists_with).
narrative_ontology:cs_reading_relation('fd50ae95-75dd-4efb-9496-9db4e8a9a545', software_control_legitimacy__property_rights_reading, coexists_with).
narrative_ontology:cs_axiom('fd50ae95-75dd-4efb-9496-9db4e8a9a545', foundational, affected_communities_hold_governance_standing).
narrative_ontology:cs_axiom_status(affected_communities_hold_governance_standing, holdable).
narrative_ontology:cs_axiom_grounding('fd50ae95-75dd-4efb-9496-9db4e8a9a545', affected_communities_hold_governance_standing, deontological).
narrative_ontology:cs_axiom('fd50ae95-75dd-4efb-9496-9db4e8a9a545', secondary, license_terms_are_revisable_social_compacts).
narrative_ontology:cs_axiom_status(license_terms_are_revisable_social_compacts, holdable).
narrative_ontology:cs_axiom_grounding('fd50ae95-75dd-4efb-9496-9db4e8a9a545', license_terms_are_revisable_social_compacts, conventional).
narrative_ontology:cs_reference_frame('fd50ae95-75dd-4efb-9496-9db4e8a9a545', commons_self_governance).
narrative_ontology:cs_drift_state('fd50ae95-75dd-4efb-9496-9db4e8a9a545', platformized_software_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('fd50ae95-75dd-4efb-9496-9db4e8a9a545', '').
narrative_ontology:cs_kernel_id(software_control_legitimacy__commons_reading, software_control_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(software_control_legitimacy__commons_reading, stakeholder_communities).
narrative_ontology:constraint_beneficiary(software_control_legitimacy__commons_reading, large_platform_vendors).
narrative_ontology:constraint_victim(software_control_legitimacy__commons_reading, project_maintainers).
narrative_ontology:constraint_victim(software_control_legitimacy__commons_reading, users_without_governance_voice).
narrative_ontology:constraint_victim(software_control_legitimacy__commons_reading, free_software_maximalists).
narrative_ontology:constraint_victim(software_control_legitimacy__commons_reading, proprietary_rights_holders).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the license, trademark, contribution, and security-disclosure rules for a shared software commons. It can revise terms, but its decisions depend on the participation of large corporate contributors and on the continued goodwill of the developer community; leaving would mean abandoning the infrastructure it stewards.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__commons_reading, commons_governance_council, agenda_setter,
    institutional, generational, constrained, global).

% Review contributions, answer security reports, cut releases, and sit on governance calls, often without proportional compensation. Their professional identity and reputation are tied to the projects they maintain, so stepping away feels like abandoning both the code and the community that depends on it.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__commons_reading, project_maintainers, payer,
    moderate, biographical, identity_locked, global).

% Contribute code, documentation, and standards work, and receive shared infrastructure they could not build alone. They can move between projects and licenses, and they influence governance through mailing lists, votes, and forks, though participation is uneven and skews toward those with time and technical standing.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__commons_reading, stakeholder_communities, beneficiary,
    organized, generational, mobile, global).

% Package and commercialize commons software, employ many contributors, and shape foundation priorities through funding and board participation. They can shift between licenses, jurisdictions, and upstream projects, and they capture much of the commercial value generated downstream of shared maintenance.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__commons_reading, large_platform_vendors, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(software_control_legitimacy__commons_reading, large_platform_vendors, agenda_setter).

% Use software governed by licenses and policies they did not negotiate, often without the technical or legal standing to participate in the bodies that set terms. They bear changes in privacy, interoperability, and support policy, and their practical exit is limited to switching products within an ecosystem they do not control.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__commons_reading, users_without_governance_voice, payer,
    powerless, immediate, constrained, global).

% Argue that all software should grant users freedom to run, study, change, and share it. They participate in commons projects but bear the cost of compromises that permit proprietary reuse, and they are treated as one faction among many rather than as holders of a decisive veto.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__commons_reading, free_software_maximalists, payer,
    organized, generational, constrained, global).

% Hold exclusive rights in software and depend on the commons for standards, interoperability, and talent. Commons rules obligate them to disclose or contribute certain code, respect license conditions, and negotiate trademark and patent terms; they can relocate to friendlier jurisdictions or dual-license, but cannot fully escape commons requirements.
narrative_ontology:constraint_stakeholder(software_control_legitimacy__commons_reading, proprietary_rights_holders, payer,
    powerful, generational, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(software_control_legitimacy__commons_reading, large_platform_vendors).
narrative_ontology:fixing_cost_class(software_control_legitimacy__commons_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Pools code, documentation, standards, and maintenance labor across many institutions so that shared digital infrastructure can be developed, reviewed, and kept secure without every party negotiating rights bilaterally.
% TRANSFER_FUNCTION: Moves labor and licensing authority from individual contributors and communities into steward institutions, and moves commercial value from downstream products toward platform vendors and foundations; obligations flow back to maintainers and users as compliance, disclosure, and support burdens.
% ABSENT_VOICES: Users without technical standing, non-English-speaking contributors, and the absolutist camps are often absent or outvoted in governance bodies. They would object that negotiated management entrenches incumbent terms, that participation requires resources they lack, and that principled positions are treated as inputs rather than alternatives.
% DISAPPEARANCE_RATIONALE: If commons governance vanished overnight, licenses, contribution rules, and security processes would have to be renegotiated bilaterally or revert to unilateral control. Foundations, downstream projects, and vendors depend on the shared rights infrastructure; the software economy would fragment into proprietary islands or unmanaged free-for-alls.
% FOUNDING_PROBLEM: Software development needed shared infrastructure across institutions, but both proprietary control and unlicensed free distribution created coordination failures: incompatible rights, free-riding on maintenance, and lock-in.
% FOUNDING_PROBLEM_CORROBORATION: Maintainers, foundation staff, and independent researchers attest that shared-infrastructure coordination remains necessary; proprietary vendors and free-software advocates attest the same problem from opposed seats. Corroboration that the current governance solves it fairly comes disproportionately from its beneficiaries, while excluded users and overburdened maintainers dispute that.
narrative_ontology:disappearance_verdict(software_control_legitimacy__commons_reading, world_rearranges).
narrative_ontology:founding_problem_status(software_control_legitimacy__commons_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(software_control_legitimacy__commons_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(software_control_legitimacy__commons_reading, 'none', 1).
narrative_ontology:epsilon_provenance(software_control_legitimacy__commons_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(software_control_legitimacy__commons_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(software_control_legitimacy__commons_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(software_control_legitimacy__commons_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope because the arrangement simultaneously solves a genuine coordination problem (pooled code, standardized interfaces, shared security review, collective license stewardship) and concentrates costs and authority asymmetrically: maintainers carry the maintenance and disclosure burden, users without standing bear terms set elsewhere, and platform vendors capture much of the downstream value. Extractiveness is 0.6 at the end of the interval because compliance, governance labor, and value capture are substantial but not total; the value describes the standing professionalized-commons arrangement, not the reading's ideal of participatory governance. Suppression is 0.54 because license enforcement and standards requirements are real yet alternatives such as forks, other licenses, and proprietary routes remain available. Theater is 0.45: consultation, codes of conduct, and open-governance branding are partly performative while key decisions move through foundation and corporate channels. Accessibility collapse is 0.4 and resistance 0.55 because exit is costly but not impossible and the terms are actively contested. The measurements share one six-point grid so every tracked metric is authored at each point; the series show steady professionalization rather than a cycle.
 *
 * PERSPECTIVAL GAP:
 *   From the council seat, the arrangement is accountable stewardship that requires compromise; from the maintainer seat, it is an obligation-generating machine that consumes biographical time while offering little exit; from the platform-vendor seat, it is a productive commons with favorable arbitrage; from the unvoiced-user seat, it is an externally administered regime whose terms arrive without consent. The same structure thus produces beneficiary-side and target-side experiences; the engine computes the per-seat divergence from power, exit, and role.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations for stakeholder communities and large platform vendors pull directionality toward the beneficiary end for those agents, especially where exit is mobile or arbitrage-grade. Victim declarations for maintainers, unvoiced users, and both absolutist camps pull toward the target end; maintainers are identity-locked, so their target directionality is near the strong end despite moderate power; unvoiced users are powerless and constrained, also near the target end; proprietary holders are victims in the governance sense but mobile and powerful, so their derived directionality is lower than a trapped agent's; free-software maximalists are organized but constrained, giving a mid-to-high value. The council administers rather than collects, with constrained exit, so it sits near the middle.
 *
 * MANDATROPHY ANALYSIS:
 *   The commons mandate has not fully outlived its function: the coordination problem of shared infrastructure is live, so this is not a zombie arrangement. But parts of the governance apparatus have become self-maintaining: meetings, policy processes, and brand management persist partly to sustain institutional positions. The tangled_rope claim keeps both facts visible and prevents the story from collapsing into either pure coordination or pure extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus,
    'How does this commons reading relate structurally to the other readings of the software-control kernel?',
    'Compare axioms, beneficiary and victim declarations, and drift states across the sibling readings; engine foreclosure analysis then decides which pairs can be held together.',
    'A freedom reading would shift legitimacy toward individual users and expand the proprietary-holder cost; a property reading would shift legitimacy toward creators and shrink commons obligations; a pragmatic reading would lower the normative stakes and treat governance as a tool choice. If these shifts are incompatible with commons axioms, some reading pairs are foreclosed rather than coexisting.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'Committer-axis structure: this story instantiates the commons reading of kernel software_control_legitimacy.').

omega_variable(
    commons_enclosure_boundary,
    'Is negotiated commons governance a genuine alternative to enclosure, or a transitional stage that legitimates it?',
    'Track license outcomes, governance membership, and downstream value capture over time; compare jurisdictions and projects with different commons rules.',
    'If commons governance widens participation and constrains capture, effective extraction is lower; if it mainly legitimates capture, effective extraction is higher.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(commons_enclosure_boundary, empirical, 'Whether commons governance is real counter-power or enclosure''s softer face.').

omega_variable(
    epsilon_rule_dependence,
    'Which specific commons rules drive extractiveness: license terms, contribution agreements, trademark policy, security disclosure, or foundation membership?',
    'Disaggregate the arrangement by rule type and compare extraction across projects with different rule bundles.',
    'If membership and trademark rules dominate, reform should target governance access; if license terms dominate, reform should target licensing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(epsilon_rule_dependence, empirical, 'The expected variability of extractiveness with commons rule design.').

omega_variable(
    absolutist_participation_denial,
    'Are the absolutist positions genuinely denied governance participation, or do forking and license choice give them effective voice?',
    'Measure whether forks and license campaigns alter governance decisions or remain exit-only; interview participants in both camps.',
    'If exit is the only channel, their cost is real and they belong in the victim set; if voice exists, they are closer to beneficiaries of plural governance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(absolutist_participation_denial, empirical, 'Whether the two absolutist camps are excluded from governance or represented through exit.').

omega_variable(
    maintainer_burden_capture,
    'Who captures the surplus from shared infrastructure relative to who bears its maintenance?',
    'Compare contribution hours, funding flows, and commercial revenue across maintainers, foundations, and platform vendors.',
    'If platform vendors capture surplus while maintainers bear costs, the arrangement is substantially extractive; if maintenance is well compensated, extractiveness falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(maintainer_burden_capture, empirical, 'The distribution of surplus and burden between maintainers and downstream beneficiaries.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(software_control_legitimacy__commons_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(soft_tr_t0, software_control_legitimacy__commons_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(soft_tr_t8, software_control_legitimacy__commons_reading, theater_ratio, 8, 0.26).
narrative_ontology:measurement(soft_tr_t16, software_control_legitimacy__commons_reading, theater_ratio, 16, 0.33).
narrative_ontology:measurement(soft_tr_t24, software_control_legitimacy__commons_reading, theater_ratio, 24, 0.38).
narrative_ontology:measurement(soft_tr_t32, software_control_legitimacy__commons_reading, theater_ratio, 32, 0.42).
narrative_ontology:measurement(soft_tr_t40, software_control_legitimacy__commons_reading, theater_ratio, 40, 0.45).

% Extraction over time
narrative_ontology:measurement(soft_be_t0, software_control_legitimacy__commons_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(soft_be_t8, software_control_legitimacy__commons_reading, base_extractiveness, 8, 0.44).
narrative_ontology:measurement(soft_be_t16, software_control_legitimacy__commons_reading, base_extractiveness, 16, 0.5).
narrative_ontology:measurement(soft_be_t24, software_control_legitimacy__commons_reading, base_extractiveness, 24, 0.55).
narrative_ontology:measurement(soft_be_t32, software_control_legitimacy__commons_reading, base_extractiveness, 32, 0.58).
narrative_ontology:measurement(soft_be_t40, software_control_legitimacy__commons_reading, base_extractiveness, 40, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(soft_su_t0, software_control_legitimacy__commons_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(soft_su_t8, software_control_legitimacy__commons_reading, suppression_requirement, 8, 0.36).
narrative_ontology:measurement(soft_su_t16, software_control_legitimacy__commons_reading, suppression_requirement, 16, 0.42).
narrative_ontology:measurement(soft_su_t24, software_control_legitimacy__commons_reading, suppression_requirement, 24, 0.47).
narrative_ontology:measurement(soft_su_t32, software_control_legitimacy__commons_reading, suppression_requirement, 32, 0.51).
narrative_ontology:measurement(soft_su_t40, software_control_legitimacy__commons_reading, suppression_requirement, 40, 0.54).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(software_control_legitimacy__commons_reading, resource_allocation).
narrative_ontology:affects_constraint(software_control_legitimacy__commons_reading, software_control_legitimacy__freedom_imperative_reading).
narrative_ontology:affects_constraint(software_control_legitimacy__commons_reading, software_control_legitimacy__pragmatic_openness_reading).
narrative_ontology:affects_constraint(software_control_legitimacy__commons_reading, software_control_legitimacy__property_rights_reading).

% DUAL FORMULATION NOTE:
% This constraint is the commons reading of the software_control_legitimacy kernel. Sibling readings treat the same kernel as user freedom, methodological pragmatism, or creator property; the family shares a referent but differs in extractiveness, beneficiary and victim structure, and axioms.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
