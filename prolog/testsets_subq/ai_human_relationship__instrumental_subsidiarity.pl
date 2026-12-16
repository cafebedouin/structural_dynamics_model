% ============================================================================
% CONSTRAINT STORY: ai_human_relationship__instrumental_subsidiarity
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_human_relationship__instrumental_subsidiarity, []).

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
 *   constraint_id: ai_human_relationship__instrumental_subsidiarity
 *   human_readable: Instrumental Subsidiarity: AI as Neutral Tool Under Legal-Ethical Governance
 *   domain: social/ethical/technological
 *
 * SUMMARY:
 *   This constraint is the standing governance arrangement that treats
 *   artificial intelligence as a morally neutral instrument and locates
 *   responsibility in use-cases, in law, and in ethics: technology serves
 *   human ends when properly governed, and subsidiarity is invoked as the
 *   procedural safeguard that keeps decision competence at the lowest capable
 *   level while transparency duties and legal frameworks protect human
 *   dignity. It is one reading of the ai_human_relationship kernel
 *   (instrumental_subsidiarity), sited where Catholic social teaching meets
 *   technology ethics and political theology. The arrangement genuinely
 *   coordinates: it lets legislators, engineers, ethicists, courts, and civil
 *   society act together without agreeing on the good, and it gives people
 *   subject to algorithmic decisions procedural recourse. It also carries
 *   asymmetric costs: the neutrality premise directs responsibility
 *   downstream from the seats that determine a system's affordances,
 *   proceduralism converts structural questions into compliance questions,
 *   and the price of error lands on the people the systems score. Assumption
 *   stated explicitly: the metrics are authored from the generating seat's
 *   assessment of the arrangement's actual operation, independent of the
 *   claimed type.
 *
 * KEY AGENTS:
 *   - ai_platform_operators: primary beneficiary (institutional/arbitrage) â design and deploy the systems, shape the standards, and are shielded by the neutral-tool allocation
 *   - legislators_and_regulators: agenda setters (institutional/constrained) â administer technology-agnostic rules and carry the legitimacy burden
 *   - affected_communities: primary targets (powerless/trapped) â bear the error and opacity costs of mediated decisions
 *   - displaced_and_gig_workers: targets (powerless/constrained) â supply the labor that makes the systems usable and absorb the reorganization
 *   - technology_ethicists_and_civil_society: analytical observers (moderate/mobile) â contest or stabilize the neutrality premise
 *   - ecclesial_teaching_authority: interpretive observer with agenda-setting capacity (institutional/analytical) â articulates subsidiarity and dignity without enforcement power
 *   - future_generations: excluded parties (powerless/trapped) â hold no seat and no exit
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_human_relationship__instrumental_subsidiarity, 0.45).
domain_priors:suppression_score(ai_human_relationship__instrumental_subsidiarity, 0.4).
domain_priors:theater_ratio(ai_human_relationship__instrumental_subsidiarity, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_human_relationship__instrumental_subsidiarity, extractiveness, 0.45).
narrative_ontology:constraint_metric(ai_human_relationship__instrumental_subsidiarity, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(ai_human_relationship__instrumental_subsidiarity, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_human_relationship__instrumental_subsidiarity, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(ai_human_relationship__instrumental_subsidiarity, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_human_relationship__instrumental_subsidiarity, tangled_rope).
narrative_ontology:human_readable(ai_human_relationship__instrumental_subsidiarity, "Instrumental Subsidiarity: AI as Neutral Tool Under Legal-Ethical Governance").
narrative_ontology:topic_domain(ai_human_relationship__instrumental_subsidiarity, "social/ethical/technological").

domain_priors:requires_active_enforcement(ai_human_relationship__instrumental_subsidiarity).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_human_relationship__instrumental_subsidiarity, 'dc2458f4-c376-4ac0-a023-d60ac462f980').
narrative_ontology:cs_kernel_codification('dc2458f4-c376-4ac0-a023-d60ac462f980', distributed).
narrative_ontology:cs_authority_grounding('dc2458f4-c376-4ac0-a023-d60ac462f980', practice).
narrative_ontology:cs_interpretation_layer_present('dc2458f4-c376-4ac0-a023-d60ac462f980').
narrative_ontology:cs_reading_relation('dc2458f4-c376-4ac0-a023-d60ac462f980', ai_human_relationship__incarnational_humanism, coexists_with).
narrative_ontology:cs_reading_relation('dc2458f4-c376-4ac0-a023-d60ac462f980', ai_human_relationship__technocratic_optimization, influences).
narrative_ontology:cs_axiom('dc2458f4-c376-4ac0-a023-d60ac462f980', foundational, technology_moral_valence_located_in_use).
narrative_ontology:cs_axiom_status(technology_moral_valence_located_in_use, holdable).
narrative_ontology:cs_axiom_grounding('dc2458f4-c376-4ac0-a023-d60ac462f980', technology_moral_valence_located_in_use, empirically_contingent).
narrative_ontology:cs_axiom('dc2458f4-c376-4ac0-a023-d60ac462f980', foundational, lowest_competent_authority_presumption).
narrative_ontology:cs_axiom_status(lowest_competent_authority_presumption, holdable).
narrative_ontology:cs_axiom_grounding('dc2458f4-c376-4ac0-a023-d60ac462f980', lowest_competent_authority_presumption, deontological).
narrative_ontology:cs_reference_frame('dc2458f4-c376-4ac0-a023-d60ac462f980', neutral_instrument_governed_by_law).
narrative_ontology:cs_drift_state('dc2458f4-c376-4ac0-a023-d60ac462f980', contemporary_ai_governance, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('dc2458f4-c376-4ac0-a023-d60ac462f980', '').
narrative_ontology:cs_kernel_id(ai_human_relationship__instrumental_subsidiarity, ai_human_relationship).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_human_relationship__instrumental_subsidiarity, ai_platform_operators).
narrative_ontology:constraint_victim(ai_human_relationship__instrumental_subsidiarity, affected_communities).
narrative_ontology:constraint_victim(ai_human_relationship__instrumental_subsidiarity, displaced_and_gig_workers).
narrative_ontology:constraint_victim(ai_human_relationship__instrumental_subsidiarity, future_generations).
narrative_ontology:constraint_vindicates(ai_human_relationship__instrumental_subsidiarity, technology_neutrality_doctrine).
narrative_ontology:constraint_vindicates(ai_human_relationship__instrumental_subsidiarity, subsidiarity_principle).
narrative_ontology:constraint_vindicates(ai_human_relationship__instrumental_subsidiarity, procedural_due_process).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Design, train, and deploy the systems, and staff the standards bodies whose technical norms the law later ratifies. They argue that responsibility should attach to concrete uses rather than to the tool itself, and they bear real compliance costs in documentation, auditing, and safety testing. The neutral-tool premise keeps questions about a system's design and purpose outside most regulatory scope, and they can shift development or route products through jurisdictions with lighter rules.
narrative_ontology:constraint_stakeholder(ai_human_relationship__instrumental_subsidiarity, ai_platform_operators, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(ai_human_relationship__instrumental_subsidiarity, ai_platform_operators, beneficiary).

% Draft and enforce technology-agnostic rules: transparency duties, conformity assessment, sectoral oversight, procurement conditions. They need the neutral-tool premise to keep rules administrable and defensible to competing moral constituencies, and they depend on industry expertise to write technical standards. They cannot leave the framework they administer; they can only reform it slowly, under lobbying pressure and election cycles.
narrative_ontology:constraint_stakeholder(ai_human_relationship__instrumental_subsidiarity, legislators_and_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Are scored, screened, and allocated by systems whose designers they never meet, under rules they cannot read. The framework gives them procedural rights (notice, appeal, explanation) that are real but slower than the harms they address. Because responsibility is allocated to use, the answering party after an error is often a public agency or a small deployer rather than the model's designer. They have no exit: the systems mediate benefits, credit, housing, and policing.
narrative_ontology:constraint_stakeholder(ai_human_relationship__instrumental_subsidiarity, affected_communities, payer,
    powerless, biographical, trapped, national).

% Label, clean, and are reorganized by the systems. The framework addresses them, if at all, as a labor-market adjustment; their bargaining position weakens as the tool is treated as autonomous and as their terms are set by contract rather than by the safeguards subsidiarity would suggest. They can change employers but not the industry's terms.
narrative_ontology:constraint_stakeholder(ai_human_relationship__instrumental_subsidiarity, displaced_and_gig_workers, payer,
    powerless, biographical, constrained, global).

% Contest or stabilize the neutrality premise through scholarship, advocacy, and consultation. They neither collect the arrangement's gains nor bear its heaviest costs, though their framing work determines whether the premise is challenged in the room where rules are written. They move between academia, firms, and agencies.
narrative_ontology:constraint_stakeholder(ai_human_relationship__instrumental_subsidiarity, technology_ethicists_and_civil_society, observer,
    moderate, biographical, mobile, national).

% Articulates subsidiarity, human dignity, and the common good as norms for technology, and is cited in policy consultation without holding enforcement power. It shapes vocabulary and legitimacy but can neither set rates nor inspect systems. Its own tradition is divided over whether technology is morally neutral, which limits how decisively it can adjudicate the premise the framework rests on.
narrative_ontology:constraint_stakeholder(ai_human_relationship__instrumental_subsidiarity, ecclesial_teaching_authority, observer,
    institutional, generational, analytical, global).
narrative_ontology:stakeholder_secondary_role(ai_human_relationship__instrumental_subsidiarity, ecclesial_teaching_authority, agenda_setter).

% Have no seat, no standing to petition, and no exit from the infrastructure being standardized now. The framework's horizons (election cycles, product cycles, compliance deadlines) are shorter than the persistence of the systems it authorizes. They bear the costs of deferred decisions and discounted risks.
narrative_ontology:constraint_stakeholder(ai_human_relationship__instrumental_subsidiarity, future_generations, payer,
    powerless, generational, trapped, universal).
narrative_ontology:stakeholder_secondary_role(ai_human_relationship__instrumental_subsidiarity, future_generations, excluded).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_human_relationship__instrumental_subsidiarity, ai_platform_operators).
narrative_ontology:fixing_cost_class(ai_human_relationship__instrumental_subsidiarity, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sustains a shared, technology-agnostic grammar in which legislators, designers, ethicists, courts, and civil society can assign responsibility and agree on minimum safeguards without consensus about the human good; it localizes decisions at the lowest competent level and reserves escalation for incapacity or externality.
% TRANSFER_FUNCTION: Moves risk and residual liability from designers and deployers toward users, public agencies, and the people the systems score; moves compliance cost from large operators toward smaller deployers and the public; moves interpretive authority toward standards bodies and regulators where technical expertise is concentrated; and moves attention from questions of system design to questions of use.
% ABSENT_VOICES: People subject to algorithmic decisions, the workers who train the systems, and future generations are not in the deliberative room. The excluded seats would object that the neutral-tool frame makes the question 'should this system exist at all' inadmissible and leaves only 'how should it be used' available. The ecclesial authority is present but without enforcement power.
% DISAPPEARANCE_RATIONALE: The neutral-tool premise and its scaffolding are load-bearing for how responsibility is currently assigned: courts, agencies, deployers, and insurers all operate on it. If it vanished overnight, liability would not simply become clearer; it would be reallocated by default to whoever is nearest the harm or to designers under strict-liability doctrines, and the transparency and conformity apparatus would lapse and be rebuilt in some other form.
% FOUNDING_PROBLEM: How to govern a powerful, opaque, rapidly proliferating technology across morally plural societies without requiring agreement on the good: assign responsibility to uses, protect the vulnerable through law, and keep decisions at the lowest competent level.
% FOUNDING_PROBLEM_CORROBORATION: No party outside the benefiting set attests the founding problem in the arrangement's own terms. The operators attest that misuse of a powerful neutral tool is the live problem; regulators, civil-society ethicists, and affected communities attest a different problem (concentrated control and unaccountable decisions). The genealogy is therefore corroborated only by its beneficiaries, while independent work in technology ethics and the testimony of affected communities support the shifted-function reading rather than the origin story.
narrative_ontology:disappearance_verdict(ai_human_relationship__instrumental_subsidiarity, world_rearranges).
narrative_ontology:founding_problem_status(ai_human_relationship__instrumental_subsidiarity, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_human_relationship__instrumental_subsidiarity, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_human_relationship__instrumental_subsidiarity, 'none', 1).
narrative_ontology:epsilon_provenance(ai_human_relationship__instrumental_subsidiarity, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_human_relationship__instrumental_subsidiarity_tests).
:- end_tests(ai_human_relationship__instrumental_subsidiarity_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.45 rather than a snare-level value because the arrangement delivers real protection: appeal rights, conformity duties, procurement conditions, and court access exist and are used. It is not lower because the neutral-tool allocation systematically directs responsibility to seats that cannot change a system's design while insulating the seats that can. Suppression at 0.40 is mostly discursive rather than coercive: the framework does not forbid criticism, but it makes certain questions inadmissible by translating them into compliance questions, and licensing plus liability exposure discipline deployers. Theater at 0.48 is high and rising because the visible output of the regime is increasingly documentation, principles, and technical standards drafted in large part by the regulated, while the adjudicative core stays thin. Accessibility collapse at 0.55 and resistance at 0.45 describe a frame that has colonized the alternatives without extinguishing them: bans, public-compute proposals, worker ownership, and precautionary halts remain articulable but are pushed to the margins, and existing resistance is fragmented among labor, civil society, and affected communities. The temporal series runs on one shared grid (0, 8, 16, 24, 32, 40) so no metric is sampled at a time point the others do not cover; both tracked metrics drift upward rather than oscillating, which fits a framework maturing into a compliance apparatus.
 *
 * PERSPECTIVAL GAP:
 *   From the operator's seat the arrangement is genuine coordination that it helped build and maintains, and the compliance burden is a real cost of responsible deployment. From the regulator's seat it is a fragile administrative achievement whose legitimacy depends on the neutral premise staying credible across moral constituencies. From the affected community's seat the same structure is enforced opacity: decisions arrive without an author, and the procedural rights on offer move more slowly than the harm. The payer seats and the beneficiary seat should therefore compute different classifications from the same structural data; the authored claim does not adjudicate that divergence.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: ai_platform_operators, which collect the gains of the neutrality allocation (liability directed downstream, technical standards shaped by their expertise) while appearing in no victim declaration. Victims: affected_communities, displaced_and_gig_workers, and future_generations, which bear costs they cannot refuse. The ecclesial teaching authority is not a beneficiary: it holds no rents and its authority is interpretive, so it sits near symmetric. Ethicists and civil society also sit near symmetric, since they neither collect nor pay heavily. Operators and regulators share the institutional power atom, so their differentiation comes from exit options (global arbitrage versus national constraint) and from role (agenda_setter plus beneficiary versus agenda_setter alone), not from an override; an override on the institutional atom would be the wrong repair because it would move both seats together.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy question is whether the neutral-tool frame still serves its founding problem or has outlived it. The classification holds at tangled_rope rather than snare because a real coordination function remains: plural moral communities do get shared, technology-agnostic rules, and affected people do get recourse. It stays above piton because the theater, though substantial, has not swallowed the function, and because concentrated beneficiaries still profit from the arrangement's persistence. R5 records the genealogy as contested: the operators attest that the founding problem (misuse of a powerful tool) is live, while the seats bearing the costs attest that the arrangement now solves a different problem, legitimating deployment.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_axis,
    'This constraint is one reading of the ai_human_relationship kernel (instrumental_subsidiarity). Is the disagreement with its siblings located in the neutrality premise, in the locus of responsibility, or in the authority structure?',
    'Compare the sibling readings'' structural data (incarnational_humanism, technocratic_optimization) against this one: the readings diverge on whether AI''s moral valence is in use or in design, and on whether authority over the relationship is procedural or substantive.',
    'If the divergence is located at the neutrality premise, this reading is a conceptual position about artifacts; if at the authority structure, it is a governance-design choice and the epsilon difference between readings is much smaller.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_axis, conceptual, 'Committer-axis: this story is the instrumental_subsidiarity reading of the ai_human_relationship kernel.').

omega_variable(
    neutrality_thesis_empirical_status,
    'Is AI morally neutral in the way this reading assumes, or does design embed values that move responsibility upstream to designers?',
    'Value-sensitive design research plus empirical audits of deployed systems: if outcomes are systematically produced by design choices rather than by downstream use, the neutrality premise fails as a description.',
    'If the premise fails, the arrangement''s effective extraction is higher than this reading''s own lights measure, and the reading converges toward incarnational_humanism''s assessment.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(neutrality_thesis_empirical_status, empirical, 'Whether tool-neutrality is descriptively true of AI systems.').

omega_variable(
    subsidiarity_honored_or_rhetorical,
    'Does the arrangement actually decide at the lowest competent level, or does subsidiarity function as a rhetorical warrant for centralization?',
    'Trace competence in concrete cases (procurement, school-district adoption, municipal surveillance ordinances, platform terms): who sets the terms and who merely ratifies?',
    'If subsidiarity is rhetorical, the arrangement''s coordination function is much smaller than claimed and the constraint moves toward a snare in which the legal and technical class is the beneficiary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(subsidiarity_honored_or_rhetorical, empirical, 'Whether subsidiarity is operational or invoked as cover.').

omega_variable(
    coordination_extraction_separability,
    'Are the protective and the extractive functions of the legal framework separable, or does protection depend on the same procedural architecture that shields designers?',
    'Compare jurisdictions that place strict liability on designers with those that allocate to users and deployers: do safety and recourse outcomes hold?',
    'If inseparable, part of the measured extraction is the price of the protection; if separable, the extraction is rent.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the framework''s protection and its shielding are the same mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_human_relationship__instrumental_subsidiarity, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_instr_sub_tr_t0, ai_human_relationship__instrumental_subsidiarity, theater_ratio, 0, 0.24).
narrative_ontology:measurement(ai_instr_sub_tr_t8, ai_human_relationship__instrumental_subsidiarity, theater_ratio, 8, 0.28).
narrative_ontology:measurement(ai_instr_sub_tr_t16, ai_human_relationship__instrumental_subsidiarity, theater_ratio, 16, 0.33).
narrative_ontology:measurement(ai_instr_sub_tr_t24, ai_human_relationship__instrumental_subsidiarity, theater_ratio, 24, 0.38).
narrative_ontology:measurement(ai_instr_sub_tr_t32, ai_human_relationship__instrumental_subsidiarity, theater_ratio, 32, 0.43).
narrative_ontology:measurement(ai_instr_sub_tr_t40, ai_human_relationship__instrumental_subsidiarity, theater_ratio, 40, 0.48).

% Extraction over time
narrative_ontology:measurement(ai_instr_sub_be_t0, ai_human_relationship__instrumental_subsidiarity, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(ai_instr_sub_be_t8, ai_human_relationship__instrumental_subsidiarity, base_extractiveness, 8, 0.33).
narrative_ontology:measurement(ai_instr_sub_be_t16, ai_human_relationship__instrumental_subsidiarity, base_extractiveness, 16, 0.37).
narrative_ontology:measurement(ai_instr_sub_be_t24, ai_human_relationship__instrumental_subsidiarity, base_extractiveness, 24, 0.4).
narrative_ontology:measurement(ai_instr_sub_be_t32, ai_human_relationship__instrumental_subsidiarity, base_extractiveness, 32, 0.43).
narrative_ontology:measurement(ai_instr_sub_be_t40, ai_human_relationship__instrumental_subsidiarity, base_extractiveness, 40, 0.45).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(ai_human_relationship__instrumental_subsidiarity, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_human_relationship__instrumental_subsidiarity, enforcement_mechanism).
narrative_ontology:affects_constraint(ai_human_relationship__instrumental_subsidiarity, ai_human_relationship__incarnational_humanism).
narrative_ontology:affects_constraint(ai_human_relationship__instrumental_subsidiarity, ai_human_relationship__technocratic_optimization).

% DUAL FORMULATION NOTE:
% Constraint family for the ai_human_relationship kernel. This story instantiates the instrumental_subsidiarity reading (neutrality plus procedural governance). Its epsilon would differ from incarnational_humanism's because that reading assesses the same standing arrangement as failing to order technology to integral human development, and from technocratic_optimization's because that reading assesses the arrangement as under-optimizing. Same kernel, three readings, three constraints, linked here rather than folded into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
