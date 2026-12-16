% ============================================================================
% CONSTRAINT STORY: ai_risk_governance_priority__existential_risk_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_risk_governance_priority__existential_risk_reading, []).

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
 *   constraint_id: ai_risk_governance_priority__existential_risk_reading
 *   human_readable: Existential-Risk Priority Regime in AI Governance
 *   domain: technology/governance/risk
 *
 * SUMMARY:
 *   One reading of the contested kernel ai_risk_governance_priority: the
 *   existential-risk reading holds that AI risk governance must prioritize
 *   preventing superintelligence scenarios that could annihilate humanity or
 *   permanently curtail its potential. The standing arrangement under contest
 *   is the governance priority regime that directs funding, agenda attention,
 *   and regulatory frameworks toward speculative frontier-model risk. The
 *   reading locates a real coordination problem (existential safety is a
 *   global public good no market actor supplies) and asymmetric capture (the
 *   frame routes resources, legitimacy, and permission to scale toward
 *   frontier labs claiming safety leadership and toward x-risk research
 *   institutions, while present-harms communities and the future people
 *   invoked as beneficiaries have no standing to check it). The reading
 *   weights speculative capability risk heavily and present algorithmic bias
 *   lightly; sibling readings reverse or entangle that weighting. Claim and
 *   metrics are independent: I claim tangled_rope because I believe both
 *   functions are structurally present, and I authored the metrics from the
 *   described operation rather than tuning them to that claim.
 *
 * KEY AGENTS:
 *   - frontier_ai_labs: primary beneficiary and agenda setter (institutional/arbitrage) - writes the safety frameworks and converts them into legitimacy to scale
 *   - xrisk_research_institutions: secondary beneficiary (organized/constrained) - supplies the expertise that grounds the priority claim and collects funding and access
 *   - ai_risk_regulators: administrative agenda setters (institutional/constrained) - draft and enforce frameworks with expertise they do not own
 *   - future_generations: nominal target and payer (powerless/trapped) - invoked as the ultimate beneficiary, structurally voiceless
 *   - present_harms_affected_communities: deprioritized payers (powerless/constrained) - bear demonstrated harms while attention moves to speculative ones
 *   - global_south_governments: excluded parties (organized/constrained) - live with decisions they do not make
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_risk_governance_priority__existential_risk_reading, 0.62).
domain_priors:suppression_score(ai_risk_governance_priority__existential_risk_reading, 0.55).
domain_priors:theater_ratio(ai_risk_governance_priority__existential_risk_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_risk_governance_priority__existential_risk_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(ai_risk_governance_priority__existential_risk_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(ai_risk_governance_priority__existential_risk_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_risk_governance_priority__existential_risk_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(ai_risk_governance_priority__existential_risk_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_risk_governance_priority__existential_risk_reading, tangled_rope).
narrative_ontology:human_readable(ai_risk_governance_priority__existential_risk_reading, "Existential-Risk Priority Regime in AI Governance").
narrative_ontology:topic_domain(ai_risk_governance_priority__existential_risk_reading, "technology/governance/risk").

domain_priors:requires_active_enforcement(ai_risk_governance_priority__existential_risk_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_risk_governance_priority__existential_risk_reading, '1314cfed-8495-4da7-a9fb-448cd089fe81').
narrative_ontology:cs_kernel_codification('1314cfed-8495-4da7-a9fb-448cd089fe81', distributed).
narrative_ontology:cs_authority_grounding('1314cfed-8495-4da7-a9fb-448cd089fe81', expertise).
narrative_ontology:cs_interpretation_layer_present('1314cfed-8495-4da7-a9fb-448cd089fe81').
narrative_ontology:cs_reading_relation('1314cfed-8495-4da7-a9fb-448cd089fe81', ai_risk_governance_priority__near_term_harms_reading, coexists_with).
narrative_ontology:cs_reading_relation('1314cfed-8495-4da7-a9fb-448cd089fe81', ai_risk_governance_priority__bridge_reading, influences).
narrative_ontology:cs_axiom('1314cfed-8495-4da7-a9fb-448cd089fe81', foundational, irreversibility_warrants_lexical_priority).
narrative_ontology:cs_axiom_status(irreversibility_warrants_lexical_priority, holdable).
narrative_ontology:cs_axiom_grounding('1314cfed-8495-4da7-a9fb-448cd089fe81', irreversibility_warrants_lexical_priority, deontological).
narrative_ontology:cs_axiom('1314cfed-8495-4da7-a9fb-448cd089fe81', foundational, superintelligence_risk_dominates_expected_harm).
narrative_ontology:cs_axiom_status(superintelligence_risk_dominates_expected_harm, holdable).
narrative_ontology:cs_axiom_grounding('1314cfed-8495-4da7-a9fb-448cd089fe81', superintelligence_risk_dominates_expected_harm, empirically_contingent).
narrative_ontology:cs_reference_frame('1314cfed-8495-4da7-a9fb-448cd089fe81', species_survival_primacy).
narrative_ontology:cs_drift_state('1314cfed-8495-4da7-a9fb-448cd089fe81', contemporary_capability_scaling, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('1314cfed-8495-4da7-a9fb-448cd089fe81', '').
narrative_ontology:cs_kernel_id(ai_risk_governance_priority__existential_risk_reading, ai_risk_governance_priority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_risk_governance_priority__existential_risk_reading, frontier_ai_labs).
narrative_ontology:constraint_beneficiary(ai_risk_governance_priority__existential_risk_reading, xrisk_research_institutions).
narrative_ontology:constraint_victim(ai_risk_governance_priority__existential_risk_reading, future_generations).
narrative_ontology:constraint_victim(ai_risk_governance_priority__existential_risk_reading, present_harms_affected_communities).
narrative_ontology:constraint_vindicates(ai_risk_governance_priority__existential_risk_reading, species_survival_primacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Builds and deploys frontier AI systems, drafts the safety frameworks and voluntary commitments that define the priority agenda, and staffs the policy bodies that write the standards. Safety leadership gives them public legitimacy and a seat at the table, which supports continued scaling; they also carry real evaluation, liability, and compliance costs, and a serious failure would land on them first. They can move across jurisdictions and shape the rules rather than only obey them.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__existential_risk_reading, frontier_ai_labs, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(ai_risk_governance_priority__existential_risk_reading, frontier_ai_labs, beneficiary).

% Produces the technical and policy work that establishes superintelligence risk as the governing priority: alignment research, forecasting, standards advice. They receive funding, prestige, and agenda access from the priority frame, and their authority rests on the claim that the risk is urgent. They do not make deployment decisions, and their standing depends on the frame staying dominant.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__existential_risk_reading, xrisk_research_institutions, beneficiary,
    organized, civilizational, constrained, global).

% Drafts and enforces frontier-model frameworks, evaluation regimes, and compute controls. Their authority depends on expertise largely supplied by the labs they regulate, they compete with each other for jurisdiction, and staff circulate between agencies and industry. They can tighten requirements, but they face strong pressure to keep domestic developers competitive.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__existential_risk_reading, ai_risk_regulators, agenda_setter,
    institutional, generational, constrained, national).

% People who do not yet exist and whose survival and potential are the stated object of the priority regime. They are invoked as the ultimate beneficiary of the arrangement but have no voice, vote, or standing to check whether the protection is real. They bear the terminal cost if the risk is mishandled, and they inherit whatever present neglect of other harms leaves behind.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__existential_risk_reading, future_generations, payer,
    powerless, civilizational, trapped, universal).

% People living with current AI effects: biased decisions, surveillance, labor displacement. As the governance agenda centers on hypothetical superintelligence, regulatory attention and funding move away from their issues. They can advocate, litigate, or organize, but they are not in the rooms where priority is set, and their harms are treated as residual.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__existential_risk_reading, present_harms_affected_communities, payer,
    powerless, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(ai_risk_governance_priority__existential_risk_reading, present_harms_affected_communities, excluded).

% States outside the small set of powers negotiating compute controls and safety frameworks. They will live with the consequences of deployment decisions made elsewhere, participate in UN consultations without binding authority, and are asked to accept a risk allocation they did not set. Some pursue their own AI capacity precisely because exclusion from the frontier is costly.
narrative_ontology:constraint_stakeholder(ai_risk_governance_priority__existential_risk_reading, global_south_governments, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_risk_governance_priority__existential_risk_reading, frontier_ai_labs).
narrative_ontology:fixing_cost_class(ai_risk_governance_priority__existential_risk_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a global public good no single actor or market will provide: reducing the chance of irreversible species-level harm from advanced AI. It coordinates evaluation standards, information sharing about dangerous capabilities, and the expectation that frontier developers demonstrate safety before deployment.
% TRANSFER_FUNCTION: Moves funding, regulatory attention, talent, and public legitimacy toward frontier AI labs, x-risk research institutions, and AGI-focused governance bodies, drawn from diffuse publics, near-term harms programs, and the future people invoked as beneficiaries. The flow also supports alignment-as-control research, adversarial testing, and governance frameworks for AGI scenarios, and in practice converts safety commitments into permission to scale.
% ABSENT_VOICES: Present-harms affected communities (not in the standards rooms, under-resourced), global south governments (consulted but not deciding), future generations (no voice by construction), and open-source or low-resource developers (locked out of frontier-table frameworks). Their objection would be that the priority ordering spends the present on a speculative future and lets the actors causing both kinds of harm write the rules.
% DISAPPEARANCE_RATIONALE: If the priority frame vanished overnight, the institutional structure built on it would reorganize: x-risk institutions would lose funding and access, labs would lose the safety legitimacy that licenses scaling (or would find other justifications), and present-harms programs and civil society would gain attention and resources. The underlying hazard from advanced AI would not disappear at all. The risk is not a social arrangement, but the priority regime around it is.
narrative_ontology:disappearance_verdict(ai_risk_governance_priority__existential_risk_reading, world_rearranges).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_risk_governance_priority__existential_risk_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_risk_governance_priority__existential_risk_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_risk_governance_priority__existential_risk_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_risk_governance_priority__existential_risk_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_risk_governance_priority__existential_risk_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_risk_governance_priority__existential_risk_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.62 at the end of the interval because the priority frame directs a large and growing share of governance attention, funding, and legitimacy to a speculative risk class while the actors who shape the frame are also its collectors. It is not higher because the coordination function is genuine: existential safety is a public good with real free-rider problems, and the institutions do produce evaluations, standards, and information sharing that a purely extractive arrangement would not need. Suppression is 0.55: the frame suppresses rival framings through funding concentration, agenda control, and the social cost of appearing to discount species survival rather than through direct coercion; alternatives remain legal and articulated. Theater is 0.45: voluntary commitments, self-administered evaluations, and safety policies that labs can revise while scaling are performative relative to the deployment they govern, though substantial technical work is real. Accessibility collapse is 0.45 and resistance 0.55 because the reading is actively contested by near-term-harm advocates, global-south states, and open-source developers, and none of the alternative framings is structurally closed off. All three time series share one grid (0, 3, 6, 9, 12, 15); the interval is an index of institutional development, not calendar years. suppression_requirement rises because the interval tracks the building of enforcement machinery (safety frameworks, compute controls, evaluation regimes), not because suppression is assumed constant. Suppression itself is authored as a raw structural property; any scaling of extractiveness by directionality or scope happens in the engine.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence follows from power and exit. From the frontier-lab seat the regime is a mix of genuine stewardship and manageable compliance, with arbitrage available across jurisdictions. From the x-risk institution seat it is a fragile public good that must be defended against complacency. From the regulator seat it is a mandate administered with expertise they do not own. From the present-community and global-south seats the same regime is an agenda that reallocates attention and protection away from them without consent. From the future-generations seat there is no perspective at all: they are the object of the regime's justification but not a participant in it, so the gap between what is claimed on their behalf and what is done is invisible to them by construction. The payer seats sit nearer the target end and the lab and institution seats nearer the beneficiary end; the reading's authority claim does not change that structural asymmetry.
 *
 * DIRECTIONALITY LOGIC:
 *   frontier_ai_labs are declared beneficiaries: they collect legitimacy, talent, and regulatory permission from the priority frame, and their arbitrage exit places them nearest the beneficiary end. xrisk_research_institutions are beneficiaries too, but their exit is constrained by dependence on the frame's dominance, so they sit low-to-moderate rather than at the extreme. future_generations and present_harms_affected_communities are declared victims: powerless and trapped or constrained, they sit near the full-target end even though the first group is rhetorically the beneficiary. global_south_governments are excluded rather than coordinated: they bear consequences without agenda power. ai_risk_regulators sit near symmetric: they gain authority but depend on the regulated and are constrained by jurisdictional competition. No directionality overrides are declared because the beneficiary/victim structure plus exit options already produces this ordering; if the labs were treated as merely regulated firms the derivation would understate their capture, but that is a question about the frame's function, recorded as an omega rather than pre-judged with an override.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the priority regime still serves the problem it was built for or has become an institution collecting under a live-sounding justification. The R5 mismatch check reads founding_problem_status (contested) against disappearance_verdict (world_rearranges): no dead-plus-rearranges mismatch, so no capture or zombie flag is generated from this story's own declarations. That is the honest answer: the founding problem is not demonstrably dead (no one has shown superintelligence risk is illusory or solved), nor is the current arrangement demonstrably the response it claims to be. Treating the regime as pure extraction would erase the real public-good function; treating it as pure coordination would erase the capture. The theater ratio of 0.45 records substantial performative maintenance without asserting that the institution is mostly theater; if the safety frameworks keep being revised downward while capability scales, that ratio is the measurement that would show it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    p_doom_estimation_validity,
    'Are existential-risk estimates for superintelligence calibrated well enough to justify lexical priority over demonstrated harms?',
    'Forecast track records scored against realized incidents; independent evaluation results published outside the labs; formal analysis of failure modes.',
    'If the estimates are speculative and unfalsifiable, the priority regime allocates resources under a threat claim no one can check; if they are validated, the regime looks like a necessary global public good and the extraction is confined to its administration.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(p_doom_estimation_validity, empirical, 'Whether the risk magnitude that drives the priority ordering is empirically grounded.').

omega_variable(
    safety_leadership_vs_regulatory_moat,
    'Do labs claiming safety leadership actually reduce catastrophic risk, or does the priority frame mainly confer regulatory legitimacy, talent, and a competitive moat on the labs that deploy fastest?',
    'Compare disclosed evaluations and incident records to deployment scale across labs; audit who writes the standards and who is licensed under them; check whether safety commitments bind after scaling decisions.',
    'If the frame functions mainly as a moat, frontier labs are the confirmed receipt of the gains and the arrangement is extractive toward present communities; if it binds labs, the coordination function dominates and the cynical beneficiary reading is too strong.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(safety_leadership_vs_regulatory_moat, empirical, 'Whether safety priority protects the public or licenses the incumbents.').

omega_variable(
    moral_priority_weighting,
    'How should governance weight certain present harms to identifiable populations against uncertain catastrophic harms to future generations?',
    'Explicit normative deliberation rather than data: a declared discount rate and risk aversion, plus democratic deliberation about the trade.',
    'Under longtermist weighting, present harms are nearly negligible and this reading''s allocation is justified; under person-affecting or present-priority weighting the same allocation is unjustified neglect and the near-term reading''s victim set is primary.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(moral_priority_weighting, preference, 'The normative weighting of future catastrophe against present harm.').

omega_variable(
    kernel_reading_contest,
    'Which reading of the ai_risk_governance_priority kernel is authoritative: existential risk, near-term harms, or the bridge?',
    'Cross-reading comparison of the same standing governance arrangement under each reading''s harm profile, plus institutional uptake and public deliberation.',
    'Sibling readings change the structure, not just the score. The near_term_harms_reading makes present marginalized communities the primary victims and treats x-risk institutions and safety-labelled labs as the primary beneficiaries of the frame, with low epsilon on speculative capability risk and high epsilon on present algorithmic bias. The bridge_reading treats both as entangled, splits the victim set across present and future parties, and demands unified frameworks. Victim set, beneficiary set, resource flow, and epsilon profile all differ across readings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'The kernel contest this constraint is one reading of.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_risk_governance_priority__existential_risk_reading, 0, 15).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_r_tr_t0, ai_risk_governance_priority__existential_risk_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(ai_r_tr_t3, ai_risk_governance_priority__existential_risk_reading, theater_ratio, 3, 0.22).
narrative_ontology:measurement(ai_r_tr_t6, ai_risk_governance_priority__existential_risk_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement(ai_r_tr_t9, ai_risk_governance_priority__existential_risk_reading, theater_ratio, 9, 0.34).
narrative_ontology:measurement(ai_r_tr_t12, ai_risk_governance_priority__existential_risk_reading, theater_ratio, 12, 0.4).
narrative_ontology:measurement(ai_r_tr_t15, ai_risk_governance_priority__existential_risk_reading, theater_ratio, 15, 0.45).

% Extraction over time
narrative_ontology:measurement(ai_r_be_t0, ai_risk_governance_priority__existential_risk_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(ai_r_be_t3, ai_risk_governance_priority__existential_risk_reading, base_extractiveness, 3, 0.38).
narrative_ontology:measurement(ai_r_be_t6, ai_risk_governance_priority__existential_risk_reading, base_extractiveness, 6, 0.45).
narrative_ontology:measurement(ai_r_be_t9, ai_risk_governance_priority__existential_risk_reading, base_extractiveness, 9, 0.52).
narrative_ontology:measurement(ai_r_be_t12, ai_risk_governance_priority__existential_risk_reading, base_extractiveness, 12, 0.58).
narrative_ontology:measurement(ai_r_be_t15, ai_risk_governance_priority__existential_risk_reading, base_extractiveness, 15, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(ai_r_su_t0, ai_risk_governance_priority__existential_risk_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(ai_r_su_t3, ai_risk_governance_priority__existential_risk_reading, suppression_requirement, 3, 0.32).
narrative_ontology:measurement(ai_r_su_t6, ai_risk_governance_priority__existential_risk_reading, suppression_requirement, 6, 0.38).
narrative_ontology:measurement(ai_r_su_t9, ai_risk_governance_priority__existential_risk_reading, suppression_requirement, 9, 0.45).
narrative_ontology:measurement(ai_r_su_t12, ai_risk_governance_priority__existential_risk_reading, suppression_requirement, 12, 0.5).
narrative_ontology:measurement(ai_r_su_t15, ai_risk_governance_priority__existential_risk_reading, suppression_requirement, 15, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_risk_governance_priority__existential_risk_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(ai_risk_governance_priority__existential_risk_reading, ai_risk_governance_priority__near_term_harms_reading).
narrative_ontology:affects_constraint(ai_risk_governance_priority__existential_risk_reading, ai_risk_governance_priority__bridge_reading).

% DUAL FORMULATION NOTE:
% The kernel ai_risk_governance_priority decomposes into three readings that assess the same standing governance arrangement with different harm profiles: existential_risk_reading (high weight on speculative superintelligence catastrophe, low on present algorithmic bias), near_term_harms_reading (the reverse), and bridge_reading (treats both as entangled). Per DP-001 each is a separate constraint with its own reading-indexed epsilon over the same referent; the family is linked here so cross-reading comparison and contamination propagation can operate.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
