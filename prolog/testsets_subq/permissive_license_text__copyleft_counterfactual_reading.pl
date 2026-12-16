% ============================================================================
% CONSTRAINT STORY: permissive_license_text__copyleft_counterfactual_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_permissive_license_text__copyleft_counterfactual_reading, []).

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
 *   constraint_id: permissive_license_text__copyleft_counterfactual_reading
 *   human_readable: Permissive License Without Reciprocity (Copyleft Counterfactual Reading)
 *   domain: software_licensing/intellectual_property/technology_governance
 *
 * SUMMARY:
 *   The permissive license (MIT, BSD, Apache) is a copyright grant that
 *   removes nearly every condition on reuse except attribution. Read through
 *   the copyleft counterfactual, its silence on reciprocity is not neutral: a
 *   derivative may be closed, and the commons that produced it receives
 *   nothing in return. The reading does not deny that the grant coordinates;
 *   it denies that coordination is its whole function. The same text that
 *   lets a standards body publish a reference implementation lets a vendor
 *   take the implementation, close it, and sell it back, and lets a hosted
 *   operator monetize it without ever distributing it. The reading's
 *   counterfactual is viral reciprocity: a license that makes downstream use
 *   conditional on preserving the same freedom, so the commons cannot be
 *   enclosed. This story is one reading of the permissive_license_text
 *   kernel.
 *
 * KEY AGENTS:
 *   - permissive_license_stewards: agenda setter (institutional/constrained) - maintain the text and the definition of acceptable terms
 *   - proprietary_software_vendors: primary beneficiary (institutional/arbitrage) - enclose derivatives without return
 *   - cloud_service_operators: beneficiary (institutional/arbitrage) - capture hosted value without distribution
 *   - commons_maintainers: primary target (moderate/constrained) - supply the labor, hold no claim
 *   - copyleft_projects_and_advocates: target (organized/constrained) - hold the reciprocity alternative
 *   - public_research_funders: target (organized/constrained) - pay for the code and buy back the product
 *   - future_commons_contributors: excluded (powerless/trapped) - inherit the arrangement without a seat
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(permissive_license_text__copyleft_counterfactual_reading, 0.72).
domain_priors:suppression_score(permissive_license_text__copyleft_counterfactual_reading, 0.5).
domain_priors:theater_ratio(permissive_license_text__copyleft_counterfactual_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(permissive_license_text__copyleft_counterfactual_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(permissive_license_text__copyleft_counterfactual_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(permissive_license_text__copyleft_counterfactual_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(permissive_license_text__copyleft_counterfactual_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(permissive_license_text__copyleft_counterfactual_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(permissive_license_text__copyleft_counterfactual_reading, tangled_rope).
narrative_ontology:human_readable(permissive_license_text__copyleft_counterfactual_reading, "Permissive License Without Reciprocity (Copyleft Counterfactual Reading)").
narrative_ontology:topic_domain(permissive_license_text__copyleft_counterfactual_reading, "software_licensing/intellectual_property/technology_governance").

domain_priors:requires_active_enforcement(permissive_license_text__copyleft_counterfactual_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(permissive_license_text__copyleft_counterfactual_reading, '7406a7ae-78e7-46d1-b412-4f9c22e2af3d').
narrative_ontology:cs_kernel_codification('7406a7ae-78e7-46d1-b412-4f9c22e2af3d', fixed_text).
narrative_ontology:cs_authority_grounding('7406a7ae-78e7-46d1-b412-4f9c22e2af3d', extraction).
narrative_ontology:cs_interpretation_layer_present('7406a7ae-78e7-46d1-b412-4f9c22e2af3d').
narrative_ontology:cs_reading_relation('7406a7ae-78e7-46d1-b412-4f9c22e2af3d', permissive_license_text__commons_coordination_reading, coexists_with).
narrative_ontology:cs_reading_relation('7406a7ae-78e7-46d1-b412-4f9c22e2af3d', permissive_license_text__corporate_moat_reading, influences).
narrative_ontology:cs_axiom('7406a7ae-78e7-46d1-b412-4f9c22e2af3d', foundational, viral_reciprocity_necessary_for_commons_preservation).
narrative_ontology:cs_axiom_status(viral_reciprocity_necessary_for_commons_preservation, holdable).
narrative_ontology:cs_axiom_grounding('7406a7ae-78e7-46d1-b412-4f9c22e2af3d', viral_reciprocity_necessary_for_commons_preservation, instrumental).
narrative_ontology:cs_axiom('7406a7ae-78e7-46d1-b412-4f9c22e2af3d', foundational, user_freedom_requires_downstream_reciprocity).
narrative_ontology:cs_axiom_status(user_freedom_requires_downstream_reciprocity, holdable).
narrative_ontology:cs_axiom_grounding('7406a7ae-78e7-46d1-b412-4f9c22e2af3d', user_freedom_requires_downstream_reciprocity, deontological).
narrative_ontology:cs_reference_frame('7406a7ae-78e7-46d1-b412-4f9c22e2af3d', reciprocal_commons_obligation).
narrative_ontology:cs_drift_state('7406a7ae-78e7-46d1-b412-4f9c22e2af3d', contemporary_permissive_dominance, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('7406a7ae-78e7-46d1-b412-4f9c22e2af3d', '').
narrative_ontology:cs_kernel_id(permissive_license_text__copyleft_counterfactual_reading, permissive_license_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(permissive_license_text__copyleft_counterfactual_reading, proprietary_software_vendors).
narrative_ontology:constraint_beneficiary(permissive_license_text__copyleft_counterfactual_reading, cloud_service_operators).
narrative_ontology:constraint_victim(permissive_license_text__copyleft_counterfactual_reading, commons_maintainers).
narrative_ontology:constraint_victim(permissive_license_text__copyleft_counterfactual_reading, copyleft_projects_and_advocates).
narrative_ontology:constraint_victim(permissive_license_text__copyleft_counterfactual_reading, public_research_funders).
narrative_ontology:constraint_vindicates(permissive_license_text__copyleft_counterfactual_reading, permissive_grant_transfers_value_without_return).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintain the license texts and the definition of acceptable open-source terms: foundations, the license-approval process, and the corporate legal departments that interpret and litigate the grant. They set what counts as a compliant license and absorb pressure to add reciprocity conditions by treating permissive terms as the neutral default. They do not collect the revenue the grant enables, but their standing depends on the norm staying stable.
narrative_ontology:constraint_stakeholder(permissive_license_text__copyleft_counterfactual_reading, permissive_license_stewards, agenda_setter,
    institutional, generational, constrained, global).

% Take permissive code into closed products with no obligation to publish modifications, share revenue, or return anything to the commons. They choose per project whether to contribute upstream, fork, or relicense their own code, and they staff the foundations and legal committees that shape the norm. Their margins include the value of volunteer and publicly funded labor.
narrative_ontology:constraint_stakeholder(permissive_license_text__copyleft_counterfactual_reading, proprietary_software_vendors, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(permissive_license_text__copyleft_counterfactual_reading, proprietary_software_vendors, agenda_setter).

% Host permissive software as a service, so the code is never distributed and even the attribution notice is not triggered. They monetize the deployment while contributing selectively to the projects they depend on. Their position is the purest form of the grant's silence: they capture the infrastructure's value without ever taking on its few remaining obligations.
narrative_ontology:constraint_stakeholder(permissive_license_text__copyleft_counterfactual_reading, cloud_service_operators, beneficiary,
    institutional, generational, arbitrage, global).

% Write and maintain the code everyone depends on, often unpaid or grant-funded, bearing support burden, security response, and burnout. Their work flows out under terms that give them no claim on downstream revenue, and leaving means abandoning the users who depend on them. They can relicense only if they hold all copyrights, which contribution history usually prevents.
narrative_ontology:constraint_stakeholder(permissive_license_text__copyleft_counterfactual_reading, commons_maintainers, payer,
    moderate, biographical, constrained, global).

% Hold the reciprocity alternative: projects and organizations that license under GPL or AGPL and argue that freedom must be preserved downstream. They watch their terms be treated as non-standard or corporate-unfriendly, lose contributors to permissively licensed competitors, and sometimes relicense under pressure. Their code cannot be combined with the permissive majority without the whole work becoming reciprocal, which is exactly the term they are asked to give up.
narrative_ontology:constraint_stakeholder(permissive_license_text__copyleft_counterfactual_reading, copyleft_projects_and_advocates, payer,
    organized, generational, constrained, global).

% Pay for research and infrastructure whose output is released under permissive terms, then buy the resulting products back as services or licenses. They hold procurement power but rarely attach reciprocity conditions, and their open-access mandates are satisfied by permissive terms that still allow enclosure. The public pays twice: once for the code, once for the product built from it.
narrative_ontology:constraint_stakeholder(permissive_license_text__copyleft_counterfactual_reading, public_research_funders, payer,
    organized, generational, constrained, national).

% Inherit the commons: the code, its maintenance debt, and the licensing norms that determine what they will be able to build and claim. They have no seat in the licensing conversation, no standing to object, and no exit from the arrangement they inherit. Their interest is represented, if at all, by maintainers and advocates speaking on their behalf.
narrative_ontology:constraint_stakeholder(permissive_license_text__copyleft_counterfactual_reading, future_commons_contributors, excluded,
    powerless, generational, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(permissive_license_text__copyleft_counterfactual_reading, proprietary_software_vendors).
narrative_ontology:fixing_cost_class(permissive_license_text__copyleft_counterfactual_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Permissive terms let code from different organizations be combined, embedded, and redistributed without per-transaction negotiation: one legal vocabulary for interoperability, standards implementation, and reuse of publicly funded output.
% TRANSFER_FUNCTION: Moves the value of volunteer and publicly funded code into proprietary products and hosted services, with no obligation to return modifications, revenue, or support; the flow runs one direction, from the commons to the firms.
% ABSENT_VOICES: Future maintainers of the commons and users of the enclosed derivatives never sit at the licensing table; unaffiliated contributors lack the legal resources or institutional standing to negotiate terms. Their objection would be that the license enabling their work also strips them of any claim on its downstream value.
% DISAPPEARANCE_RATIONALE: If permissive licensing vanished overnight, a large share of shared code would need relicensing or replacement, enterprises would face immediate legal exposure, standards bodies and foundations would have to renegotiate terms, and products built on enclosed permissive code would have to be rebuilt, opened, or withdrawn. The seats that benefit depend on it enough that the rearrangement would be immediate and contested.
% FOUNDING_PROBLEM: Before permissive licensing, code reuse across organizational boundaries required case-by-case legal negotiation: incompatible proprietary terms, university licenses, and government restrictions made shared infrastructure expensive to assemble and redistribute.
% FOUNDING_PROBLEM_CORROBORATION: Stewards and vendors attest that the friction problem remains live (compliance burden, license proliferation, uncertainty over new uses). Copyleft advocates and empirical license researchers attest that it is substantially solved and that the arrangement now persists for enclosure. No party outside the beneficiary set attests that the arrangement's current scope, including its silence on reciprocity, is necessary for coordination.
narrative_ontology:disappearance_verdict(permissive_license_text__copyleft_counterfactual_reading, world_rearranges).
narrative_ontology:founding_problem_status(permissive_license_text__copyleft_counterfactual_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(permissive_license_text__copyleft_counterfactual_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(permissive_license_text__copyleft_counterfactual_reading, 'none', 1).
narrative_ontology:epsilon_provenance(permissive_license_text__copyleft_counterfactual_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(permissive_license_text__copyleft_counterfactual_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(permissive_license_text__copyleft_counterfactual_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(permissive_license_text__copyleft_counterfactual_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.72 because the grant's operative effect is one-directional: code, maintenance labor, and publicly funded research flow out, while modifications, revenue, and support obligations do not flow back. Suppression is 0.50 rather than higher: nothing coerces a maintainer, but the reciprocity alternative is economically marginalized because reciprocal code cannot be combined with the permissive majority. Accessibility collapse is 0.35 because the alternative remains visible and viable in important sectors (the Linux kernel), so the reading's own premise requires that alternatives have not collapsed. Resistance is 0.55: relicensing pushes, the SSPL and Commons Clause, maintainer protests, and copyleft advocacy all push back, and some resistance comes from beneficiaries who want reciprocity against hosted competitors. Theater is 0.34: the community-benefit narrative is real but increasingly performs a function that legal permission for enclosure supplies. Both tracked series share one grid (1989, 1998, 2006, 2014, 2020, 2024); extractiveness rises with the commercialization of open source and the hosted-service era, and theater rises as the open-source brand diverges from the reciprocity norms of the 1980s and 1990s.
 *
 * PERSPECTIVAL GAP:
 *   From the vendor seat the grant looks like a gift economy with real contribution in return; from the maintainer seat it looks like a one-way valve; from the copyleft seat it looks like a competitive weapon aimed at reciprocity; from the funder seat it looks like paying twice. The engine computes per-seat classifications from the same structural facts, so these divergences should appear as different computed types for the same constraint rather than as an inconsistency in the story.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit at the low-d end: the grant subsidizes their use of the commons, and their arbitrage-grade exit (relicense, dual-license, fork, or choose where to contribute) keeps them nearest the beneficiary end. Victims sit at the high-d end: maintainers are constrained by dependency and copyright fragmentation, copyleft projects by incompatibility with the permissive majority, funders by procurement practice. Stewards sit near symmetric: they administer the norm, collect none of the revenue, and have limited room to change it. Future contributors are excluded and trapped, which places them near the full-target end without a voice in the derivation.
 *
 * MANDATROPHY ANALYSIS:
 *   The permissive mandate was to reduce legal friction for reuse, and that problem is largely solved. The arrangement persists because the seats that benefit from its silence resist the reciprocity term that would restore the commons, and because those who bear the cost are dispersed and often hold no copyright in the projects they maintain. If the founding problem is dead while the world would rearrange without the arrangement, that mismatch is the capture signature this reading predicts. The classification stays tangled_rope because the residual coordination is genuine (standards, interoperability, academic sharing), but the receipt surface records how far operation has drifted toward capture.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Is the permissive grant''s silence on reciprocity a coordination device, a commons-enclosure mechanism, or a competitive moat? The same fixed text supports all three readings.',
    'Compare the readings'' epsilon authorings over the same referent and test their divergent predictions against license-adoption shares, firm contribution data, and value capture in derivative products.',
    'If the coordination reading is right, epsilon is low and the arrangement is benign infrastructure; if this reading is right, epsilon is high and reciprocity is the missing structural term; if the moat reading is right, the loss lands on competition rather than on the commons. Classification and remedy both change.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Committer structure: this is the copyleft_counterfactual_reading of kernel permissive_license_text; siblings are commons_coordination_reading and corporate_moat_reading. This reading locates the disagreement in the absence of a reciprocity obligation.').

omega_variable(
    reciprocity_necessity,
    'Is viral reciprocity actually necessary to prevent enclosure, or can foundations, procurement conditions, or governance agreements sustain the commons without it?',
    'Empirical comparison of return flow into GPL-family versus permissive projects, and of commons health where non-license institutions (foundations, paid maintainers) are strong.',
    'If reciprocity is not necessary, the reading''s central claim weakens and the measured extraction is better attributed to underinvestment than to the license''s silence.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(reciprocity_necessity, empirical, 'Whether the reciprocity obligation is structurally required or one institutional solution among several.').

omega_variable(
    enclosure_magnitude,
    'What share of the value produced from permissive code is captured by proprietary derivatives and hosted services rather than returned to the commons?',
    'Measure corporate upstream contributions, paid maintainer hours, and the revenue attributable to products built on permissive dependencies.',
    'A small return gap would lower epsilon toward rope; a large one supports reading the arrangement as captured rather than merely hybrid.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enclosure_magnitude, empirical, 'The size of the one-directional transfer from commons to firms.').

omega_variable(
    saas_loophole_scope,
    'Does non-distribution deployment make the transfer operate without even the notice obligations, so that the reciprocity alternative must be network-reciprocal (AGPL-style) rather than distribution-triggered?',
    'Track AGPL adoption, the SSPL and Commons Clause responses, and litigation over whether hosted use is distribution.',
    'If hosted use escapes the grant entirely, epsilon is higher than a distribution-based analysis suggests and GPL alone is not the necessary alternative.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(saas_loophole_scope, empirical, 'Whether the modern deployment mode strengthens the reading''s claim or shows its remedy is insufficient.').

omega_variable(
    maintainer_consent,
    'Do maintainers choose permissive terms freely, or under employer, career, and ecosystem pressure that makes the choice structural rather than voluntary?',
    'Surveys and interviews of maintainers, plus analysis of employer affiliation and of who holds copyright in projects that relicense.',
    'If the choice is constrained, maintainers sit nearer the full-target end of directionality; if voluntary, nearer symmetric and the transfer is less asymmetric than the reading claims.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(maintainer_consent, empirical, 'Whether the payer seat''s exposure is chosen or imposed.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(permissive_license_text__copyleft_counterfactual_reading, 1989, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(perm_tr_t1989, permissive_license_text__copyleft_counterfactual_reading, theater_ratio, 1989, 0.08).
narrative_ontology:measurement(perm_tr_t1998, permissive_license_text__copyleft_counterfactual_reading, theater_ratio, 1998, 0.16).
narrative_ontology:measurement(perm_tr_t2006, permissive_license_text__copyleft_counterfactual_reading, theater_ratio, 2006, 0.21).
narrative_ontology:measurement(perm_tr_t2014, permissive_license_text__copyleft_counterfactual_reading, theater_ratio, 2014, 0.26).
narrative_ontology:measurement(perm_tr_t2020, permissive_license_text__copyleft_counterfactual_reading, theater_ratio, 2020, 0.31).
narrative_ontology:measurement(perm_tr_t2024, permissive_license_text__copyleft_counterfactual_reading, theater_ratio, 2024, 0.34).

% Extraction over time
narrative_ontology:measurement(perm_be_t1989, permissive_license_text__copyleft_counterfactual_reading, base_extractiveness, 1989, 0.36).
narrative_ontology:measurement(perm_be_t1998, permissive_license_text__copyleft_counterfactual_reading, base_extractiveness, 1998, 0.46).
narrative_ontology:measurement(perm_be_t2006, permissive_license_text__copyleft_counterfactual_reading, base_extractiveness, 2006, 0.55).
narrative_ontology:measurement(perm_be_t2014, permissive_license_text__copyleft_counterfactual_reading, base_extractiveness, 2014, 0.62).
narrative_ontology:measurement(perm_be_t2020, permissive_license_text__copyleft_counterfactual_reading, base_extractiveness, 2020, 0.68).
narrative_ontology:measurement(perm_be_t2024, permissive_license_text__copyleft_counterfactual_reading, base_extractiveness, 2024, 0.72).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(permissive_license_text__copyleft_counterfactual_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(permissive_license_text__copyleft_counterfactual_reading, information_standard).
narrative_ontology:affects_constraint(permissive_license_text__copyleft_counterfactual_reading, permissive_license_text__commons_coordination_reading).
narrative_ontology:affects_constraint(permissive_license_text__copyleft_counterfactual_reading, permissive_license_text__corporate_moat_reading).

% DUAL FORMULATION NOTE:
% Constraint family: permissive_license_text. The same fixed text read three ways. This reading (copyleft counterfactual) and corporate_moat_reading share a high-epsilon diagnosis but locate the loss differently (commons depletion versus competitive foreclosure), while commons_coordination_reading authors low epsilon for the same referent. Family members are separate stories because epsilon changes with the reading, not with the observable.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
