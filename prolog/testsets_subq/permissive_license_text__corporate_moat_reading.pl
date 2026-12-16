% ============================================================================
% CONSTRAINT STORY: permissive_license_text__corporate_moat_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_permissive_license_text__corporate_moat_reading, []).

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
 *   constraint_id: permissive_license_text__corporate_moat_reading
 *   human_readable: Permissive License Grant as Corporate Moat
 *   domain: software/intellectual_property/technology_governance
 *
 * SUMMARY:
 *   Permissive licenses such as MIT, BSD, and Apache-2.0 grant everyone the
 *   right to use, modify, and redistribute code with minimal conditions and
 *   impose no obligation to publish modifications or share revenue. This
 *   story is the corporate-moat reading of that kernel: the same
 *   non-reciprocity that the commons reading treats as friction minimization
 *   is read here as a structural transfer of value from the people who write
 *   code to the firms that build proprietary products on it. The reading does
 *   not deny the coordination function; it denies that coordination is the
 *   whole of what the license does. Claim and metrics are authored
 *   independently: the constraint is claimed as a snare while accessibility
 *   collapse and resistance stay moderate, because reciprocal alternatives do
 *   exist and are actively advocated.
 *
 * KEY AGENTS:
 *   - enterprise_corporations: Primary beneficiary (institutional/mobile) â captures the value of the code without a reciprocal duty and funds the norm-maintenance apparatus
 *   - proprietary_derivative_vendors: Beneficiary (organized/mobile) â converts open components into closed products
 *   - individual_maintainers: Primary payer (moderate/constrained) â irrevocably grants permission and bears the support burden
 *   - upstream_contributors: Payer (powerless/constrained) â patches flow downstream with no leverage over terms
 *   - foundation_stewards: Agenda setter (institutional/constrained) â administers the norms, funded by the beneficiaries
 *   - license_review_body: Agenda setter (organized/constrained) â certifies what counts as open source
 *   - copyleft_license_community: Excluded (organized/constrained) â would demand reciprocity but holds no decision seat
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(permissive_license_text__corporate_moat_reading, 0.55).
domain_priors:suppression_score(permissive_license_text__corporate_moat_reading, 0.55).
domain_priors:theater_ratio(permissive_license_text__corporate_moat_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(permissive_license_text__corporate_moat_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(permissive_license_text__corporate_moat_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(permissive_license_text__corporate_moat_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(permissive_license_text__corporate_moat_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(permissive_license_text__corporate_moat_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(permissive_license_text__corporate_moat_reading, snare).
narrative_ontology:human_readable(permissive_license_text__corporate_moat_reading, "Permissive License Grant as Corporate Moat").
narrative_ontology:topic_domain(permissive_license_text__corporate_moat_reading, "software/intellectual_property/technology_governance").

domain_priors:requires_active_enforcement(permissive_license_text__corporate_moat_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(permissive_license_text__corporate_moat_reading, 'e60af8fc-80fd-4c92-9e04-f979ca6b40bb').
narrative_ontology:cs_kernel_codification('e60af8fc-80fd-4c92-9e04-f979ca6b40bb', fixed_text).
narrative_ontology:cs_authority_grounding('e60af8fc-80fd-4c92-9e04-f979ca6b40bb', extraction).
narrative_ontology:cs_interpretation_layer_present('e60af8fc-80fd-4c92-9e04-f979ca6b40bb').
narrative_ontology:cs_reading_relation('e60af8fc-80fd-4c92-9e04-f979ca6b40bb', permissive_license_text__commons_coordination_reading, coexists_with).
narrative_ontology:cs_reading_relation('e60af8fc-80fd-4c92-9e04-f979ca6b40bb', permissive_license_text__copyleft_counterfactual_reading, influences).
narrative_ontology:cs_axiom('e60af8fc-80fd-4c92-9e04-f979ca6b40bb', foundational, nonreciprocity_constitutes_uncompensated_transfer).
narrative_ontology:cs_axiom_status(nonreciprocity_constitutes_uncompensated_transfer, holdable).
narrative_ontology:cs_axiom_grounding('e60af8fc-80fd-4c92-9e04-f979ca6b40bb', nonreciprocity_constitutes_uncompensated_transfer, deontological).
narrative_ontology:cs_axiom('e60af8fc-80fd-4c92-9e04-f979ca6b40bb', secondary, license_stability_serves_adopter_interest).
narrative_ontology:cs_axiom_status(license_stability_serves_adopter_interest, holdable).
narrative_ontology:cs_axiom_grounding('e60af8fc-80fd-4c92-9e04-f979ca6b40bb', license_stability_serves_adopter_interest, empirically_contingent).
narrative_ontology:cs_reference_frame('e60af8fc-80fd-4c92-9e04-f979ca6b40bb', interoperability_standard_framework).
narrative_ontology:cs_drift_state('e60af8fc-80fd-4c92-9e04-f979ca6b40bb', contemporary_platform_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e60af8fc-80fd-4c92-9e04-f979ca6b40bb', '').
narrative_ontology:cs_kernel_id(permissive_license_text__corporate_moat_reading, permissive_license_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(permissive_license_text__corporate_moat_reading, enterprise_corporations).
narrative_ontology:constraint_beneficiary(permissive_license_text__corporate_moat_reading, proprietary_derivative_vendors).
narrative_ontology:constraint_victim(permissive_license_text__corporate_moat_reading, individual_maintainers).
narrative_ontology:constraint_victim(permissive_license_text__corporate_moat_reading, upstream_contributors).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Absorb permissively licensed components into proprietary products and services with no payment obligation to the authors. They employ many of the same maintainers, fund the foundations that administer license norms, and hold board seats where the definition of open source is settled. Their exit is easy: they may use the code, fork it, or drop it, and the terms impose no reciprocal duty on them.
narrative_ontology:constraint_stakeholder(permissive_license_text__corporate_moat_reading, enterprise_corporations, beneficiary,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(permissive_license_text__corporate_moat_reading, enterprise_corporations, agenda_setter).

% Build closed-source products on open foundations, returning patches selectively and publishing no modifications. Their position depends on the permissive norm staying in force: if an upstream relicensed to reciprocal terms they would face a choice between compliance, forking the last permissive version, or replacing the component.
narrative_ontology:constraint_stakeholder(permissive_license_text__corporate_moat_reading, proprietary_derivative_vendors, beneficiary,
    organized, biographical, mobile, global).

% Write and maintain the code downstream firms depend on. Once published under a permissive license the grant is irrevocable, so they cannot withdraw permission from existing versions. They carry support, security, and community costs while capturing little of the value their code generates. They can stop maintaining or relicense future releases, but neither reaches what has already been given away, and relicensing is publicly treated as betrayal.
narrative_ontology:constraint_stakeholder(permissive_license_text__corporate_moat_reading, individual_maintainers, payer,
    moderate, biographical, constrained, global).

% Send patches under the project's existing terms, which flow into proprietary derivatives with nothing beyond a notice file. They have the least visibility into where their work goes and the least leverage over the terms under which it is given.
narrative_ontology:constraint_stakeholder(permissive_license_text__corporate_moat_reading, upstream_contributors, payer,
    powerless, biographical, constrained, global).

% Administer projects and the license norms around them. Funded substantially by corporate membership dues, with board seats held by member companies. They treat license stability as a fiduciary virtue and license proliferation as the chief risk to be managed, which places them structurally alongside the adopters even when their staff are drawn from the maintainer population.
narrative_ontology:constraint_stakeholder(permissive_license_text__corporate_moat_reading, foundation_stewards, agenda_setter,
    institutional, generational, constrained, global).

% Decides which licenses may be called open source. Its definition treats added conditions with suspicion, so a license demanding payment or return from commercial users is unlikely to be certified. The body is small, lightly funded, and lobbied by both the corporate adopters and the reciprocity camp.
narrative_ontology:constraint_stakeholder(permissive_license_text__corporate_moat_reading, license_review_body, agenda_setter,
    organized, generational, constrained, global).

% Argues that non-reciprocal grants are the mechanism of capture and that reciprocity is the necessary alternative. Its position is treated as one faction within open source rather than as a party to the definition of it: it holds no seat where license norms are certified, and its advocacy is characterized as adding restrictions rather than as a competing governance model.
narrative_ontology:constraint_stakeholder(permissive_license_text__corporate_moat_reading, copyleft_license_community, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(permissive_license_text__corporate_moat_reading, enterprise_corporations).
narrative_ontology:fixing_cost_class(permissive_license_text__corporate_moat_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one standardized, machine-readable legal grant that lets code cross organizational boundaries without per-transaction negotiation: identical terms apply to everyone, permission is granted in advance, and adopters need not contact authors.
% TRANSFER_FUNCTION: Moves engineering labor and the value of reusable code from individual maintainers and contributors to downstream commercial adopters, who convert it into proprietary products and services. The license transfers permission, not payment; nothing in its terms obliges a return.
% ABSENT_VOICES: Maintainers who want reciprocity are structurally absent from the certification of license norms: added conditions are classified as not-open-source, foundation boards are funded by member companies, and contributors are dispersed individuals with no seat. The copyleft community is present as a faction but never as a decision-maker.
% DISAPPEARANCE_RATIONALE: If the permissive grant vanished overnight, cross-organizational reuse would return to negotiated agreements, every proprietary product built on open components would face immediate legal exposure, and downstream firms would retreat to internal codebases or pay for licenses. The arrangements that depend on it are enormous, which is why the mandate question is contested rather than settled.
% FOUNDING_PROBLEM: Sharing code across organizational boundaries was legally costly: without a standard grant each reuse required negotiation, and adopters could not know what they were permitted to do. The text was written to remove that friction and let code circulate.
% FOUNDING_PROBLEM_CORROBORATION: Corporations and foundation stewards attest the friction problem is still live, citing adoption barriers and compliance cost. Individual maintainers, the copyleft community, and independent legal scholarship attest that the friction problem is solved and the arrangement now persists as a transfer mechanism. No seat outside the beneficiary set attests that the arrangement still serves the authors.
narrative_ontology:disappearance_verdict(permissive_license_text__corporate_moat_reading, world_rearranges).
narrative_ontology:founding_problem_status(permissive_license_text__corporate_moat_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(permissive_license_text__corporate_moat_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(permissive_license_text__corporate_moat_reading, 'none', 1).
narrative_ontology:epsilon_provenance(permissive_license_text__corporate_moat_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(permissive_license_text__corporate_moat_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(permissive_license_text__corporate_moat_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(permissive_license_text__corporate_moat_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.55) rather than severe: the code is genuinely available to everyone, not only to the beneficiaries, and much of the value is widely distributed. It is nonzero because the permission is one-directional: adopters may keep derivative works closed and pay nothing, so the marginal value of the labor is captured downstream. Suppression is 0.55, which is not coercion in the ordinary sense but the irrevocability of the grant combined with the norm that relicensing is a betrayal. Accessibility collapse is 0.45 because copyleft and source-available alternatives remain available at a cost in adoption. Resistance is 0.40, visible in relicensing waves and copyleft advocacy. Theater is 0.42: the open-source identity does real work, but a growing share of the discourse is license-stability advocacy that defends the beneficiaries' position. All three series share one time grid so every metric is authored at every examined point; suppression_requirement rises because the compliance and certification apparatus hardened over the interval rather than because new coercion appeared.
 *
 * PERSPECTIVAL GAP:
 *   From the corporate seat the license is a coordination standard that lowers transaction costs and lets everyone build on shared infrastructure; the reciprocity obligation it declines to impose would be a tax on adoption. From the maintainer seat the same terms are a one-way valve: the grant is irrevocable, the derivative works are closed, and the returns are reputational rather than material. The license review body sees itself as protecting a definition; maintainers see that definition as the mechanism that excludes their claim. The engine computes per-seat classifications from the declared structure; this reading does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary seats sit at the low-d end: enterprise corporations and proprietary derivative vendors collect the value of the code without a reciprocal duty, and their exit is mobile, since they can fork, replace, or drop a component. The payer seats sit at the high-d end: individual maintainers and upstream contributors have already granted irrevocable permission and face constrained exit. Foundation stewards and the license review body are not simple beneficiaries; they administer the norm while being funded or lobbied by the beneficiaries, which is why their structural position is flagged as an omega rather than resolved by an override.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of the permissive license was friction reduction. The classification question is whether that mandate is still served or whether the arrangement persists on the strength of the beneficiaries' interest in license stability. A snare classification here does not require the coordination function to be absent; it requires that persistence be explained by the extraction rather than by the coordination. If the coordination story were sufficient, restoring reciprocity would collapse adoption; the corporate-contribution omega is the test. If corporations returned value proportional to what they capture, this reading would collapse into the commons reading. If they return marginal value, persistence is explained by capture. Fixing the norm is prohibitive for any single maintainer: the grant is irrevocable, the ecosystem is vast, and the certification apparatus is funded by the seats that would have to approve the fix.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Is permissive licensing a coordination standard whose non-reciprocity is incidental, or a structural transfer from maintainers to corporate adopters?',
    'Compare license-family adoption against corporate concentration and contribution data across ecosystems that adopted permissive versus reciprocal licenses; the sibling readings (commons_coordination_reading, copyleft_counterfactual_reading) are the alternative framings and would be supported if reciprocity restrictions materially reduced adoption or if permissive ecosystems showed flat downstream concentration.',
    'If coordination dominates, the constraint moves toward rope and extractiveness falls; if transfer dominates, the snare classification stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-level ambiguity: coordination versus transfer as the primary function of the same text.').

omega_variable(
    corporate_contribution_offset,
    'How much value do corporate adopters return, through paid maintainers, upstream patches, foundation funding, and security investment, relative to the value they capture?',
    'Contribution accounting matched against downstream revenue attributable to open-source components, plus employment data for maintainers of critical projects.',
    'Substantial return would reduce extractiveness toward rope; marginal return would leave the snare classification standing.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(corporate_contribution_offset, empirical, 'Net value flow between adopters and authors.').

omega_variable(
    suppression_structural_vs_internalized,
    'Is maintainer non-exit structural (irrevocability, dispersed copyright, employer dependency) or internalized (open-source identity, community obligation)?',
    'Post-exit trajectory: observe maintainers who do relicense to source-available or copyleft terms and measure whether the felt constraint persists after the legal one is removed.',
    'If internalized, effective suppression is higher than the structural measure, since the norm travels with the maintainer after exit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_vs_internalized, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    proprietary_derivative_value_measurability,
    'Can the value captured in closed derivative works be measured at all, given that the modifications are never published?',
    'Indirect measurement via product revenue, hiring, and dependency audits from software bills of materials rather than direct inspection of derivative source.',
    'If unmeasurable, extractiveness can only be bounded from below and the reading''s central claim stays partly unfalsifiable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(proprietary_derivative_value_measurability, empirical, 'Measurement limit on the extraction the reading alleges.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(permissive_license_text__corporate_moat_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(perm_tr_t0, permissive_license_text__corporate_moat_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(perm_tr_t6, permissive_license_text__corporate_moat_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(perm_tr_t12, permissive_license_text__corporate_moat_reading, theater_ratio, 12, 0.29).
narrative_ontology:measurement(perm_tr_t18, permissive_license_text__corporate_moat_reading, theater_ratio, 18, 0.34).
narrative_ontology:measurement(perm_tr_t24, permissive_license_text__corporate_moat_reading, theater_ratio, 24, 0.38).
narrative_ontology:measurement(perm_tr_t30, permissive_license_text__corporate_moat_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(perm_be_t0, permissive_license_text__corporate_moat_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(perm_be_t6, permissive_license_text__corporate_moat_reading, base_extractiveness, 6, 0.35).
narrative_ontology:measurement(perm_be_t12, permissive_license_text__corporate_moat_reading, base_extractiveness, 12, 0.42).
narrative_ontology:measurement(perm_be_t18, permissive_license_text__corporate_moat_reading, base_extractiveness, 18, 0.47).
narrative_ontology:measurement(perm_be_t24, permissive_license_text__corporate_moat_reading, base_extractiveness, 24, 0.52).
narrative_ontology:measurement(perm_be_t30, permissive_license_text__corporate_moat_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(perm_su_t0, permissive_license_text__corporate_moat_reading, suppression_requirement, 0, 0.22).
narrative_ontology:measurement(perm_su_t6, permissive_license_text__corporate_moat_reading, suppression_requirement, 6, 0.3).
narrative_ontology:measurement(perm_su_t12, permissive_license_text__corporate_moat_reading, suppression_requirement, 12, 0.38).
narrative_ontology:measurement(perm_su_t18, permissive_license_text__corporate_moat_reading, suppression_requirement, 18, 0.44).
narrative_ontology:measurement(perm_su_t24, permissive_license_text__corporate_moat_reading, suppression_requirement, 24, 0.5).
narrative_ontology:measurement(perm_su_t30, permissive_license_text__corporate_moat_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(permissive_license_text__corporate_moat_reading, information_standard).
narrative_ontology:affects_constraint(permissive_license_text__corporate_moat_reading, permissive_license_text__commons_coordination_reading).
narrative_ontology:affects_constraint(permissive_license_text__corporate_moat_reading, permissive_license_text__copyleft_counterfactual_reading).

% DUAL FORMULATION NOTE:
% One kernel, three readings, three separate constraints. The commons reading treats non-reciprocity as the absence of cost; the copyleft reading treats it as the cause of exploitation and prescribes reciprocity; this reading treats it as the mechanism of capture and points at the derivative work and the norm-maintenance apparatus. Shared text, different beneficiary sets, different victim sets, different extractiveness.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
