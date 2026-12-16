% ============================================================================
% CONSTRAINT STORY: gpl_copyleft_scope__enforcement_vacuum_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gpl_copyleft_scope__enforcement_vacuum_reading, []).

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
 *   constraint_id: gpl_copyleft_scope__enforcement_vacuum_reading
 *   human_readable: GPL Copyleft Scope Under Enforcement Vacuum
 *   domain: legal/technological
 *
 * SUMMARY:
 *   The GPL attaches reciprocal obligations to 'work based on the Program,'
 *   and no US appellate court has decided whether a proprietary module that
 *   is dynamically linked to GPL code is such a work. Because the text is
 *   fixed and the courts are silent, the operative constraint is supplied by
 *   whichever interpretive community has enforcement capacity in a given
 *   context: FSF-aligned projects read linking as copyleft-triggering and
 *   rely on moral authority plus sporadic, donor-funded litigation;
 *   industry-dominated ecosystems read the boundary narrowly in practice and
 *   rely on compliance programs that satisfy the letter. This story is one
 *   reading of the gpl_copyleft_scope kernel (enforcement_vacuum_reading). It
 *   does not adjudicate the scope question; it models the arrangement that
 *   the absence of adjudication produces. The reading is deliberately not
 *   folded into its siblings: the extractiveness authored here describes the
 *   vacuum arrangement, not the strong-copyleft or narrow-scope arrangements.
 *
 * KEY AGENTS:
 *   - - fsf_license_custodian: Interpretive authority and text custodian (institutional/constrained) - sets the reading, bears unrecovered cost
 *   - - software_freedom_conservancy: Litigation enforcer (organized/identity_locked) - pursues compliance suits, cannot obtain a scope ruling
 *   - - linux_kernel_community: Primary commons beneficiary (organized/constrained) - pools contributions under the license, tolerates a narrower practice
 *   - - commercial_gpl_consolidators: Primary beneficiary (powerful/mobile) - captures commons value under letter compliance
 *   - - compliance_tooling_vendors: Secondary beneficiary (organized/mobile) - monetizes the uncertainty
 *   - - embedded_product_startups: Payer (moderate/constrained) - clarity-seeking adopters bearing disproportionate legal cost
 *   - - downstream_device_owners: Payer and absent party (powerless/trapped) - promised source, receive notices
 *   - - independent_maintainers: Payer (powerless/constrained) - copyright holders without legal resources
 *   - - security_researchers: Excluded voice (moderate/constrained) - would reframe scope as a safety question
 *   - - us_federal_appellate_courts: Analytical observer (institutional/analytical) - silent on the scope question
 *   - - european_civil_law_courts: Analytical observer (institutional/analytical) - persuasive but non-binding adjudications
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gpl_copyleft_scope__enforcement_vacuum_reading, 0.28).
domain_priors:suppression_score(gpl_copyleft_scope__enforcement_vacuum_reading, 0.22).
domain_priors:theater_ratio(gpl_copyleft_scope__enforcement_vacuum_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gpl_copyleft_scope__enforcement_vacuum_reading, extractiveness, 0.28).
narrative_ontology:constraint_metric(gpl_copyleft_scope__enforcement_vacuum_reading, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(gpl_copyleft_scope__enforcement_vacuum_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gpl_copyleft_scope__enforcement_vacuum_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(gpl_copyleft_scope__enforcement_vacuum_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gpl_copyleft_scope__enforcement_vacuum_reading, tangled_rope).
narrative_ontology:human_readable(gpl_copyleft_scope__enforcement_vacuum_reading, "GPL Copyleft Scope Under Enforcement Vacuum").
narrative_ontology:topic_domain(gpl_copyleft_scope__enforcement_vacuum_reading, "legal/technological").

domain_priors:requires_active_enforcement(gpl_copyleft_scope__enforcement_vacuum_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gpl_copyleft_scope__enforcement_vacuum_reading, '1c72177e-9e78-4aee-84da-e37a1a2ba93e').
narrative_ontology:cs_kernel_codification('1c72177e-9e78-4aee-84da-e37a1a2ba93e', fixed_text).
narrative_ontology:cs_authority_grounding('1c72177e-9e78-4aee-84da-e37a1a2ba93e', distributed).
narrative_ontology:cs_reading_relation('1c72177e-9e78-4aee-84da-e37a1a2ba93e', gpl_copyleft_scope__strong_copyleft_reading, coexists_with).
narrative_ontology:cs_reading_relation('1c72177e-9e78-4aee-84da-e37a1a2ba93e', gpl_copyleft_scope__narrow_scope_reading, coexists_with).
narrative_ontology:cs_axiom('1c72177e-9e78-4aee-84da-e37a1a2ba93e', foundational, precedent_vacuum_licenses_plural_readings).
narrative_ontology:cs_axiom_status(precedent_vacuum_licenses_plural_readings, holdable).
narrative_ontology:cs_axiom_grounding('1c72177e-9e78-4aee-84da-e37a1a2ba93e', precedent_vacuum_licenses_plural_readings, empirically_contingent).
narrative_ontology:cs_axiom('1c72177e-9e78-4aee-84da-e37a1a2ba93e', foundational, enforcement_capacity_fixes_operative_scope).
narrative_ontology:cs_axiom_status(enforcement_capacity_fixes_operative_scope, holdable).
narrative_ontology:cs_axiom_grounding('1c72177e-9e78-4aee-84da-e37a1a2ba93e', enforcement_capacity_fixes_operative_scope, conventional).
narrative_ontology:cs_reference_frame('1c72177e-9e78-4aee-84da-e37a1a2ba93e', licensed_interpretive_pluralism).
narrative_ontology:cs_drift_state('1c72177e-9e78-4aee-84da-e37a1a2ba93e', contemporary_compliance_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('1c72177e-9e78-4aee-84da-e37a1a2ba93e', '').
narrative_ontology:cs_kernel_id(gpl_copyleft_scope__enforcement_vacuum_reading, gpl_copyleft_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gpl_copyleft_scope__enforcement_vacuum_reading, linux_kernel_community).
narrative_ontology:constraint_beneficiary(gpl_copyleft_scope__enforcement_vacuum_reading, commercial_gpl_consolidators).
narrative_ontology:constraint_beneficiary(gpl_copyleft_scope__enforcement_vacuum_reading, compliance_tooling_vendors).
narrative_ontology:constraint_victim(gpl_copyleft_scope__enforcement_vacuum_reading, embedded_product_startups).
narrative_ontology:constraint_victim(gpl_copyleft_scope__enforcement_vacuum_reading, downstream_device_owners).
narrative_ontology:constraint_victim(gpl_copyleft_scope__enforcement_vacuum_reading, independent_maintainers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(gpl_copyleft_scope__enforcement_vacuum_reading, fsf_license_custodian).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Drafts and publishes the GPL, holds copyright in many works licensed under it, and issues interpretive guidance on what the license requires. Its authority rests on custody of the text rather than on any court's endorsement. It bears stewardship and enforcement costs it cannot recover, and it has chosen selective enforcement, prioritizing quiet compliance over litigation that might produce a bad holding.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__enforcement_vacuum_reading, fsf_license_custodian, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(gpl_copyleft_scope__enforcement_vacuum_reading, fsf_license_custodian, payer).

% Finances and staffs litigation on behalf of contributors whose works are distributed under copyleft. It pursues compliance suits against device makers that ship GPL code without source, funded by donors rather than by damages, and it cannot obtain a scope ruling on its own because defendants settle or the cases turn on narrower grounds. Its mission defines what it is; abandoning the role would mean abandoning the reason it exists.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__enforcement_vacuum_reading, software_freedom_conservancy, agenda_setter,
    organized, generational, identity_locked, global).

% Maintains the largest GPLv2 codebase and depends on the license's reciprocity to keep contributions pooled. Its culture tolerates proprietary loadable modules and permissive-licensed firmware blobs, so its practice is narrower than the FSF's reading while its existence depends on the license. It does not adjudicate linking scope; individual maintainers do compliance triage.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__enforcement_vacuum_reading, linux_kernel_community, beneficiary,
    organized, generational, constrained, global).

% Ship GPL code at scale in devices and services. They run compliance programs that produce notices, source offers, and SBOMs, satisfy the letter of the license, and retain the value of the code without reciprocal disclosure of the parts they care about. Because they can absorb litigation risk and negotiate directly with enforcement organizations, ambiguity costs them least and leaves them room to architect around the contested boundary.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__enforcement_vacuum_reading, commercial_gpl_consolidators, beneficiary,
    powerful, biographical, mobile, global).

% Sell scanning, audit, and SBOM products to adopters who need to demonstrate diligence. Their market grows with procurement requirements and with the absence of clear rules: they do not need the scope question resolved, only the risk to stay visible enough that buyers keep paying to manage it.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__enforcement_vacuum_reading, compliance_tooling_vendors, beneficiary,
    organized, biographical, mobile, global).

% Build products that link or bundle GPL components and need a yes-or-no answer to ship. Counsel gives them risk ranges; they either release more than they believe is required or bet on never being contacted. The cost of clarity is large relative to their size, and they cannot negotiate with an enforcement organization from a position of strength.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__enforcement_vacuum_reading, embedded_product_startups, payer,
    moderate, biographical, constrained, global).

% Buy devices that contain GPL code. The license promises them access to source; what they receive is a notice and a written offer, and the source they can request is rarely buildable. They have no practical standing to enforce anything and no way to know what was withheld.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__enforcement_vacuum_reading, downstream_device_owners, payer,
    powerless, biographical, trapped, global).
narrative_ontology:stakeholder_secondary_role(gpl_copyleft_scope__enforcement_vacuum_reading, downstream_device_owners, excluded).

% Hold copyright in small GPL projects and do compliance work in their spare time. They receive requests from companies and from enforcement organizations, have no legal budget, and are the ones who must decide whether to push back. Their interests are not represented in negotiations between large vendors and enforcement organizations.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__enforcement_vacuum_reading, independent_maintainers, payer,
    powerless, biographical, constrained, global).

% Need source access to audit embedded devices and would argue that the scope question is a safety question, not only a freedom question. They are not parties to license negotiations or to litigation, and their findings rarely enter the compliance record that vendors produce.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__enforcement_vacuum_reading, security_researchers, excluded,
    moderate, biographical, constrained, global).

% Have addressed peripheral GPL questions, such as enforceability as a copyright condition, antitrust, and whether the license is a contract, without reaching whether dynamic linking creates a derivative work. Standing, settlement, and the expense of appellate litigation keep the scope question from arriving in a clean posture; their silence is what the other seats' strategies are built around.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__enforcement_vacuum_reading, us_federal_appellate_courts, observer,
    institutional, generational, analytical, national).

% Have adjudicated GPL disputes in Germany and France, including enforceability and linking-adjacent questions, under procedural rules that differ from US practice and without binding effect in the US. They supply persuasive authority that the communities with enforcement capacity cite selectively.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__enforcement_vacuum_reading, european_civil_law_courts, observer,
    institutional, generational, analytical, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gpl_copyleft_scope__enforcement_vacuum_reading, commercial_gpl_consolidators).
narrative_ontology:fixing_cost_class(gpl_copyleft_scope__enforcement_vacuum_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Standardizes reciprocal obligations across a code commons so that contributions can flow between projects without per-project negotiation: the license text works as a shared protocol specifying what recipients may do with derivative works.
% TRANSFER_FUNCTION: Moves source code and modification rights from contributors to recipients; under unresolved scope it also moves compliance risk and legal cost from large adopters to smaller vendors, maintainers, and end users, and moves enforcement labor onto donor-funded organizations.
% ABSENT_VOICES: Device owners who never receive buildable source, maintainers without legal budgets, security researchers who need source to audit hardware, and developers outside the jurisdiction whose courts are silent. They would argue that reciprocity is not being delivered, but they are not parties to the negotiations that set de facto compliance norms.
% DISAPPEARANCE_RATIONALE: The kernel, the toolchain, and thousands of projects would have to relicense or restructure; compliance programs and the tooling market built around them would lose their object; the FSF and Conservancy would lose their reason for existence; and the commons would fragment into permissive and proprietary zones or be reconstituted under a different text. Every seat is organized around this license.
% FOUNDING_PROBLEM: Prevent free-riding on a shared code commons while preserving recipients' freedom to use, study, modify, and share: reciprocity at scale without per-project negotiation.
% FOUNDING_PROBLEM_CORROBORATION: The FSF and Conservancy attest the problem is live, citing locked devices and withheld source. Industry compliance bodies and vendors attest it is largely solved through process compliance rather than litigation. No court attests either. The independent corroboration that exists is the persistence of non-compliant devices found by auditors, which supports the live reading on the user-freedom axis and the solved reading on the vendor-reciprocity axis.
narrative_ontology:disappearance_verdict(gpl_copyleft_scope__enforcement_vacuum_reading, world_rearranges).
narrative_ontology:founding_problem_status(gpl_copyleft_scope__enforcement_vacuum_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gpl_copyleft_scope__enforcement_vacuum_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gpl_copyleft_scope__enforcement_vacuum_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gpl_copyleft_scope__enforcement_vacuum_reading, 0.28, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gpl_copyleft_scope__enforcement_vacuum_reading_tests).
:- end_tests(gpl_copyleft_scope__enforcement_vacuum_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are independent authored facts. The claimed type is tangled_rope because the license genuinely coordinates a commons while distributing cost asymmetrically. Extractiveness is 0.28: the transfer the license actually enforces is small relative to the value pooled, and the extraction is the uncertainty premium plus the reciprocity value large adopters retain. Suppression is 0.22: participation is voluntary and alternatives (permissive, proprietary, dual-licensed) are cheap, so coercion is contractual and rarely exercised; the suppression series dips at T=22 as enforcement capacity decentralized, then rises with institutional litigation. Theater is 0.48: notices, boilerplate headers, scanner output, and written offers nobody can build from are a growing share of compliance activity. Accessibility collapse is 0.30 because alternatives remain real; resistance is 0.42 because vendors re-architect around the boundary (user-space drivers, replacement libc, loadable modules) and push permissive relicensing. All series share one time grid, so no metric is silently backfilled at an earlier time point. Receipt: the gains of the vacuum land with commercial_gpl_consolidators, which retains the reciprocity value; fixing is prohibitive because no party with standing has both the incentive and the resources to litigate the linking question to judgment, and the parties best able to litigate benefit from leaving it unresolved.
 *
 * PERSPECTIVAL GAP:
 *   From the FSF's seat the arrangement is a coordination promise being eroded by non-enforcement; from a consolidator's seat it is a compliance cost with a low probability of consequence; from a startup's seat it is a risk premium priced by lawyers who cannot give a yes-or-no answer; from a device owner's seat it is a license that never delivers anything usable. The engine computes these per-seat divergences from power and exit data; the authored claim does not adjudicate which seat is right.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary seats (linux_kernel_community, commercial_gpl_consolidators, compliance_tooling_vendors) sit toward the beneficiary end: the arrangement subsidizes them, most sharply for consolidators, which have mobile exit and can absorb risk. Payer seats sit toward the target end: downstream_device_owners are trapped, embedded_product_startups and independent_maintainers are constrained, and none can set the compliance terms. The FSF and Conservancy are agenda setters with partial exposure: they set interpretation but cannot recover enforcement costs, so their derived directionality should land mid-range. The courts are analytical seats that neither collect nor pay. No explicit override is authored because the beneficiary/victim declarations plus exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The vacuum invites two misreadings: pure coordination (everyone shares the standard, so extraction is merely transaction cost) or pure extraction (the freedom rhetoric is cover for vendor capture). Tangled rope holds both and forces the corpus to keep the evidence for each. Mandatrophy is live: the founding reciprocity problem is plausibly dead for large vendors whose compliance programs satisfy the letter, while the user-freedom problem remains live. The R5 status is authored as contested rather than dead, so the mismatch consumer should not fire a zombie flag; if corroboration later showed the reciprocity problem dead while the arrangement persists for defensive and market reasons, the honest drift would be toward piton, and if extraction concentrated while the freedom justification persisted, toward snare.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading (enforcement_vacuum_reading) of the gpl_copyleft_scope kernel: does the operative scope of the GPL''s derivative-work clause live in the text, or in the enforcement capacity of whichever interpretive community is present?',
    'A definitive appellate holding on dynamic linking, or a comparative study of outcomes across FSF-aligned projects and industry-dominated ecosystems operating under the same license text.',
    'If the text determines scope, this reading collapses into strong_copyleft_reading or narrow_scope_reading and its uncertainty premium disappears; if enforcement capacity determines scope, the sibling readings describe local equilibria rather than the constraint itself.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'One reading of the gpl_copyleft_scope kernel; sibling readings would relocate the derivative-work boundary and the beneficiary/victim set.').

omega_variable(
    precedent_collapse_direction,
    'If a US appellate court decides whether dynamic linking creates a derivative work, which way would the vacuum collapse?',
    'Track the next appellate decision and the reactions of the compliance industry, the FSF, and commercial adopters.',
    'A broad-scope holding raises effective extraction for proprietary module vendors and converts their exit from mobile to trapped; a narrow-scope holding lowers extraction for commercial consolidators and turns the FSF''s interpretation into one position among many.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(precedent_collapse_direction, empirical, 'Direction the vacuum would collapse if adjudicated.').

omega_variable(
    enforcement_capacity_vs_text,
    'In a specific dispute, is the operative outcome determined by the license text or by which community can enforce it?',
    'Compare outcomes across contexts: FSF-aligned projects where Conservancy litigation is possible versus industry-dominated ecosystems where compliance programs and cross-licensing set norms, and across jurisdictions (US versus German and French civil litigation).',
    'If capacity dominates, the same text yields different effective constraints per context, and the analysis must be decomposed per interpretive community rather than per license.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_capacity_vs_text, empirical, 'Whether text or enforcement capacity fixes operative meaning.').

omega_variable(
    pluralism_benign_or_regressive,
    'Is licensed pluralism a stable low-friction equilibrium, or a redistribution of risk from large adopters to small vendors and end users?',
    'Measure the distribution of compliance costs and enforcement outcomes by adopter size, and assess how often downstream users actually receive maintainable source.',
    'If benign, the constraint is near pure coordination and the extraction is a transaction cost; if regressive, it is a low-extraction hybrid trending toward extraction for the smallest seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(pluralism_benign_or_regressive, preference, 'Whether the vacuum is efficient flexibility or regressive risk allocation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gpl_copyleft_scope__enforcement_vacuum_reading, 0, 34).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gpl__tr_t0, gpl_copyleft_scope__enforcement_vacuum_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(gpl__tr_t6, gpl_copyleft_scope__enforcement_vacuum_reading, theater_ratio, 6, 0.22).
narrative_ontology:measurement(gpl__tr_t12, gpl_copyleft_scope__enforcement_vacuum_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(gpl__tr_t17, gpl_copyleft_scope__enforcement_vacuum_reading, theater_ratio, 17, 0.36).
narrative_ontology:measurement(gpl__tr_t22, gpl_copyleft_scope__enforcement_vacuum_reading, theater_ratio, 22, 0.42).
narrative_ontology:measurement(gpl__tr_t27, gpl_copyleft_scope__enforcement_vacuum_reading, theater_ratio, 27, 0.46).
narrative_ontology:measurement(gpl__tr_t34, gpl_copyleft_scope__enforcement_vacuum_reading, theater_ratio, 34, 0.48).

% Extraction over time
narrative_ontology:measurement(gpl__be_t0, gpl_copyleft_scope__enforcement_vacuum_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(gpl__be_t6, gpl_copyleft_scope__enforcement_vacuum_reading, base_extractiveness, 6, 0.14).
narrative_ontology:measurement(gpl__be_t12, gpl_copyleft_scope__enforcement_vacuum_reading, base_extractiveness, 12, 0.18).
narrative_ontology:measurement(gpl__be_t17, gpl_copyleft_scope__enforcement_vacuum_reading, base_extractiveness, 17, 0.21).
narrative_ontology:measurement(gpl__be_t22, gpl_copyleft_scope__enforcement_vacuum_reading, base_extractiveness, 22, 0.24).
narrative_ontology:measurement(gpl__be_t27, gpl_copyleft_scope__enforcement_vacuum_reading, base_extractiveness, 27, 0.26).
narrative_ontology:measurement(gpl__be_t34, gpl_copyleft_scope__enforcement_vacuum_reading, base_extractiveness, 34, 0.28).

% Suppression requirement over time
narrative_ontology:measurement(gpl__su_t0, gpl_copyleft_scope__enforcement_vacuum_reading, suppression_requirement, 0, 0.05).
narrative_ontology:measurement(gpl__su_t6, gpl_copyleft_scope__enforcement_vacuum_reading, suppression_requirement, 6, 0.1).
narrative_ontology:measurement(gpl__su_t12, gpl_copyleft_scope__enforcement_vacuum_reading, suppression_requirement, 12, 0.16).
narrative_ontology:measurement(gpl__su_t17, gpl_copyleft_scope__enforcement_vacuum_reading, suppression_requirement, 17, 0.2).
narrative_ontology:measurement(gpl__su_t22, gpl_copyleft_scope__enforcement_vacuum_reading, suppression_requirement, 22, 0.18).
narrative_ontology:measurement(gpl__su_t27, gpl_copyleft_scope__enforcement_vacuum_reading, suppression_requirement, 27, 0.21).
narrative_ontology:measurement(gpl__su_t34, gpl_copyleft_scope__enforcement_vacuum_reading, suppression_requirement, 34, 0.22).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gpl_copyleft_scope__enforcement_vacuum_reading, information_standard).
narrative_ontology:affects_constraint(gpl_copyleft_scope__enforcement_vacuum_reading, gpl_copyleft_scope__strong_copyleft_reading).
narrative_ontology:affects_constraint(gpl_copyleft_scope__enforcement_vacuum_reading, gpl_copyleft_scope__narrow_scope_reading).

% DUAL FORMULATION NOTE:
% Constraint family over the single GPL derivative-work kernel. The enforcement-vacuum reading models the arrangement produced by the absence of adjudication (low extractiveness, plural interpretive authority); the strong-copyleft reading models the FSF's broad boundary; the narrow-scope reading models the traditional copyright boundary. They are separate stories because their extractiveness, beneficiary sets, and authority structures differ: a court ruling would not re-measure this constraint, it would replace it with one of its siblings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
