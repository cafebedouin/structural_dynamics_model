% ============================================================================
% CONSTRAINT STORY: permissive_license_text__commons_coordination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_permissive_license_text__commons_coordination_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: permissive_license_text__commons_coordination_reading
 *   human_readable: Permissive License Text as Commons Coordination Standard
 *   domain: software_licensing/intellectual_property/technology_governance
 *
 * SUMMARY:
 *   The permissive license text (MIT, BSD, Apache-2.0 family) is a short
 *   standing grant layered over copyright: it keeps the author's copyright
 *   and gives everyone else permission to copy, modify, merge, publish, and
 *   distribute, conditioned only on keeping the notice. This story is the
 *   commons-coordination reading of the permissive_license_text kernel: it
 *   treats the text as a low-extraction coordination standard whose function
 *   is to remove per-transaction legal negotiation from reuse and to make a
 *   universal implementer pool possible. The sibling readings of the same
 *   kernel are separate constraints linked through
 *   network.affects_constraints and are not described here. Metrics are
 *   authored as descriptively true of the text's operation, independently of
 *   the rope claim.
 *
 * KEY AGENTS:
 *   - universal_implementer_pool: Primary beneficiary (moderate/mobile) â receives the standing grant, owes only attribution
 *   - downstream_commercial_integrators: Beneficiary (organized/mobile) â commercial reuse under proprietary terms
 *   - upstream_license_authors: Agenda setter (moderate/mobile) â choose and attach the terms
 *   - open_source_license_stewards: Agenda setter (institutional/constrained) â administer the canonical license vocabulary
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(permissive_license_text__commons_coordination_reading, 0.1).
domain_priors:suppression_score(permissive_license_text__commons_coordination_reading, 0.04).
domain_priors:theater_ratio(permissive_license_text__commons_coordination_reading, 0.12).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(permissive_license_text__commons_coordination_reading, extractiveness, 0.1).
narrative_ontology:constraint_metric(permissive_license_text__commons_coordination_reading, suppression_requirement, 0.04).
narrative_ontology:constraint_metric(permissive_license_text__commons_coordination_reading, theater_ratio, 0.12).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(permissive_license_text__commons_coordination_reading, accessibility_collapse, 0.1).
narrative_ontology:constraint_metric(permissive_license_text__commons_coordination_reading, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(permissive_license_text__commons_coordination_reading, rope).
narrative_ontology:human_readable(permissive_license_text__commons_coordination_reading, "Permissive License Text as Commons Coordination Standard").
narrative_ontology:topic_domain(permissive_license_text__commons_coordination_reading, "software_licensing/intellectual_property/technology_governance").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(permissive_license_text__commons_coordination_reading, '505afe65-55cd-4d50-bc95-fdf5727e46b2').
narrative_ontology:cs_kernel_codification('505afe65-55cd-4d50-bc95-fdf5727e46b2', fixed_text).
narrative_ontology:cs_authority_grounding('505afe65-55cd-4d50-bc95-fdf5727e46b2', practice).
narrative_ontology:cs_reading_relation('505afe65-55cd-4d50-bc95-fdf5727e46b2', permissive_license_text__corporate_moat_reading, coexists_with).
narrative_ontology:cs_reading_relation('505afe65-55cd-4d50-bc95-fdf5727e46b2', permissive_license_text__copyleft_counterfactual_reading, influences).
narrative_ontology:cs_axiom('505afe65-55cd-4d50-bc95-fdf5727e46b2', foundational, frictionless_reuse_is_the_primary_aim_of_licensing).
narrative_ontology:cs_axiom_status(frictionless_reuse_is_the_primary_aim_of_licensing, holdable).
narrative_ontology:cs_axiom_grounding('505afe65-55cd-4d50-bc95-fdf5727e46b2', frictionless_reuse_is_the_primary_aim_of_licensing, instrumental).
narrative_ontology:cs_axiom('505afe65-55cd-4d50-bc95-fdf5727e46b2', foundational, attribution_is_sufficient_return_to_authors).
narrative_ontology:cs_axiom_status(attribution_is_sufficient_return_to_authors, holdable).
narrative_ontology:cs_axiom_grounding('505afe65-55cd-4d50-bc95-fdf5727e46b2', attribution_is_sufficient_return_to_authors, conventional).
narrative_ontology:cs_reference_frame('505afe65-55cd-4d50-bc95-fdf5727e46b2', frictionless_reuse_norm).
narrative_ontology:cs_drift_state('505afe65-55cd-4d50-bc95-fdf5727e46b2', contemporary_platform_era, gap(practice_drift, minor, true)).
narrative_ontology:cs_created_at('505afe65-55cd-4d50-bc95-fdf5727e46b2', '').
narrative_ontology:cs_kernel_id(permissive_license_text__commons_coordination_reading, permissive_license_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(permissive_license_text__commons_coordination_reading, universal_implementer_pool).
narrative_ontology:constraint_beneficiary(permissive_license_text__commons_coordination_reading, downstream_commercial_integrators).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Anyone who reuses the code: a solo developer, a research lab, a firm. The text hands them a standing permission to copy, modify, merge, and distribute without negotiation, with no royalty owed and no further restriction imposed on their own derivative works. Attribution and the warranty disclaimer are all that flows back. They can leave for other code or other terms at any time, which is why the grant has to be attractive rather than enforced.
narrative_ontology:constraint_stakeholder(permissive_license_text__commons_coordination_reading, universal_implementer_pool, beneficiary,
    moderate, generational, mobile, global).

% Firms that fold permissively licensed components into products they ship under proprietary terms. The grant lets them do so without publishing their own code; what they owe back is the attribution notice and nothing else. They receive the same terms as every other implementer, but they have the resources to comply at scale and to press standards bodies over license vocabulary.
narrative_ontology:constraint_stakeholder(permissive_license_text__commons_coordination_reading, downstream_commercial_integrators, beneficiary,
    organized, generational, mobile, global).

% The people who attach the text to their work. They keep copyright and give away the right to exclude: they set the terms for their own releases and can choose different terms for the next one. What they get back is credit, adoption, and volunteered contributions. Their leverage is per-project, not systemic.
narrative_ontology:constraint_stakeholder(permissive_license_text__commons_coordination_reading, upstream_license_authors, agenda_setter,
    moderate, biographical, mobile, global).

% Bodies that maintain the canonical list of approved license texts and machine-readable identifiers. They own no code; they administer the vocabulary that lets an implementer recognize a permissive grant at a glance and lets compliance tooling check it automatically. Their process is slow, consensus-bound, and exposed to license-proliferation pressure from every direction.
narrative_ontology:constraint_stakeholder(permissive_license_text__commons_coordination_reading, open_source_license_stewards, agenda_setter,
    institutional, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(permissive_license_text__commons_coordination_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Removes per-transaction legal negotiation from code reuse. Copyright's default is all-rights-reserved, so every copy, merge, or redistribution across an organizational boundary would otherwise require permission. The text supplies one short, standard, machine-recognizable grant that any implementer can accept by compliance alone, so a universal pool can build on the same code without bilateral agreements.
% TRANSFER_FUNCTION: Moves permission-to-implement, and the code itself, from upstream authors to the implementer pool, and moves attribution credit back. No royalties and no reciprocal source release: the only return channel is the notice plus whatever contributions the pool volunteers.
% ABSENT_VOICES: The end user of a downstream product is never a party and never reads the terms; contributors who would want reciprocity have no standing in the text itself. Both are present in the wider licensing debate but absent from this grant, which is part of why the grant stays short enough to be read.
% DISAPPEARANCE_RATIONALE: Every project that depends on permissively licensed code would have to renegotiate or stop: the default reverts to all-rights-reserved, cross-organizational reuse slows to negotiated pace, and the compliance tooling that assumes standardized permissive terms loses its object. The pool would fragment into bilateral agreements.
% FOUNDING_PROBLEM: Default copyright makes reuse a legal transaction: without a grant, each copy or derivative across an organizational boundary needs permission, a per-project negotiation cost that scales with the number of parties.
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the beneficiary set by legal and economic scholarship on transaction costs in licensing, by standards bodies and procurement rules that mandate permissive terms for interoperability, and by the stewardship bodies that maintain the license list. Reciprocity advocates corroborate the founding problem while disputing that this text resolves it.
narrative_ontology:disappearance_verdict(permissive_license_text__commons_coordination_reading, world_rearranges).
narrative_ontology:founding_problem_status(permissive_license_text__commons_coordination_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(permissive_license_text__commons_coordination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(permissive_license_text__commons_coordination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(permissive_license_text__commons_coordination_reading, 0.1, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(permissive_license_text__commons_coordination_reading_tests).
:- end_tests(permissive_license_text__commons_coordination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Rope rather than tangled rope: the text coordinates (it lets strangers combine code without negotiation) and carries no asymmetric extraction that requires enforcement. Extractiveness of 0.10 is the residual cost of attribution compliance and notice management; suppression of 0.04 because nothing is coerced (the grant is an offer, and refusal means simply not using the code); accessibility_collapse of 0.10 because alternatives (reciprocal, proprietary, public domain) remain fully available; resistance of 0.20 because reciprocity advocates and license critics actively argue against permissive norms without obstructing the grant's operation. Theater of 0.12: some compliance activity is ritual (headers copied without understanding, identifier tags added to satisfy tooling) but the notice requirement is functional. The temporal record runs on one shared grid of six time points across the interval (early standardization to the contemporary platform era); both tracked metrics drift slowly upward as compliance infrastructure professionalizes, and the final values equal the base properties. Claim and metrics are authored independently: if the engine computes a different seat type, that divergence is the measurement.
 *
 * PERSPECTIVAL GAP:
 *   From the implementer seat the text is pure coordination: a permission with no price. From the author seat it is a gift with a small asymmetry: the author surrenders exclusion and receives credit and adoption rather than payment. From the steward seat it is administrative vocabulary, and the approval process is where the real contest lives. The engine computes these differences from the declared power and exit atoms; no seat is a target because there is no victim set.
 *
 * DIRECTIONALITY LOGIC:
 *   Both declared beneficiary groups sit near the beneficiary end (low d): they collect the grant without administering it. Upstream authors sit near symmetric: they give away exclusion rights and receive attribution and contributions. Stewards sit slightly above symmetric: they bear maintenance costs for a vocabulary others use without capturing the reuse benefit. No agent is declared a victim, so no seat sits at the full-target end; the residual extraction is spread thinly rather than concentrated.
 *
 * MANDATROPHY ANALYSIS:
 *   No mandatrophy: the founding problem (default copyright makes reuse a per-project negotiation) is live, and the text still performs the function it was written for. Theater is low, and the drift state records license proliferation around the edges rather than an atrophied core. The constraint does not persist by inertia; it persists because implementers keep choosing it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among readings of the permissive license text actually sit: in the welfare of implementers, in the distribution of value between authors and integrators, or in the reciprocity obligation the text omits?',
    'Measure contribution and derivative-value flows under permissive versus reciprocal terms; if integrators capture most downstream value while upstream contribution stagnates, the disagreement is distributive; if commons output grows with permissive adoption, it is about welfare.',
    'A distributive finding would move this reading''s extractiveness upward toward the tangled-rope region and give the reciprocal reading a victim set; a welfare finding would keep the rope classification and leave the proprietary-capture reading as a local case.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the sibling-reading disagreement for the permissive_license_text kernel.').

omega_variable(
    attribution_sufficiency,
    'Does an attribution notice constitute adequate return to upstream authors, or is it structurally insufficient as reciprocity?',
    'Track contribution-back rates and commercial value capture for a matched sample of permissively licensed projects.',
    'If attribution is insufficient, the constraint is partly extractive and the reciprocal alternative gains support; if sufficient, the rope classification holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(attribution_sufficiency, empirical, 'Whether attribution satisfies the authorial claim under permissive terms.').

omega_variable(
    friction_sensitivity_of_reuse,
    'How much does legal friction actually suppress implementation, compared with the counterfactual of negotiated or reciprocal licenses?',
    'Natural experiments where procurement or standards bodies mandate permissive terms, compared with domains relying on negotiated licenses.',
    'If reuse is insensitive to license friction, the coordination function is smaller than this reading claims and the extractiveness proportionally larger.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(friction_sensitivity_of_reuse, empirical, 'The causal size of the friction-reduction effect.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(permissive_license_text__commons_coordination_reading, 0, 35).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(perm_tr_t0, permissive_license_text__commons_coordination_reading, theater_ratio, 0, 0.03).
narrative_ontology:measurement(perm_tr_t7, permissive_license_text__commons_coordination_reading, theater_ratio, 7, 0.05).
narrative_ontology:measurement(perm_tr_t14, permissive_license_text__commons_coordination_reading, theater_ratio, 14, 0.07).
narrative_ontology:measurement(perm_tr_t21, permissive_license_text__commons_coordination_reading, theater_ratio, 21, 0.09).
narrative_ontology:measurement(perm_tr_t28, permissive_license_text__commons_coordination_reading, theater_ratio, 28, 0.11).
narrative_ontology:measurement(perm_tr_t35, permissive_license_text__commons_coordination_reading, theater_ratio, 35, 0.12).

% Extraction over time
narrative_ontology:measurement(perm_be_t0, permissive_license_text__commons_coordination_reading, base_extractiveness, 0, 0.05).
narrative_ontology:measurement(perm_be_t7, permissive_license_text__commons_coordination_reading, base_extractiveness, 7, 0.06).
narrative_ontology:measurement(perm_be_t14, permissive_license_text__commons_coordination_reading, base_extractiveness, 14, 0.08).
narrative_ontology:measurement(perm_be_t21, permissive_license_text__commons_coordination_reading, base_extractiveness, 21, 0.09).
narrative_ontology:measurement(perm_be_t28, permissive_license_text__commons_coordination_reading, base_extractiveness, 28, 0.1).
narrative_ontology:measurement(perm_be_t35, permissive_license_text__commons_coordination_reading, base_extractiveness, 35, 0.1).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(permissive_license_text__commons_coordination_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(permissive_license_text__commons_coordination_reading, information_standard).
narrative_ontology:affects_constraint(permissive_license_text__commons_coordination_reading, permissive_license_text__corporate_moat_reading).
narrative_ontology:affects_constraint(permissive_license_text__commons_coordination_reading, permissive_license_text__copyleft_counterfactual_reading).

% DUAL FORMULATION NOTE:
% The permissive_license_text kernel decomposes into three readings: commons coordination (this story), corporate moat, and copyleft counterfactual. They share the same text and differ in where they locate its costs; each is a separate invariant-extractiveness constraint linked to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
