% ============================================================================
% CONSTRAINT STORY: ost_article_ii_non_appropriation__international_regime
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ost_article_ii_non_appropriation__international_regime, []).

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
 *   constraint_id: ost_article_ii_non_appropriation__international_regime
 *   human_readable: Article II Non-Appropriation Deferral to a Future International Regime
 *   domain: international_law/space_commons_governance
 *
 * SUMMARY:
 *   Article II of the Outer Space Treaty forbids national appropriation of
 *   celestial bodies 'by claim of sovereignty, by means of use or occupation,
 *   or by any other means', while Article I preserves free access and use for
 *   all states. This story is the reading that Article II does not decide
 *   whether extracted resources can become property: it remits the question
 *   to a future multilateral regime, on the model of Article XI's duty to
 *   consult and the treaty's amendment machinery, and holds that no
 *   interpretation has authority until such a regime exists. The de facto
 *   arrangement is therefore a deferral, administered on one side by national
 *   licensing statutes and on the other by a consensus-bound COPUOS process.
 *   First-mover firms operate in the resulting grey zone, and the negotiation
 *   is stalled by a zero-sum distributive dispute over whether resources will
 *   go by first possession or be shared.
 *
 * KEY AGENTS:
 *   - first_mover_resource_firms: beneficiary and risk-bearer (moderate/constrained) -- extract under national licenses without title
 *   - national_authorizing_states: de facto administrators and beneficiaries (institutional/arbitrage) -- legislate the grey zone
 *   - non_spacefaring_states_bloc: payers without exit (organized/trapped) -- hold the commons claim
 *   - copuos_legal_working_group: agenda setter by mandate (institutional/constrained) -- administers the deferral
 *   - planetary_science_community: excluded voice (moderate/constrained) -- would object on heritage grounds
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ost_article_ii_non_appropriation__international_regime, 0.48).
domain_priors:suppression_score(ost_article_ii_non_appropriation__international_regime, 0.35).
domain_priors:theater_ratio(ost_article_ii_non_appropriation__international_regime, 0.6).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__international_regime, extractiveness, 0.48).
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__international_regime, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__international_regime, theater_ratio, 0.6).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__international_regime, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(ost_article_ii_non_appropriation__international_regime, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ost_article_ii_non_appropriation__international_regime, scaffold).
narrative_ontology:human_readable(ost_article_ii_non_appropriation__international_regime, "Article II Non-Appropriation Deferral to a Future International Regime").
narrative_ontology:topic_domain(ost_article_ii_non_appropriation__international_regime, "international_law/space_commons_governance").

domain_priors:requires_active_enforcement(ost_article_ii_non_appropriation__international_regime).
narrative_ontology:has_sunset_clause(ost_article_ii_non_appropriation__international_regime).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ost_article_ii_non_appropriation__international_regime, 'f7c9d561-4e70-4cdb-8c04-dc752a5793c8').
narrative_ontology:cs_kernel_codification('f7c9d561-4e70-4cdb-8c04-dc752a5793c8', fixed_text).
narrative_ontology:cs_authority_grounding('f7c9d561-4e70-4cdb-8c04-dc752a5793c8', distributed).
narrative_ontology:cs_reading_relation('f7c9d561-4e70-4cdb-8c04-dc752a5793c8', ost_article_ii_non_appropriation__extraction_permissive, influences).
narrative_ontology:cs_reading_relation('f7c9d561-4e70-4cdb-8c04-dc752a5793c8', ost_article_ii_non_appropriation__commons_conservation, coexists_with).
narrative_ontology:cs_axiom('f7c9d561-4e70-4cdb-8c04-dc752a5793c8', foundational, no_authoritative_reading_absent_multilateral_framework).
narrative_ontology:cs_axiom_status(no_authoritative_reading_absent_multilateral_framework, holdable).
narrative_ontology:cs_axiom_grounding('f7c9d561-4e70-4cdb-8c04-dc752a5793c8', no_authoritative_reading_absent_multilateral_framework, conventional).
narrative_ontology:cs_axiom('f7c9d561-4e70-4cdb-8c04-dc752a5793c8', secondary, article_xi_consultation_binds_resource_states).
narrative_ontology:cs_axiom_status(article_xi_consultation_binds_resource_states, holdable).
narrative_ontology:cs_axiom_grounding('f7c9d561-4e70-4cdb-8c04-dc752a5793c8', article_xi_consultation_binds_resource_states, conventional).
narrative_ontology:cs_reference_frame('f7c9d561-4e70-4cdb-8c04-dc752a5793c8', deferred_multilateral_allocation_framework).
narrative_ontology:cs_drift_state('f7c9d561-4e70-4cdb-8c04-dc752a5793c8', unilateral_licensing_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('f7c9d561-4e70-4cdb-8c04-dc752a5793c8', '').
narrative_ontology:cs_kernel_id(ost_article_ii_non_appropriation__international_regime, ost_article_ii_non_appropriation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ost_article_ii_non_appropriation__international_regime, first_mover_resource_firms).
narrative_ontology:constraint_beneficiary(ost_article_ii_non_appropriation__international_regime, national_authorizing_states).
narrative_ontology:constraint_victim(ost_article_ii_non_appropriation__international_regime, non_spacefaring_states_bloc).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(ost_article_ii_non_appropriation__international_regime, first_mover_resource_firms).
narrative_ontology:constraint_vindicates(ost_article_ii_non_appropriation__international_regime, celestial_sovereignty_prohibition).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Prospect and intend to extract water ice, metals, and regolith volatiles under national licenses. The deferral helps them: no multilateral rule blocks the taking, no title regime charges for it, and investors price the option. It also hurts them: no authority confirms their title, a future regime could recharacterize what they hold, and capital carries a legal discount. They cannot operate without a state's authorization, and no authorizing state can give them title good against the treaty as a whole.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__international_regime, first_mover_resource_firms, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(ost_article_ii_non_appropriation__international_regime, first_mover_resource_firms, payer).

% Enact resource-property statutes and assert that Article II bars only sovereign claims, not private ownership of what is extracted. By legislating while the multilateral question is open they create facts a future regime must accommodate, and they can conform to any eventual regime faster than states with no space industry. They administer the deferral in practice: the grey zone is their licensing regime.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__international_regime, national_authorizing_states, agenda_setter,
    institutional, generational, arbitrage, national).

% Hold that celestial resources are the common heritage and cannot be allocated without a benefit-sharing regime. They gain nothing from the deferral: they cannot extract, and each year of ambiguity lets first movers convert the commons into possession. Leaving the treaty would forfeit the only legal basis for their claim, and in a consensus process their negotiators are outlasted and outresourced.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__international_regime, non_spacefaring_states_bloc, payer,
    organized, generational, trapped, global).

% Convenes states on the legal aspects of space resource activities under a consensus mandate. It administers the deferral: it produces definitions, work plans, and conference text, while any binding outcome requires agreement among states with opposed distributive interests. Its mandate is the nearest thing the deferral has to a sunset date.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__international_regime, copuos_legal_working_group, agenda_setter,
    institutional, generational, constrained, global).

% Would object that extraction disturbs scientifically unique sites: permanently shadowed craters, volatile deposits that record solar history, and surfaces preserved for sample return. They can publish and advise, but they grant no licenses and hold no seat where authorizations are issued; heritage protection is not in the working group's mandate.
narrative_ontology:constraint_stakeholder(ost_article_ii_non_appropriation__international_regime, planetary_science_community, excluded,
    moderate, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ost_article_ii_non_appropriation__international_regime, first_mover_resource_firms).
narrative_ontology:fixing_cost_class(ost_article_ii_non_appropriation__international_regime, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps one commons regime intact while allocation is unresolved: it preserves freedom of exploration and use for every party, prevents any state from converting celestial bodies into sovereign territory, and holds open the possibility that a future regime will allocate resources by rule rather than by possession.
% TRANSFER_FUNCTION: Moves the option value of celestial resources from the undifferentiated commons to whoever can act first under national authorization. No title is formally transferred; what moves is de facto access, and with it the bargaining position that a future regime will have to accommodate.
% ABSENT_VOICES: Non-spacefaring states are formally present in the working group but absent from the licensing decisions that set the facts; planetary science and heritage interests have no seat at the authorization table; future generations cannot be represented in a consensus process that discounts them to zero.
% DISAPPEARANCE_RATIONALE: If the deferral vanished overnight, either a permissive title regime or a prohibition would govern. Authorizing states would have to conform or denounce, firms' valuations would reprice immediately, and the COPUOS process would lose its agenda. The ambiguity is load-bearing: it is what lets extraction proceed while the commons claim stays formally intact.
% FOUNDING_PROBLEM: Prevent any sovereign territorial claim over celestial bodies while preserving free access and use for all states, in the absence of any agreed mechanism for allocating what is taken from them.
% FOUNDING_PROBLEM_CORROBORATION: The commons-claimant states and independent space-law scholarship outside the licensing states attest that the founding problem is still live and is being eroded by licensed extraction; the authorizing states and the firms they license attest that it is solved and that the deferral is working as designed. No party outside the benefiting set attests that the arrangement is functioning as intended.
narrative_ontology:disappearance_verdict(ost_article_ii_non_appropriation__international_regime, world_rearranges).
narrative_ontology:founding_problem_status(ost_article_ii_non_appropriation__international_regime, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ost_article_ii_non_appropriation__international_regime, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ost_article_ii_non_appropriation__international_regime, 'none', 1).
narrative_ontology:epsilon_provenance(ost_article_ii_non_appropriation__international_regime, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ost_article_ii_non_appropriation__international_regime_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ost_article_ii_non_appropriation__international_regime, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ost_article_ii_non_appropriation__international_regime_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The interval runs from the treaty's entry into force (t=0, 1967) to the present working-group era (t=30, 2025), roughly two years per unit, so the series reads as the life of the deferral. Extractiveness is moderate (0.48): the deferral takes nothing itself, but it leaves the taking unallocated, and the value of that permission accrues to whoever acts first. Suppression is low (0.35): no coercive machinery enforces a moratorium; the only coercion is national licensing, which conditions operations on a state's authorization, and the consultation duty is diplomatic. Theater is high (0.60): the working group produces definitions and work plans while the consensus rule guarantees no binding allocation, and decades of process have yielded no instrument. Accessibility collapse is moderate (0.45): a regime remains negotiable, but each year of licensed activity narrows what a regime could redistribute. Resistance is 0.55: the commons-claimant bloc and some spacefaring states resist the permissive practice, and the licensing states resist any moratorium. The claimed type and the metrics are authored independently; a scaffold whose theater ratio has climbed past 0.5 is exactly the kind of divergence the engine is meant to measure, not something to reconcile by hand. All three metrics are authored on one shared six-point grid so no point substitutes an end-state scalar.
 *
 * PERSPECTIVAL GAP:
 *   From the licensing states' seat the deferral is functioning coordination: they administer it, they gain from it, and they can conform to whatever regime arrives. From the commons claimants' seat the same structure is uncompensated taking without exit. From the firms' seat it is both permission and uninsurable risk. From the working group's seat it is a mandate it cannot discharge without unanimity. The engine computes these divergences from the declared power and exit positions; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The firms and the licensing states are declared beneficiaries: the firms receive the option value of extraction, the states receive regulatory advantage and strategic position. The commons-claimant bloc is the declared target: it bears the erosion of the commons claim with no ability to leave the regime producing it. The science community is excluded rather than targeted -- it neither collects nor pays under the current arrangement, but it would bear irreversible costs if extraction proceeds. The working group is an agenda setter that is itself constrained by unanimity.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the deferral is coordination or extraction, and the honest answer is that it is transitional support whose transition is not occurring. Treating it as pure extraction would erase the real coordination function: the regime does keep the Moon outside sovereign claims and does preserve free use. Treating it as pure coordination would erase the distributional fact that ambiguity transfers the commons to first movers. Declaring it a scaffold with a declared sunset keeps the transition visible as the thing being justified, while the rising theater ratio records that the justification is outliving the transition. If the working-group mandate ends without an instrument, the arrangement is better described as inertial maintenance of a consultation ritual with extraction accruing to a narrow set; if a regime ratifies possession already acquired, the deferral will have been allocation by default.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_determination,
    'Which reading of Article II do the treaty text and subsequent practice actually support: the deferral to a future regime, the extraction-permissive reading, or the commons-conservation reading?',
    'Textual and travaux preparatoires analysis of Article II and Article XI, together with a settled multilateral instrument or authoritative judicial interpretation resolving whether ''use or occupation'' reaches private ownership of extracted resources.',
    'If the permissive reading is authoritative, this constraint''s extractiveness falls sharply, since the deferral would be a clarified permission rather than an unallocated taking; if the conservation reading is authoritative, extractiveness rises sharply, since licensed extraction would be a tolerated breach of Article II.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_determination, conceptual, 'Kernel under-determination: this is one reading of ost_article_ii_non_appropriation, and the readings disagree on whether Article II reaches extracted resources.').

omega_variable(
    sunset_honored_or_theatrical,
    'Is the COPUOS working-group mandate a real sunset for the deferral, or an indefinite consultation ritual?',
    'Whether the working group''s mandate closes with an adopted instrument, a declared moratorium, or no outcome; the treaty''s amendment and review machinery provides the formal test.',
    'If no instrument emerges, the scaffold''s transition justification is exhausted and the arrangement is better described as inertial maintenance with extraction accruing to first movers; if an instrument is adopted, the deferral was genuine temporary support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sunset_honored_or_theatrical, empirical, 'Whether the deferral''s declared transition actually terminates.').

omega_variable(
    de_facto_appropriation_threshold,
    'Does extraction of a resource amount to appropriation of the site, of the deposit, or of nothing at all under Article II?',
    'Legal analysis of whether resource ownership implies exclusion of others from the location, plus any future regime text that defines the boundary.',
    'If extraction is de facto appropriation, the permissive practice is a breach and the suppression required to hold the arrangement is much higher than measured; if it is not, the deferral concerns only allocation and its extractiveness is lower.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(de_facto_appropriation_threshold, conceptual, 'The unresolved boundary between taking a resource and appropriating where it lies.').

omega_variable(
    allocation_baseline_first_possession_or_shared_benefit,
    'Should the future regime allocate celestial resources by first possession, by benefit-sharing, or by some hybrid?',
    'Multilateral negotiation; the answer depends on distributive preferences rather than on further empirical data.',
    'A first-possession baseline leaves the current extraction distribution intact and makes the deferral continuous with the eventual regime; a benefit-sharing baseline converts the arrangement into a coordinated commons and reduces the extractiveness borne by the commons-claimant bloc.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(allocation_baseline_first_possession_or_shared_benefit, preference, 'The zero-sum distributive question that stalls the regime negotiation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ost_article_ii_non_appropriation__international_regime, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ost__tr_t0, ost_article_ii_non_appropriation__international_regime, theater_ratio, 0, 0.2).
narrative_ontology:measurement(ost__tr_t6, ost_article_ii_non_appropriation__international_regime, theater_ratio, 6, 0.28).
narrative_ontology:measurement(ost__tr_t12, ost_article_ii_non_appropriation__international_regime, theater_ratio, 12, 0.34).
narrative_ontology:measurement(ost__tr_t18, ost_article_ii_non_appropriation__international_regime, theater_ratio, 18, 0.42).
narrative_ontology:measurement(ost__tr_t24, ost_article_ii_non_appropriation__international_regime, theater_ratio, 24, 0.52).
narrative_ontology:measurement(ost__tr_t30, ost_article_ii_non_appropriation__international_regime, theater_ratio, 30, 0.6).

% Extraction over time
narrative_ontology:measurement(ost__be_t0, ost_article_ii_non_appropriation__international_regime, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(ost__be_t6, ost_article_ii_non_appropriation__international_regime, base_extractiveness, 6, 0.16).
narrative_ontology:measurement(ost__be_t12, ost_article_ii_non_appropriation__international_regime, base_extractiveness, 12, 0.24).
narrative_ontology:measurement(ost__be_t18, ost_article_ii_non_appropriation__international_regime, base_extractiveness, 18, 0.33).
narrative_ontology:measurement(ost__be_t24, ost_article_ii_non_appropriation__international_regime, base_extractiveness, 24, 0.42).
narrative_ontology:measurement(ost__be_t30, ost_article_ii_non_appropriation__international_regime, base_extractiveness, 30, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(ost__su_t0, ost_article_ii_non_appropriation__international_regime, suppression_requirement, 0, 0.12).
narrative_ontology:measurement(ost__su_t6, ost_article_ii_non_appropriation__international_regime, suppression_requirement, 6, 0.17).
narrative_ontology:measurement(ost__su_t12, ost_article_ii_non_appropriation__international_regime, suppression_requirement, 12, 0.21).
narrative_ontology:measurement(ost__su_t18, ost_article_ii_non_appropriation__international_regime, suppression_requirement, 18, 0.26).
narrative_ontology:measurement(ost__su_t24, ost_article_ii_non_appropriation__international_regime, suppression_requirement, 24, 0.3).
narrative_ontology:measurement(ost__su_t30, ost_article_ii_non_appropriation__international_regime, suppression_requirement, 30, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ost_article_ii_non_appropriation__international_regime, resource_allocation).
narrative_ontology:affects_constraint(ost_article_ii_non_appropriation__international_regime, ost_article_ii_non_appropriation__extraction_permissive).
narrative_ontology:affects_constraint(ost_article_ii_non_appropriation__international_regime, ost_article_ii_non_appropriation__commons_conservation).

% DUAL FORMULATION NOTE:
% Article II non-appropriation is one kernel with three readings: this file (international_regime) holds the question open; the extraction_permissive reading closes it in favor of private ownership of extracted resources; the commons_conservation reading closes it against de facto appropriation. The readings share the sovereignty prohibition and differ on whether it reaches resources. Linked for contamination propagation: authority gained by the permissive reading lowers this reading's extraction estimate, and authority gained by the conservation reading raises it.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
