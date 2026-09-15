% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__msun_d2
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__msun_d2, []).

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
    narrative_ontology:boltzmann_floor_override/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: salic_prohibition__sovereign_override_reading__msun_d2
 *   human_readable: Salic Prohibition as Revocable Positive Law Subject to Sovereign Legislative Authority
 *   domain: constitutional/political
 *
 * SUMMARY:
 *   The Salic prohibition, traditionally interpreted as barring female
 *   succession to certain thrones, is read here as a revocable rule of
 *   positive law subject to sovereign legislative authority. Under this
 *   reading, the prohibition persists only as long as the sovereign does not
 *   enact a contrary law (such as a Pragmatic Sanction permitting female
 *   succession), and challengers to such a sovereign act are framed as rebels
 *   against legitimate authority. The constraint thus enables dynastic
 *   continuity through sovereign discretion while carrying a sunset clause
 *   (expiry 31 December 2031 unless renewed). This reading contrasts with the
 *   immutable_mandate_reading (Salic law as divine/natural law) and the
 *   cognatic_reversion_reading (Salic law as a Frankish custom not binding on
 *   non-Frankish peoples).
 *
 * KEY AGENTS:
 *   - sovereign: powerful, biographical horizon, mobile exit — sets and administers the succession rule, can override it via legislative act
 *   - dynastic_house: institutional, generational horizon, arbitrage exit — benefits from clear succession rules and sovereign stability
 *   - noble_estates: organized, biographical horizon, constrained exit — benefit from predictability but bear costs of exclusion from succession if female lines are barred
 *   - female_line_claimants: powerless, biographical horizon, identity_locked exit — excluded from succession unless sovereign overrides the prohibition
 *   - challengers_to_sovereign_override: moderate, biographical horizon, trapped exit — attempt to enforce Salic prohibition against sovereign will, risking treason charges
 *   - legislative_body: organized, biographical horizon, mobile exit — enact succession laws but subject to sovereign veto or dissolution
 *   - foreign_powers: powerful, generational horizon, arbitrage exit — may intervene to support or oppose succession outcomes based on geopolitical interest
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__msun_d2, 0.15).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__msun_d2, 0.25).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__msun_d2, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d2, extractiveness, 0.15).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d2, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d2, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d2, accessibility_collapse, 0.85).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__msun_d2, resistance, 0.1).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__msun_d2, rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__msun_d2, "Salic Prohibition as Revocable Positive Law Subject to Sovereign Legislative Authority").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__msun_d2, "constitutional/political").

domain_priors:requires_active_enforcement(salic_prohibition__sovereign_override_reading__msun_d2).
narrative_ontology:has_sunset_clause(salic_prohibition__sovereign_override_reading__msun_d2).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__msun_d2, 'b22805fb-7f05-433d-8e69-cc27a997e8aa').
narrative_ontology:cs_kernel_codification('b22805fb-7f05-433d-8e69-cc27a997e8aa', fixed_text).
narrative_ontology:cs_authority_grounding('b22805fb-7f05-433d-8e69-cc27a997e8aa', extraction).
narrative_ontology:cs_reading_relation('b22805fb-7f05-433d-8e69-cc27a997e8aa', salic_prohibition__immutable_mandate_reading__msun_d2, influences).
narrative_ontology:cs_reading_relation('b22805fb-7f05-433d-8e69-cc27a997e8aa', salic_prohibition__cognatic_reversion_reading__msun_d2, influences).
narrative_ontology:cs_axiom('b22805fb-7f05-433d-8e69-cc27a997e8aa', foundational, sovereign_supremacy_in_successsion).
narrative_ontology:cs_axiom_status(sovereign_supremacy_in_successsion, holdable).
narrative_ontology:cs_axiom_grounding('b22805fb-7f05-433d-8e69-cc27a997e8aa', sovereign_supremacy_in_successsion, conventional).
narrative_ontology:cs_axiom('b22805fb-7f05-433d-8e69-cc27a997e8aa', foundational, revocability_of_default_rules).
narrative_ontology:cs_axiom_status(revocability_of_default_rules, holdable).
narrative_ontology:cs_axiom_grounding('b22805fb-7f05-433d-8e69-cc27a997e8aa', revocability_of_default_rules, conventional).
narrative_ontology:cs_created_at('b22805fb-7f05-433d-8e69-cc27a997e8aa', '2026-06-11T10:30:00Z').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__msun_d2, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__msun_d2, dynastic_house).
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__msun_d2, noble_estates).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__msun_d2, female_line_claimants).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__msun_d2, challengers_to_sovereign_override).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__msun_d2, male_preference_primogeniture).
narrative_ontology:constraint_vindicates(salic_prohibition__sovereign_override_reading__msun_d2, sovereign_prerogative_in_succession).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and administers succession rules; can override the Salic prohibition via legislative act (e.g., Pragmatic Sanction) to permit female succession, gaining stability and control over dynastic continuity.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d2, sovereign, agenda_setter,
    powerful, biographical, mobile, national).

% Benefits from clear succession rules and sovereign stability; accepts exclusion of female lines as a trade-off for predictability and reduced conflict over inheritance.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d2, dynastic_house, beneficiary,
    institutional, generational, arbitrage, national).

% Benefit from predictability in succession but bear indirect costs when female lines are barred, as their influence depends on marital alliances that may be excluded from inheritance.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d2, noble_estates, beneficiary,
    organized, biographical, constrained, national).

% Excluded from succession unless the sovereign overrides the prohibition; their exit is identity-locked because their dynastic identity and political aspirations are fused with the expectation of inheritance.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d2, female_line_claimants, payer,
    powerless, biographical, identity_locked, national).

% Seek to enforce the Salic prohibition against sovereign will (e.g., by refusing to recognize a female heir), risking treason charges and military suppression; their exit is trapped due to dependence on sovereign favor for political survival.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d2, challengers_to_sovereign_override, payer,
    moderate, biographical, trapped, national).

% Enacts succession laws but subject to sovereign veto or dissolution; coordinates the formal process of succession rule changes.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d2, legislative_body, agenda_setter,
    organized, biographical, mobile, national).

% May intervene to support or oppose succession outcomes based on geopolitical interest (e.g., preventing unification or securing alliances); neither directly collect nor pay from the constraint.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__msun_d2, foreign_powers, observer,
    powerful, generational, arbitrage, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(salic_prohibition__sovereign_override_reading__msun_d2, diffuse).
narrative_ontology:fixing_cost_class(salic_prohibition__sovereign_override_reading__msun_d2, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a default rule to prevent succession disputes by establishing clear inheritance norms, reducing conflict over dynastic continuity.
% TRANSFER_FUNCTION: Moves the expectation of succession from female lines to male lines unless overridden by sovereign act, shifting dynastic advantage and marital alliance value toward agnatic lineages.
% ABSENT_VOICES: Female-line claimants and their supporters would object if present, but are structurally excluded from succession councils and inheritance deliberations unless the sovereign permits their inclusion via override.
% DISAPPEARANCE_RATIONALE: If the Salic prohibition vanished overnight, succession would default to cognatic principles or become subject to constant negotiation, increasing dynastic instability and prompting sovereigns to enact new rules (e.g., absolute primogeniture) or face frequent succession crises.
% FOUNDING_PROBLEM: Early medieval Frankish kingdoms needed a clear rule to prevent inheritance splitting and fratricidal conflict over throne succession.
% FOUNDING_PROBLEM_CORROBORATION: Medieval chroniclers (e.g., Gregory of Tours) and modern historians of Merovingian succession attest the founding problem was live in the 5th–8th centuries but is no longer relevant, as later dynasties developed alternative mechanisms (e.g., elective monarchy, primogeniture with concessions) to manage succession.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__msun_d2, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__msun_d2, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__msun_d2, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__msun_d2, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__msun_d2, 0.15, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__msun_d2_tests).
:- end_tests(salic_prohibition__sovereign_override_reading__msun_d2_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.15) because the constraint's primary function is coordination: it provides a default rule that prevents succession disputes, and sovereigns can override it at relatively low political cost when needed. Suppression is moderate-low (0.25) because enforcement relies on the sovereign's authority and legislative conformity; overt resistance is rare but latent resistance exists among female-line claimants and traditionalists. Accessibility collapse is high (0.85) because, absent sovereign override, the rule functions as a near-absolute bar in practice — alternatives only exist via sovereign act. Resistance is low (0.10) because the constraint is mostly self-enforcing through legitimacy; active resistance only arises when sovereignty is contested. Theater ratio is low (0.10) because the rule's operation is largely procedural and not performative; most activity involves standard legislative succession processes rather than theatrical compliance.
 *
 * PERSPECTIVAL GAP:
 *   The sovereign experiences the constraint as a coordination tool it wields; female-line claimants experience it as an identity-locked barrier to status; challengers experience it as a trapped position where enforcing the rule risks being labeled a rebel. The engine computes this divergence from the declared structural data — beneficiaries gain low d → low/negative χ; targets gain high d → high χ.
 *
 * DIRECTIONALITY LOGIC:
 *   The sovereign and legislative body are structural beneficiaries (d near 0.0): they set the rule and can modify it, gaining stability and control. The dynastic house and noble estates are secondary beneficiaries (d ~0.2): they gain predictability but accept exclusion of female lines as a trade-off. Female-line claimants are targets (d near 0.8): they are excluded unless the sovereign acts, and their exit is identity-locked due to dynastic identity. Challengers to sovereign override are targets (d ~0.7): they seek to enforce the prohibition against sovereign will and face political suppression. Foreign powers are observers/diffuse beneficiaries (d ~0.4): they gain or lose based on alignment with succession outcomes but do not directly pay or collect.
 *
 * MANDATROPHY ANALYSIS:
 *   The Salic prohibition as revocable positive law avoids mandatrophy because its function (providing a default succession rule) remains live and its persistence depends on sovereign discretion, not inertia. The explicit sunset clause (expiry 2031) reinforces its transitional design — it is meant to be renewed or replaced, not perpetuated performatively. If the sovereign consistently renews it without substantive debate, it risks becoming a piton, but the current analysis treats the sunset clause as structurally meaningful.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    revocability_of_salic_law,
    'Is the Salic prohibition truly revocable by sovereign act, or does its persistence depend on deeper cultural or customary inertia that constrains sovereign power?',
    'Historical analysis of sovereign attempts to override Salic law: frequency of successful vs. blocked attempts, and whether failed attempts stemmed from legal limits or political cost.',
    'If revocable in practice, the constraint operates as a coordination mechanism with sovereign discretion; if effectively irrevocable despite nominal revocability, it functions as a near-mountain with extraction via political risk.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(revocability_of_salic_law, empirical, 'Whether sovereign legislative authority can reliably override Salic prohibition').

omega_variable(
    commiter_frame_kernel_contest,
    'What is the structural relationship between the sovereign_override_reading and the immutable_mandate_reading and cognatic_reversion_reading of the Salic prohibition kernel?',
    'Textual and historical analysis of founding documents, succession practices, and sovereign declarations to determine which readings are logically compatible within a single dynastic framework.',
    'Determines whether the kernel admits multiple coherent readings or if one reading logically excludes the others within any legitimate succession framework.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(commiter_frame_kernel_contest, conceptual, 'Kernel under-determination among competing readings of Salic prohibition').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__msun_d2, 0, 25).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_tr_t0, salic_prohibition__sovereign_override_reading__msun_d2, theater_ratio, 0, 0.05).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_tr_t5, salic_prohibition__sovereign_override_reading__msun_d2, theater_ratio, 5, 0.07).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_tr_t10, salic_prohibition__sovereign_override_reading__msun_d2, theater_ratio, 10, 0.09).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_tr_t15, salic_prohibition__sovereign_override_reading__msun_d2, theater_ratio, 15, 0.1).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_tr_t20, salic_prohibition__sovereign_override_reading__msun_d2, theater_ratio, 20, 0.11).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_tr_t25, salic_prohibition__sovereign_override_reading__msun_d2, theater_ratio, 25, 0.12).

% Extraction over time
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_be_t0, salic_prohibition__sovereign_override_reading__msun_d2, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_be_t5, salic_prohibition__sovereign_override_reading__msun_d2, base_extractiveness, 5, 0.12).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_be_t10, salic_prohibition__sovereign_override_reading__msun_d2, base_extractiveness, 10, 0.13).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_be_t15, salic_prohibition__sovereign_override_reading__msun_d2, base_extractiveness, 15, 0.14).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_be_t20, salic_prohibition__sovereign_override_reading__msun_d2, base_extractiveness, 20, 0.14).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_be_t25, salic_prohibition__sovereign_override_reading__msun_d2, base_extractiveness, 25, 0.15).

% Suppression requirement over time
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_su_t0, salic_prohibition__sovereign_override_reading__msun_d2, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_su_t5, salic_prohibition__sovereign_override_reading__msun_d2, suppression_requirement, 5, 0.21).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_su_t10, salic_prohibition__sovereign_override_reading__msun_d2, suppression_requirement, 10, 0.22).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_su_t15, salic_prohibition__sovereign_override_reading__msun_d2, suppression_requirement, 15, 0.23).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_su_t20, salic_prohibition__sovereign_override_reading__msun_d2, suppression_requirement, 20, 0.24).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__msun_d2_su_t25, salic_prohibition__sovereign_override_reading__msun_d2, suppression_requirement, 25, 0.25).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(salic_prohibition__sovereign_override_reading__msun_d2, resource_allocation).
narrative_ontology:boltzmann_floor_override(salic_prohibition__sovereign_override_reading__msun_d2, 0.15).
narrative_ontology:affects_constraint(salic_prohibition__sovereign_override_reading__msun_d2, salic_prohibition__immutable_mandate_reading__msun_d2).
narrative_ontology:affects_constraint(salic_prohibition__sovereign_override_reading__msun_d2, salic_prohibition__cognatic_reversion_reading__msun_d2).

% DUAL FORMULATION NOTE:
% The salic_prohibition kernel decomposes into three structurally distinct readings: this sovereign_override_reading (revocable positive law), the immutable_mandate_reading (natural/divine law), and the cognatic_reversion_reading (Frankish custom). Each reading has distinct beneficiary/victim structures, directionality profiles, and ε values. This reading influences the others by setting the baseline assumption of sovereign supremacy in succession law, which the other readings must either accommodate or reject.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
