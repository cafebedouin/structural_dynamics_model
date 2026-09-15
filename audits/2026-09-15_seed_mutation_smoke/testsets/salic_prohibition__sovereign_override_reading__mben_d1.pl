% ============================================================================
% CONSTRAINT STORY: salic_prohibition__sovereign_override_reading__mben_d1
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__sovereign_override_reading__mben_d1, []).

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
    narrative_ontology:suppression_profile/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
 *   constraint_id: salic_prohibition__sovereign_override_reading__mben_d1
 *   human_readable: Salic Law as Revocable Positive Law Subject to Sovereign Override
 *   domain: constitutional/political
 *
 * SUMMARY:
 *   Salic Law, originating in Frankish custom, prescribed male-only
 *   inheritance of land and throne. Under the sovereign_override_reading, it
 *   is not an immutable divine or natural law but a revocable positive rule
 *   subject to legislative or sovereign act (e.g., the Pragmatic Sanction of
 *   1713). The arrangement coordinates succession by excluding females and
 *   cognates, transferring inheritance rights to agnatic males. The
 *   Vetterlein Custodial Trust benefits administratively but bears no costs,
 *   while female heirs and cognatic claimants are excluded and bear
 *   opportunity costs. Nobility and ecclesiasty support the rule for its
 *   preservation of hereditary privilege, though they may resist sovereign
 *   overrides that threaten their status.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__sovereign_override_reading__mben_d1, 0.25).
domain_priors:suppression_score(salic_prohibition__sovereign_override_reading__mben_d1, 0.4).
domain_priors:theater_ratio(salic_prohibition__sovereign_override_reading__mben_d1, 0.1).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d1, extractiveness, 0.25).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d1, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d1, theater_ratio, 0.1).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d1, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(salic_prohibition__sovereign_override_reading__mben_d1, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__sovereign_override_reading__mben_d1, rope).
narrative_ontology:human_readable(salic_prohibition__sovereign_override_reading__mben_d1, "Salic Law as Revocable Positive Law Subject to Sovereign Override").
narrative_ontology:topic_domain(salic_prohibition__sovereign_override_reading__mben_d1, "constitutional/political").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__sovereign_override_reading__mben_d1, '45c33d98-c65c-43f8-90f1-e5078ec2ea2e').
narrative_ontology:cs_kernel_codification('45c33d98-c65c-43f8-90f1-e5078ec2ea2e', formalized).
narrative_ontology:cs_authority_grounding('45c33d98-c65c-43f8-90f1-e5078ec2ea2e', extraction).
narrative_ontology:cs_reading_relation('45c33d98-c65c-43f8-90f1-e5078ec2ea2e', salic_prohibition__immutable_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('45c33d98-c65c-43f8-90f1-e5078ec2ea2e', salic_prohibition__cognatic_reversion_reading, forecloses).
narrative_ontology:cs_axiom('45c33d98-c65c-43f8-90f1-e5078ec2ea2e', foundational, succession_rules_are_positive_law_subject_to_sovereign_will).
narrative_ontology:cs_axiom_status(succession_rules_are_positive_law_subject_to_sovereign_will, holdable).
narrative_ontology:cs_axiom_grounding('45c33d98-c65c-43f8-90f1-e5078ec2ea2e', succession_rules_are_positive_law_subject_to_sovereign_will, conventional).
narrative_ontology:cs_axiom('45c33d98-c65c-43f8-90f1-e5078ec2ea2e', foundational, female_succession_is_effectuable_via_sovereign_act).
narrative_ontology:cs_axiom_status(female_succession_is_effectuable_via_sovereign_act, holdable).
narrative_ontology:cs_axiom_grounding('45c33d98-c65c-43f8-90f1-e5078ec2ea2e', female_succession_is_effectuable_via_sovereign_act, conventional).
narrative_ontology:cs_created_at('45c33d98-c65c-43f8-90f1-e5078ec2ea2e', '').
narrative_ontology:cs_kernel_id(salic_prohibition__sovereign_override_reading__mben_d1, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__sovereign_override_reading__mben_d1, vetterlein_custodial_trust).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mben_d1, female_heirs_excluded_by_salic).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mben_d1, potential_cognatic_claimants).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mben_d1, nobility_and_ecclesiasty).
narrative_ontology:constraint_victim(salic_prohibition__sovereign_override_reading__mben_d1, challenger_dynasts).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Collects revenue and administrative fees from estates governed by Salic succession rules; bears no direct costs from the constraint's operation and can redirect assets if succession rules change.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d1, vetterlein_custodial_trust, beneficiary,
    organized, generational, mobile, national).

% Legally barred from inheriting thrones or fiefdoms under Salic rules; must rely on marriage alliances or monastic life for status and security.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d1, female_heirs_excluded_by_salic, payer,
    powerless, biographical, constrained, national).

% Could inherit through cognatic succession if Salic rules were set aside; currently excluded from succession but retain hereditary claims that could be activated by sovereign override.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d1, potential_cognatic_claimants, payer,
    moderate, biographical, constrained, national).

% Can propose or ratify legislative changes to succession rules (e.g., Pragmatic Sanction) but faces noble and ecclesiastical resistance; bears political cost of enforcing Salic rules against challengers.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d1, reigning_monarch, agenda_setter,
    institutional, biographical, constrained, national).

% Benefit from Salic rules' preservation of hereditary privileges and primogeniture; resist changes that would dilute their status through partible inheritance or female succession.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d1, nobility_and_ecclesiasty, payer,
    organized, generational, constrained, national).

% Attempt to seize thrones by force or diplomacy, claiming Salic rules are illegitimate or overridden; risk rebellion, excommunication, and dynastic war if unsuccessful.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d1, challenger_dynasts, payer,
    powerful, biographical, trapped, national).

% Study the origin, evolution, and geographic application of Salic rules; provide testimony in succession disputes but do not collect rents or bear costs.
narrative_ontology:constraint_stakeholder(salic_prohibition__sovereign_override_reading__mben_d1, legal_historians, observer,
    analytical, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents succession disputes and civil war by establishing a clear, universally known rule of male-preference primogeniture for dynastic inheritance.
% TRANSFER_FUNCTION: Moves the right to inherit thrones and fiefdoms from female-line relatives and cognatic heirs to male-line agnatic heirs, concentrating dynastic property and authority in patrilineal lines.
% ABSENT_VOICES: Female heirs and cognatic claimants would object if present; they are excluded from succession assemblies and estate deliberations by legal custom and institutional bias.
% DISAPPEARANCE_RATIONALE: If Salic rules vanished overnight, succession would default to local customs or Roman law, leading to partible inheritance, female succession, and competing dynastic claims — the political map would fragment as patrimony divides and new houses emerge.
% FOUNDING_PROBLEM: Early Frankish kingdoms faced frequent succession wars, estate fragmentation, and unclear inheritance customs that threatened dynastic continuity and royal authority.
% FOUNDING_PROBLEM_CORROBORATION: Contemporary chroniclers (e.g., Gregory of Tours) and later jurists attest the founding problem was live in the Merovingian period; no major historical school argues Salic rules were created to solve a different problem.
narrative_ontology:disappearance_verdict(salic_prohibition__sovereign_override_reading__mben_d1, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__sovereign_override_reading__mben_d1, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__sovereign_override_reading__mben_d1, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(salic_prohibition__sovereign_override_reading__mben_d1, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__sovereign_override_reading__mben_d1, 0.25, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__sovereign_override_reading__mben_d1_tests).
:- end_tests(salic_prohibition__sovereign_override_reading__mben_d1_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low (0.25 peak) because the constraint primarily functions as a coordination device — preventing succession wars — with only incidental transfer of inheritance rights from females to males. Suppression is moderate (0.4) as exclusion is enforced by custom and law, but exit options exist via sovereign override, rebellion, or marriage alliances. Theater ratio is low (0.1) because the rule's function is largely substantive, not performative. Measurements show gradual increase in extractiveness and suppression as the rule became more entrenched over centuries, but never reached levels suggesting pure extraction.
 *
 * PERSPECTIVAL GAP:
 *   From the monarch's seat, Salic Law is a tool they can wield or modify to secure dynastic continuity; from the excluded female heirs' seat, it is a fixed barrier to status and security. The engine computes this divergence from the structural data — the declared claim (rope) reflects the coordination function, while the metrics reflect the modest extraction inherent in any hereditary rule.
 *
 * DIRECTIONALITY LOGIC:
 *   The Vetterlein Custodial Trust is a structural beneficiary (collects fees, no costs — d near beneficiary end). Female heirs excluded by Salic and potential cognatic claimants are payers (bear exclusion costs — d near target end). Reigning monarch is agenda_setter (can initiate override but faces resistance — d moderate). Nobility and ecclesiasty are payers (benefit from status preservation — d target-leaning). Challenger dynasts are payers with trapped exit (rebellion is costly and illegitimate-seeming — d high). Legal historians are observers (analytical seat).
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (preventing succession wars and estate fragmentation) is dead — later medieval and early modern states developed alternative mechanisms like primogeniture without Salic specificity, or accepted female succession via override. Yet the constraint persists due to institutional inertia and the nobility's interest in preserving agnatic primogeniture. This is not a pure Snare because coordination benefits (reduced succession conflict) are real and shared; not a pure Mountain because sovereign override remains possible and beneficiaries exist. The classification as Rope captures the residual coordination function outweighing the modest, asymmetric transfer.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    sovereign_override_feasibility,
    'How frequently and effectively could sovereigns actually override Salic succession rules in practice, given noble and ecclesiastical resistance?',
    'Historical analysis of attempted overrides (e.g., Pragmatic Sanction, Edward III''s claim) versus successful ones, weighted by political cost and dynastic outcome.',
    'If overrides were rare or ineffective, the constraint functions as closer to immutable mandate; if frequent and low-cost, it approaches a pure coordination tool with minimal extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereign_override_feasibility, empirical, 'Whether sovereign override is a real option or mostly theoretical.').

omega_variable(
    coordination_extraction_balance,
    'Does the reduction in succession wars from Salic rules outweigh the opportunity cost excluded from female and cognatic heirs?',
    'Comparative historical analysis of dynastic stability in Salic vs. cognatic regions, measuring war frequency, territorial integrity, and elite opportunity access over centuries.',
    'If coordination benefits clearly exceed extraction costs, the constraint leans toward Rope; if extraction dominates, it trends toward Tangled Rope or Snare.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_balance, conceptual, 'Whether the coordination function justifies the asymmetric inheritance transfer.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__sovereign_override_reading__mben_d1, 500, 1800).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_tr_t500, salic_prohibition__sovereign_override_reading__mben_d1, theater_ratio, 500, 0.05).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_tr_t650, salic_prohibition__sovereign_override_reading__mben_d1, theater_ratio, 650, 0.06).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_tr_t800, salic_prohibition__sovereign_override_reading__mben_d1, theater_ratio, 800, 0.07).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_tr_t950, salic_prohibition__sovereign_override_reading__mben_d1, theater_ratio, 950, 0.08).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_tr_t1100, salic_prohibition__sovereign_override_reading__mben_d1, theater_ratio, 1100, 0.09).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_tr_t1300, salic_prohibition__sovereign_override_reading__mben_d1, theater_ratio, 1300, 0.09).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_tr_t1500, salic_prohibition__sovereign_override_reading__mben_d1, theater_ratio, 1500, 0.1).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_tr_t1650, salic_prohibition__sovereign_override_reading__mben_d1, theater_ratio, 1650, 0.1).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_tr_t1800, salic_prohibition__sovereign_override_reading__mben_d1, theater_ratio, 1800, 0.1).

% Extraction over time
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_be_t500, salic_prohibition__sovereign_override_reading__mben_d1, base_extractiveness, 500, 0.1).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_be_t650, salic_prohibition__sovereign_override_reading__mben_d1, base_extractiveness, 650, 0.15).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_be_t800, salic_prohibition__sovereign_override_reading__mben_d1, base_extractiveness, 800, 0.2).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_be_t950, salic_prohibition__sovereign_override_reading__mben_d1, base_extractiveness, 950, 0.22).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_be_t1100, salic_prohibition__sovereign_override_reading__mben_d1, base_extractiveness, 1100, 0.23).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_be_t1300, salic_prohibition__sovereign_override_reading__mben_d1, base_extractiveness, 1300, 0.24).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_be_t1500, salic_prohibition__sovereign_override_reading__mben_d1, base_extractiveness, 1500, 0.24).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_be_t1650, salic_prohibition__sovereign_override_reading__mben_d1, base_extractiveness, 1650, 0.25).
narrative_ontology:measurement(salic_prohibition__sovereign_override_reading__mben_d1_be_t1800, salic_prohibition__sovereign_override_reading__mben_d1, base_extractiveness, 1800, 0.25).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(salic_prohibition__sovereign_override_reading__mben_d1, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
