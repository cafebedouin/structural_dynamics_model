% ============================================================================
% CONSTRAINT STORY: article_27_veto_power__sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article_27_veto_power__sovereignty_reading, []).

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
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: article_27_veto_power__sovereignty_reading
 *   human_readable: P5 Veto as Westphalian Consent Requirement
 *   domain: international_relations/institutional_design/constitutional_law
 *
 * SUMMARY:
 *   Article 27(3) of the UN Charter requires the concurring votes of all five
 *   permanent members for any substantive Security Council decision. This
 *   story is the sovereignty reading of that kernel: the veto is the
 *   Charter's expression of the Westphalian consent principle -- no state can
 *   be bound by international law without its consent -- applied to the
 *   states whose enforcement capacity reaches globally. On this reading the
 *   veto is a mountain: it would persist regardless of who defended it,
 *   because any institution empowered to compel a great power would face the
 *   same resistance. The reading authors a low epsilon, a high accessibility
 *   collapse, and no beneficiary/victim transfer: the differential protection
 *   the P5 enjoy is attributed to capability, not to a rent the rule
 *   collects. That attribution is exactly what the omega variables hold open.
 *
 * KEY AGENTS:
 *   - permanent_five_members: agenda-setter seat (institutional/arbitrage) -- hold the consent requirement
 *   - elected_security_council_members: cost-bearing excluded seat (moderate/constrained) -- two-year terms, no veto
 *   - general_assembly_membership: excluded seat (organized/constrained) -- voice without authorization
 *   - populations_in_zones_of_blocked_enforcement: cost-bearing seat (powerless/trapped) -- consequences of non-authorization
 *   - international_law_scholarship: analytical observer (analytical/analytical) -- interprets the veto's legal character
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article_27_veto_power__sovereignty_reading, 0.18).
domain_priors:suppression_score(article_27_veto_power__sovereignty_reading, 0.32).
domain_priors:theater_ratio(article_27_veto_power__sovereignty_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article_27_veto_power__sovereignty_reading, extractiveness, 0.18).
narrative_ontology:constraint_metric(article_27_veto_power__sovereignty_reading, suppression_requirement, 0.32).
narrative_ontology:constraint_metric(article_27_veto_power__sovereignty_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article_27_veto_power__sovereignty_reading, accessibility_collapse, 0.84).
narrative_ontology:constraint_metric(article_27_veto_power__sovereignty_reading, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article_27_veto_power__sovereignty_reading, mountain).
narrative_ontology:human_readable(article_27_veto_power__sovereignty_reading, "P5 Veto as Westphalian Consent Requirement").
narrative_ontology:topic_domain(article_27_veto_power__sovereignty_reading, "international_relations/institutional_design/constitutional_law").

domain_priors:emerges_naturally(article_27_veto_power__sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article_27_veto_power__sovereignty_reading, '36535f81-6622-4dc1-8004-40f5f1cf4a23').
narrative_ontology:cs_kernel_codification('36535f81-6622-4dc1-8004-40f5f1cf4a23', fixed_text).
narrative_ontology:cs_authority_grounding('36535f81-6622-4dc1-8004-40f5f1cf4a23', lineage).
narrative_ontology:cs_interpretation_layer_present('36535f81-6622-4dc1-8004-40f5f1cf4a23').
narrative_ontology:cs_reading_relation('36535f81-6622-4dc1-8004-40f5f1cf4a23', article_27_veto_power__coordination_reading, coexists_with).
narrative_ontology:cs_reading_relation('36535f81-6622-4dc1-8004-40f5f1cf4a23', article_27_veto_power__oligopoly_reading, influences).
narrative_ontology:cs_axiom('36535f81-6622-4dc1-8004-40f5f1cf4a23', foundational, sovereign_consent_grounds_legal_obligation).
narrative_ontology:cs_axiom_status(sovereign_consent_grounds_legal_obligation, holdable).
narrative_ontology:cs_axiom_grounding('36535f81-6622-4dc1-8004-40f5f1cf4a23', sovereign_consent_grounds_legal_obligation, deontological).
narrative_ontology:cs_axiom('36535f81-6622-4dc1-8004-40f5f1cf4a23', foundational, enforcement_capacity_determines_legal_reach).
narrative_ontology:cs_axiom_status(enforcement_capacity_determines_legal_reach, holdable).
narrative_ontology:cs_axiom_grounding('36535f81-6622-4dc1-8004-40f5f1cf4a23', enforcement_capacity_determines_legal_reach, empirically_contingent).
narrative_ontology:cs_reference_frame('36535f81-6622-4dc1-8004-40f5f1cf4a23', charter_consent_framework).
narrative_ontology:cs_drift_state('36535f81-6622-4dc1-8004-40f5f1cf4a23', contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('36535f81-6622-4dc1-8004-40f5f1cf4a23', '').
narrative_ontology:cs_kernel_id(article_27_veto_power__sovereignty_reading, article_27_veto_power).

% --- Structural relationships ---
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(article_27_veto_power__sovereignty_reading, elected_security_council_members).
narrative_ontology:constraint_victim(article_27_veto_power__sovereignty_reading, populations_in_zones_of_blocked_enforcement).
narrative_ontology:constraint_vindicates(article_27_veto_power__sovereignty_reading, westphalian_consent_principle).
narrative_ontology:constraint_vindicates(article_27_veto_power__sovereignty_reading, great_power_unanimity_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the veto over every substantive Security Council resolution. On this reading they exercise the sovereign consent requirement: no obligation can be imposed on a state that retains the enforcement capacity to resist it. They can also act outside the Council when a resolution is unavailable, so the veto costs them little and preserves legal shielding, agenda control, and the ability to protect clients. Leaving the Charter is not a live option; it would surrender legal standing they otherwise use.
narrative_ontology:constraint_stakeholder(article_27_veto_power__sovereignty_reading, permanent_five_members, agenda_setter,
    institutional, generational, arbitrage, global).

% Sit for two-year terms, draft and negotiate resolutions, chair sanctions committees, and supply the votes needed to authorize anything. They cannot veto, and their initiatives can be terminated by one permanent member's negative vote. Their exit is constrained by their terms and by the value of Council membership; their leverage is persuasion, sequencing, and going public.
narrative_ontology:constraint_stakeholder(article_27_veto_power__sovereignty_reading, elected_security_council_members, payer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(article_27_veto_power__sovereignty_reading, elected_security_council_members, excluded).

% Meet in the General Assembly, one vote per state, where resolutions are non-binding. They can pass resolutions, request advisory opinions, and invoke the Uniting for Peace route, but none of these authorizes enforcement. They are excluded from the veto by design; withdrawal from the UN is available in law but is not a serious option for most states.
narrative_ontology:constraint_stakeholder(article_27_veto_power__sovereignty_reading, general_assembly_membership, excluded,
    organized, generational, constrained, global).

% Live where Council action is blocked or diluted: civilians in Ukraine, Syria, Gaza, Sudan, and other affected zones. They have no standing in the Council's procedure and bear the consequences of non-authorization: prolonged fighting, restricted humanitarian access, no enforcement remedy. Their exit is to flee, which most cannot do.
narrative_ontology:constraint_stakeholder(article_27_veto_power__sovereignty_reading, populations_in_zones_of_blocked_enforcement, payer,
    powerless, immediate, trapped, local).

% Studies the veto's legal character and legitimacy: whether Article 27(3) is a procedural rule, an expression of sovereign equality, or a privilege that defeats the Charter's purposes. Produces the arguments the other seats borrow, but has no vote and no enforcement capacity.
narrative_ontology:constraint_stakeholder(article_27_veto_power__sovereignty_reading, international_law_scholarship, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article_27_veto_power__sovereignty_reading, diffuse).
narrative_ontology:fixing_cost_class(article_27_veto_power__sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a decision procedure that keeps the states with the greatest enforcement capacity inside the collective security system: no binding enforcement is authorized against a permanent member without its concurrence, so the Council cannot become an instrument against a great power.
% TRANSFER_FUNCTION: Moves authority to authorize enforcement from a Council majority to each permanent member, and moves the cost of non-authorization onto the populations in affected zones and onto the elected members who carry mandates they cannot authorize. No material transfer to the P5 beyond legal shielding of their own action.
% ABSENT_VOICES: Populations in zones of blocked enforcement and the great majority of member states without permanent seats would object; they are present only as subjects of the Council's agenda or as non-binding voices in the General Assembly.
% DISAPPEARANCE_RATIONALE: If Article 27(3) vanished overnight, the Council could authorize enforcement by majority and great powers would face complying, ignoring, or leaving. Legal form would rearrange immediately; whether outcomes would change is disputed: this reading holds enforcement would still require great-power cooperation, so the change would be on paper, while excluded seats hold that authorization itself shifts legitimacy and options.
% FOUNDING_PROBLEM: How to make a universal security organization that great powers with enforcement capacity will join and remain in, when no external power can compel them.
% FOUNDING_PROBLEM_CORROBORATION: Attested by the San Francisco record (the great-power unanimity requirement was insisted on by the US and USSR), by the failure of the Military Staff Committee and the League's great-power exits, and by realist and institutionalist scholarship outside the P5 governments; the P5 governments themselves attest it whenever they justify veto use.
narrative_ontology:disappearance_verdict(article_27_veto_power__sovereignty_reading, contested).
narrative_ontology:founding_problem_status(article_27_veto_power__sovereignty_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article_27_veto_power__sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article_27_veto_power__sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article_27_veto_power__sovereignty_reading, 0.18, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article_27_veto_power__sovereignty_reading_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(article_27_veto_power__sovereignty_reading, ExtMetricName, E),
    domain_priors:suppression_score(article_27_veto_power__sovereignty_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(article_27_veto_power__sovereignty_reading),
    narrative_ontology:constraint_metric(article_27_veto_power__sovereignty_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(article_27_veto_power__sovereignty_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(article_27_veto_power__sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Epsilon (0.18) is the residual extraction visible even on the reading's own account: blocked authorization imposes unevenly distributed costs. It rises with the salience of blocked enforcement (Syria 2011, Ukraine 2022, Gaza 2023-25) and falls during cooperative moments (1991). Suppression (0.32) is the foreclosure of the alternative decision path rather than coercion: the veto is legal authority backed by the Charter and by P5 capabilities. Theater (0.22) rises as public Council activity -- statements, consultations, presidential notes -- substitutes for operative decisions. Accessibility collapse (0.84) is high because a binding majoritarian Council is not an available alternative once enforcement capacity is understood. Resistance (0.38) reflects reform pressure (Security Council reform, the veto initiative, the ACT group), which has not altered the consent requirement. The temporal grid is shared: base_extractiveness and theater_ratio are both authored at every time point.
 *
 * PERSPECTIVAL GAP:
 *   The P5 seat sees the veto as a condition of participation and a legal shield; the elected-member seat sees two years of work converted into a vetoable package; the affected-population seat sees impunity. The engine computes per-seat classifications from power and exit options; this reading does not adjudicate those differences.
 *
 * DIRECTIONALITY LOGIC:
 *   No beneficiary or victim is declared. The sovereignty reading holds that the consent requirement protects sovereigns generally and that the P5's greater protection is a function of capability, not of a transfer the rule performs. The populations seat is marked payer (it bears the consequences), but no extraction target is declared, because on this reading the costs are attributable to the underlying power distribution rather than to the rule. No directionality overrides are authored.
 *
 * MANDATROPHY ANALYSIS:
 *   The kernel supports two misreadings: pure extraction (if the P5's shielding were the whole story) and pure coordination (if war prevention were). The sovereignty reading locates the function in the consent requirement. Whether the arrangement persists because of that function or because its architects benefit from it is the classification question, held open in the omegas rather than settled by the claim.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_law_vs_constructed_rule,
    'Is the P5 veto a structural necessity of enforcing law among states with unequal enforcement capacity, or a constructed privilege of the 1945 settlement that protects its architects?',
    'Comparative study of great-power institutions (Congress of Vienna, League of Nations Council, nuclear deterrence) and counterfactual analysis of majoritarian Security Council enforcement: does authorization change behavior when the target can resist?',
    'If structural, the mountain claim holds and measured extraction is an artifact of attributing the costs of anarchy to the rule; if constructed, the P5''s legal immunity is a rent and the constraint is tangled_rope or snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_law_vs_constructed_rule, conceptual, 'Whether the veto is a law of the international system or a privilege of its founders.').

omega_variable(
    p5_differential_protection,
    'Does the consent principle protect all sovereigns equally, or does the veto concentrate legal protection on the five states with global-reach enforcement capacity?',
    'Count Chapter VII authorizations and blocked resolutions by target and sponsor over the interval; compare enforcement action against P5 and non-P5 states.',
    'If protection is concentrated, the no-beneficiary framing fails and the P5 are structural beneficiaries, which the engine would register through the false-summit path; if protection tracks capability generally, the mountain reading is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(p5_differential_protection, empirical, 'Whether the veto''s protection is general to sovereignty or concentrated on the P5.').

omega_variable(
    reading_disagreement_locus,
    'Where do the sovereignty, coordination, and oligopoly readings of the article_27_veto_power kernel actually diverge: in the veto''s causal function, in who bears its costs, or only in the normative evaluation of the same facts?',
    'Compare the three readings'' epsilon values, beneficiary structures, and claimed types over the same referent (the standing Article 27(3) arrangement).',
    'If they differ only in evaluation, the readings are one constraint under three framings; if they differ in causal claims or beneficiary structure, they are distinct constraints with distinct classifications.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_disagreement_locus, conceptual, 'Locates the disagreement between sibling readings of the Article 27 veto kernel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article_27_veto_power__sovereignty_reading, 1945, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(arti_tr_t1945, article_27_veto_power__sovereignty_reading, theater_ratio, 1945, 0.06).
narrative_ontology:measurement(arti_tr_t1956, article_27_veto_power__sovereignty_reading, theater_ratio, 1956, 0.12).
narrative_ontology:measurement(arti_tr_t1971, article_27_veto_power__sovereignty_reading, theater_ratio, 1971, 0.15).
narrative_ontology:measurement(arti_tr_t1991, article_27_veto_power__sovereignty_reading, theater_ratio, 1991, 0.1).
narrative_ontology:measurement(arti_tr_t2011, article_27_veto_power__sovereignty_reading, theater_ratio, 2011, 0.18).
narrative_ontology:measurement(arti_tr_t2022, article_27_veto_power__sovereignty_reading, theater_ratio, 2022, 0.2).
narrative_ontology:measurement(arti_tr_t2025, article_27_veto_power__sovereignty_reading, theater_ratio, 2025, 0.22).

% Extraction over time
narrative_ontology:measurement(arti_be_t1945, article_27_veto_power__sovereignty_reading, base_extractiveness, 1945, 0.04).
narrative_ontology:measurement(arti_be_t1956, article_27_veto_power__sovereignty_reading, base_extractiveness, 1956, 0.08).
narrative_ontology:measurement(arti_be_t1971, article_27_veto_power__sovereignty_reading, base_extractiveness, 1971, 0.12).
narrative_ontology:measurement(arti_be_t1991, article_27_veto_power__sovereignty_reading, base_extractiveness, 1991, 0.08).
narrative_ontology:measurement(arti_be_t2011, article_27_veto_power__sovereignty_reading, base_extractiveness, 2011, 0.15).
narrative_ontology:measurement(arti_be_t2022, article_27_veto_power__sovereignty_reading, base_extractiveness, 2022, 0.17).
narrative_ontology:measurement(arti_be_t2025, article_27_veto_power__sovereignty_reading, base_extractiveness, 2025, 0.18).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(article_27_veto_power__sovereignty_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article_27_veto_power__sovereignty_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article_27_veto_power__sovereignty_reading, article_27_veto_power__coordination_reading).
narrative_ontology:affects_constraint(article_27_veto_power__sovereignty_reading, article_27_veto_power__oligopoly_reading).

% DUAL FORMULATION NOTE:
% Article 27(3) is one kernel with multiple readings. This file instantiates the sovereignty reading: the consent requirement as a structural feature. The coordination reading treats the same text as a war-prevention mechanism; the oligopoly reading treats it as entrenched oligopoly. Each reading has its own epsilon over the shared referent, per the epsilon-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
