% ============================================================================
% CONSTRAINT STORY: article_27_veto_power__coordination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article_27_veto_power__coordination_reading, []).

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
 *   constraint_id: article_27_veto_power__coordination_reading
 *   human_readable: Article 27 Veto as Great-Power War-Prevention Gate
 *   domain: international_relations/institutional_design/constitutional_law
 *
 * SUMMARY:
 *   Article 27(3) of the UN Charter gives each permanent member of the
 *   Security Council a veto over substantive decisions, including decisions
 *   that would authorize enforcement action. This story is the coordination
 *   reading of that kernel: the veto is treated as the unanimity gate that
 *   keeps collective security from becoming a mechanism for compelling a
 *   nuclear-armed great power into a military confrontation it rejects. On
 *   this reading the Council's enforcement power is credible only because it
 *   cannot be turned against a great power without that power's concurrence;
 *   the price is that the Council forgoes action in exactly the cases where a
 *   great power is a party. The reading holds that the alternative
 *   (majority-driven authorization against a rejecting nuclear state) is not
 *   a better world but a path to great-power war, so the foregone enforcement
 *   is a coordination cost rather than a rent. Sibling readings of the same
 *   kernel locate the same arrangement differently: the oligopoly reading
 *   treats the discretion as entrenchment and rent extraction, the
 *   sovereignty reading treats it as the Westphalian consent principle
 *   applied to the states with global enforcement capacity. The claimed type
 *   is authored from this reading's structural argument while the metrics are
 *   authored descriptively; the engine computes the result.
 *
 * KEY AGENTS:
 *   - p5_permanent_members: agenda-setter (institutional/arbitrage) â holds the veto and administers the Charter amendment formula
 *   - non_p5_member_states: beneficiary (organized/constrained) â receives the non-excludable security benefit without a veto
 *   - un_security_council_e10: excluded (organized/constrained) â sits on the Council, drafts and votes, cannot veto
 *   - international_law_scholars: observer (analytical/analytical) â reconstructs Article 27 interpretation and produces competing readings
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article_27_veto_power__coordination_reading, 0.22).
domain_priors:suppression_score(article_27_veto_power__coordination_reading, 0.12).
domain_priors:theater_ratio(article_27_veto_power__coordination_reading, 0.2).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article_27_veto_power__coordination_reading, extractiveness, 0.22).
narrative_ontology:constraint_metric(article_27_veto_power__coordination_reading, suppression_requirement, 0.12).
narrative_ontology:constraint_metric(article_27_veto_power__coordination_reading, theater_ratio, 0.2).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article_27_veto_power__coordination_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(article_27_veto_power__coordination_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article_27_veto_power__coordination_reading, rope).
narrative_ontology:human_readable(article_27_veto_power__coordination_reading, "Article 27 Veto as Great-Power War-Prevention Gate").
narrative_ontology:topic_domain(article_27_veto_power__coordination_reading, "international_relations/institutional_design/constitutional_law").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article_27_veto_power__coordination_reading, 'c46629c2-62e9-42fc-bb58-851ca0b54ab1').
narrative_ontology:cs_kernel_codification('c46629c2-62e9-42fc-bb58-851ca0b54ab1', fixed_text).
narrative_ontology:cs_authority_grounding('c46629c2-62e9-42fc-bb58-851ca0b54ab1', lineage).
narrative_ontology:cs_interpretation_layer_present('c46629c2-62e9-42fc-bb58-851ca0b54ab1').
narrative_ontology:cs_reading_relation('c46629c2-62e9-42fc-bb58-851ca0b54ab1', article_27_veto_power__oligopoly_reading, coexists_with).
narrative_ontology:cs_reading_relation('c46629c2-62e9-42fc-bb58-851ca0b54ab1', article_27_veto_power__sovereignty_reading, influences).
narrative_ontology:cs_axiom('c46629c2-62e9-42fc-bb58-851ca0b54ab1', foundational, great_power_war_prevention_justifies_unanimity).
narrative_ontology:cs_axiom_status(great_power_war_prevention_justifies_unanimity, holdable).
narrative_ontology:cs_axiom_grounding('c46629c2-62e9-42fc-bb58-851ca0b54ab1', great_power_war_prevention_justifies_unanimity, empirically_contingent).
narrative_ontology:cs_axiom('c46629c2-62e9-42fc-bb58-851ca0b54ab1', secondary, enforcement_against_rejecting_nuclear_power_is_self_defeating).
narrative_ontology:cs_axiom_status(enforcement_against_rejecting_nuclear_power_is_self_defeating, holdable).
narrative_ontology:cs_axiom_grounding('c46629c2-62e9-42fc-bb58-851ca0b54ab1', enforcement_against_rejecting_nuclear_power_is_self_defeating, instrumental).
narrative_ontology:cs_reference_frame('c46629c2-62e9-42fc-bb58-851ca0b54ab1', great_power_unanimity_as_collective_security_precondition).
narrative_ontology:cs_drift_state('c46629c2-62e9-42fc-bb58-851ca0b54ab1', contemporary_post_cold_war_order, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('c46629c2-62e9-42fc-bb58-851ca0b54ab1', '').
narrative_ontology:cs_kernel_id(article_27_veto_power__coordination_reading, article_27_veto_power).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article_27_veto_power__coordination_reading, non_p5_member_states).
narrative_ontology:constraint_beneficiary(article_27_veto_power__coordination_reading, p5_permanent_members).
narrative_ontology:constraint_vindicates(article_27_veto_power__coordination_reading, great_power_concordance_principle).
narrative_ontology:constraint_vindicates(article_27_veto_power__coordination_reading, collective_security_non_compellability).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Five states hold a veto over substantive Security Council decisions and over Charter amendments. Each can block any resolution it judges against its security interests, and none can be compelled into a military confrontation by a Council vote. They administer the arrangement and are protected by it; they can ignore or exit the Council's authority without losing the legitimacy it confers on their other diplomacy.
narrative_ontology:constraint_stakeholder(article_27_veto_power__coordination_reading, p5_permanent_members, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(article_27_veto_power__coordination_reading, p5_permanent_members, beneficiary).

% All other UN members sit outside the veto. They receive the Council's collective-security product and the negative good of great-power war avoidance whether or not they want it. They cannot amend the Charter without P5 ratification, cannot compel the Council to act on their disputes, and leaving the UN is formally available but costly.
narrative_ontology:constraint_stakeholder(article_27_veto_power__coordination_reading, non_p5_member_states, beneficiary,
    organized, generational, constrained, global).

% Ten elected members serve two-year terms on the Council. They draft, negotiate and vote on resolutions but cannot veto, and they watch initiatives blocked by a single permanent member. Under the veto initiative they can trigger a General Assembly debate after a veto, but they cannot overturn it. They are in the room and outside the decision.
narrative_ontology:constraint_stakeholder(article_27_veto_power__coordination_reading, un_security_council_e10, excluded,
    organized, biographical, constrained, global).

% Analysts of the Charter and of Council practice reconstruct how Article 27 has been interpreted (the abstention practice, the substantive/procedural distinction) and produce competing accounts of what the veto does. They observe the structure and neither pay its costs nor collect its gains.
narrative_ontology:constraint_stakeholder(article_27_veto_power__coordination_reading, international_law_scholars, observer,
    analytical, generational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article_27_veto_power__coordination_reading, p5_permanent_members).
narrative_ontology:fixing_cost_class(article_27_veto_power__coordination_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Prevents the Security Council from adopting enforcement measures that a nuclear-armed permanent member rejects. Collective security needs a decision rule that no great power can be compelled by majority vote into a military confrontation it treats as existential; the unanimity gate supplies that rule and keeps Council authorization from becoming the trigger for great-power war.
% TRANSFER_FUNCTION: Moves decision rights over collective enforcement from the Council majority to each permanent member's consent, and withholds Council authorization in exactly the cases where the target can escalate. What flows is legitimacy and authorization, not money: the benefit of avoided escalation is non-excludable, while the cost of foregone enforcement falls on the states whose disputes are shielded by a veto.
% ABSENT_VOICES: States directly affected by vetoed action (Ukraine, Syria, Myanmar, Gaza) and the ten elected members, who sit on the Council without a veto, would argue that the same gate protects aggressors as readily as it prevents war. They are present only as excluded seats; General Assembly veto-initiative debates are the closest thing to their voice in the decision.
% DISAPPEARANCE_RATIONALE: If the veto vanished overnight, the Council could authorize enforcement against a permanent member or its ally. The affected power would either exit the Charter framework or treat the Council as an adversary coalition, and the authorization system would lose the participation of exactly the states whose forces make it real. The likely rearrangement is not world peace but a shift to coalitional enforcement outside the Council, with the collective-security chapter becoming formal rather than operative.
% FOUNDING_PROBLEM: The 1945 settlement had to reconcile a Security Council with real enforcement power against a great-power membership that would not join a body able to act against it. The unanimity gate was the price of great-power participation in collective security.
% FOUNDING_PROBLEM_CORROBORATION: Charter drafting records (the Yalta formula, the 1945 San Francisco proceedings) attest the design intent, and Cold War and post-Cold War historians attest the near-misses the gate absorbed (Korea, Cuba, Suez, the 1973 alert, Able Archer). Nuclear-strategy scholarship outside the benefiting parties attests the continued stakes. States pushing veto restraint (the ACT group, Liechtenstein's veto initiative) attest that the founding problem is felt as live while disputing that the veto is the right mechanism; some states and scholars go further and call the gate dispensable, which is the contest recorded in the war_prevention_counterfactual omega.
narrative_ontology:disappearance_verdict(article_27_veto_power__coordination_reading, world_rearranges).
narrative_ontology:founding_problem_status(article_27_veto_power__coordination_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article_27_veto_power__coordination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article_27_veto_power__coordination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article_27_veto_power__coordination_reading, 0.22, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article_27_veto_power__coordination_reading_tests).
:- end_tests(article_27_veto_power__coordination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is low-to-moderate (0.22): the arrangement imposes real costs on states whose security disputes are shielded by a veto, and it forgoes enforcement the Charter's text promises. Suppression is low (0.12): no state is coerced into membership by the veto itself; exit from the UN is formally available and alternatives (General Assembly, regional organizations, coalitions) persist. Accessibility collapse is moderate (0.35) because the constraint forecloses one path (Council authorization) while leaving others open. Resistance (0.35) comes from veto-restraint campaigns and affected states. Theater (0.20) is modest: Council deliberation is not mere ritual, but a share of its activity is performative in cases where a veto is anticipated. The temporal series sits on a single shared grid (0, 16, 32, 48, 64, 80 years from 1945) and shows a gradual rise in both extraction and theater as veto use became routine rather than exceptional and as the Council's fixed membership outlived the 1945 power distribution.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently. From the P5 seat the arrangement is protection, and the Council is a tool that must not be turned against the states that make it credible. From the elected-member seat the same Council is a chamber where drafting and negotiation are routinely nullified by five votes held by parties who are often themselves the subject of the proceeding. Non-P5 states receive the security benefit whether or not their own disputes are the ones vetoed, which is why this reading can claim a universal beneficiary class while an affected state experiences the same mechanism as a cost in its particular case. The engine computes the divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   p5_permanent_members hold institutional power, arbitrage-grade exit (they can ignore or exit the Council's authority), and are declared beneficiaries: their d sits near the beneficiary end. non_p5_member_states are declared beneficiaries too but are constrained rather than mobile (no amendment without P5 ratification, no veto), so their d is less beneficiary-side than the P5's but still below the midpoint. The elected members are excluded from the veto rather than declared beneficiaries or victims, so they fall to the power atom's fallback: they receive the Council's legitimacy product while their initiatives are blocked. No directionality overrides are declared, because the beneficiary declarations plus exit options already distinguish the seats, and an override keyed on the organized power atom would blur the elected members and the non-P5 states together.
 *
 * MANDATROPHY ANALYSIS:
 *   The 1945 mandate was great-power concordance as the precondition for collective security; the question is whether that mandate is dead and the arrangement persists only by inertia. This reading answers no: with several nuclear-armed states and a P5 whose members can no longer be coerced by one another, the problem the gate was built for is live. The R5 interview records founding_problem_status = live with disappearance_verdict = world_rearranges, so the mismatch consumer should not flag this story as a zombie. The reading's weakness is causal attribution: non-war among great powers may be produced by nuclear deterrence rather than by the veto, in which case the arrangement would be decorative for war prevention while still distributing discretion. That is recorded in the war_prevention_counterfactual omega rather than resolved here. The receipt surface records the concentration honestly: the discretion accrues to the P5 even though the benefit is non-excludable, and the cost of fixing is prohibitive because Article 108 requires P5 ratification.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the contest among the readings of article_27_veto_power actually sit: in the war-prevention function, in the distribution of discretion, or in the consent principle?',
    'Structural comparison across the three readings. The coordination reading (this story) locates the disagreement at the war-prevention counterfactual and derives epsilon from collective-action failure risk without the unanimity gate; the oligopoly_reading would relocate it to beneficiary and victim structure (P5 as beneficiaries, other states as victims) and raise epsilon; the sovereignty_reading would relocate it to the consent question and treat the veto as a consent gate rather than a war-prevention mechanism.',
    'If the oligopoly reading holds, this story''s universal beneficiary class contracts to the P5 and a victim class appears. If the sovereignty reading holds, the coordination function is consent rather than war prevention and the beneficiary set is all treaty-bound states rather than all states.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis provenance: this story is one reading of kernel article_27_veto_power (coordination_reading); the omega records what the sibling readings would change structurally.').

omega_variable(
    war_prevention_counterfactual,
    'Would great-power war have occurred without the unanimity gate, or is great-power non-war attributable to nuclear deterrence, bipolarity and alliance structure?',
    'Counterfactual analysis of Council votes that would have passed absent vetoes (Korea 1950 was possible only during the Soviet boycott; Suez 1956; the 2003 Iraq authorization debate), compared with League of Nations cases and with great-power confrontations outside the UN framework. The counterfactual is intrinsically unobservable, so the best available evidence is process-tracing of near-misses.',
    'If the veto is not causally load-bearing, epsilon rises: the arrangement would impose enforcement costs without producing the claimed benefit, moving this reading toward the oligopoly reading''s structure.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(war_prevention_counterfactual, empirical, 'Whether the unanimity gate causes great-power peace or merely accompanies it.').

omega_variable(
    affected_states_cost_incidence,
    'Do states whose security disputes are vetoed count as victims of the arrangement, or as beneficiaries of the same non-compellability principle that also protects them from selective great-power enforcement?',
    'For each case, ask whether the same state would receive enforcement authorization if the veto were removed in its particular case, or whether it would face selective enforcement by the P5 (the 1991-2003 Iraq pattern). Compare post-veto outcomes for disputes involving P5 parties (Ukraine, Gaza) with disputes not involving them (Myanmar, Syria).',
    'If affected states are worse off in their particular cases but better off in the general case, the victim question is a preference ordering over distributions rather than a structural fact, which is why this reading declares no victim class while the oligopoly reading does.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(affected_states_cost_incidence, preference, 'Whether blocked states are victims or beneficiaries of the same gate.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article_27_veto_power__coordination_reading, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(arti_tr_t0, article_27_veto_power__coordination_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(arti_tr_t16, article_27_veto_power__coordination_reading, theater_ratio, 16, 0.1).
narrative_ontology:measurement(arti_tr_t32, article_27_veto_power__coordination_reading, theater_ratio, 32, 0.12).
narrative_ontology:measurement(arti_tr_t48, article_27_veto_power__coordination_reading, theater_ratio, 48, 0.15).
narrative_ontology:measurement(arti_tr_t64, article_27_veto_power__coordination_reading, theater_ratio, 64, 0.18).
narrative_ontology:measurement(arti_tr_t80, article_27_veto_power__coordination_reading, theater_ratio, 80, 0.2).

% Extraction over time
narrative_ontology:measurement(arti_be_t0, article_27_veto_power__coordination_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(arti_be_t16, article_27_veto_power__coordination_reading, base_extractiveness, 16, 0.12).
narrative_ontology:measurement(arti_be_t32, article_27_veto_power__coordination_reading, base_extractiveness, 32, 0.15).
narrative_ontology:measurement(arti_be_t48, article_27_veto_power__coordination_reading, base_extractiveness, 48, 0.18).
narrative_ontology:measurement(arti_be_t64, article_27_veto_power__coordination_reading, base_extractiveness, 64, 0.2).
narrative_ontology:measurement(arti_be_t80, article_27_veto_power__coordination_reading, base_extractiveness, 80, 0.22).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(article_27_veto_power__coordination_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article_27_veto_power__coordination_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article_27_veto_power__coordination_reading, article_27_veto_power__oligopoly_reading).
narrative_ontology:affects_constraint(article_27_veto_power__coordination_reading, article_27_veto_power__sovereignty_reading).

% DUAL FORMULATION NOTE:
% The three stories are readings of one kernel (article_27_veto_power), not one story viewed from several angles: each has its own epsilon, beneficiary and victim structure, and claimed type, and they are linked so that legitimacy drift in one propagates to the others. This reading supplies the functional justification the oligopoly reading must overcome; the sovereignty reading supplies the consent premise this reading treats instrumentally.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
