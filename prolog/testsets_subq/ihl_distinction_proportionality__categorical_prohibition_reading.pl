% ============================================================================
% CONSTRAINT STORY: ihl_distinction_proportionality__categorical_prohibition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ihl_distinction_proportionality__categorical_prohibition_reading, []).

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
 *   constraint_id: ihl_distinction_proportionality__categorical_prohibition_reading
 *   human_readable: Categorical Martens Clause Prohibition on Autonomous Weapons
 *   domain: international_humanitarian_law/military_ethics/technology_governance
 *
 * SUMMARY:
 *   The Martens Clause keeps civilians and combatants under the protection of
 *   the principles of humanity and the dictates of public conscience in cases
 *   not covered by explicit rules. This constraint is the categorical
 *   prohibition reading of that principle for autonomous weapons: crossing
 *   the threshold of machine-decided killing violates human dignity per se,
 *   so the technology is unlawful in every case and its technical performance
 *   in distinction or proportionality is irrelevant to legality. The reading
 *   treats the clause as an autonomous source of prohibition rather than an
 *   interpretive aid. The story measures the constraint's operation in the
 *   international legal and diplomatic order of the autonomy era, where it is
 *   asserted by humanitarian coalitions and by states without autonomy
 *   capabilities, and resisted by states and firms that hold them. The claim
 *   is tangled_rope; the metrics are authored independently and describe
 *   substantial extraction, substantial suppression, rising theatrical
 *   invocation, and high resistance.
 *
 * KEY AGENTS:
 *   - states_with_advanced_autonomous_systems: primary target (powerful/constrained) - bears the prohibition's capability extraction
 *   - autonomous_weapons_industry: secondary target (powerful/mobile) - bears market restriction
 *   - states_lacking_laws_capability: primary beneficiary (organized/constrained) - gains a frozen capability distribution
 *   - anti_militarist_civil_society: beneficiary and agenda pusher (organized/mobile) - gains normative goods
 *   - civilians_under_autonomous_force: protected beneficiary, excluded seat (powerless/trapped) - bears residual risk
 *   - ihl_treaty_process_delegates: agenda setter (institutional/constrained) - administers codification
 *   - military_operators: payer (organized/constrained) - loses tactical options, gains legal clarity
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ihl_distinction_proportionality__categorical_prohibition_reading, 0.76).
domain_priors:suppression_score(ihl_distinction_proportionality__categorical_prohibition_reading, 0.68).
domain_priors:theater_ratio(ihl_distinction_proportionality__categorical_prohibition_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ihl_distinction_proportionality__categorical_prohibition_reading, extractiveness, 0.76).
narrative_ontology:constraint_metric(ihl_distinction_proportionality__categorical_prohibition_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(ihl_distinction_proportionality__categorical_prohibition_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ihl_distinction_proportionality__categorical_prohibition_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(ihl_distinction_proportionality__categorical_prohibition_reading, resistance, 0.71).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ihl_distinction_proportionality__categorical_prohibition_reading, tangled_rope).
narrative_ontology:human_readable(ihl_distinction_proportionality__categorical_prohibition_reading, "Categorical Martens Clause Prohibition on Autonomous Weapons").
narrative_ontology:topic_domain(ihl_distinction_proportionality__categorical_prohibition_reading, "international_humanitarian_law/military_ethics/technology_governance").

domain_priors:requires_active_enforcement(ihl_distinction_proportionality__categorical_prohibition_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ihl_distinction_proportionality__categorical_prohibition_reading, '4ca8eb6e-904d-483c-b9f7-2315c23fc731').
narrative_ontology:cs_kernel_codification('4ca8eb6e-904d-483c-b9f7-2315c23fc731', fixed_text).
narrative_ontology:cs_authority_grounding('4ca8eb6e-904d-483c-b9f7-2315c23fc731', practice).
narrative_ontology:cs_interpretation_layer_present('4ca8eb6e-904d-483c-b9f7-2315c23fc731').
narrative_ontology:cs_reading_relation('4ca8eb6e-904d-483c-b9f7-2315c23fc731', ihl_distinction_proportionality__human_agency_reading, influences).
narrative_ontology:cs_reading_relation('4ca8eb6e-904d-483c-b9f7-2315c23fc731', ihl_distinction_proportionality__outcomes_based_reading, forecloses).
narrative_ontology:cs_axiom('4ca8eb6e-904d-483c-b9f7-2315c23fc731', foundational, machine_decided_killing_violates_human_dignity_per_se).
narrative_ontology:cs_axiom_status(machine_decided_killing_violates_human_dignity_per_se, holdable).
narrative_ontology:cs_axiom_grounding('4ca8eb6e-904d-483c-b9f7-2315c23fc731', machine_decided_killing_violates_human_dignity_per_se, deontological).
narrative_ontology:cs_axiom('4ca8eb6e-904d-483c-b9f7-2315c23fc731', foundational, martens_clause_grounds_independent_prohibition).
narrative_ontology:cs_axiom_status(martens_clause_grounds_independent_prohibition, holdable).
narrative_ontology:cs_axiom_grounding('4ca8eb6e-904d-483c-b9f7-2315c23fc731', martens_clause_grounds_independent_prohibition, conventional).
narrative_ontology:cs_reference_frame('4ca8eb6e-904d-483c-b9f7-2315c23fc731', martens_clause_as_autonomous_prohibition).
narrative_ontology:cs_drift_state('4ca8eb6e-904d-483c-b9f7-2315c23fc731', contemporary_autonomy_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('4ca8eb6e-904d-483c-b9f7-2315c23fc731', '').
narrative_ontology:cs_kernel_id(ihl_distinction_proportionality__categorical_prohibition_reading, ihl_distinction_proportionality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ihl_distinction_proportionality__categorical_prohibition_reading, anti_militarist_civil_society).
narrative_ontology:constraint_beneficiary(ihl_distinction_proportionality__categorical_prohibition_reading, states_lacking_laws_capability).
narrative_ontology:constraint_victim(ihl_distinction_proportionality__categorical_prohibition_reading, states_with_advanced_autonomous_systems).
narrative_ontology:constraint_victim(ihl_distinction_proportionality__categorical_prohibition_reading, autonomous_weapons_industry).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(ihl_distinction_proportionality__categorical_prohibition_reading, civilians_under_autonomous_force).
narrative_ontology:constraint_victim(ihl_distinction_proportionality__categorical_prohibition_reading, military_operators).
narrative_ontology:constraint_vindicates(ihl_distinction_proportionality__categorical_prohibition_reading, martens_clause_humanity_principle).
narrative_ontology:constraint_vindicates(ihl_distinction_proportionality__categorical_prohibition_reading, human_dignity_non_instrumentalization).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% A transnational coalition of disarmament NGOs, ethicists, faith groups, and humanitarian lawyers that campaigns for a binding ban. It gains normative satisfaction and organizational purpose if the prohibition is adopted, and it does much of the public agenda-setting on the question. It holds no enforcement power of its own and can shift its campaigns to other weapons issues.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__categorical_prohibition_reading, anti_militarist_civil_society, beneficiary,
    organized, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(ihl_distinction_proportionality__categorical_prohibition_reading, anti_militarist_civil_society, agenda_setter).

% States without the industrial base or budget to field autonomous weapons. A categorical ban freezes the capability distribution where it stands and spares them the cost of competing in autonomy; they support the norm but have little leverage to enforce it and cannot easily acquire the technology if they decide to.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__categorical_prohibition_reading, states_lacking_laws_capability, beneficiary,
    organized, generational, constrained, global).

% Military powers with fielded or near-fielded autonomous systems and the industrial ecosystems to sustain them. A categorical prohibition would remove a class of capabilities and the advantage they confer; they resist binding text, interpret the norm narrowly, or decline to join. They can absorb reputational costs, so the norm constrains them without physically stopping them.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__categorical_prohibition_reading, states_with_advanced_autonomous_systems, payer,
    powerful, generational, constrained, global).

% Prime contractors and technology firms whose product lines depend on autonomy. A ban would restrict markets and research programs, and they lobby against categorical language; they can pivot product lines and jurisdictions, so the restriction falls unevenly across firms and countries.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__categorical_prohibition_reading, autonomous_weapons_industry, payer,
    powerful, generational, mobile, global).

% Populations exposed to machine-decided violence. They are the prohibition's intended beneficiaries but have no seat in the negotiations, no exit from the underlying conflicts, and no capacity to enforce the norm; their protection depends on the compliance of states that are not accountable to them.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__categorical_prohibition_reading, civilians_under_autonomous_force, beneficiary,
    powerless, immediate, trapped, global).
narrative_ontology:stakeholder_secondary_role(ihl_distinction_proportionality__categorical_prohibition_reading, civilians_under_autonomous_force, excluded).

% Diplomats and legal advisers in the CCW/GGE and UN General Assembly processes who administer the codification of the norm. Binding text in the CCW requires consensus, so a small number of advanced states can block it; the process produces language, declarations, and non-binding resolutions.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__categorical_prohibition_reading, ihl_treaty_process_delegates, agenda_setter,
    institutional, generational, constrained, global).

% Commanders and staff officers who would lose tactical options under a categorical ban but gain a clear legal line. Their exposure is biographical, in career and liability, and their exit is constrained by the chain of command; they are both restricted by the norm and protected by its clarity.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__categorical_prohibition_reading, military_operators, payer,
    organized, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ihl_distinction_proportionality__categorical_prohibition_reading, states_lacking_laws_capability).
narrative_ontology:fixing_cost_class(ihl_distinction_proportionality__categorical_prohibition_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a bright-line restraint that states can verify and agree on without case-by-case performance adjudication, protects non-combatants from machine-paced force, reduces the risk of an autonomy arms race, and gives commanders a clear legal rule.
% TRANSFER_FUNCTION: Moves military-technological option value away from the states and firms that hold autonomous systems toward the states that do not, and moves normative authority toward the humanitarian coalition; where complied with, it also shifts risk away from civilians under machine-decided force.
% ABSENT_VOICES: Civilians under machine-decided force have no vote in the CCW or General Assembly processes and are represented only indirectly by humanitarian organizations; future generations inherit the precedent; neither can enforce the norm. Capability-lacking states are present but have little procedural leverage under consensus rules.
% DISAPPEARANCE_RATIONALE: If the prohibition vanished, the legal debate would shift entirely to performance standards, procurement and deployment would accelerate, the humanitarian coalition would lose its normative anchor, and capability-lacking states would lose a relative-position argument. The rearrangement would appear in doctrine, treaty text, and deployment patterns rather than in any single institution.
% FOUNDING_PROBLEM: New weapons technologies outran explicit legal rules. The Martens Clause was adopted in 1899 to ensure that no gap in protection leaves combatants and civilians at the mercy of technological change, and AP I Article 1(2) carried it into modern IHL.
% FOUNDING_PROBLEM_CORROBORATION: The ICRC and a large group of states attest that the gap-filling problem is live for autonomy; the 1996 ICJ nuclear-weapons advisory opinion referred to the Martens Clause as part of the fabric of humanitarian protection while declining to resolve its application to nuclear weapons; states with advanced autonomous systems attest that existing distinction and proportionality rules already fill the gap and no new prohibition is needed. Historical scholarship on the 1899 drafting corroborates the gap-filling origin from outside the beneficiary set.
narrative_ontology:disappearance_verdict(ihl_distinction_proportionality__categorical_prohibition_reading, world_rearranges).
narrative_ontology:founding_problem_status(ihl_distinction_proportionality__categorical_prohibition_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ihl_distinction_proportionality__categorical_prohibition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ihl_distinction_proportionality__categorical_prohibition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ihl_distinction_proportionality__categorical_prohibition_reading, 0.76, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ihl_distinction_proportionality__categorical_prohibition_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ihl_distinction_proportionality__categorical_prohibition_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ihl_distinction_proportionality__categorical_prohibition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim and the metrics are authored independently. The claim is tangled_rope: a categorical line does genuine coordination work, since it is verifiable without case-by-case adjudication, it protects non-combatants, and it stabilizes expectations against an autonomy arms race, while distributing military advantage asymmetrically and depending on active advocacy and institutional maintenance. Extraction is high (0.76) because the norm's content removes an entire capability class from the states and firms that hold it. Suppression (0.68) is high but not physical: the technology can still be developed, and the norm works through legal and reputational pressure rather than force. Theater (0.44) is substantial because the Martens Clause is invoked constantly in diplomatic language while binding text remains absent. Accessibility collapse (0.58) is moderate because interpretive evasion, non-adherence, and non-party status remain available. Resistance (0.71) is high from the seats whose capability is at stake. The time series runs on one shared grid. Extraction and suppression-requirement rise together as the technology matures: the prohibition's stakes grow with the capability, and the effort needed to hold it grows with the stakes. The theater ratio rises more slowly, tracking the widening gap between categorical rhetoric and the absence of enforceable rules. On the receipt surface, the gains are named to the capability-lacking states because a ban freezes the distribution in their favor; fixing cost is cheap because a coalition of powerful states can block binding text under CCW consensus or decline to adhere, and the military advantage at stake is large relative to the reputational cost of evasion.
 *
 * PERSPECTIVAL GAP:
 *   From the advanced states' seat the same structure reads as a constraint imposed by have-nots and advocacy coalitions, extracting strategic advantage through moral language. From the capability-lacking states' seat it reads as a stabilizing norm that prevents a capability gap from hardening into a permanent hierarchy. From the civilians' seat it is protective but unenforceable, because their protection depends on the compliance of exactly the states that resist. The engine computes per-seat types from power and exit; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The advanced states and the industry are targets with high directionality: the norm removes capability and market, and their exit is constrained but real. The capability-lacking states and the advocacy coalition are beneficiaries with low directionality: the norm transfers relative position and normative goods to them at little cost. Civilians are beneficiaries with trapped exit: they are the norm's protected objects rather than its agents, and they carry the residual risk if it fails. The treaty process is an agenda setter that neither collects nor pays. Military operators are payers whose restriction buys legal clarity.
 *
 * MANDATROPHY ANALYSIS:
 *   The Martens Clause's founding mandate is gap-filling protection. Two misclassifications are available. Read as pure coordination, the asymmetric transfer of advantage disappears and the resistance of the advanced states looks irrational. Read as pure extraction, the genuine verification and protection function of a categorical line disappears and the reading looks like moral cover. The tangled_rope classification keeps both facts. If the binding process stays deadlocked while the rhetoric continues, the theater ratio should keep rising and the arrangement would drift toward a piton: a prohibition maintained in declarations while the technology proceeds. The current theater ratio is not yet in that range, but the trend is what to watch.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Within kernel ihl_distinction_proportionality, is the governing obligation a means-based categorical prohibition (this reading), a requirement of irreducible human agency at the point of force, or a technology-neutral outcomes standard?',
    'State practice and opinio juris over the next decade: treaty text, military manuals, court interpretation, and the recorded performance of autonomous systems in distinction and proportionality.',
    'Sibling readings instantiate different constraints over the same kernel. The categorical prohibition bans the entire technology class and has the highest extractiveness; the outcomes-based reading leaves the technology lawful where performance is adequate and concentrates extractiveness in demonstrated failures; the human-agency reading prohibits only configurations where human judgment is absent at the moment of force.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Which reading of the ihl_distinction_proportionality kernel correctly states the governing obligation.').

omega_variable(
    martens_clause_legal_status,
    'Is the Martens Clause an autonomous source of legal prohibition or only an interpretive aid for applying existing rules?',
    'Judicial and treaty-body interpretation, state opinio juris, and the drafting record of the 1899 Hague preamble and AP I Article 1(2).',
    'If it is only an interpretive aid, this reading''s extractiveness falls sharply: the categorical ban would lack an independent legal basis and the technology would be governed by distinction and proportionality alone. If autonomous, the per se prohibition stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(martens_clause_legal_status, conceptual, 'Legal status of the Martens Clause as independent prohibition or interpretive aid.').

omega_variable(
    public_conscience_content,
    'What do the dictates of public conscience require for autonomous weapons: total prohibition, meaningful human control, or transparent regulation?',
    'Deliberative opinion evidence, UN General Assembly voting patterns, and the stated positions of humanitarian organizations and affected populations.',
    'If public conscience requires only human control or regulation, the categorical reading overstates extractiveness and the human-agency reading better fits the norm''s content; if it requires total prohibition, this reading is confirmed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(public_conscience_content, preference, 'Whether public conscience supports categorical prohibition or a weaker standard.').

omega_variable(
    dignity_threshold_human_control,
    'Does meaningful human control over the decision to use force cure the claimed dignity violation, or does the autonomy of the engagement decision itself constitute it?',
    'Normative analysis of human dignity in IHL, combined with empirical study of where human control is actually exercised in fielded systems.',
    'If human control cures the violation, the human-agency reading is the correct constraint and the categorical reading overstates its extraction; if not, the per se claim holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(dignity_threshold_human_control, conceptual, 'Whether human control remedies the claimed per se dignity violation.').

omega_variable(
    categorical_verifiability,
    'Is a categorical prohibition more verifiable in practice than an outcomes standard, or does the definitional contest over what counts as autonomous make both equally unverifiable?',
    'Comparative analysis of verification regimes in other weapons bans, such as chemical weapons, anti-personnel mines, and cluster munitions, against the definitional disputes in the LAWS negotiations.',
    'If the categorical line is more verifiable, the coordination function in this reading is strong and the tangled_rope classification is supported; if not, the coordination story weakens and the arrangement looks more extractive.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(categorical_verifiability, empirical, 'Whether a categorical line solves the verification problem better than a performance standard.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ihl_distinction_proportionality__categorical_prohibition_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ihl_cat_prohibition_tr_t0, ihl_distinction_proportionality__categorical_prohibition_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(ihl_cat_prohibition_tr_t6, ihl_distinction_proportionality__categorical_prohibition_reading, theater_ratio, 6, 0.25).
narrative_ontology:measurement(ihl_cat_prohibition_tr_t12, ihl_distinction_proportionality__categorical_prohibition_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(ihl_cat_prohibition_tr_t18, ihl_distinction_proportionality__categorical_prohibition_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(ihl_cat_prohibition_tr_t24, ihl_distinction_proportionality__categorical_prohibition_reading, theater_ratio, 24, 0.4).
narrative_ontology:measurement(ihl_cat_prohibition_tr_t30, ihl_distinction_proportionality__categorical_prohibition_reading, theater_ratio, 30, 0.44).

% Extraction over time
narrative_ontology:measurement(ihl_cat_prohibition_be_t0, ihl_distinction_proportionality__categorical_prohibition_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(ihl_cat_prohibition_be_t6, ihl_distinction_proportionality__categorical_prohibition_reading, base_extractiveness, 6, 0.58).
narrative_ontology:measurement(ihl_cat_prohibition_be_t12, ihl_distinction_proportionality__categorical_prohibition_reading, base_extractiveness, 12, 0.63).
narrative_ontology:measurement(ihl_cat_prohibition_be_t18, ihl_distinction_proportionality__categorical_prohibition_reading, base_extractiveness, 18, 0.68).
narrative_ontology:measurement(ihl_cat_prohibition_be_t24, ihl_distinction_proportionality__categorical_prohibition_reading, base_extractiveness, 24, 0.72).
narrative_ontology:measurement(ihl_cat_prohibition_be_t30, ihl_distinction_proportionality__categorical_prohibition_reading, base_extractiveness, 30, 0.76).

% Suppression requirement over time
narrative_ontology:measurement(ihl_cat_prohibition_su_t0, ihl_distinction_proportionality__categorical_prohibition_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(ihl_cat_prohibition_su_t6, ihl_distinction_proportionality__categorical_prohibition_reading, suppression_requirement, 6, 0.46).
narrative_ontology:measurement(ihl_cat_prohibition_su_t12, ihl_distinction_proportionality__categorical_prohibition_reading, suppression_requirement, 12, 0.52).
narrative_ontology:measurement(ihl_cat_prohibition_su_t18, ihl_distinction_proportionality__categorical_prohibition_reading, suppression_requirement, 18, 0.58).
narrative_ontology:measurement(ihl_cat_prohibition_su_t24, ihl_distinction_proportionality__categorical_prohibition_reading, suppression_requirement, 24, 0.63).
narrative_ontology:measurement(ihl_cat_prohibition_su_t30, ihl_distinction_proportionality__categorical_prohibition_reading, suppression_requirement, 30, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ihl_distinction_proportionality__categorical_prohibition_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(ihl_distinction_proportionality__categorical_prohibition_reading, human_agency_reading).
narrative_ontology:affects_constraint(ihl_distinction_proportionality__categorical_prohibition_reading, outcomes_based_reading).

% DUAL FORMULATION NOTE:
% Kernel reading family: ihl_distinction_proportionality decomposes into three readings, each a separate constraint with its own extractiveness. This is the categorical prohibition reading, which bans the whole technology class regardless of performance; the family members are linked through cs_structure.reading_relations and through this network edge.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
