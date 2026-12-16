% ============================================================================
% CONSTRAINT STORY: feud_obligation_kernel__stateless_coordination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_feud_obligation_kernel__stateless_coordination_reading, []).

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
 *   constraint_id: feud_obligation_kernel__stateless_coordination_reading
 *   human_readable: Blood-Feud Obligations as Self-Enforcing Kin Justice (Stateless Coordination Reading)
 *   domain: legal_anthropology/medieval_history/comparative_political_systems
 *
 * SUMMARY:
 *   The blood feud is the classic institution of stateless legal order: when
 *   a kin group suffers homicide or injury, the obligation to pursue redress
 *   binds its members, and the threat of retaliation binds the aggressor's
 *   kin. This story is the stateless_coordination_reading of the
 *   feud_obligation_kernel. It reads the kernel as a self-enforcing
 *   coordination mechanism that supplies justice and deterrence where no
 *   central enforcer exists, and it treats alternatives such as wergild and
 *   arbitration as coexisting rather than suppressed. The sibling readings of
 *   the same kernel treat the obligation as a destructive extraction cycle
 *   and as an illicit vengeance practice superseded by divine and
 *   institutional authority. The metrics below are descriptive estimates of
 *   the arrangement's operation in Latin Europe, c. 900-1300, and the claimed
 *   type is an independent structural judgment, not a restatement of the
 *   reading.
 *
 * KEY AGENTS:
 *   - feuding_kin_groups: Primary beneficiary (organized/constrained) -- receives compensation, honor, and deterrence as a corporate group
 *   - kin_group_members: Bearer of the obligation (moderate/identity_locked) -- pays with risk and labor while collecting protection
 *   - kin_defectors: Secondary target (powerless/constrained) -- bears honor loss and expulsion
 *   - household_dependents: Residual bearer (powerless/trapped) -- absorbs violence and transfer without standing
 *   - settlement_brokers: Agenda administrator (organized/mobile) -- brokers compositions and gains standing from settlements
 *   - emergent_territorial_authorities: Competing authority (institutional/arbitrage) -- absorbs feud jurisdiction into territorial courts
 *   - ecclesiastical_authorities: Excluded normative rival (institutional/constrained) -- condemns vengeance and offers penance and asylum
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(feud_obligation_kernel__stateless_coordination_reading, 0.38).
domain_priors:suppression_score(feud_obligation_kernel__stateless_coordination_reading, 0.28).
domain_priors:theater_ratio(feud_obligation_kernel__stateless_coordination_reading, 0.2).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(feud_obligation_kernel__stateless_coordination_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(feud_obligation_kernel__stateless_coordination_reading, suppression_requirement, 0.28).
narrative_ontology:constraint_metric(feud_obligation_kernel__stateless_coordination_reading, theater_ratio, 0.2).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(feud_obligation_kernel__stateless_coordination_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(feud_obligation_kernel__stateless_coordination_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(feud_obligation_kernel__stateless_coordination_reading, tangled_rope).
narrative_ontology:human_readable(feud_obligation_kernel__stateless_coordination_reading, "Blood-Feud Obligations as Self-Enforcing Kin Justice (Stateless Coordination Reading)").
narrative_ontology:topic_domain(feud_obligation_kernel__stateless_coordination_reading, "legal_anthropology/medieval_history/comparative_political_systems").

domain_priors:requires_active_enforcement(feud_obligation_kernel__stateless_coordination_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(feud_obligation_kernel__stateless_coordination_reading, '8b5007de-0e58-4d73-9ed4-10125db1fa9f').
narrative_ontology:cs_kernel_codification('8b5007de-0e58-4d73-9ed4-10125db1fa9f', implicit).
narrative_ontology:cs_authority_grounding('8b5007de-0e58-4d73-9ed4-10125db1fa9f', practice).
narrative_ontology:cs_reading_relation('8b5007de-0e58-4d73-9ed4-10125db1fa9f', feud_obligation_kernel__extraction_cycle_reading, coexists_with).
narrative_ontology:cs_reading_relation('8b5007de-0e58-4d73-9ed4-10125db1fa9f', feud_obligation_kernel__christianized_pacification_reading, coexists_with).
narrative_ontology:cs_axiom('8b5007de-0e58-4d73-9ed4-10125db1fa9f', foundational, honor_is_juridical_standing).
narrative_ontology:cs_axiom_status(honor_is_juridical_standing, holdable).
narrative_ontology:cs_axiom_grounding('8b5007de-0e58-4d73-9ed4-10125db1fa9f', honor_is_juridical_standing, conventional).
narrative_ontology:cs_axiom('8b5007de-0e58-4d73-9ed4-10125db1fa9f', foundational, mutual_deterrence_produces_stateless_order).
narrative_ontology:cs_axiom_status(mutual_deterrence_produces_stateless_order, holdable).
narrative_ontology:cs_axiom_grounding('8b5007de-0e58-4d73-9ed4-10125db1fa9f', mutual_deterrence_produces_stateless_order, empirically_contingent).
narrative_ontology:cs_reference_frame('8b5007de-0e58-4d73-9ed4-10125db1fa9f', stateless_self_enforcement_equilibrium).
narrative_ontology:cs_drift_state('8b5007de-0e58-4d73-9ed4-10125db1fa9f', contemporary_state_monopoly_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('8b5007de-0e58-4d73-9ed4-10125db1fa9f', '').
narrative_ontology:cs_kernel_id(feud_obligation_kernel__stateless_coordination_reading, feud_obligation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(feud_obligation_kernel__stateless_coordination_reading, feuding_kin_groups).
narrative_ontology:constraint_victim(feud_obligation_kernel__stateless_coordination_reading, kin_defectors).
narrative_ontology:constraint_victim(feud_obligation_kernel__stateless_coordination_reading, household_dependents).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(feud_obligation_kernel__stateless_coordination_reading, kin_group_members).
narrative_ontology:constraint_beneficiary(feud_obligation_kernel__stateless_coordination_reading, settlement_brokers).
narrative_ontology:constraint_victim(feud_obligation_kernel__stateless_coordination_reading, kin_group_members).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Corporate descent groups that hold claims for homicide and injury against other groups. When one of their people is killed, the group's honor records a debt that can be pressed by retaliation, by a demand for compensation, or in arbitration. A settled claim brings them cattle, silver, marriage ties, and standing; a running feud brings losses in the same currency. They can leave the feud only by settling, migrating, or submitting to a stronger jurisdiction.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__stateless_coordination_reading, feuding_kin_groups, beneficiary,
    organized, generational, constrained, regional).

% The individuals whose persons the obligation commands. They are called to fight, to guard, to contribute to compensation payments, and to carry the group's honor in their conduct. Good standing brings protection and inheritance; a feud call can cost them life or limb. Their own horizon is a lifetime, and the group's honor can consume it.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__stateless_coordination_reading, kin_group_members, payer,
    moderate, biographical, identity_locked, regional).
narrative_ontology:stakeholder_secondary_role(feud_obligation_kernel__stateless_coordination_reading, kin_group_members, beneficiary).

% Members who refuse a feud call, seek peace, convert, or accept a settlement against the group's honor. They lose standing, may be disinherited or expelled, and lose the protection of the kin network precisely when retaliation against them is cheapest. They have taken exit at a price the group sets.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__stateless_coordination_reading, kin_defectors, payer,
    powerless, biographical, constrained, regional).

% Women, children, servants, and unfree people attached to feud households. They do not declare or settle feuds but carry their costs: displacement, retaliation, transfer as part of compensation, and loss of the protectors the system supplies. Their options lie mostly inside the household the feud shapes.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__stateless_coordination_reading, household_dependents, payer,
    powerless, biographical, trapped, regional).

% Elders, law-speakers, chieftains, and clergy who mediate between parties, fix compensation, arrange the marriages and sureties that close settlements, and keep a record of obligations. Their standing grows when a dispute closes peacefully, and they have an interest in the feud remaining manageable enough to settle.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__stateless_coordination_reading, settlement_brokers, agenda_setter,
    organized, generational, mobile, regional).
narrative_ontology:stakeholder_secondary_role(feud_obligation_kernel__stateless_coordination_reading, settlement_brokers, beneficiary).

% Kings, dukes, and counts who claim jurisdiction over violence superior to the kin. They issue peace ordinances, sell or grant justice, tax compositions, and exploit feuds to extend their reach into the localities. What they want is for the kin's authority to become their courts' authority.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__stateless_coordination_reading, emergent_territorial_authorities, agenda_setter,
    institutional, generational, arbitrage, national).

% Bishops, monasteries, and clergy who condemn vengeance in principle while offering penance, asylum, and peace institutions in practice. They negotiate many settlements but are excluded from the honor settlement itself, and they hold a rival claim that legitimate violence belongs to God and to the delegates of God's authority.
narrative_ontology:constraint_stakeholder(feud_obligation_kernel__stateless_coordination_reading, ecclesiastical_authorities, excluded,
    institutional, civilizational, constrained, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(feud_obligation_kernel__stateless_coordination_reading, feuding_kin_groups).
narrative_ontology:fixing_cost_class(feud_obligation_kernel__stateless_coordination_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the collective-action problem of redress without a central enforcer: by making each kin group answerable for its members' wrongs and vulnerable to retaliation, it prices aggression and gives wronged groups a credible route to compensation or vengeance, producing an enforceable order of rights among autonomous groups.
% TRANSFER_FUNCTION: Moves honor, risk, and compensation between kin groups -- cattle, silver, marriage ties, and blood from the wrongdoer's group to the wronged group -- and moves individual members' labor, safety, and obedience into the corporate honor of their group.
% ABSENT_VOICES: Household dependents, who bear the violence and can be transferred in settlements but have no standing to declare or end a feud; and ecclesiastical pacifists, who hold that vengeance belongs to God but are kept out of the honor settlement. Both would object in the feud's councils if they had a seat there.
% DISAPPEARANCE_RATIONALE: The feud obligation is load-bearing for order in the setting: if it vanished overnight, kin groups would lose their enforcement capacity, the existing order of rights would be up for grabs, and either predation would rise until another enforcer (lordship, royal courts, or armed factions) filled the vacuum, or the groups would have to accept central authority immediately. The arrangement's removal reorganizes the system; it does not leave it unchanged.
% FOUNDING_PROBLEM: How to secure redress for homicide and injury, and restrain retaliation, when no central authority can enforce judgments among autonomous kin groups.
% FOUNDING_PROBLEM_CORROBORATION: The problem's reality is attested outside the benefiting parties by medieval law codes recording both feud and compensation schedules (the leges barbarorum, Gragas, the Sachsenspiegel), by ecclesiastical writers who condemn vengeance while negotiating compositions, and by legal anthropologists working from comparative material. Whether the arrangement solved it is disputed: consolidated states claim the problem is dead on their territory, weak-state contexts attest it is live, and the extraction_cycle_reading argues the arrangement perpetuated the violence it purported to solve.
narrative_ontology:disappearance_verdict(feud_obligation_kernel__stateless_coordination_reading, world_rearranges).
narrative_ontology:founding_problem_status(feud_obligation_kernel__stateless_coordination_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(feud_obligation_kernel__stateless_coordination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(feud_obligation_kernel__stateless_coordination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(feud_obligation_kernel__stateless_coordination_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(feud_obligation_kernel__stateless_coordination_reading_tests).
:- end_tests(feud_obligation_kernel__stateless_coordination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is moderate (0.38) because the obligation commands real goods from real people -- risk of life, labor, compensation, honor -- even though it also supplies protection; it is not a rent collected by a detached owner. Suppression is low (0.28) because the reading's central structural feature is that alternative dispute mechanisms remain available: wergild, arbitration, church asylum, migration, and submission to a lord all coexist with the feud. Accessibility collapse is correspondingly partial (0.35): once a person understands the honor system, exit is costly and discrediting but not closed. Resistance (0.40) reflects the real parties who work against it: defectors, clergy, centralizing lords, and settlement brokers who prefer composition. Theater is low (0.20): oath and honor display are real parts of the mechanism, not substitutes for it. The temporal series run on a single shared grid (900/1000/1100/1200/1300): extractiveness declines as territorial courts and composition procedures absorb the feud's functions, theater rises gently as honor display survives the function, and suppression requirement peaks around 1100 -- high-medieval honor competition intensified the demands of kin obligation at the same moment that peace legislation and lordship began to compete for enforcement capacity -- before declining as jurisdiction shifted to courts.
 *
 * PERSPECTIVAL GAP:
 *   Seats compute differently from their positions. From the feuding kin group's seat, the obligation is protective coordination that converts a wrong into a recoverable debt. From the member's seat, it is a binding call on their body. From the dependent's or defector's seat, it is the machinery that distributes violence onto those with the least standing. From the territorial authority's seat, it is a competitor jurisdiction to be absorbed. The engine derives these differences from the beneficiary and victim declarations plus exit options; the authored claimed type does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Feuding kin groups sit nearest the beneficiary end: compensation, honor, and deterrence flow to the corporate group, and its exit is constrained rather than trapped. Defectors and household dependents sit nearest the target end: they carry the costs without the compensating honor, and their exits are, respectively, constrained and trapped. Kin members are mixed: identity-locked by honor, they pay with risk while collecting protection. Settlement brokers and territorial authorities are neither full beneficiaries nor targets: their d is shaped by their mobile or arbitrage exits, which let them move between parties. Ecclesiastical authorities are constrained in the world they must operate in, so their d is closer to symmetric despite their moral opposition to the practice.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification protects against two opposite errors. It prevents calling the feud pure coordination: the honor economy does move costs onto defectors, dependents, and members in ways no participant consented to, and the declared victims record that. It also prevents calling it pure extraction: the coordination service is real -- wronged groups do recover compensation and security, and alternatives such as wergild are not suppressed but relied upon. The R5 interview records the founding problem as contested rather than dead, because the arrangement's mandate is live in stateless conditions and displaced, not refuted, in consolidated states; a dead founding problem with world_rearranges would have flagged a zombie institution, which this story does not assert.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is the stateless_coordination_reading of the feud_obligation_kernel: where exactly do the sibling readings (extraction_cycle_reading, christianized_pacification_reading) diverge structurally from this one?',
    'Side-by-side comparison of the three kernel readings'' constraint stories: beneficiary and victim sets, claimed types, metrics, and cs_structure axioms.',
    'Locates the contested commitment: whether the reading disagreement is about feud''s net product (order versus depletion), its legitimacy (natural justice versus illicit vengeance), or both.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading decomposition of the feud obligation kernel.').

omega_variable(
    coordination_vs_cycle,
    'Does feud produce a stable order of enforceable rights, or a self-amplifying cycle of retaliation that depletes the groups caught in it?',
    'Comparative ethnographic and historical case data: feud duration, settlement rates, homicide series, and the conditions under which wergild arbitration succeeds or fails.',
    'If coordination dominates, the constraint sits nearer the rope end and the stateless reading is vindicated; if the cycle dominates, it moves toward the snare end and the extraction_cycle_reading is vindicated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_vs_cycle, empirical, 'Whether feud''s net structural effect is deterrence and order or depletion.').

omega_variable(
    honor_suppression_mechanism,
    'Is the honor coercion that enforces feud obligations structural (external sanctions, expulsion, material loss) or internalized (shame, identity fused with the kin group''s standing)?',
    'Post-exit trajectories of defectors, converts, and migrants: if sanctions persist in their absence or suppression follows them, the mechanism is partly internalized.',
    'If internalized, effective suppression is higher than the scalar suggests and exit-based directionality is overstated for kin members.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(honor_suppression_mechanism, empirical, 'Structural versus internalized honor enforcement.').

omega_variable(
    naturalness_of_feud,
    'Are kin-based redress obligations an irreducible feature of human sociality, or a historically constructed institution that specific ideologies and material conditions sustain?',
    'Cross-cultural and archaeological comparison, plus evidence from societies that have dismantled feud institutions within a generation.',
    'If irreducible, classification shifts toward natural-constraint treatment; if constructed, the beneficiary and extraction structure is fully contingent and the readings'' disputes become resolvable by institutional design.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(naturalness_of_feud, conceptual, 'Whether the feud obligation has a natural or constructed basis.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(feud_obligation_kernel__stateless_coordination_reading, 900, 1300).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(feud_stateless_tr_t900, feud_obligation_kernel__stateless_coordination_reading, theater_ratio, 900, 0.14).
narrative_ontology:measurement(feud_stateless_tr_t1000, feud_obligation_kernel__stateless_coordination_reading, theater_ratio, 1000, 0.16).
narrative_ontology:measurement(feud_stateless_tr_t1100, feud_obligation_kernel__stateless_coordination_reading, theater_ratio, 1100, 0.18).
narrative_ontology:measurement(feud_stateless_tr_t1200, feud_obligation_kernel__stateless_coordination_reading, theater_ratio, 1200, 0.19).
narrative_ontology:measurement(feud_stateless_tr_t1300, feud_obligation_kernel__stateless_coordination_reading, theater_ratio, 1300, 0.2).

% Extraction over time
narrative_ontology:measurement(feud_stateless_be_t900, feud_obligation_kernel__stateless_coordination_reading, base_extractiveness, 900, 0.5).
narrative_ontology:measurement(feud_stateless_be_t1000, feud_obligation_kernel__stateless_coordination_reading, base_extractiveness, 1000, 0.47).
narrative_ontology:measurement(feud_stateless_be_t1100, feud_obligation_kernel__stateless_coordination_reading, base_extractiveness, 1100, 0.44).
narrative_ontology:measurement(feud_stateless_be_t1200, feud_obligation_kernel__stateless_coordination_reading, base_extractiveness, 1200, 0.41).
narrative_ontology:measurement(feud_stateless_be_t1300, feud_obligation_kernel__stateless_coordination_reading, base_extractiveness, 1300, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(feud_stateless_su_t900, feud_obligation_kernel__stateless_coordination_reading, suppression_requirement, 900, 0.3).
narrative_ontology:measurement(feud_stateless_su_t1000, feud_obligation_kernel__stateless_coordination_reading, suppression_requirement, 1000, 0.36).
narrative_ontology:measurement(feud_stateless_su_t1100, feud_obligation_kernel__stateless_coordination_reading, suppression_requirement, 1100, 0.44).
narrative_ontology:measurement(feud_stateless_su_t1200, feud_obligation_kernel__stateless_coordination_reading, suppression_requirement, 1200, 0.35).
narrative_ontology:measurement(feud_stateless_su_t1300, feud_obligation_kernel__stateless_coordination_reading, suppression_requirement, 1300, 0.28).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(feud_obligation_kernel__stateless_coordination_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(feud_obligation_kernel__stateless_coordination_reading, feud_obligation_kernel__extraction_cycle_reading).
narrative_ontology:affects_constraint(feud_obligation_kernel__stateless_coordination_reading, feud_obligation_kernel__christianized_pacification_reading).

% DUAL FORMULATION NOTE:
% The feud obligation is a constraint family: one kernel, three readings. This file is the stateless-coordination reading (epsilon authored for the standing arrangement as a decentralized enforcement order); its siblings are the extraction-cycle reading and the christianized-pacification reading, which assess the same referent with different epsilon because their readings of what the arrangement does differ. The edge set links the readings so contamination and comparison analysis can travel across them; it does not assert that the readings agree.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
