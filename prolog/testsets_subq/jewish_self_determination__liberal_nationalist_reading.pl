% ============================================================================
% CONSTRAINT STORY: jewish_self_determination__liberal_nationalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jewish_self_determination__liberal_nationalist_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: jewish_self_determination__liberal_nationalist_reading
 *   human_readable: Jewish National Self-Determination as Equal Claim (Liberal Nationalist Reading)
 *   domain: political_philosophy/nationalism_studies/postcolonial_theory
 *
 * SUMMARY:
 *   The constraint is the claim that the Jewish people are a nation entitled
 *   to self-determination on the same terms as other peoples. It is a
 *   secular, generalizable principle: the Jewish case is an instance of a
 *   norm that applies to all nations, and its legitimacy depends on being
 *   applied symmetrically rather than as a privilege. In operation it
 *   supports the Jewish national movement's claim to sovereign recognition
 *   and the state that realizes it, while its own premise commits it to
 *   recognizing the parallel claims of other peoples, including Palestinians.
 *   The reading treats territorial partition with mutual recognition as the
 *   remedy for overlapping claims; where partition is absent or asymmetric,
 *   the same principle's operation becomes costly for the party that remains
 *   without sovereignty.
 *
 * KEY AGENTS:
 *   - - jewish_national_movement: Primary beneficiary (organized/constrained) â the collective claimant seeking equal national standing
 *   - - state_of_israel: Agenda setter (institutional/constrained) â administers the sovereignty the norm legitimizes
 *   - - israeli_jewish_citizenry: Beneficiary and cost-bearer (organized/constrained) â holds sovereignty and pays in security terms
 *   - - jewish_diaspora_communities: Beneficiary (moderate/constrained) â gains status and a refuge option without administering the arrangement
 *   - - palestinian_national_movement: Counter-claimant and payer (organized/constrained) â bears the costs of unresolved partition
 *   - - international_legal_institutions: Analytical observer (institutional/analytical) â interprets and adjudicates the norm
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jewish_self_determination__liberal_nationalist_reading, 0.26).
domain_priors:suppression_score(jewish_self_determination__liberal_nationalist_reading, 0.28).
domain_priors:theater_ratio(jewish_self_determination__liberal_nationalist_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jewish_self_determination__liberal_nationalist_reading, extractiveness, 0.26).
narrative_ontology:constraint_metric(jewish_self_determination__liberal_nationalist_reading, suppression_requirement, 0.28).
narrative_ontology:constraint_metric(jewish_self_determination__liberal_nationalist_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jewish_self_determination__liberal_nationalist_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(jewish_self_determination__liberal_nationalist_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jewish_self_determination__liberal_nationalist_reading, rope).
narrative_ontology:human_readable(jewish_self_determination__liberal_nationalist_reading, "Jewish National Self-Determination as Equal Claim (Liberal Nationalist Reading)").
narrative_ontology:topic_domain(jewish_self_determination__liberal_nationalist_reading, "political_philosophy/nationalism_studies/postcolonial_theory").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jewish_self_determination__liberal_nationalist_reading, '8ff23001-e5b3-46b9-952c-062bdf3b485c').
narrative_ontology:cs_kernel_codification('8ff23001-e5b3-46b9-952c-062bdf3b485c', formalized).
narrative_ontology:cs_authority_grounding('8ff23001-e5b3-46b9-952c-062bdf3b485c', practice).
narrative_ontology:cs_interpretation_layer_present('8ff23001-e5b3-46b9-952c-062bdf3b485c').
narrative_ontology:cs_reading_relation('8ff23001-e5b3-46b9-952c-062bdf3b485c', jewish_self_determination__indigenous_return_reading, influences).
narrative_ontology:cs_reading_relation('8ff23001-e5b3-46b9-952c-062bdf3b485c', jewish_self_determination__settler_colonial_reading, influences).
narrative_ontology:cs_reading_relation('8ff23001-e5b3-46b9-952c-062bdf3b485c', jewish_self_determination__religious_covenant_reading, coexists_with).
narrative_ontology:cs_reading_relation('8ff23001-e5b3-46b9-952c-062bdf3b485c', jewish_self_determination__diasporist_reading, coexists_with).
narrative_ontology:cs_axiom('8ff23001-e5b3-46b9-952c-062bdf3b485c', foundational, jewish_nationhood_is_secular_political).
narrative_ontology:cs_axiom_status(jewish_nationhood_is_secular_political, holdable).
narrative_ontology:cs_axiom_grounding('8ff23001-e5b3-46b9-952c-062bdf3b485c', jewish_nationhood_is_secular_political, empirically_contingent).
narrative_ontology:cs_axiom('8ff23001-e5b3-46b9-952c-062bdf3b485c', foundational, equal_national_self_determination_is_symmetric).
narrative_ontology:cs_axiom_status(equal_national_self_determination_is_symmetric, holdable).
narrative_ontology:cs_axiom_grounding('8ff23001-e5b3-46b9-952c-062bdf3b485c', equal_national_self_determination_is_symmetric, deontological).
narrative_ontology:cs_axiom('8ff23001-e5b3-46b9-952c-062bdf3b485c', secondary, mutual_recognition_partition_is_legitimate_remedy).
narrative_ontology:cs_axiom_status(mutual_recognition_partition_is_legitimate_remedy, holdable).
narrative_ontology:cs_axiom_grounding('8ff23001-e5b3-46b9-952c-062bdf3b485c', mutual_recognition_partition_is_legitimate_remedy, conventional).
narrative_ontology:cs_created_at('8ff23001-e5b3-46b9-952c-062bdf3b485c', '').
narrative_ontology:cs_kernel_id(jewish_self_determination__liberal_nationalist_reading, jewish_self_determination).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jewish_self_determination__liberal_nationalist_reading, jewish_national_movement).
narrative_ontology:constraint_beneficiary(jewish_self_determination__liberal_nationalist_reading, jewish_diaspora_communities).
narrative_ontology:constraint_beneficiary(jewish_self_determination__liberal_nationalist_reading, israeli_jewish_citizenry).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(jewish_self_determination__liberal_nationalist_reading, palestinian_national_movement).
narrative_ontology:constraint_victim(jewish_self_determination__liberal_nationalist_reading, israeli_jewish_citizenry).
narrative_ontology:constraint_victim(jewish_self_determination__liberal_nationalist_reading, palestinian_national_movement).
narrative_ontology:constraint_vindicates(jewish_self_determination__liberal_nationalist_reading, equal_national_self_determination_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The organized claimant that seeks recognition of the Jewish people as a nation entitled to self-determination on the same terms as other peoples. It gains international legitimacy, a legal footing for sovereignty, and the capacity to argue for open immigration and refuge. Its exit from the claim is constrained: abandoning it would mean abandoning the framework that secures refuge and the state's standing, and generations of diaspora mobilization are invested in it.
narrative_ontology:constraint_stakeholder(jewish_self_determination__liberal_nationalist_reading, jewish_national_movement, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(jewish_self_determination__liberal_nationalist_reading, jewish_national_movement, agenda_setter).

% Communities outside the state that identify with the national claim and for whom it provides recognized status, a refuge option, and a source of identity. They gain from the norm's recognition without administering it. Their exit is constrained for identity reasons: individuals can assimilate or disengage, but the collective identity is bound up with the claim, and the practical options run from migration to advocacy to quiet distance.
narrative_ontology:constraint_stakeholder(jewish_self_determination__liberal_nationalist_reading, jewish_diaspora_communities, beneficiary,
    moderate, generational, constrained, global).

% The population that holds citizenship in the state realizing the claim. It gains normal political existence, a majority position, and the protections of statehood; it also pays through military service, war, and the costs of contested sovereignty. Individual emigration is possible, but most are constrained by family, work, language, and identity.
narrative_ontology:constraint_stakeholder(jewish_self_determination__liberal_nationalist_reading, israeli_jewish_citizenry, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(jewish_self_determination__liberal_nationalist_reading, israeli_jewish_citizenry, payer).

% The institutional actor that administers the sovereignty the norm legitimizes: it controls borders, enforces the territorial arrangement, and represents the Jewish national claim in international fora. It gains standing and the capacity to act. Its exit from the norm would mean relocating the ground of its legitimacy to something other than equal national rights.
narrative_ontology:constraint_stakeholder(jewish_self_determination__liberal_nationalist_reading, state_of_israel, agenda_setter,
    institutional, generational, constrained, national).

% The parallel national claimant over the same territory. Under the parity principle it is a co-claimant and would gain from symmetric application; in the standing arrangement it holds no sovereignty and bears dispossession, statelessness, and military governance in varying degrees. Its exit is constrained by the other party's control of the territory and by the absence of an agreed partition.
narrative_ontology:constraint_stakeholder(jewish_self_determination__liberal_nationalist_reading, palestinian_national_movement, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(jewish_self_determination__liberal_nationalist_reading, palestinian_national_movement, beneficiary).

% States, courts, and treaty bodies that interpret self-determination norms and recognize or withhold recognition. They observe the parties' claims, adjudicate legal questions, and can raise or lower the legitimacy costs of the arrangement. They are not subject to the constraint as a party, but their interpretive choices shape what counts as compliance.
narrative_ontology:constraint_stakeholder(jewish_self_determination__liberal_nationalist_reading, international_legal_institutions, observer,
    institutional, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared principle for allocating political authority among nations with overlapping territorial claims: each people holds an equal right of self-determination, exercised through mutual recognition and, where claims collide, through partition. It addresses the problem of how a historically stateless people can claim political rights without asserting a unique or superior status.
% TRANSFER_FUNCTION: Moves international legitimacy and sovereign authority toward the Jewish national movement and the state that realizes it, and moves the costs of unresolved partition toward the Palestinian national movement. In the norm's intended operation the transfer is a mutual limitation of maximal claims; in the standing arrangement the limitation has been asymmetric.
% ABSENT_VOICES: Palestinian representatives would object that the parity principle has been applied to one nation and withheld from the other; they sit in some fora and are absent from others. Dissenting diaspora voices would object to the state form, and religious claimants to the secular ground; both are minority presences in the fora where recognition is argued.
% DISAPPEARANCE_RATIONALE: The state's international standing, diaspora identity claims, and the bargaining framework with the Palestinian movement are all articulated in the language of equal national rights. Without the norm, legitimacy would have to be re-argued from other premises (historical title, covenant, or force), which would reorganize both the state's foreign relations and the diaspora's self-description.
% FOUNDING_PROBLEM: Jewish statelessness and vulnerability: a dispersed people with no guaranteed refuge and no seat among nations, after the collapse of the minority-rights system in the 1930s and 1940s and the failure of emancipation to prevent mass persecution.
% FOUNDING_PROBLEM_CORROBORATION: Antisemitism researchers, refugee organizations, and diaspora communities outside the Israeli government attest that the refuge problem persists. Historians of 1948, Israeli and Palestinian alike, attest that the state's establishment entailed the displacement of another national population, which this reading treats as a partition cost to be remedied rather than the founding purpose. No single source outside the benefiting parties attests the whole genealogy.
narrative_ontology:disappearance_verdict(jewish_self_determination__liberal_nationalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(jewish_self_determination__liberal_nationalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jewish_self_determination__liberal_nationalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jewish_self_determination__liberal_nationalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jewish_self_determination__liberal_nationalist_reading, 0.26, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jewish_self_determination__liberal_nationalist_reading_tests).
:- end_tests(jewish_self_determination__liberal_nationalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is low-to-moderate (0.26) because the constraint is a coordination principle whose costs are mostly the coordination cost of mutual limitation, not a transfer from a captive party; it rises over the interval as sovereignty consolidates without a settlement. Suppression is low (0.28) because the norm is sustained mainly by recognition and legitimacy rather than by coercive silencing, though enforcement of the underlying territorial arrangement supplies the increase in the later time points. Theater is moderate (0.35) because universalist justification and particularist practice diverge: the parity language is genuinely held by many of the norm's proponents and genuinely functional in the international legitimacy economy, but it also performs work that the current arrangement does not deliver. The claimed type (rope) and the metrics are authored independently; the engine decides whether the operation computes as coordination or as a hybrid.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary seats the constraint is a legitimate general principle that secures refuge, recognition, and normal political existence; from the Palestinian seat the same principle is the measure of what has not been granted, and the arrangement that applies it to one nation only is the source of dispossession. The state seat experiences the norm as the foundation of its standing, and the diaspora seat experiences it as identity and an option of refuge. The engine computes these as different effective extraction values from the declared structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the Jewish national movement, the diaspora communities, and the Israeli citizenry that holds the resulting sovereignty; they sit toward the beneficiary end (low d) because the standing arrangement delivers recognition and refuge to them. The state is the agenda setter: it administers the sovereignty that the norm legitimizes. The Palestinian national movement is declared as payer with a secondary beneficiary role: under the parity principle it is a co-claimant and would gain from symmetric application, while in the standing arrangement it bears the costs of unresolved partition and is the party from whom sovereignty has been withheld. No victim set is declared because the reading attributes these costs to the absence of partition rather than to the principle itself; the partition-feasibility omega holds that attribution open. International legal institutions observe at analytical distance.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested rather than dead: refuge from antisemitism remains live while the sovereignty solution has outlived some conditions of its original justification (a state that was a refuge is also a party to an unresolved national conflict). The classification does not mislabel the norm as pure extraction: the coordination function (mutual recognition and a generalizable principle of equal national rights) is real and the beneficiaries are not merely rent collectors. Nor does it mislabel the norm as pure coordination: the theater ratio and rising extractiveness record the gap between the parity claim and the asymmetric arrangement. An inert-institution reading is blocked because the constraint is actively contested and functional, not vestigial.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among readings of the jewish_self_determination kernel lie, and what would a sibling reading change structurally?',
    'Compare this constraint against the sibling readings generated from the same kernel, attending to the declared ground of the claim, the beneficiary and victim sets, and the authored base extractiveness.',
    'This constraint is the liberal_nationalist_reading: it grounds the claim in secular equal national rights and declares no victims in principle, treating partition as the remedy. A sibling reading would change the structure: the indigenous_return_reading grounds the claim in unbroken indigeneity and treats Zionism as decolonization; the religious_covenant_reading grounds it in divine covenant outside secular political frameworks; the diasporist_reading denies that territorial sovereignty secures Jewish flourishing; the settler_colonial_reading would author the Palestinian population as victims of the standing arrangement with substantially higher extraction. Adopting any sibling would change the victim set and the epsilon for the same kernel.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: one reading of the jewish_self_determination kernel; the disagreement is located in the ground of the claim and the victim set.').

omega_variable(
    partition_feasibility,
    'Does a mutually recognized territorial partition remain feasible, or has settlement and sovereignty consolidation foreclosed it?',
    'Diplomatic, demographic, and territorial analysis of viable arrangements, together with the parties'' stated positions and the record of recognition negotiations.',
    'If partition is infeasible, the reading''s no-victim premise fails: the standing arrangement would compute as a hybrid or extractive constraint with the Palestinian population as a victim set, raising effective extraction substantially and moving the claimed type toward tangled rope or snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(partition_feasibility, empirical, 'Whether mutual recognition and partition remain available, or whether the reading''s premise has been overtaken.').

omega_variable(
    principle_application_gap,
    'Is the measured cost a property of the parity principle itself or of its asymmetric application?',
    'Compare the norm''s operation where claims are symmetric (diaspora cultural rights, recognition of other national movements, willingness to share sovereignty) against where they are not (territorial control, settlement, legal asymmetry).',
    'If the cost inheres in the principle, the claimed rope is a snare in disguise; if it inheres in the application, the principle remains a coordination norm with an implementation failure that partition would remedy.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(principle_application_gap, empirical, 'Whether the extraction belongs to the principle or to its application.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jewish_self_determination__liberal_nationalist_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jewi_tr_t0, jewish_self_determination__liberal_nationalist_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(jewi_tr_t6, jewish_self_determination__liberal_nationalist_reading, theater_ratio, 6, 0.22).
narrative_ontology:measurement(jewi_tr_t12, jewish_self_determination__liberal_nationalist_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(jewi_tr_t18, jewish_self_determination__liberal_nationalist_reading, theater_ratio, 18, 0.3).
narrative_ontology:measurement(jewi_tr_t24, jewish_self_determination__liberal_nationalist_reading, theater_ratio, 24, 0.33).
narrative_ontology:measurement(jewi_tr_t30, jewish_self_determination__liberal_nationalist_reading, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(jewi_be_t0, jewish_self_determination__liberal_nationalist_reading, base_extractiveness, 0, 0.14).
narrative_ontology:measurement(jewi_be_t6, jewish_self_determination__liberal_nationalist_reading, base_extractiveness, 6, 0.17).
narrative_ontology:measurement(jewi_be_t12, jewish_self_determination__liberal_nationalist_reading, base_extractiveness, 12, 0.2).
narrative_ontology:measurement(jewi_be_t18, jewish_self_determination__liberal_nationalist_reading, base_extractiveness, 18, 0.22).
narrative_ontology:measurement(jewi_be_t24, jewish_self_determination__liberal_nationalist_reading, base_extractiveness, 24, 0.24).
narrative_ontology:measurement(jewi_be_t30, jewish_self_determination__liberal_nationalist_reading, base_extractiveness, 30, 0.26).

% Suppression requirement over time
narrative_ontology:measurement(jewi_su_t0, jewish_self_determination__liberal_nationalist_reading, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(jewi_su_t6, jewish_self_determination__liberal_nationalist_reading, suppression_requirement, 6, 0.14).
narrative_ontology:measurement(jewi_su_t12, jewish_self_determination__liberal_nationalist_reading, suppression_requirement, 12, 0.18).
narrative_ontology:measurement(jewi_su_t18, jewish_self_determination__liberal_nationalist_reading, suppression_requirement, 18, 0.22).
narrative_ontology:measurement(jewi_su_t24, jewish_self_determination__liberal_nationalist_reading, suppression_requirement, 24, 0.26).
narrative_ontology:measurement(jewi_su_t30, jewish_self_determination__liberal_nationalist_reading, suppression_requirement, 30, 0.28).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jewish_self_determination__liberal_nationalist_reading, identity_coordination).
narrative_ontology:affects_constraint(jewish_self_determination__liberal_nationalist_reading, jewish_self_determination__indigenous_return_reading).
narrative_ontology:affects_constraint(jewish_self_determination__liberal_nationalist_reading, jewish_self_determination__settler_colonial_reading).
narrative_ontology:affects_constraint(jewish_self_determination__liberal_nationalist_reading, jewish_self_determination__religious_covenant_reading).
narrative_ontology:affects_constraint(jewish_self_determination__liberal_nationalist_reading, jewish_self_determination__diasporist_reading).

% DUAL FORMULATION NOTE:
% One reading of the jewish_self_determination kernel. The siblings read the same kernel through different grounds (indigeneity, covenant, diaspora autonomy, colonial critique) and produce different epsilon values and victim sets. This reading treats the kernel as a secular parity principle resolved by mutual recognition and partition.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
