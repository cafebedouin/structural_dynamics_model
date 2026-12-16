% ============================================================================
% CONSTRAINT STORY: jewish_self_determination__indigenous_return_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jewish_self_determination__indigenous_return_reading, []).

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
 *   constraint_id: jewish_self_determination__indigenous_return_reading
 *   human_readable: Jewish Indigenous Return and Self-Determination
 *   domain: political_philosophy/nationalism_studies/postcolonial_theory
 *
 * SUMMARY:
 *   This story instantiates the indigenous-return reading of Jewish
 *   self-determination: Jewish people are held to be indigenous to the land
 *   with an unbroken connection, so the return and sovereignty project is
 *   framed as decolonization rather than colonization. The arrangement is
 *   modeled as a coordination of collective survival, return, and
 *   self-governance. Its claimed type is rope; the authored metrics describe
 *   a contested, enforced arrangement and are not tuned to the claim. Within
 *   this reading, Palestinian presence is not treated as a competing
 *   national-indigenous claim; the excluded seat records that position
 *   without converting it into the reading's victim set.
 *
 * KEY AGENTS:
 *   - jewish_claimants_to_ancestral_land: beneficiary (organized/identity_locked)
 *   - zionist_state_institutions: agenda_setter (institutional/constrained)
 *   - diaspora_jewish_communities: beneficiary (moderate/mobile)
 *   - palestinian_residents: excluded (moderate/constrained)
 *   - international_legal_scholars: observer (analytical/analytical)
 *   - archaeological_historical_researchers: observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jewish_self_determination__indigenous_return_reading, 0.32).
domain_priors:suppression_score(jewish_self_determination__indigenous_return_reading, 0.45).
domain_priors:theater_ratio(jewish_self_determination__indigenous_return_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jewish_self_determination__indigenous_return_reading, extractiveness, 0.32).
narrative_ontology:constraint_metric(jewish_self_determination__indigenous_return_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(jewish_self_determination__indigenous_return_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jewish_self_determination__indigenous_return_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(jewish_self_determination__indigenous_return_reading, resistance, 0.68).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jewish_self_determination__indigenous_return_reading, rope).
narrative_ontology:human_readable(jewish_self_determination__indigenous_return_reading, "Jewish Indigenous Return and Self-Determination").
narrative_ontology:topic_domain(jewish_self_determination__indigenous_return_reading, "political_philosophy/nationalism_studies/postcolonial_theory").

domain_priors:requires_active_enforcement(jewish_self_determination__indigenous_return_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jewish_self_determination__indigenous_return_reading, '27e97422-ac7a-4821-9571-e6311bbdc2ab').
narrative_ontology:cs_kernel_codification('27e97422-ac7a-4821-9571-e6311bbdc2ab', distributed).
narrative_ontology:cs_authority_grounding('27e97422-ac7a-4821-9571-e6311bbdc2ab', lineage).
narrative_ontology:cs_interpretation_layer_present('27e97422-ac7a-4821-9571-e6311bbdc2ab').
narrative_ontology:cs_reading_relation('27e97422-ac7a-4821-9571-e6311bbdc2ab', jewish_self_determination__liberal_nationalist_reading, influences).
narrative_ontology:cs_reading_relation('27e97422-ac7a-4821-9571-e6311bbdc2ab', jewish_self_determination__settler_colonial_reading, forecloses).
narrative_ontology:cs_reading_relation('27e97422-ac7a-4821-9571-e6311bbdc2ab', jewish_self_determination__religious_covenant_reading, coexists_with).
narrative_ontology:cs_reading_relation('27e97422-ac7a-4821-9571-e6311bbdc2ab', jewish_self_determination__diasporist_reading, influences).
narrative_ontology:cs_axiom('27e97422-ac7a-4821-9571-e6311bbdc2ab', foundational, jewish_people_are_indigenous_to_the_land).
narrative_ontology:cs_axiom_status(jewish_people_are_indigenous_to_the_land, holdable).
narrative_ontology:cs_axiom_grounding('27e97422-ac7a-4821-9571-e6311bbdc2ab', jewish_people_are_indigenous_to_the_land, empirically_contingent).
narrative_ontology:cs_axiom('27e97422-ac7a-4821-9571-e6311bbdc2ab', foundational, zionism_is_decolonization_not_colonization).
narrative_ontology:cs_axiom_status(zionism_is_decolonization_not_colonization, holdable).
narrative_ontology:cs_axiom_grounding('27e97422-ac7a-4821-9571-e6311bbdc2ab', zionism_is_decolonization_not_colonization, deontological).
narrative_ontology:cs_reference_frame('27e97422-ac7a-4821-9571-e6311bbdc2ab', ancestral_homeland_continuity).
narrative_ontology:cs_drift_state('27e97422-ac7a-4821-9571-e6311bbdc2ab', contemporary_postcolonial_critique, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('27e97422-ac7a-4821-9571-e6311bbdc2ab', '').
narrative_ontology:cs_kernel_id(jewish_self_determination__indigenous_return_reading, jewish_self_determination).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jewish_self_determination__indigenous_return_reading, jewish_claimants_to_ancestral_land).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(jewish_self_determination__indigenous_return_reading, diaspora_jewish_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the claim that the land is their ancestral homeland and that their connection to it has been continuous. The arrangement gives them political membership, security, and cultural continuity. For those who hold the claim as constitutive of identity, leaving it is not a live option; for others, it is a matter of degree.
narrative_ontology:constraint_stakeholder(jewish_self_determination__indigenous_return_reading, jewish_claimants_to_ancestral_land, beneficiary,
    organized, generational, identity_locked, regional).

% Administer immigration, citizenship, land allocation, and borders. They maintain the public narrative of return and defense, and they bear the diplomatic and military costs of the arrangement. Their own room to abandon the framework is limited by coalition politics and institutional identity.
narrative_ontology:constraint_stakeholder(jewish_self_determination__indigenous_return_reading, zionist_state_institutions, agenda_setter,
    institutional, generational, constrained, national).

% Support the arrangement through philanthropy, advocacy, and demographic ties. They receive a sense of collective security and belonging, though they can and sometimes do distance themselves. Their relationship to the claim ranges from constitutive to optional.
narrative_ontology:constraint_stakeholder(jewish_self_determination__indigenous_return_reading, diaspora_jewish_communities, beneficiary,
    moderate, generational, mobile, global).

% Live within the territory under a political framework that does not recognize their national claim as equal. Within this reading, they are treated as later-arriving residents or as a civil minority with limited political standing. They face land loss, movement restrictions, and unequal rights, and they would dispute the reading's account if seated as a national party.
narrative_ontology:constraint_stakeholder(jewish_self_determination__indigenous_return_reading, palestinian_residents, excluded,
    moderate, generational, constrained, local).

% Study whether indigenous rights, self-determination, and decolonization norms support or constrain the arrangement. They neither receive its benefits nor bear its direct costs. Their assessments diverge, and their work is cited by both supporters and critics.
narrative_ontology:constraint_stakeholder(jewish_self_determination__indigenous_return_reading, international_legal_scholars, observer,
    analytical, generational, analytical, global).

% Produce evidence on ancient presence, demographic continuity, and rupture. Their findings are used by all sides. Within this reading, the evidence is taken to support a continuous Jewish connection, while other researchers emphasize discontinuity and competing presence.
narrative_ontology:constraint_stakeholder(jewish_self_determination__indigenous_return_reading, archaeological_historical_researchers, observer,
    analytical, generational, analytical, regional).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a framework for collective self-governance, immigration, and mutual defense for a people constituted around return to an ancestral homeland.
% TRANSFER_FUNCTION: Moves political membership, land access, and security toward Jewish claimants and diaspora supporters; allocates civil status and restricted political standing to non-Jewish residents.
% ABSENT_VOICES: Palestinian national claimants, postcolonial critics, and diaspora Jewish critics would object that the indigenous framing subordinates a competing national presence and that the arrangement's costs are not acknowledged. They are outside the reading's authoritative conversation; the reading seats them as excluded or analytical dissent.
% DISAPPEARANCE_RATIONALE: The state, immigration regime, and security apparatus built around the claim would reorganize. Jewish claimants would lose a structure of self-governance and defense; Palestinian residents would gain room for a competing national claim. The political order of the land would not remain the same.
% FOUNDING_PROBLEM: Diasporic statelessness, persecution, and the absence of a secure political home for Jewish collective life.
% FOUNDING_PROBLEM_CORROBORATION: Jewish claimants and Zionist historians attest the problem as live. Palestinian scholars, postcolonial critics, and some diaspora Jewish critics attest that it is differently located or that the arrangement has outlived its justification. No independent consensus exists outside the beneficiary set.
narrative_ontology:disappearance_verdict(jewish_self_determination__indigenous_return_reading, world_rearranges).
narrative_ontology:founding_problem_status(jewish_self_determination__indigenous_return_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jewish_self_determination__indigenous_return_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jewish_self_determination__indigenous_return_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jewish_self_determination__indigenous_return_reading, 0.32, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jewish_self_determination__indigenous_return_reading_tests).
:- end_tests(jewish_self_determination__indigenous_return_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.32) because the arrangement governs land, citizenship, and movement for a whole population, not because the reading concedes an indigenous other's victimhood. Suppression (0.45) reflects border, policing, and legal enforcement; it is a raw structural property, not scaled by scope. Theater (0.22) is moderate: narrative and ritual maintenance of the return claim are substantial but not dominant over material governance. Accessibility collapse (0.38) is partial: alternatives to the arrangement exist and are actively contested. Resistance (0.68) is high because the arrangement is rejected by the excluded national claimant and much of the international system. The measurement series traces enforcement hardening and narrative consolidation over the interval.
 *
 * PERSPECTIVAL GAP:
 *   From the Jewish claimant seat the same structure is indigenous return and collective protection; from the Palestinian resident seat it is dispossession and unequal rule. The engine computes this divergence from the seats; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Jewish claimants are beneficiaries: the arrangement delivers security, membership, and land access, and identity-lock keeps their d near the beneficiary end. State institutions set the agenda and enforce it; they are not pure beneficiaries, since they bear defense and legitimacy costs. Diaspora communities receive belonging and can exit more easily, so their d is closer to symmetric. Palestinian residents bear the arrangement's costs without being seated as a national party; their d is target-side even though the reading does not declare them victims. Analytical observers sit outside the transfer.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading's founding problem is diasporic vulnerability and statelessness. That problem is contested: supporters say it remains live, while critics say the arrangement has outlived its justification or created a new set of costs. Because the status is contested rather than dead, the R5 mismatch consumer does not flag capture. If the founding problem were judged dead while the arrangement persisted and the world would rearrange on its disappearance, the same structure would read as a zombie institution.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    indigenous_status_operationalization,
    'What operational criteria define indigenous status here: genetic descent, cultural continuity, religious practice, continuous residence, or political peoplehood?',
    'Pre-registered comparative application of indigenous-rights criteria and historical demography to the competing claims.',
    'Different criteria yield different answers for Jewish and Palestinian claims; if continuity is cultural rather than demographic, the unbroken-connection premise is redefined.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(indigenous_status_operationalization, conceptual, 'The criteria by which indigenous status is assessed remain underdetermined.').

omega_variable(
    palestinian_claim_recognition,
    'If Palestinian national-indigenous claim is recognized as co-equal rather than later or subordinate, does the arrangement''s extractiveness rise from low to high?',
    'Legal and historical adjudication of competing indigenous claims, plus comparative cases of overlapping indigenous claims.',
    'Recognition would convert the reading from a coordination of return into a tangled or extractive arrangement over contested land; the reading''s own self-account would not change, but the standing arrangement''s measured extraction would.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(palestinian_claim_recognition, empirical, 'Whether recognizing a competing indigenous claim changes the measured extraction.').

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its sibling readings located?',
    'Compare the readings'' axioms: this reading locates the disagreement in the characterization of Jewish presence as indigenous return rather than settler-colonial dispossession; the settler-colonial sibling denies the indigenous premise, while the liberal-nationalist sibling accepts nationhood without the indigenous framing.',
    'If the indigenous premise is accepted, the reading''s structure is rope-like; if rejected, the same arrangement is settler-colonial extraction.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This is one reading of the jewish_self_determination kernel; sibling readings are separate constraints.').

omega_variable(
    identity_coordination_vs_extraction,
    'Does the identity-coordination function of Jewish self-determination genuinely coordinate belonging, or does it cover asymmetric allocation of land and political rights?',
    'Distributional audit of land, citizenship, and violence under the arrangement, compared with identity-coordination baselines.',
    'If cover, the constraint computes as tangled rope or snare despite its rope claim; if genuine, the identity coordination is a real collective good.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_coordination_vs_extraction, empirical, 'Whether identity coordination is genuine or a cover for asymmetric allocation.').

omega_variable(
    unbroken_connection_meaning,
    'What does ''unbroken connection'' mean given demographic rupture, exile, and return?',
    'Historical demography combined with legal doctrine on continuity and peoplehood.',
    'A strict demographic reading is harder to sustain than a cultural or religious continuity reading; the reading''s mountain-like historical premise depends on which is meant.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(unbroken_connection_meaning, conceptual, 'The sense in which the connection is claimed to be unbroken.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jewish_self_determination__indigenous_return_reading, 0, 76).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jewish_indigenous_tr_t0, jewish_self_determination__indigenous_return_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(jewish_indigenous_tr_t15, jewish_self_determination__indigenous_return_reading, theater_ratio, 15, 0.11).
narrative_ontology:measurement(jewish_indigenous_tr_t30, jewish_self_determination__indigenous_return_reading, theater_ratio, 30, 0.14).
narrative_ontology:measurement(jewish_indigenous_tr_t45, jewish_self_determination__indigenous_return_reading, theater_ratio, 45, 0.17).
narrative_ontology:measurement(jewish_indigenous_tr_t60, jewish_self_determination__indigenous_return_reading, theater_ratio, 60, 0.2).
narrative_ontology:measurement(jewish_indigenous_tr_t76, jewish_self_determination__indigenous_return_reading, theater_ratio, 76, 0.22).

% Extraction over time
narrative_ontology:measurement(jewish_indigenous_be_t0, jewish_self_determination__indigenous_return_reading, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(jewish_indigenous_be_t15, jewish_self_determination__indigenous_return_reading, base_extractiveness, 15, 0.15).
narrative_ontology:measurement(jewish_indigenous_be_t30, jewish_self_determination__indigenous_return_reading, base_extractiveness, 30, 0.2).
narrative_ontology:measurement(jewish_indigenous_be_t45, jewish_self_determination__indigenous_return_reading, base_extractiveness, 45, 0.25).
narrative_ontology:measurement(jewish_indigenous_be_t60, jewish_self_determination__indigenous_return_reading, base_extractiveness, 60, 0.29).
narrative_ontology:measurement(jewish_indigenous_be_t76, jewish_self_determination__indigenous_return_reading, base_extractiveness, 76, 0.32).

% Suppression requirement over time
narrative_ontology:measurement(jewish_indigenous_su_t0, jewish_self_determination__indigenous_return_reading, suppression_requirement, 0, 0.18).
narrative_ontology:measurement(jewish_indigenous_su_t15, jewish_self_determination__indigenous_return_reading, suppression_requirement, 15, 0.24).
narrative_ontology:measurement(jewish_indigenous_su_t30, jewish_self_determination__indigenous_return_reading, suppression_requirement, 30, 0.31).
narrative_ontology:measurement(jewish_indigenous_su_t45, jewish_self_determination__indigenous_return_reading, suppression_requirement, 45, 0.37).
narrative_ontology:measurement(jewish_indigenous_su_t60, jewish_self_determination__indigenous_return_reading, suppression_requirement, 60, 0.42).
narrative_ontology:measurement(jewish_indigenous_su_t76, jewish_self_determination__indigenous_return_reading, suppression_requirement, 76, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jewish_self_determination__indigenous_return_reading, identity_coordination).
narrative_ontology:affects_constraint(jewish_self_determination__indigenous_return_reading, jewish_self_determination__liberal_nationalist_reading).
narrative_ontology:affects_constraint(jewish_self_determination__indigenous_return_reading, jewish_self_determination__settler_colonial_reading).
narrative_ontology:affects_constraint(jewish_self_determination__indigenous_return_reading, jewish_self_determination__religious_covenant_reading).
narrative_ontology:affects_constraint(jewish_self_determination__indigenous_return_reading, jewish_self_determination__diasporist_reading).

% DUAL FORMULATION NOTE:
% This is one reading in the jewish_self_determination family; sibling readings are separate constraints with their own metrics, beneficiary/victim structures, and classifications. The links support contamination-propagation analysis without merging the readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
