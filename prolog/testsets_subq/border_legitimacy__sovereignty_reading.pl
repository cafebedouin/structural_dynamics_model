% ============================================================================
% CONSTRAINT STORY: border_legitimacy__sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_border_legitimacy__sovereignty_reading, []).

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
 *   constraint_id: border_legitimacy__sovereignty_reading
 *   human_readable: Territorial Sovereignty and the State's Right to Exclude
 *   domain: political_philosophy/migration_studies/international_law
 *
 * SUMMARY:
 *   This constraint is the sovereignty_reading of the kernel
 *   border_legitimacy: border authority derives from territorial sovereignty
 *   and the state has a legitimate right to exclude. The story is authored as
 *   one clean reading with a single stable extractiveness over the shared
 *   referent (the standing admission regime), not as an average across
 *   readings; the sibling readings freedom_of_movement_reading and
 *   humanitarian_obligation_reading are separate constraints linked through
 *   network.affects_constraints. The metrics describe how the arrangement
 *   actually operates: exclusion imposes durable costs on identifiable people
 *   and its persistence rests on active enforcement, while the coordination
 *   it performs (jurisdiction, allocation of responsibility for protection,
 *   membership, conflict prevention) is genuine. The reading's legitimacy
 *   claim and the authored metrics are independent facts: the reading says
 *   the exclusion is justified, the metrics say it extracts. The engine
 *   computes per-seat classifications from the stakeholder structural data.
 *
 * KEY AGENTS:
 *   - territorial_state_governments: agenda setter and beneficiary (institutional/constrained) - administers admission, collects authority and control
 *   - receiving_state_citizens: primary beneficiary (organized/mobile) - receives the protective goods of exclusion
 *   - human_smuggling_networks: intermediary beneficiary (moderate/mobile) - earns fees from the exclusion gradient
 *   - excluded_would_be_migrants: primary target (powerless/trapped) - bears the costs of exclusion, no voice
 *   - undocumented_residents: target (powerless/trapped) - lives under deportability, labor discounted
 *   - asylum_seekers: target (powerless/constrained) - legal claim as the only lawful route
 *   - border_enforcement_agencies: enforcer (moderate/constrained) - carries out the coercion
 *   - humanitarian_courts_and_legal_aid: analytical observer (institutional/analytical) - reviews and documents, does not set policy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(border_legitimacy__sovereignty_reading, 0.72).
domain_priors:suppression_score(border_legitimacy__sovereignty_reading, 0.78).
domain_priors:theater_ratio(border_legitimacy__sovereignty_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(border_legitimacy__sovereignty_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(border_legitimacy__sovereignty_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(border_legitimacy__sovereignty_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(border_legitimacy__sovereignty_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(border_legitimacy__sovereignty_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(border_legitimacy__sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(border_legitimacy__sovereignty_reading, "Territorial Sovereignty and the State's Right to Exclude").
narrative_ontology:topic_domain(border_legitimacy__sovereignty_reading, "political_philosophy/migration_studies/international_law").

domain_priors:requires_active_enforcement(border_legitimacy__sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(border_legitimacy__sovereignty_reading, '8c45fce8-392a-484e-aa65-6692cbd86178').
narrative_ontology:cs_kernel_codification('8c45fce8-392a-484e-aa65-6692cbd86178', fixed_text).
narrative_ontology:cs_authority_grounding('8c45fce8-392a-484e-aa65-6692cbd86178', practice).
narrative_ontology:cs_interpretation_layer_present('8c45fce8-392a-484e-aa65-6692cbd86178').
narrative_ontology:cs_reading_relation('8c45fce8-392a-484e-aa65-6692cbd86178', border_legitimacy__freedom_of_movement_reading, coexists_with).
narrative_ontology:cs_reading_relation('8c45fce8-392a-484e-aa65-6692cbd86178', border_legitimacy__humanitarian_obligation_reading, influences).
narrative_ontology:cs_axiom('8c45fce8-392a-484e-aa65-6692cbd86178', foundational, territorial_sovereignty_includes_admission_authority).
narrative_ontology:cs_axiom_status(territorial_sovereignty_includes_admission_authority, holdable).
narrative_ontology:cs_axiom_grounding('8c45fce8-392a-484e-aa65-6692cbd86178', territorial_sovereignty_includes_admission_authority, conventional).
narrative_ontology:cs_axiom('8c45fce8-392a-484e-aa65-6692cbd86178', foundational, collective_self_determination_grounds_membership_control).
narrative_ontology:cs_axiom_status(collective_self_determination_grounds_membership_control, holdable).
narrative_ontology:cs_axiom_grounding('8c45fce8-392a-484e-aa65-6692cbd86178', collective_self_determination_grounds_membership_control, deontological).
narrative_ontology:cs_reference_frame('8c45fce8-392a-484e-aa65-6692cbd86178', westphalian_territorial_sovereignty).
narrative_ontology:cs_drift_state('8c45fce8-392a-484e-aa65-6692cbd86178', contemporary_human_rights_era, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('8c45fce8-392a-484e-aa65-6692cbd86178', '').
narrative_ontology:cs_kernel_id(border_legitimacy__sovereignty_reading, border_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(border_legitimacy__sovereignty_reading, receiving_state_citizens).
narrative_ontology:constraint_beneficiary(border_legitimacy__sovereignty_reading, human_smuggling_networks).
narrative_ontology:constraint_beneficiary(border_legitimacy__sovereignty_reading, territorial_state_governments).
narrative_ontology:constraint_victim(border_legitimacy__sovereignty_reading, excluded_would_be_migrants).
narrative_ontology:constraint_victim(border_legitimacy__sovereignty_reading, undocumented_residents).
narrative_ontology:constraint_victim(border_legitimacy__sovereignty_reading, asylum_seekers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the admission regime: issues and refuses visas, runs the border and detention apparatus, decides asylum claims, and removes people without status. Defends the exclusion power as an incident of territorial sovereignty, and collects both the authority and the practical benefits of controlling who lives within its jurisdiction. It is bound by treaty obligations, reciprocity with other states, and domestic politics, so it cannot simply abandon the regime even if it wanted to.
narrative_ontology:constraint_stakeholder(border_legitimacy__sovereignty_reading, territorial_state_governments, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(border_legitimacy__sovereignty_reading, territorial_state_governments, beneficiary).

% Hold membership and political voice in the receiving state. They receive the labor-market protection, welfare sustainability, cultural continuity, and physical security that controlled admission is said to secure, and they carry the fiscal and moral costs of enforcement. Their votes set the direction of admission policy.
narrative_ontology:constraint_stakeholder(border_legitimacy__sovereignty_reading, receiving_state_citizens, beneficiary,
    organized, generational, mobile, national).

% Move people across or around the barrier for a fee. Their business exists because lawful admission is scarce; the tighter the enforcement gradient, the higher the price and the greater the danger of the journey they sell. They profit from the gap between exclusion and demand without setting it.
narrative_ontology:constraint_stakeholder(border_legitimacy__sovereignty_reading, human_smuggling_networks, beneficiary,
    moderate, immediate, mobile, regional).

% Are refused visas, turned back at ports and fences, or intercepted before arrival. They bear the costs of exclusion: lost opportunity, family separation, detention, and dangerous journeys, and they have no vote in the state that excludes them. Giving up the destination is not a real exit; the exclusion is against them wherever they remain.
narrative_ontology:constraint_stakeholder(border_legitimacy__sovereignty_reading, excluded_would_be_migrants, payer,
    powerless, biographical, trapped, global).
narrative_ontology:stakeholder_secondary_role(border_legitimacy__sovereignty_reading, excluded_would_be_migrants, excluded).

% Live and work inside the receiving state without lawful status. They supply labor at discount wages, cannot access most services or political voice, and live under the threat of removal; leaving the country would mean losing the life they have built there.
narrative_ontology:constraint_stakeholder(border_legitimacy__sovereignty_reading, undocumented_residents, payer,
    powerless, biographical, trapped, national).

% Can invoke protection under international law, but meet detention, backlogged adjudication, and externalized processing. The legal pathway exists and is administered by the same authority that seeks to keep admissions low. Their options are constrained: the claim is their only lawful route, and abandoning it returns them to the circumstances they fled.
narrative_ontology:constraint_stakeholder(border_legitimacy__sovereignty_reading, asylum_seekers, payer,
    powerless, biographical, constrained, global).

% Patrol, screen, detain, and remove. They carry out the coercion the regime requires, work under political pressure when enforcement is either too weak or too harsh, and have little say in the rules they apply.
narrative_ontology:constraint_stakeholder(border_legitimacy__sovereignty_reading, border_enforcement_agencies, agenda_setter,
    moderate, biographical, constrained, national).

% Review removals and asylum denials, monitor detention conditions, and document rights violations. They can slow individual cases and set procedural limits, but they do not set admission policy.
narrative_ontology:constraint_stakeholder(border_legitimacy__sovereignty_reading, humanitarian_courts_and_legal_aid, observer,
    institutional, generational, analytical, national).

narrative_ontology:fixing_cost_class(border_legitimacy__sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Assigns every person and territory to a responsible political authority: it fixes jurisdiction, allocates responsibility for protection and welfare, defines membership in a political community, and makes boundaries mutual so that territorial conflict is replaced by legal order. The admission regime is the operational edge of that allocation.
% TRANSFER_FUNCTION: Moves people, labor, and the costs of exclusion: labor and welfare opportunities are preserved for citizens and employers in the receiving state while would-be entrants lose access; authority and territorial control accrue to the state; fees accrue to intermediaries. The excluded bear the costs in lost opportunity, danger, and family separation.
% ABSENT_VOICES: Would-be migrants have no vote in the states that exclude them, and undocumented residents have no political voice where they live; both would contest the rules if seated in the conversation that sets them. Also absent from that conversation are the residents of sending states who bear the labor-export consequences.
% DISAPPEARANCE_RATIONALE: If the exclusion authority vanished overnight, admission, labor markets, welfare redistribution, and jurisdictional responsibility would reorganize immediately: states would have to reallocate the responsibility for protection they currently assign at the border, and political community membership would lose its operative boundary. The world would rearrange, though not necessarily collapse.
% FOUNDING_PROBLEM: How to divide the earth among political communities with stable jurisdictions, assign responsibility for protection, and prevent territorial conflict.
% FOUNDING_PROBLEM_CORROBORATION: States and international lawyers attest the problem is still live, citing security, self-government, and responsibility allocation. Outside the beneficiary set, human-rights courts, refugee agencies, and migration scholars attest that the original jurisdictional problem could be solved without excluding migrants, and that the arrangement now serves labor control and sovereignty assertion as much as the founding problem. No party outside the benefiting set attests the strong exclusion mandate as still necessary.
narrative_ontology:disappearance_verdict(border_legitimacy__sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(border_legitimacy__sovereignty_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(border_legitimacy__sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(border_legitimacy__sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(border_legitimacy__sovereignty_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(border_legitimacy__sovereignty_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(border_legitimacy__sovereignty_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(border_legitimacy__sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.72: exclusion imposes large, durable costs on people who did not choose them (denial of entry, detention, deportability, dangerous journeys) and the arrangement's persistence rests on enforcement rather than the consent of those governed. Suppression is 0.78 because the regime is coercive at its edge (detention, removal, fences, carrier sanctions, externalized processing) and lawful alternatives for would-be entrants are narrow by design. Theater is 0.32: the security and humanitarian-management functions are real, but a visible share of enforcement demonstrates control rather than producing it. Accessibility collapse is 0.58: once the regime is understood, lawful alternatives for most would-be migrants do collapse, yet irregular routes, asylum claims, and policy reversal remain available. Resistance is 0.42: evasion, smuggling, migrant-rights advocacy, sanctuary practices, and scholarly critique are real, but publics in receiving states broadly support admission control. The claimed type is tangled_rope: the coordination function is genuine (jurisdiction, responsibility for protection, political community) and the extraction is genuine and asymmetric (migrants pay; citizens, the state, and intermediaries collect), held in place by active enforcement. Claim and metrics are authored independently; the engine computes per-seat types. The temporal series share one grid (1648, 1914, 1951, 1989, 2001, 2015, 2024) so no metric is sampled at a time another is not.
 *
 * PERSPECTIVAL GAP:
 *   From the state and citizen seats the arrangement is experienced as coordination: it secures a political community, a welfare system, and a legal order, and its coercion looks like ordinary law enforcement. From the excluded migrant seat the same structure is experienced as coercive denial with no voice and no exit; from the undocumented resident seat as a permanent condition of deportability that discounts their labor; from the asylum seeker seat as a protected status administered through deterrence. From the smuggling network's seat it is a business opportunity. The engine computes these divergences from the stakeholder structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (citizens, the state, smuggling intermediaries) are declared on the beneficiary side with exit options that keep them mobile or merely constrained, so they sit near the beneficiary end of the directionality scale. Victims (would-be migrants, undocumented residents, asylum seekers) are declared as payers; trapped seats sit nearest the full-target end, while constrained seats such as asylum seekers, whose legal claim gives them some mobility, sit high but not maximal. The state holds two seats at once (agenda setter and beneficiary), so it is genuinely dual-positioned. No directionality overrides are declared: the derivation from beneficiary and victim declarations plus exit options already captures the structure.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (jurisdictional allocation and responsibility for protection) may be substantially solved while the exclusion regime persists for other functions: labor control, sovereignty assertion, and domestic political competition over migration. The R5 mismatch consumer reads founding_problem_status (contested) against disappearance_verdict (world_rearranges); a contested status does not trigger the capture flag, whereas a dead status with a world that would rearrange would. The fixing_cost is authored as prohibitive: no single receiving state can remove the constraint unilaterally, because unilateral openness transfers control to other states and exposes the opener to competitive and domestic costs that exceed its own benefit, so the cost to fix is prohibitive for whoever could fix it even though the aggregate benefit of fixing is large. The tangled_rope classification prevents mislabeling in both directions: the coordination component is real, so the arrangement is not pure extraction, and the extraction component is real, so it is not pure coordination either.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Which reading of border_legitimacy correctly grounds the admission regime: sovereignty, freedom of movement, or humanitarian obligation?',
    'Normative argument plus legal-institutional analysis of how border authority is actually justified and constrained across jurisdictions.',
    'If the freedom_of_movement reading grounds it, the exclusion is presumptively illegitimate and the same arrangement reads as extraction with a thin coordination cover; if sovereignty grounds it, the exclusion is legitimate constraint and the extraction is a cost of legitimate order. The metric series is authored over the shared referent, so this omega records the committer disagreement without changing extractiveness.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Which kernel reading grounds the arrangement.').

omega_variable(
    territorial_exclusion_necessity,
    'Is exclusion necessary to any political order (bounded membership as a structural condition) or contingent to the modern state system?',
    'Comparative institutional analysis: open-border zones such as Schengen, the historical free-migration period before 1914, common travel areas, and municipal-level open-access cases, checking which coordination functions actually fail without boundaries.',
    'If necessary, the extraction is largely irreducible and the arrangement sits near a natural limit; if contingent, the high extractiveness on exclusion is a choice sustained by enforcement and the coordination function could be severed from it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(territorial_exclusion_necessity, empirical, 'Whether bounded membership is structurally necessary.').

omega_variable(
    lawful_exclusion_victim_status,
    'Is legally authorized exclusion a cost that states may impose, or an injury that makes the excluded a victim regardless of legality?',
    'Examining how comparable legal systems treat lawful but severe impositions, and whether the victim concept in the framework tracks harm borne or wrongfulness.',
    'If legality removes victim status, extractiveness on exclusion drops sharply for this reading; if harm borne is the test, the sovereignty reading''s legitimacy claim coexists with high extractiveness and the excluded remain in the victim set.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(lawful_exclusion_victim_status, conceptual, 'Whether lawful exclusion constitutes victims.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(border_legitimacy__sovereignty_reading, 1648, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bord_tr_t1648, border_legitimacy__sovereignty_reading, theater_ratio, 1648, 0.08).
narrative_ontology:measurement(bord_tr_t1914, border_legitimacy__sovereignty_reading, theater_ratio, 1914, 0.12).
narrative_ontology:measurement(bord_tr_t1951, border_legitimacy__sovereignty_reading, theater_ratio, 1951, 0.18).
narrative_ontology:measurement(bord_tr_t1989, border_legitimacy__sovereignty_reading, theater_ratio, 1989, 0.2).
narrative_ontology:measurement(bord_tr_t2001, border_legitimacy__sovereignty_reading, theater_ratio, 2001, 0.24).
narrative_ontology:measurement(bord_tr_t2015, border_legitimacy__sovereignty_reading, theater_ratio, 2015, 0.28).
narrative_ontology:measurement(bord_tr_t2024, border_legitimacy__sovereignty_reading, theater_ratio, 2024, 0.32).

% Extraction over time
narrative_ontology:measurement(bord_be_t1648, border_legitimacy__sovereignty_reading, base_extractiveness, 1648, 0.35).
narrative_ontology:measurement(bord_be_t1914, border_legitimacy__sovereignty_reading, base_extractiveness, 1914, 0.5).
narrative_ontology:measurement(bord_be_t1951, border_legitimacy__sovereignty_reading, base_extractiveness, 1951, 0.56).
narrative_ontology:measurement(bord_be_t1989, border_legitimacy__sovereignty_reading, base_extractiveness, 1989, 0.6).
narrative_ontology:measurement(bord_be_t2001, border_legitimacy__sovereignty_reading, base_extractiveness, 2001, 0.64).
narrative_ontology:measurement(bord_be_t2015, border_legitimacy__sovereignty_reading, base_extractiveness, 2015, 0.69).
narrative_ontology:measurement(bord_be_t2024, border_legitimacy__sovereignty_reading, base_extractiveness, 2024, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(bord_su_t1648, border_legitimacy__sovereignty_reading, suppression_requirement, 1648, 0.2).
narrative_ontology:measurement(bord_su_t1914, border_legitimacy__sovereignty_reading, suppression_requirement, 1914, 0.38).
narrative_ontology:measurement(bord_su_t1951, border_legitimacy__sovereignty_reading, suppression_requirement, 1951, 0.48).
narrative_ontology:measurement(bord_su_t1989, border_legitimacy__sovereignty_reading, suppression_requirement, 1989, 0.58).
narrative_ontology:measurement(bord_su_t2001, border_legitimacy__sovereignty_reading, suppression_requirement, 2001, 0.66).
narrative_ontology:measurement(bord_su_t2015, border_legitimacy__sovereignty_reading, suppression_requirement, 2015, 0.74).
narrative_ontology:measurement(bord_su_t2024, border_legitimacy__sovereignty_reading, suppression_requirement, 2024, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(border_legitimacy__sovereignty_reading, identity_coordination).
narrative_ontology:affects_constraint(border_legitimacy__sovereignty_reading, freedom_of_movement_reading).
narrative_ontology:affects_constraint(border_legitimacy__sovereignty_reading, humanitarian_obligation_reading).

% DUAL FORMULATION NOTE:
% Kernel family border_legitimacy: this sovereignty_reading shares its referent (the standing admission regime) with freedom_of_movement_reading and humanitarian_obligation_reading. The readings differ because they assess the same arrangement by different lights: sovereignty sees legitimate constraint with justified exclusion; freedom of movement sees presumptive illegitimacy and therefore higher extractiveness; humanitarian obligation sees a bounded duty of admission, an intermediate position. Each is authored as its own constraint with its own metrics; none is folded into another.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
