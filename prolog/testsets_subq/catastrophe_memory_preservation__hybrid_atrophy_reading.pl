% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_preservation__hybrid_atrophy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_preservation__hybrid_atrophy_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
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
 *   constraint_id: catastrophe_memory_preservation__hybrid_atrophy_reading
 *   human_readable: Catastrophe Commemoration Rite (Hybrid Atrophy Reading)
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   A generational commemorative rite carries the memory of a catastrophe
 *   that once threatened a community's survival. In its historical setting
 *   the rite encoded practical hazard knowledge alongside the memory: when to
 *   flee, whom to trust, which routes and seasons were dangerous, how to
 *   reconstitute a household after loss. Under modernity the environment
 *   those practices were selected for has changed; schools, archives,
 *   insurance, kin networks, and state warning systems now carry most
 *   operational hazard knowledge. The rite persists as a dense calendar of
 *   fasts, vigils, and mourning duties, sustained by real grief work,
 *   communal identity, and institutional continuity. This reading treats the
 *   survival function as environment-indexed and largely atrophied, the
 *   mourning function as genuine but residual, and the arrangement as
 *   imposing a moderate, declining burden on present-generation households
 *   and ritual laborers while returning mainly identity cohesion to the
 *   community. The metrics are authored independently of the claimed type:
 *   the claim is that this is an atrophied former function maintained by
 *   inertia and performed continuity, and the numbers describe what is
 *   actually borne and returned.
 *
 * KEY AGENTS:
 *   - liturgical_custodians: administers and interprets the rite, controls the authorized memory (institutional/identity_locked)
 *   - orthoprax_households: observes the calendar and bears its cost (moderate/constrained)
 *   - communal_identity_recipients: collects belonging and mutual-aid access (organized/mobile)
 *   - ritual_labor_bearers: performs preparation and mourning logistics (powerless/constrained)
 *   - lapsed_descendants: doubts or has left; not admitted to the authorized conversation (moderate/mobile)
 *   - comparative_religion_scholars: studies whether the rite transmits competence or continuity (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_preservation__hybrid_atrophy_reading, 0.35).
domain_priors:suppression_score(catastrophe_memory_preservation__hybrid_atrophy_reading, 0.28).
domain_priors:theater_ratio(catastrophe_memory_preservation__hybrid_atrophy_reading, 0.72).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_preservation__hybrid_atrophy_reading, extractiveness, 0.35).
narrative_ontology:constraint_metric(catastrophe_memory_preservation__hybrid_atrophy_reading, suppression_requirement, 0.28).
narrative_ontology:constraint_metric(catastrophe_memory_preservation__hybrid_atrophy_reading, theater_ratio, 0.72).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_preservation__hybrid_atrophy_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(catastrophe_memory_preservation__hybrid_atrophy_reading, resistance, 0.32).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_preservation__hybrid_atrophy_reading, piton).
narrative_ontology:human_readable(catastrophe_memory_preservation__hybrid_atrophy_reading, "Catastrophe Commemoration Rite (Hybrid Atrophy Reading)").
narrative_ontology:topic_domain(catastrophe_memory_preservation__hybrid_atrophy_reading, "religious_studies/collective_memory/ritual_practice").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_preservation__hybrid_atrophy_reading, '03a82f0c-7bf1-463b-a041-8f49d763952e').
narrative_ontology:cs_kernel_codification('03a82f0c-7bf1-463b-a041-8f49d763952e', distributed).
narrative_ontology:cs_authority_grounding('03a82f0c-7bf1-463b-a041-8f49d763952e', practice).
narrative_ontology:cs_interpretation_layer_present('03a82f0c-7bf1-463b-a041-8f49d763952e').
narrative_ontology:cs_reading_relation('03a82f0c-7bf1-463b-a041-8f49d763952e', catastrophe_memory_preservation__survival_competence_reading, influences).
narrative_ontology:cs_reading_relation('03a82f0c-7bf1-463b-a041-8f49d763952e', catastrophe_memory_preservation__mourning_practice_reading, coexists_with).
narrative_ontology:cs_axiom('03a82f0c-7bf1-463b-a041-8f49d763952e', foundational, survival_function_is_environment_indexed).
narrative_ontology:cs_axiom_status(survival_function_is_environment_indexed, holdable).
narrative_ontology:cs_axiom_grounding('03a82f0c-7bf1-463b-a041-8f49d763952e', survival_function_is_environment_indexed, empirically_contingent).
narrative_ontology:cs_axiom('03a82f0c-7bf1-463b-a041-8f49d763952e', secondary, mourning_residue_does_not_restore_operational_transfer).
narrative_ontology:cs_axiom_status(mourning_residue_does_not_restore_operational_transfer, holdable).
narrative_ontology:cs_axiom_grounding('03a82f0c-7bf1-463b-a041-8f49d763952e', mourning_residue_does_not_restore_operational_transfer, empirically_contingent).
narrative_ontology:cs_reference_frame('03a82f0c-7bf1-463b-a041-8f49d763952e', operational_memory_rite).
narrative_ontology:cs_drift_state('03a82f0c-7bf1-463b-a041-8f49d763952e', late_modern_secularization, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('03a82f0c-7bf1-463b-a041-8f49d763952e', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_preservation__hybrid_atrophy_reading, catastrophe_memory_preservation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_preservation__hybrid_atrophy_reading, communal_identity_recipients).
narrative_ontology:constraint_victim(catastrophe_memory_preservation__hybrid_atrophy_reading, orthoprax_households).
narrative_ontology:constraint_victim(catastrophe_memory_preservation__hybrid_atrophy_reading, ritual_labor_bearers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer the commemorative calendar, authorize which readings of the catastrophe may be preached, and train the next cohort of officiants. They receive deference, a modest institutional livelihood, and control over the memory's public form; most of what they collect is reinvested in maintaining buildings, calendars, and pastoral labor. Their authority is fused with the institution's continuity: they cannot abandon the rite without losing the professional and personal identity built around it.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__hybrid_atrophy_reading, liturgical_custodians, agenda_setter,
    institutional, generational, identity_locked, national).

% Observe the fasts, dietary rules, pilgrimage obligations, and mourning duties on the inherited calendar, spending time, income, and emotional labor. The memory they transmit is vivid, but the practical hazard knowledge it once carried has largely moved to schools, archives, and state warning systems. Leaving means accepting social distance from family and community; staying means carrying obligations whose adaptive return is hard to demonstrate.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__hybrid_atrophy_reading, orthoprax_households, payer,
    moderate, biographical, constrained, regional).

% Draw belonging, boundary definition, and access to mutual-aid networks from the shared commemoration. The benefit does not depend on whether the operational content survives: cohesion is produced by gathering and remembering together. Members can move to other communities or identity sources at moderate cost.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__hybrid_atrophy_reading, communal_identity_recipients, beneficiary,
    organized, generational, mobile, regional).

% Prepare the spaces, food, and burial and mourning logistics that make the rite happen, typically without the authority or visibility of the officiants. They absorb the unglamorous portion of the burden and have the least say over how the memory is interpreted.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__hybrid_atrophy_reading, ritual_labor_bearers, payer,
    powerless, biographical, constrained, local).

% Have left or openly doubt the inherited practice, often while remaining tied to family and community by other bonds. They would argue that the survival justification is obsolete and that the burden falls unevenly, but the authorized conversation about the rite is conducted without them. Exit is available to them personally, at the price of estrangement from those who stay.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__hybrid_atrophy_reading, lapsed_descendants, excluded,
    moderate, biographical, mobile, regional).

% Study whether commemorative rites transmit operational knowledge or symbolic continuity, comparing communities that keep, modify, or drop the practice. They neither pay nor collect; their analysis can support or undermine either justification, and participants know their findings may be used by reformers and custodians alike.
narrative_ontology:constraint_stakeholder(catastrophe_memory_preservation__hybrid_atrophy_reading, comparative_religion_scholars, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_preservation__hybrid_atrophy_reading, diffuse).
narrative_ontology:fixing_cost_class(catastrophe_memory_preservation__hybrid_atrophy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates a shared calendrical memory and a bounded community of mutual obligation: the rite synchronizes households on one calendar, marks membership boundaries, channels structured grief work, and provides mutual-aid access. In its historical setting it also encoded hazard recognition, alliance signals, and reconstitution knowledge after loss.
% TRANSFER_FUNCTION: Moves time, income, and emotional labor from households (and disproportionately from ritual labor bearers) into a commemorative institution and a communal identity pool; transmits the authorized memory narrative and residual deference to custodians. The operational hazard knowledge it once returned now flows mostly from other institutions, so the return to those who pay has thinned.
% ABSENT_VOICES: Lapsed descendants and doubting members, who would argue that the survival framing is obsolete and the burden misallocated; historians of disaster memory, who would dispute the operational-competence claim; ritual laborers, whose burden is real but whose interpretation is not authorized; and the catastrophe dead themselves, who cannot testify. They appear here as excluded or observer seats, not as participants in the authorized reading.
% DISAPPEARANCE_RATIONALE: Households' calendars, mutual-aid obligations, and mourning support would reorganize around secular or alternative institutions within a generation, and identity boundary work would migrate to other markers. The operational-survival function would barely register its absence, since archives, schools, insurance, and state warning systems now carry hazard knowledge. Because the mourning and identity functions organize real arrangements, the verdict is rearrangement rather than no change.
% FOUNDING_PROBLEM: To carry the memory and practical hazard knowledge of a catastrophe across generations so that descendants could recognize recurrence and survive it, and to give the dead and the survivors a structured form of commemoration.
% FOUNDING_PROBLEM_CORROBORATION: Custodians attest that the problem is live, arguing that memory of persecution still protects against assimilation and recurrence. Outside the beneficiary set, historians of disaster memory, folklorists of oral hazard knowledge, and lapsed descendants attest that operational content has migrated to other institutions and the rite now performs identity and mourning. No single outside source adjudicates; the comparative record is mixed, which is why the status is contested rather than live or dead.
narrative_ontology:disappearance_verdict(catastrophe_memory_preservation__hybrid_atrophy_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_preservation__hybrid_atrophy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_preservation__hybrid_atrophy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_preservation__hybrid_atrophy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_preservation__hybrid_atrophy_reading, 0.35, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_preservation__hybrid_atrophy_reading_tests).
:- end_tests(catastrophe_memory_preservation__hybrid_atrophy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate and declining (0.52 at t=0 to 0.35 at t=100): as participation becomes voluntary and hazard knowledge migrates to other institutions, the per-capita burden falls, but it does not reach zero because calendrical and mourning obligations remain costly and socially enforced. Theater ratio rises (0.28 to 0.72) as the survival justification is increasingly performed rather than delivered: commemorative rhetoric asserts protective continuity while the operational content is no longer transmitted. Suppression is low (0.28) because exit is socially costly rather than physically barred. Accessibility collapse is moderate (0.45): the rite's totalizing memory frame makes alternatives such as secular commemoration, historical scholarship, or other communities less visible than they are. Resistance is moderate-low (0.32), mounted by reformers, lapsed descendants, and historians who dispute the competence claim. The drift is not explicitly acknowledged by the authority structure, which continues to present the rite as living continuity even where interpretive elites quietly reframe it, so the drift state is authored as substantial and unacknowledged. Both tracked metrics share one time grid (0, 20, 40, 60, 80, 100) so no metric is sampled on a different schedule than another.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge structurally. Custodians are identity-locked administrators: from their seat the rite is a sacred trust and a life's work, and challenge reads as a threat to continuity rather than as a burden. Households are constrained payers who experience the same calendar as an obligation whose return is hard to demonstrate. Identity recipients are mobile beneficiaries for whom the rite works: they collect cohesion and can leave if it stops working. Ritual laborers bear the least visible cost with the least authority. Scholars sit outside both cost and benefit. Because these seats differ in exit options and in what flows to or from them, the engine should compute different seat classifications from the same constraint data.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary and victim declarations drive directionality. communal_identity_recipients are declared beneficiaries: they collect cohesion without administering the rite, and their mobility damps effective extraction toward the beneficiary end. orthoprax_households and ritual_labor_bearers are declared victims: cost flows from them, and constrained exit pushes them toward the target end, with laborers nearer full target because they lack even interpretive authority. Custodians are neither declared beneficiary nor victim: they hold institutional power but identity-locked exit, so their structural position is mixed, prestige and control against maintenance cost and locked identity, and should land nearer the symmetric middle than a naive power fallback would place them. The historical survival beneficiary cannot appear as a seat: it is a past population, and its gains are the counterfactual against which present cost is measured.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was survival transmission; the function has atrophied while the institution persists. The reading distinguishes two errors. Treating the rite as pure extraction would miss real mourning coordination and real identity goods and would misread voluntary participation. Treating it as pure coordination would take the survival justification at face value and miss that the present generation pays for a function that no longer returns. The hybrid account instead locates the atrophy precisely: the coordination that remains is mourning and identity, the mandate that persists in rhetoric is survival, and the cost falls on those who inherit both. No seat captures the residual flow: the identity good is non-appropriable and the custodians' receipts are largely consumed by maintenance, which is why gain_flow is authored as diffuse rather than naming a capturer. Fixing cost is prohibitive: removing the arrangement would require dismantling a living community practice and its mourning support, a cost no single actor could recover from any benefit of removal. Whether any party profits enough to maintain it or is hurt enough to fix it is left open in the piton_vs_tangled_rope omega; the mandate has outlived its function but not its constituency.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is the hybrid_atrophy_reading of the kernel catastrophe_memory_preservation: is the operational survival function genuinely atrophied under modernity, or has it merely migrated to a different transmission channel?',
    'Compare hazard-recognition and survival outcomes across communities that retain versus drop the rite while holding other transmission channels (schools, archives, state warning systems, kin networks) constant; supplement with documented cases where ritual content demonstrably encoded operational knowledge later acted upon.',
    'If atrophied, the constraint is an atrophied former function whose beneficiaries have shifted from historical survival to in-group identity and whose extraction is residual and declining; if merely migrated, the survival_competence_reading is closer to true and the practice remains a coordination mechanism with adaptive payoff.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, empirical, 'Kernel catastrophe_memory_preservation, reading hybrid_atrophy_reading. The disagreement is located on the operational-transfer claim: survival_competence_reading holds the rite still transmits threat-recognition; mourning_practice_reading holds it never carried operational transfer and preserves only symbolic continuity; this reading holds transfer was real, is environment-indexed, and has atrophied into mourning residue.').

omega_variable(
    beneficiary_shift_survival_to_identity,
    'Has the beneficiary structure shifted from historical survival to in-group identity, leaving present-generation households and ritual laborers bearing cost without adaptive payoff?',
    'Measure what participants actually receive: hazard-relevant knowledge and preparedness among participants versus matched non-participants, against identity cohesion, mutual-aid access, and grief-support outcomes.',
    'If identity is the only return, the coordination function is identity_coordination and the burden is a residual cost with no adaptive transfer; if operational returns persist, part of the burden is the price of real coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_shift_survival_to_identity, empirical, 'Whether the return on the practice has shifted from survival competence to in-group identity goods.').

omega_variable(
    piton_vs_tangled_rope,
    'Is this an atrophied former function maintained by inertia and performance, or a live mourning and identity coordination with asymmetric custodial extraction?',
    'Assess whether any party is hurt enough to fix it or benefits enough to maintain it: compare maintenance effort and institutional revenue against the quality of mourning support and identity goods delivered, and observe whether removal would meet indifference or organized resistance.',
    'Determines the seat classifications: inertia implies diffuse cost with no capturer; live asymmetric coordination implies identifiable beneficiaries and payers.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(piton_vs_tangled_rope, conceptual, 'Whether the residual arrangement is best described as atrophied maintenance or as ongoing coordinated extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_preservation__hybrid_atrophy_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_preservation__hybrid_atrophy_reading, theater_ratio, 0, 0.28).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_preservation__hybrid_atrophy_reading, theater_ratio, 20, 0.36).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_preservation__hybrid_atrophy_reading, theater_ratio, 40, 0.45).
narrative_ontology:measurement(cata_tr_t60, catastrophe_memory_preservation__hybrid_atrophy_reading, theater_ratio, 60, 0.55).
narrative_ontology:measurement(cata_tr_t80, catastrophe_memory_preservation__hybrid_atrophy_reading, theater_ratio, 80, 0.64).
narrative_ontology:measurement(cata_tr_t100, catastrophe_memory_preservation__hybrid_atrophy_reading, theater_ratio, 100, 0.72).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_preservation__hybrid_atrophy_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_preservation__hybrid_atrophy_reading, base_extractiveness, 20, 0.5).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_preservation__hybrid_atrophy_reading, base_extractiveness, 40, 0.47).
narrative_ontology:measurement(cata_be_t60, catastrophe_memory_preservation__hybrid_atrophy_reading, base_extractiveness, 60, 0.43).
narrative_ontology:measurement(cata_be_t80, catastrophe_memory_preservation__hybrid_atrophy_reading, base_extractiveness, 80, 0.39).
narrative_ontology:measurement(cata_be_t100, catastrophe_memory_preservation__hybrid_atrophy_reading, base_extractiveness, 100, 0.35).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(catastrophe_memory_preservation__hybrid_atrophy_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_preservation__hybrid_atrophy_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_preservation__hybrid_atrophy_reading, catastrophe_memory_preservation__survival_competence_reading).
narrative_ontology:affects_constraint(catastrophe_memory_preservation__hybrid_atrophy_reading, catastrophe_memory_preservation__mourning_practice_reading).

% DUAL FORMULATION NOTE:
% The kernel catastrophe_memory_preservation decomposes into three readings with structurally different extraction profiles: survival_competence_reading (operational transmission intact, low extraction), mourning_practice_reading (symbolic continuity only, low-to-moderate extraction), and this hybrid_atrophy_reading (real transfer that has atrophied, moderate and declining extraction borne by present-generation households and ritual laborers). They are separate constraints with separate stakeholders and metrics; the edges record that evidence gathered for one changes the legitimacy conditions of the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
