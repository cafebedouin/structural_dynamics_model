% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_kernel__symbol_continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_kernel__symbol_continuity_reading, []).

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
    narrative_ontology:stakeholder_non_agent/2,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: catastrophe_memory_kernel__symbol_continuity_reading
 *   human_readable: Mourning Liturgy as Carrier of Symbolic Continuity and Collective Identity
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   This story is the symbol-continuity reading of the catastrophe-memory
 *   kernel: the mourning rite is understood as the carrier that preserves a
 *   community's symbolic world and its sense of itself across catastrophe.
 *   The reading personifies what it preserves as tradition-continuity itself,
 *   but the schema requires actors, so the beneficiary seat is resolved to
 *   the coalition that carries the tradition (the mourning congregation and
 *   the liturgical officiants), while tradition continuity is recorded as a
 *   vindicated proposition. The cost the reading names as adaptive
 *   modification is likewise resolved to the agents who propose or embody it
 *   (liturgical reformers and grief dissenters). Metrics are authored
 *   independently of the claim: extractiveness is low because the rite
 *   transfers little material surplus, while the same structure still
 *   coordinates some parties and disciplines others.
 *
 * KEY AGENTS:
 *   - mourning_congregation: primary beneficiary (organized/constrained) - receives identity continuity and mutual recognition
 *   - liturgical_officiants: agenda setter and secondary beneficiary (institutional/constrained) - administers the form and derives standing from its continuity
 *   - grief_dissenters: primary payer (powerless/identity_locked) - bears the cost of the form's rigidity
 *   - liturgical_reformers: secondary payer (moderate/constrained) - proposes adaptive modification and bears the loyalty cost
 *   - uncommemorated_dead: excluded non-agent (powerless/trapped) - named by no liturgy
 *   - memory_studies_scholars: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_kernel__symbol_continuity_reading, 0.24).
domain_priors:suppression_score(catastrophe_memory_kernel__symbol_continuity_reading, 0.3).
domain_priors:theater_ratio(catastrophe_memory_kernel__symbol_continuity_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_kernel__symbol_continuity_reading, extractiveness, 0.24).
narrative_ontology:constraint_metric(catastrophe_memory_kernel__symbol_continuity_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(catastrophe_memory_kernel__symbol_continuity_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_kernel__symbol_continuity_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(catastrophe_memory_kernel__symbol_continuity_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_kernel__symbol_continuity_reading, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_kernel__symbol_continuity_reading, "Mourning Liturgy as Carrier of Symbolic Continuity and Collective Identity").
narrative_ontology:topic_domain(catastrophe_memory_kernel__symbol_continuity_reading, "religious_studies/collective_memory/ritual_practice").

domain_priors:requires_active_enforcement(catastrophe_memory_kernel__symbol_continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_kernel__symbol_continuity_reading, 'e967058f-8176-412e-9ccd-f698c7c87852').
narrative_ontology:cs_kernel_codification('e967058f-8176-412e-9ccd-f698c7c87852', fixed_text).
narrative_ontology:cs_authority_grounding('e967058f-8176-412e-9ccd-f698c7c87852', lineage).
narrative_ontology:cs_interpretation_layer_present('e967058f-8176-412e-9ccd-f698c7c87852').
narrative_ontology:cs_reading_relation('e967058f-8176-412e-9ccd-f698c7c87852', catastrophe_memory_kernel__boundary_maintenance_reading, coexists_with).
narrative_ontology:cs_reading_relation('e967058f-8176-412e-9ccd-f698c7c87852', catastrophe_memory_kernel__survival_competence_reading, influences).
narrative_ontology:cs_reading_relation('e967058f-8176-412e-9ccd-f698c7c87852', catastrophe_memory_kernel__trauma_encoding_reading, coexists_with).
narrative_ontology:cs_axiom('e967058f-8176-412e-9ccd-f698c7c87852', foundational, continuity_of_form_constitutes_collective_identity).
narrative_ontology:cs_axiom_status(continuity_of_form_constitutes_collective_identity, holdable).
narrative_ontology:cs_axiom_grounding('e967058f-8176-412e-9ccd-f698c7c87852', continuity_of_form_constitutes_collective_identity, empirically_contingent).
narrative_ontology:cs_axiom('e967058f-8176-412e-9ccd-f698c7c87852', secondary, fidelity_to_the_dead_constrains_adaptation).
narrative_ontology:cs_axiom_status(fidelity_to_the_dead_constrains_adaptation, holdable).
narrative_ontology:cs_axiom_grounding('e967058f-8176-412e-9ccd-f698c7c87852', fidelity_to_the_dead_constrains_adaptation, deontological).
narrative_ontology:cs_reference_frame('e967058f-8176-412e-9ccd-f698c7c87852', liturgical_transmission_fidelity).
narrative_ontology:cs_drift_state('e967058f-8176-412e-9ccd-f698c7c87852', contemporary_pluralist_memory_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('e967058f-8176-412e-9ccd-f698c7c87852', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_kernel__symbol_continuity_reading, catastrophe_memory_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_kernel__symbol_continuity_reading, mourning_congregation).
narrative_ontology:constraint_beneficiary(catastrophe_memory_kernel__symbol_continuity_reading, liturgical_officiants).
narrative_ontology:constraint_victim(catastrophe_memory_kernel__symbol_continuity_reading, grief_dissenters).
narrative_ontology:constraint_victim(catastrophe_memory_kernel__symbol_continuity_reading, liturgical_reformers).
narrative_ontology:constraint_vindicates(catastrophe_memory_kernel__symbol_continuity_reading, tradition_continuity).
narrative_ontology:constraint_vindicates(catastrophe_memory_kernel__symbol_continuity_reading, symbolic_transmission_preserves_identity).
narrative_ontology:constraint_vindicates(catastrophe_memory_kernel__symbol_continuity_reading, mourning_practice_as_identity_marker).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Gathers for the mourning observances and finds its losses placed in a continuous story stretching back before the catastrophe and forward to descendants. Receives a shared calendar, a common language for grief, and mutual recognition as bearers of the same identity. Individual members can stop attending, but doing so means losing the company that mourns with them and the sense that their dead remain within the community's memory.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__symbol_continuity_reading, mourning_congregation, beneficiary,
    organized, generational, constrained, regional).

% Administers the memorial liturgy: decides what is recited, who may lead, and which dead are named. Derives standing from the continuity of the form and is answerable to the congregation for its integrity. Can revise the rite in principle, but every revision must be justified against the claim that the tradition has been faithfully transmitted.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__symbol_continuity_reading, liturgical_officiants, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_kernel__symbol_continuity_reading, liturgical_officiants, beneficiary).

% Mourners whose loss does not fit the authorized form: the death is not of the kind the liturgy names, the grief does not follow its sequence, or the words available do not hold what happened. Bear the labor of translating private loss into public form, or of mourning silently outside it. Leaving the community would relieve the mismatch but would also mean losing the only company that remembers their dead with them.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__symbol_continuity_reading, grief_dissenters, payer,
    powerless, biographical, identity_locked, local).

% Members who propose adapted language, added names, or a changed sequence so the rite can hold more of what the community has lived. Their proposals are evaluated against the continuity claim, and they bear the reputational cost of being read as disloyal to the dead. Can leave for another community, but at the cost of abandoning the specific tradition that formed them.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__symbol_continuity_reading, liturgical_reformers, payer,
    moderate, biographical, constrained, regional).

% The dead whom the rite does not name: those without surviving kin, those whose deaths the community does not recognize, those on the wrong side of a catastrophe's accounting. They have no voice in the liturgy's composition, and their absence from the memorial is what the dissenters' proposals would address.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__symbol_continuity_reading, uncommemorated_dead, excluded,
    powerless, civilizational, trapped, universal).
narrative_ontology:stakeholder_non_agent(catastrophe_memory_kernel__symbol_continuity_reading, uncommemorated_dead).

% Study how mourning liturgies carry identity across generations: comparing traditions, interviewing mourners, and debating whether the rite transmits symbols, competence, trauma, or boundaries. They have no stake in the rite's administration and can shift between the sibling readings as evidence warrants.
narrative_ontology:constraint_stakeholder(catastrophe_memory_kernel__symbol_continuity_reading, memory_studies_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_kernel__symbol_continuity_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared, repeatable form in which a community can place its losses in one continuous story, synchronize remembrance, and recognize each other as bearers of the same identity across generations.
% TRANSFER_FUNCTION: Moves attention, mourning labor, and interpretive authority from the congregation and from dissenting mourners toward the custodians of the form; what is transmitted is symbolic continuity and identity, not material surplus or survival capacity.
% ABSENT_VOICES: The uncommemorated dead cannot speak in the liturgy's composition; grief dissenters and reformers are seated but not heard in decisions about the form. Their objections would concern which losses the rite can hold and who pays for its continuity.
% DISAPPEARANCE_RATIONALE: If the rite vanished overnight, the congregation would have to find other carriers for collective memory (other rituals, memorial institutions, family practices), and the identity it sustains would be reorganized rather than unchanged; dissenters would lose both the constraint and the community it holds.
% FOUNDING_PROBLEM: Catastrophe breaks a community's ability to hold its dead and itself in one continuous story; the mourning rite was built to place the dead in a transmissible frame so the living can remain one people across generations.
% FOUNDING_PROBLEM_CORROBORATION: The officiants and congregation attest it from inside the tradition. Outside the beneficiary set, historians of religion and anthropologists document post-catastrophe consolidation of mourning liturgies across traditions, and dissenting mourners attest the problem while disputing that the authorized form solves it.
narrative_ontology:disappearance_verdict(catastrophe_memory_kernel__symbol_continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_kernel__symbol_continuity_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_kernel__symbol_continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_kernel__symbol_continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_kernel__symbol_continuity_reading, 0.24, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_kernel__symbol_continuity_reading_tests).
:- end_tests(catastrophe_memory_kernel__symbol_continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.24): the rite moves attention, labor, and authority rather than material surplus, and most participants receive the continuity they are asked to maintain. Suppression is moderate (0.30): conformity is held by social authority, inclusion in the memorial, and the cost of leaving a community that remembers one's dead, not by coercion. Theater is moderate-low (0.28): symbolic performance is the function, but some maintenance is commemorative display whose connection to the transmission it claims thins as direct memory fades. Accessibility collapse is 0.45: alternatives to the rite exist outside the community, but within it exit is costly and the form is taken as the only available language for grief. Resistance is 0.35: reformers and dissenters push against the form while most participants do not. The temporal series runs on one shared grid: extractiveness drifts slowly upward as custodianship institutionalizes, theater rises as direct memory fades, and suppression requirement falls as the rite routinizes from post-catastrophe intensity to inherited observance. The claimed type is tangled rope because the same structure that coordinates remembrance also imposes asymmetric costs on those whose loss or proposal does not fit the authorized form; from the congregation's seat it reads as pure coordination, from the dissenter's seat as extraction.
 *
 * PERSPECTIVAL GAP:
 *   From the officiant and congregation seats the rite is coordination: a shared form that makes collective mourning possible and carries identity across generations. From the dissenters' seat the same form is a demand that private loss be made speakable in words that may not hold it, with exit meaning the loss of the community that remembers one's dead. The scholars' seat can hold both descriptions at once. The engine computes these seat differences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The mourning congregation and the officiants are declared beneficiaries: the first receives identity continuity and mutual recognition, the second receives standing from administering the uninterrupted form. Dissenters and reformers are declared victims: they bear the labor of translating loss into the form (or of mourning outside it) and the reputational cost of proposing adaptation. The beneficiary seats therefore sit toward the beneficiary end of directionality and the victim seats toward the target end; the uncommemorated dead are an excluded non-agent and do not enter the derivation, and the scholars are an analytical observer with no stake in the rite's administration.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (holding a community's dead and its identity in one continuous story after catastrophe) is still live, so the constraint is not declared mandatrophic. Rising theater ratio is a warning, not a verdict: if transmission became commemorative performance with no identity yield, the reading's coordination story would thin toward piton-like inertia. Classifying as tangled rope rather than snare keeps the genuine coordination visible, and rather than rope keeps the dissenters' costs visible. If the rite were pure extraction the symbolic continuity would be cover; if pure coordination the asymmetric costs would be invisible. The receipt surface is authored diffuse: the yield is collective continuity, not a rent captured by one seat.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_symbol_continuity,
    'This constraint is one reading of catastrophe_memory_kernel (the symbol_continuity_reading). Which structural elements would the sibling readings change?',
    'Author each sibling as its own constraint story and compare structural data: the survival_competence reading moves the beneficiary set toward competence transmission and raises extractiveness; the trauma_encoding reading moves victims toward inheritors of encoded trauma; the boundary_maintenance reading moves the coordination function toward group demarcation.',
    'If the readings differ only in framing, the family collapses to one constraint; if they differ structurally, the difference is located in the transfer function and the beneficiary/victim sets, not in the shared ritual practice.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_symbol_continuity, conceptual, 'Kernel frame: symbol continuity as one reading of catastrophe memory').

omega_variable(
    symbolic_versus_operational_transmission,
    'Does the mourning rite transmit only symbolic continuity and identity, or does it also transmit operational survival competence?',
    'Comparative ethnography of communities that maintained the rite versus those that abandoned it, measuring identity persistence and survival-relevant outcomes independently.',
    'If competence transfers, the survival_competence_reading is partly vindicated and this reading''s low extractiveness understates the rite''s function; if not, the symbolic reading stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(symbolic_versus_operational_transmission, empirical, 'Whether ritual transmission is symbolic or competence-bearing').

omega_variable(
    rigidity_cost_source,
    'Are the costs borne by dissenters and reformers intrinsic to the mourning form, or products of the custodians'' enforcement choices?',
    'Compare communities using the same liturgy under different inclusion policies (who may lead, which deaths are named, how much variation is permitted).',
    'If the costs are enforcement-contingent, suppression is a policy variable and the tangled structure could loosen without losing continuity; if intrinsic, the cost is the price of continuity itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rigidity_cost_source, empirical, 'Whether ritual rigidity costs are intrinsic or enforced').

omega_variable(
    fixing_cost_class,
    'Is adapting the mourning rite to include dissenters cheap or prohibitive for the custodians who could do it?',
    'Observe actual revision episodes and measure the legitimacy cost borne by officiants after a successful liturgical change against the benefit to previously excluded mourners.',
    'Cheap would make the rigidity transient neglect; prohibitive would make it structural to the institution''s authority. The receipt surface''s cost half is left unauthored until this resolves.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(fixing_cost_class, empirical, 'Cost class of adapting the rite').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_kernel__symbol_continuity_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_kernel__symbol_continuity_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(cata_tr_t20, catastrophe_memory_kernel__symbol_continuity_reading, theater_ratio, 20, 0.16).
narrative_ontology:measurement(cata_tr_t40, catastrophe_memory_kernel__symbol_continuity_reading, theater_ratio, 40, 0.2).
narrative_ontology:measurement(cata_tr_t60, catastrophe_memory_kernel__symbol_continuity_reading, theater_ratio, 60, 0.24).
narrative_ontology:measurement(cata_tr_t80, catastrophe_memory_kernel__symbol_continuity_reading, theater_ratio, 80, 0.27).
narrative_ontology:measurement(cata_tr_t100, catastrophe_memory_kernel__symbol_continuity_reading, theater_ratio, 100, 0.28).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_kernel__symbol_continuity_reading, base_extractiveness, 0, 0.16).
narrative_ontology:measurement(cata_be_t20, catastrophe_memory_kernel__symbol_continuity_reading, base_extractiveness, 20, 0.18).
narrative_ontology:measurement(cata_be_t40, catastrophe_memory_kernel__symbol_continuity_reading, base_extractiveness, 40, 0.2).
narrative_ontology:measurement(cata_be_t60, catastrophe_memory_kernel__symbol_continuity_reading, base_extractiveness, 60, 0.22).
narrative_ontology:measurement(cata_be_t80, catastrophe_memory_kernel__symbol_continuity_reading, base_extractiveness, 80, 0.23).
narrative_ontology:measurement(cata_be_t100, catastrophe_memory_kernel__symbol_continuity_reading, base_extractiveness, 100, 0.24).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_memory_kernel__symbol_continuity_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(cata_su_t20, catastrophe_memory_kernel__symbol_continuity_reading, suppression_requirement, 20, 0.38).
narrative_ontology:measurement(cata_su_t40, catastrophe_memory_kernel__symbol_continuity_reading, suppression_requirement, 40, 0.34).
narrative_ontology:measurement(cata_su_t60, catastrophe_memory_kernel__symbol_continuity_reading, suppression_requirement, 60, 0.31).
narrative_ontology:measurement(cata_su_t80, catastrophe_memory_kernel__symbol_continuity_reading, suppression_requirement, 80, 0.3).
narrative_ontology:measurement(cata_su_t100, catastrophe_memory_kernel__symbol_continuity_reading, suppression_requirement, 100, 0.3).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_kernel__symbol_continuity_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_kernel__symbol_continuity_reading, catastrophe_memory_kernel__boundary_maintenance_reading).
narrative_ontology:affects_constraint(catastrophe_memory_kernel__symbol_continuity_reading, catastrophe_memory_kernel__survival_competence_reading).
narrative_ontology:affects_constraint(catastrophe_memory_kernel__symbol_continuity_reading, catastrophe_memory_kernel__trauma_encoding_reading).

% DUAL FORMULATION NOTE:
% The catastrophe-memory kernel decomposes into four readings of one persisting commitment: ritual as symbolic continuity, as survival competence, as trauma encoding, and as boundary maintenance. Each reading is a separate constraint with its own epsilon; this story is the symbol-continuity reading, which transmits identity through form without claiming operational survival yield.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
