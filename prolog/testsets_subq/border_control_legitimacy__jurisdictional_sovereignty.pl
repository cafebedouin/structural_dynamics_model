% ============================================================================
% CONSTRAINT STORY: border_control_legitimacy__jurisdictional_sovereignty
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_border_control_legitimacy__jurisdictional_sovereignty, []).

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
 *   constraint_id: border_control_legitimacy__jurisdictional_sovereignty
 *   human_readable: Territorial Admission Control Under Jurisdictional Sovereignty
 *   domain: political philosophy / international law / migration studies
 *
 * SUMMARY:
 *   This is one reading of the border_control_legitimacy kernel. It holds
 *   that sovereignty is jurisdictional authority, the power to regulate
 *   rights and obligations within territory, and that this authority does not
 *   by itself entail border closure. Admission control is therefore a
 *   separable power that must be justified by legitimacy: the protection
 *   obligations owed to persons present or claiming protection, the labor
 *   needs of the receiving economy, and the consent of residents. The reading
 *   acknowledges two victim sets (excluded migrants, and residents displaced
 *   or burdened by admission) and subjects enforcement to proportionality and
 *   necessity tests. Legitimacy crisis occurs when enforcement violates basic
 *   human rights or when admission undermines public consent. The metrics
 *   describe the standing arrangement, the admission regime running from 1951
 *   to the present, as this reading sees it: substantially extractive,
 *   heavily enforced, and with a substantial performative component.
 *
 * KEY AGENTS:
 *   - - territorial_state_administration: administrator of admission, detention, and removal (institutional/constrained) â sets and enforces the rules, bears legitimacy risk
 *   - - established_residents: protected population and consent holder (organized/constrained) â benefits, pays, and votes
 *   - - asylum_seekers_and_excluded_migrants: primary target (powerless/trapped) â bears exclusion, detention, and removal
 *   - - undocumented_migrant_workers: target (powerless/constrained) â bears deportability as a labor discipline
 *   - - employers_relying_on_migrant_labor: beneficiary (organized/arbitrage) â collects the labor-cost advantage
 *   - - detention_and_border_contractors: beneficiary (organized/mobile) â revenue scales with enforcement volume
 *   - - noncitizen_residents_without_vote: excluded seat (moderate/constrained) â governed and taxed, not represented
 *   - - regional_human_rights_courts: analytical observer (institutional/analytical) â adjudicates proportionality one measure at a time
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(border_control_legitimacy__jurisdictional_sovereignty, 0.58).
domain_priors:suppression_score(border_control_legitimacy__jurisdictional_sovereignty, 0.72).
domain_priors:theater_ratio(border_control_legitimacy__jurisdictional_sovereignty, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(border_control_legitimacy__jurisdictional_sovereignty, extractiveness, 0.58).
narrative_ontology:constraint_metric(border_control_legitimacy__jurisdictional_sovereignty, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(border_control_legitimacy__jurisdictional_sovereignty, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(border_control_legitimacy__jurisdictional_sovereignty, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(border_control_legitimacy__jurisdictional_sovereignty, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(border_control_legitimacy__jurisdictional_sovereignty, tangled_rope).
narrative_ontology:human_readable(border_control_legitimacy__jurisdictional_sovereignty, "Territorial Admission Control Under Jurisdictional Sovereignty").
narrative_ontology:topic_domain(border_control_legitimacy__jurisdictional_sovereignty, "political philosophy / international law / migration studies").

domain_priors:requires_active_enforcement(border_control_legitimacy__jurisdictional_sovereignty).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(border_control_legitimacy__jurisdictional_sovereignty, 'bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec').
narrative_ontology:cs_kernel_codification('bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec', fixed_text).
narrative_ontology:cs_authority_grounding('bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec', practice).
narrative_ontology:cs_interpretation_layer_present('bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec').
narrative_ontology:cs_reading_relation('bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec', border_control_legitimacy__sovereignty_primary, coexists_with).
narrative_ontology:cs_reading_relation('bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec', border_control_legitimacy__freedom_of_movement_primary, influences).
narrative_ontology:cs_axiom('bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec', foundational, jurisdiction_does_not_entail_border_closure).
narrative_ontology:cs_axiom_status(jurisdiction_does_not_entail_border_closure, holdable).
narrative_ontology:cs_axiom_grounding('bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec', jurisdiction_does_not_entail_border_closure, conventional).
narrative_ontology:cs_axiom('bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec', foundational, protection_obligations_constrain_admission_authority).
narrative_ontology:cs_axiom_status(protection_obligations_constrain_admission_authority, holdable).
narrative_ontology:cs_axiom_grounding('bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec', protection_obligations_constrain_admission_authority, deontological).
narrative_ontology:cs_axiom('bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec', secondary, public_consent_conditions_admission_legitimacy).
narrative_ontology:cs_axiom_status(public_consent_conditions_admission_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec', public_consent_conditions_admission_legitimacy, conventional).
narrative_ontology:cs_reference_frame('bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec', territorial_jurisdiction_bounded_by_protection_obligations).
narrative_ontology:cs_drift_state('bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec', contemporary_deterrence_and_externalization_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('bdbbcc74-8daa-40ce-94c9-e8a3fbe37cec', '').
narrative_ontology:cs_kernel_id(border_control_legitimacy__jurisdictional_sovereignty, border_control_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(border_control_legitimacy__jurisdictional_sovereignty, territorial_state_administration).
narrative_ontology:constraint_beneficiary(border_control_legitimacy__jurisdictional_sovereignty, established_residents).
narrative_ontology:constraint_beneficiary(border_control_legitimacy__jurisdictional_sovereignty, employers_relying_on_migrant_labor).
narrative_ontology:constraint_beneficiary(border_control_legitimacy__jurisdictional_sovereignty, detention_and_border_contractors).
narrative_ontology:constraint_victim(border_control_legitimacy__jurisdictional_sovereignty, asylum_seekers_and_excluded_migrants).
narrative_ontology:constraint_victim(border_control_legitimacy__jurisdictional_sovereignty, undocumented_migrant_workers).
narrative_ontology:constraint_victim(border_control_legitimacy__jurisdictional_sovereignty, noncitizen_residents_without_vote).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(border_control_legitimacy__jurisdictional_sovereignty, established_residents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers admission, detention, status determination, and removal, and issues the documents on which every other seat's legal position depends. It holds the jurisdictional competence this reading describes: the power to attach rights and obligations to persons present in the territory. It must justify each exercise as necessary and proportionate against protection obligations, labor needs, and the consent of the residents it answers to; courts and elections are the two ways its authority is corrected when it cannot.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__jurisdictional_sovereignty, territorial_state_administration, agenda_setter,
    institutional, generational, constrained, national).

% Receive the protection the arrangement exists to provide: public safety, enforceable rights, and wage and housing conditions that admission policy influences. They also bear admission's costs, including housing pressure, wage competition in some sectors, and fiscal strain in some services. Their consent is one of the three legitimacy weights; they express it through elections and public opinion, and they are the only seat whose voice is institutionally counted.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__jurisdictional_sovereignty, established_residents, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(border_control_legitimacy__jurisdictional_sovereignty, established_residents, payer).

% Ask to enter or remain and bear the cost of refusal: detention, expulsion, return to unsafe conditions, or life in limbo without work rights. They have no vote and no standing in the receiving state's political process, and under non-entree policies they often have no access to the territory in which their claim could be adjudicated. The exit the arrangement closes is the one they cannot control: leaving is not an option they hold.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__jurisdictional_sovereignty, asylum_seekers_and_excluded_migrants, payer,
    powerless, biographical, trapped, global).

% Work inside the territory without full legal status, so their rights are enforceable in theory and contingent in practice. Deportability sets the terms of their employment: they accept conditions and wages that status holders can refuse, and they pay taxes and rents while being ineligible for many of the protections those payments fund. Return to origin is formally available and often materially costly.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__jurisdictional_sovereignty, undocumented_migrant_workers, payer,
    powerless, biographical, constrained, national).

% Gain a disciplined labor supply from the combination of admission restrictions and deportability: workers who cannot easily change employers or bargain over conditions. They lobby for the admission categories and enforcement intensity that suit their sector and can relocate operations when a jurisdiction's rules tighten. They collect the labor-cost advantage that the enforcement apparatus produces.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__jurisdictional_sovereignty, employers_relying_on_migrant_labor, beneficiary,
    organized, biographical, arbitrage, national).

% Provide detention capacity, surveillance technology, transport, and processing services under public contracts. Revenue scales with enforcement volume rather than with protection outcomes, which gives them an interest in the apparatus's expansion and in the persistence of the demand it serves.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__jurisdictional_sovereignty, detention_and_border_contractors, beneficiary,
    organized, generational, mobile, national).

% Live, work, and pay taxes lawfully or semi-lawfully without electoral voice over the admission rules that determine their status and the enforcement intensity they face. They would have something to say about the balance of protection, labor, and consent because they are on all three sides of it, but the legitimacy calculus is conducted without them.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__jurisdictional_sovereignty, noncitizen_residents_without_vote, excluded,
    moderate, biographical, constrained, national).

% Adjudicate complaints that removal, detention, or non-admission violates rights the state is bound to respect. They can suspend an individual measure, order compensation, and articulate proportionality standards that reshape the enforcement apparatus over time, but they cannot set admission policy or allocate labor needs. Their seat is analytical: they read the structure and rule on its legality without collecting or paying.
narrative_ontology:constraint_stakeholder(border_control_legitimacy__jurisdictional_sovereignty, regional_human_rights_courts, observer,
    institutional, generational, analytical, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(border_control_legitimacy__jurisdictional_sovereignty, employers_relying_on_migrant_labor).
narrative_ontology:fixing_cost_class(border_control_legitimacy__jurisdictional_sovereignty, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a legal order in which rights and obligations attach to persons within a territory: it records identities, adjudicates claims, distributes work authorizations, provides protection to those who cannot return, and enforces the resulting statuses. It also coordinates the provision of public goods among residents by regulating the rate and composition of arrivals, which is the labor-market and fiscal side of the same mechanism.
% TRANSFER_FUNCTION: Moves labor and legal status from people outside the territory, who supply work under restricted rights, toward employers, residents, and administrative apparatuses inside it; and moves the costs of enforcement (detention, removal, exclusion, limbo) from the receiving polity onto excluded migrants and onto non-citizen residents who pay but do not vote.
% ABSENT_VOICES: People who would migrate and are never admitted, and those expelled, have no seat in the receiving state's deliberation; lawful non-citizen residents who pay taxes and are subject to the rules have no electoral voice; the publics of origin states appear only as diplomatic counterparties. Their objection would be that the legitimacy balance is computed by the parties standing on the winning side of it.
% DISAPPEARANCE_RATIONALE: If territorial admission control vanished overnight, labor markets, wages, housing, welfare systems, and the legal meaning of citizenship would reorganize within months; the apparatus that attaches status to persons would have to be rebuilt on another basis, and the states that now adjudicate protection claims would either absorb or refuse a large new population. The arrangement is not a natural fact: its parties, its revenues, and its protection functions all depend on it existing.
% FOUNDING_PROBLEM: In the aftermath of the Second World War, states faced mass statelessness and the refusal of refuge, and needed a framework that both recognized territorial jurisdiction over admission and guaranteed protection to persons who could not return home.
% FOUNDING_PROBLEM_CORROBORATION: UNHCR and regional human rights courts attest that the protection problem remains live while deterrence has displaced it in practice; states and their electorates attest that mass arrivals and labor-market strain make the original framework unsustainable. Each attests from its own seat and neither attests the other's account; no party outside the benefiting structure corroborates the claim that the arrangement still serves its founding purpose without qualification.
narrative_ontology:disappearance_verdict(border_control_legitimacy__jurisdictional_sovereignty, world_rearranges).
narrative_ontology:founding_problem_status(border_control_legitimacy__jurisdictional_sovereignty, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(border_control_legitimacy__jurisdictional_sovereignty, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(border_control_legitimacy__jurisdictional_sovereignty, 'none', 1).
narrative_ontology:epsilon_provenance(border_control_legitimacy__jurisdictional_sovereignty, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(border_control_legitimacy__jurisdictional_sovereignty_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(border_control_legitimacy__jurisdictional_sovereignty, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(border_control_legitimacy__jurisdictional_sovereignty_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The constraint is claimed as tangled rope: the admission regime solves real coordination problems (legal status, protection, labor matching) while extracting from identifiable parties through the same structure, and it cannot hold without active enforcement. The metrics are authored independently of that claim. Extractiveness (0.58) is substantial but not maximal because the protection function is real and non-rival for some claimants. Suppression (0.72) is higher than extractiveness because the regime's persistence under non-entree depends on coercion applied before adjudication rather than on the consent of the governed. Theater (0.45) is moderate: enforcement spending is only weakly related to measured flows, which are dominated by labor demand and status transitions rather than by patrols, so a substantial share of the apparatus is performative sovereignty. Accessibility collapse (0.62) is high for migrants and moderate for residents. Resistance (0.50) reflects active litigation, sanctuary practices, and political contestation. The measurement series run on one shared grid (1951, 1985, 2000, 2010, 2018, 2024) with the 1951 Refugee Convention as the reference point; suppression, extractiveness, and theater all rise as enforcement capacity, externalization, and deterrence infrastructure accumulate. No metric was tuned to produce a category.
 *
 * PERSPECTIVAL GAP:
 *   From the state administration's seat, the arrangement is jurisdictional housekeeping: applying rules to persons, with enforcement as a necessary backstop. From the asylum seeker's seat, the same rules are a wall operated before any adjudication of rights. From the employer's seat, the arrangement is a labor-supply parameter. From the non-citizen resident's seat, it is a status hierarchy that taxes without representation. From the rights court's seat, it is a set of individual measures to be tested one at a time. The engine computes these seats' positions from power, exit, and beneficiary/victim declarations; the prose only describes the asymmetry.
 *
 * DIRECTIONALITY LOGIC:
 *   The state administration, resident citizens, employers, and enforcement contractors are declared beneficiaries: the arrangement delivers authority, protection, labor, and revenue to them. Excluded migrants, undocumented workers, and non-voting residents are declared victims: they bear detention, expulsion, deportability, and political voicelessness. Exit options modulate the targets: asylum seekers are trapped (the arrangement closes the exit they would take), undocumented workers are constrained (return is formally possible and materially costly), non-voting residents are constrained. The beneficiaries' exits differ: employers hold arbitrage (they can relocate), contractors are mobile, resident citizens are constrained but have voice, and the administration is constrained by courts and elections. The trapped target's effective directionality sits nearest the full-target end; the arbitrage beneficiary's nearest the beneficiary end.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the protection regime's founding purpose is still served or whether the apparatus has outlived it. The data support a mixed verdict rather than a single one: the arrangement still performs real coordination (status adjudication, protection for some claimants, labor matching), which argues against a purely inertial reading, while the deterrence turn and the growth of enforcement capacity relative to adjudication capacity show genuine mandate drift. The dual victim set is what keeps the analysis from collapsing into either pure coordination or pure extraction: the same enforcement that protects residents also burdens them and the migrants, and the legitimacy test is precisely the question of how those burdens are weighted.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly do the three readings of the border_control_legitimacy kernel diverge structurally?',
    'Pairwise comparison of the readings on two axes: (a) whether territorial jurisdiction analytically entails entry control; (b) whether legitimacy is weighted primarily by public consent or by individual rights. Comparing the sibling stories'' beneficiary/victim sets and axioms locates each disagreement.',
    'If the readings diverge on (a) only, they are variants of one sovereignty claim and might be re-merged; if they diverge on both axes, the kernel genuinely decomposes into three constraints with different extractiveness.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the disagreement between jurisdictional_sovereignty, sovereignty_primary, and freedom_of_movement_primary.').

omega_variable(
    closure_authority_entailment,
    'Does sovereignty as jurisdictional authority analytically entail the power to determine who may enter the jurisdiction?',
    'Comparative constitutional and international-law analysis of legal orders that separate jurisdiction from entry control (EU internal borders, common-travel areas, treaty-based free-movement regimes), plus historical analysis of whether entry control is an incident of jurisdiction or a historically contingent accretion.',
    'If entailment holds, this reading collapses into sovereignty_primary and closure is a legitimate incident of jurisdiction; if it fails, the closure power needs independent justification and this reading''s proportionality framework governs.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(closure_authority_entailment, conceptual, 'Whether entry control is entailed by jurisdictional sovereignty or is a separable power.').

omega_variable(
    dual_victim_commensurability,
    'How should the harms borne by excluded migrants be weighed against the harms borne by displaced residents when both are real?',
    'Distributional analysis of who bears which costs, plus normative work on whether the two victim sets'' losses are comparable in kind (rights and bodily safety versus wages, housing, and fiscal burden).',
    'If the harms are incommensurable, proportionality review cannot be a single scalar test and the reading must specify a priority ordering; if commensurable, a cost-benefit standard could adjudicate admission levels.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(dual_victim_commensurability, preference, 'How to weigh the dual victim sets the reading acknowledges.').

omega_variable(
    enforcement_efficacy,
    'Does the enforcement apparatus actually determine admission outcomes, or is much of it performative relative to labor demand, visa categories, and overstaying?',
    'Comparison of border-enforcement spending with measured outcomes (apprehensions, overstays, labor demand) across jurisdictions, plus natural experiments where enforcement intensity changed while flows did not.',
    'High performativity would raise the theater ratio and shift the analysis toward the symbolic-maintenance account, weakening the coordination justification for the suppression burden.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_efficacy, empirical, 'Whether border enforcement is functional or largely symbolic.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(border_control_legitimacy__jurisdictional_sovereignty, 1951, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bord_tr_t1951, border_control_legitimacy__jurisdictional_sovereignty, theater_ratio, 1951, 0.15).
narrative_ontology:measurement(bord_tr_t1985, border_control_legitimacy__jurisdictional_sovereignty, theater_ratio, 1985, 0.2).
narrative_ontology:measurement(bord_tr_t2000, border_control_legitimacy__jurisdictional_sovereignty, theater_ratio, 2000, 0.28).
narrative_ontology:measurement(bord_tr_t2010, border_control_legitimacy__jurisdictional_sovereignty, theater_ratio, 2010, 0.34).
narrative_ontology:measurement(bord_tr_t2018, border_control_legitimacy__jurisdictional_sovereignty, theater_ratio, 2018, 0.4).
narrative_ontology:measurement(bord_tr_t2024, border_control_legitimacy__jurisdictional_sovereignty, theater_ratio, 2024, 0.45).

% Extraction over time
narrative_ontology:measurement(bord_be_t1951, border_control_legitimacy__jurisdictional_sovereignty, base_extractiveness, 1951, 0.36).
narrative_ontology:measurement(bord_be_t1985, border_control_legitimacy__jurisdictional_sovereignty, base_extractiveness, 1985, 0.41).
narrative_ontology:measurement(bord_be_t2000, border_control_legitimacy__jurisdictional_sovereignty, base_extractiveness, 2000, 0.47).
narrative_ontology:measurement(bord_be_t2010, border_control_legitimacy__jurisdictional_sovereignty, base_extractiveness, 2010, 0.52).
narrative_ontology:measurement(bord_be_t2018, border_control_legitimacy__jurisdictional_sovereignty, base_extractiveness, 2018, 0.56).
narrative_ontology:measurement(bord_be_t2024, border_control_legitimacy__jurisdictional_sovereignty, base_extractiveness, 2024, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(bord_su_t1951, border_control_legitimacy__jurisdictional_sovereignty, suppression_requirement, 1951, 0.28).
narrative_ontology:measurement(bord_su_t1985, border_control_legitimacy__jurisdictional_sovereignty, suppression_requirement, 1985, 0.38).
narrative_ontology:measurement(bord_su_t2000, border_control_legitimacy__jurisdictional_sovereignty, suppression_requirement, 2000, 0.5).
narrative_ontology:measurement(bord_su_t2010, border_control_legitimacy__jurisdictional_sovereignty, suppression_requirement, 2010, 0.6).
narrative_ontology:measurement(bord_su_t2018, border_control_legitimacy__jurisdictional_sovereignty, suppression_requirement, 2018, 0.68).
narrative_ontology:measurement(bord_su_t2024, border_control_legitimacy__jurisdictional_sovereignty, suppression_requirement, 2024, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(border_control_legitimacy__jurisdictional_sovereignty, enforcement_mechanism).
narrative_ontology:affects_constraint(border_control_legitimacy__jurisdictional_sovereignty, border_control_legitimacy__sovereignty_primary).
narrative_ontology:affects_constraint(border_control_legitimacy__jurisdictional_sovereignty, border_control_legitimacy__freedom_of_movement_primary).

% DUAL FORMULATION NOTE:
% Three readings of one kernel share the referent (the standing border-control arrangement) but author different extractiveness: sovereignty_primary reads closure as constitutive and near-zero-extraction from the state's seat; freedom_of_movement_primary reads closure as near-total extraction; this reading reads a mixed arrangement whose extraction is real but bounded by proportionality and consent. They are separate constraints, not one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
