% ============================================================================
% CONSTRAINT STORY: udhr_authority__binding_universalism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_udhr_authority__binding_universalism_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: udhr_authority__binding_universalism_reading
 *   human_readable: UDHR Binding Universalism: Justiciable Individual Rights Enforceable Against States Regardless of Consent
 *   domain: international_law/political_philosophy/human_rights
 *
 * SUMMARY:
 *   The Universal Declaration of Human Rights, adopted in 1948, states a
 *   common standard of rights. This constraint is the authority claim that
 *   those rights are justiciable individual rights enforceable against states
 *   regardless of consent: obligation runs to persons rather than only to
 *   other states, and adjudicative bodies may act whether or not the state
 *   accepted their jurisdiction. The arrangement is carried by treaty bodies
 *   and optional protocols, regional human rights courts, domestic
 *   incorporation, and the interpretive work of advocates and scholars. From
 *   this reading's own position, states are governed by a normative order
 *   they did not individually negotiate, while persons acquire standing and a
 *   shared vocabulary for claims. The authored metrics describe a mature
 *   arrangement with real coordination and substantial authority transfer:
 *   tribunals and advocacy organizations administer a normative structure
 *   that constrains state autonomy and, through enforcement, imposes costs on
 *   populations. Claim and metrics are authored independently: tangled_rope
 *   is the structural claim; the engine computes what each seat experiences.
 *
 * KEY AGENTS:
 *   - individual_rights_claimants: rights-holders who petition against their own state (powerless / constrained)
 *   - human_rights_tribunals: treaty bodies and regional courts that interpret and adjudicate (institutional / identity_locked)
 *   - sovereign_state_governments: addressees of the obligations, including non-consenting states (institutional / constrained)
 *   - civil_society_advocates: organized networks that document, litigate, and transmit claims (organized / mobile)
 *   - enforcement_exposed_populations: people who bear the material costs of rights-based enforcement (powerless / trapped)
 *   - international_law_scholars: analytical observers who reconstruct the authority structure (analytical / analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(udhr_authority__binding_universalism_reading, 0.64).
domain_priors:suppression_score(udhr_authority__binding_universalism_reading, 0.58).
domain_priors:theater_ratio(udhr_authority__binding_universalism_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(udhr_authority__binding_universalism_reading, extractiveness, 0.64).
narrative_ontology:constraint_metric(udhr_authority__binding_universalism_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(udhr_authority__binding_universalism_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(udhr_authority__binding_universalism_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(udhr_authority__binding_universalism_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(udhr_authority__binding_universalism_reading, tangled_rope).
narrative_ontology:human_readable(udhr_authority__binding_universalism_reading, "UDHR Binding Universalism: Justiciable Individual Rights Enforceable Against States Regardless of Consent").
narrative_ontology:topic_domain(udhr_authority__binding_universalism_reading, "international_law/political_philosophy/human_rights").

domain_priors:requires_active_enforcement(udhr_authority__binding_universalism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(udhr_authority__binding_universalism_reading, '10aae6bd-8139-45cd-a558-564ff6e6f0ac').
narrative_ontology:cs_kernel_codification('10aae6bd-8139-45cd-a558-564ff6e6f0ac', fixed_text).
narrative_ontology:cs_authority_grounding('10aae6bd-8139-45cd-a558-564ff6e6f0ac', expertise).
narrative_ontology:cs_interpretation_layer_present('10aae6bd-8139-45cd-a558-564ff6e6f0ac').
narrative_ontology:cs_reading_relation('10aae6bd-8139-45cd-a558-564ff6e6f0ac', udhr_authority__aspirational_sovereignty_reading, forecloses).
narrative_ontology:cs_reading_relation('10aae6bd-8139-45cd-a558-564ff6e6f0ac', udhr_authority__customary_emergence_reading, coexists_with).
narrative_ontology:cs_axiom('10aae6bd-8139-45cd-a558-564ff6e6f0ac', foundational, consent_independent_bindingness).
narrative_ontology:cs_axiom_status(consent_independent_bindingness, holdable).
narrative_ontology:cs_axiom_grounding('10aae6bd-8139-45cd-a558-564ff6e6f0ac', consent_independent_bindingness, deontological).
narrative_ontology:cs_axiom('10aae6bd-8139-45cd-a558-564ff6e6f0ac', foundational, individual_claim_justiciable_against_state).
narrative_ontology:cs_axiom_status(individual_claim_justiciable_against_state, holdable).
narrative_ontology:cs_axiom_grounding('10aae6bd-8139-45cd-a558-564ff6e6f0ac', individual_claim_justiciable_against_state, conventional).
narrative_ontology:cs_created_at('10aae6bd-8139-45cd-a558-564ff6e6f0ac', '').
narrative_ontology:cs_kernel_id(udhr_authority__binding_universalism_reading, udhr_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(udhr_authority__binding_universalism_reading, individual_rights_claimants).
narrative_ontology:constraint_beneficiary(udhr_authority__binding_universalism_reading, human_rights_tribunals).
narrative_ontology:constraint_beneficiary(udhr_authority__binding_universalism_reading, civil_society_advocates).
narrative_ontology:constraint_victim(udhr_authority__binding_universalism_reading, sovereign_state_governments).
narrative_ontology:constraint_victim(udhr_authority__binding_universalism_reading, enforcement_exposed_populations).
narrative_ontology:constraint_vindicates(udhr_authority__binding_universalism_reading, individual_subjectivity_in_international_law).
narrative_ontology:constraint_vindicates(udhr_authority__binding_universalism_reading, human_dignity_as_legal_ground).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Individuals and groups who invoke the declared rights against their own government before treaty bodies, regional courts, or domestic courts. They receive standing, a shared normative vocabulary, and occasionally a remedy; they carry long delays, evidentiary burdens, weak enforcement of favorable decisions, and the risk of reprisal. Leaving the claim means giving up the only forum that addresses their government by a standard the government did not write for them.
narrative_ontology:constraint_stakeholder(udhr_authority__binding_universalism_reading, individual_rights_claimants, beneficiary,
    powerless, biographical, constrained, national).

% Treaty bodies and regional human rights courts that interpret the UDHR-derived instruments, decide admissibility, and issue judgments or views. Their authority compounds with each binding decision, and they cannot repudiate the premise that rights bind states without consent without dissolving their own jurisdiction. They depend on states for budgets and for compliance, so their reach is bounded by the same governments they adjudicate.
narrative_ontology:constraint_stakeholder(udhr_authority__binding_universalism_reading, human_rights_tribunals, agenda_setter,
    institutional, generational, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(udhr_authority__binding_universalism_reading, human_rights_tribunals, beneficiary).

% Legal clinics, NGOs, and advocacy networks that document violations, bring test cases, and translate the standard into domestic campaigns. They draw funding, legitimacy, and staff from the authority of the rights regime, and they can shift between jurisdictions and forums when one closes. They are also targets of states that resent the transmission of claims.
narrative_ontology:constraint_stakeholder(udhr_authority__binding_universalism_reading, civil_society_advocates, beneficiary,
    organized, biographical, mobile, global).

% Governments that are the addressees of the obligations, including governments that never accepted this reading. They bear reporting duties, adverse judgments, reputational costs, and limits on their internal autonomy. They can reserve, derogate, delay, or denounce particular instruments, but they cannot publicly reject the normative field without losing legitimacy. The strongest states shape the tribunals and can starve their budgets; the weakest are bound most tightly in practice.
narrative_ontology:constraint_stakeholder(udhr_authority__binding_universalism_reading, sovereign_state_governments, payer,
    institutional, generational, constrained, national).

% Ordinary people in states that are the target of rights-based conditionality, sanctions, or intervention. They receive little of the protection the regime promises and bear much of the material cost of its enforcement: economic disruption, political instability, and sometimes violence. They have no standing in the adjudication, no ability to opt out, and no seat from which to contest the enforcement done in their name.
narrative_ontology:constraint_stakeholder(udhr_authority__binding_universalism_reading, enforcement_exposed_populations, payer,
    powerless, biographical, trapped, national).

% Jurists and academics who reconstruct the authority of the UDHR, dispute its sources, and supply the doctrinal vocabulary that tribunals and states use. They neither collect the regime's gains nor bear its judgments; their standing depends on the plausibility of the account they produce.
narrative_ontology:constraint_stakeholder(udhr_authority__binding_universalism_reading, international_law_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(udhr_authority__binding_universalism_reading, human_rights_tribunals).
narrative_ontology:fixing_cost_class(udhr_authority__binding_universalism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one shared normative standard for the treatment of persons and a common adjudicative vocabulary, so that individuals, states, courts, and advocates can coordinate expectations about what obligations exist and where claims can be brought; it also gives states a credible-commitment device against their own internal predation.
% TRANSFER_FUNCTION: Transfers adjudicative and interpretive authority, together with the compliance costs that accompany it, from state governments to treaty bodies, courts, and claimants; transfers legitimacy and resources to the human rights interpretive class; and transmits claims from individuals to institutions empowered to rule on them.
% ABSENT_VOICES: Absent as interpreters: dissenting state coalitions that are bound but have no seat able to revise the bindingness premise (they appear only as payers). Absent entirely: communities whose normative orders ground obligation in something other than the UDHR, and future generations who inherit the interpretive authority without having consented to it.
% DISAPPEARANCE_RATIONALE: Overnight removal would return interpretive authority to state consent: individual petitions, compulsory jurisdiction, and the universal anchor of domestic rights clauses would lose their footing, the interpretive class would lose its mandate, and states would regain discretion over the treatment of their own citizens. Some domestic rights institutions would survive on independent constitutional grounds, so the rearrangement is partial rather than total.
% FOUNDING_PROBLEM: Post-war need for a common standard for the treatment of persons that could reach inside the sovereign state, after atrocities committed under sovereignty's shield.
% FOUNDING_PROBLEM_CORROBORATION: Corroborated from outside the benefiting parties by the UN Charter's preamble and the Nuremberg record, by state governments themselves (which invoke, comply with, and contest the norms), and by scholarly histories of the drafting such as Glendon's A World Made New; civil-society documentation corroborates the pattern of violations but comes from within the beneficiary set. Whether the binding reading is the right solution remains contested by states and scholars.
narrative_ontology:disappearance_verdict(udhr_authority__binding_universalism_reading, world_rearranges).
narrative_ontology:founding_problem_status(udhr_authority__binding_universalism_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(udhr_authority__binding_universalism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(udhr_authority__binding_universalism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(udhr_authority__binding_universalism_reading, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(udhr_authority__binding_universalism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(udhr_authority__binding_universalism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(udhr_authority__binding_universalism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.64): the constraint imposes duties on states without their consent and channels adjudicative authority to tribunals; extraction is substantial but not total, because much of the obligation remains hortatory and many remedies are symbolic. Suppression (0.58): rejecting the norm publicly is costly, yet there is no physical coercive machinery and states retain reservation, evasion, and denunciation, so suppression is reputational and institutional rather than absolute. Theater ratio (0.45): reporting rituals and unenforced views are performative, while regional courts and domestic incorporation do functional work. Accessibility collapse (0.45): the alternative of consent-based authority remains widely practiced, so alternatives do not collapse once the constraint is understood. Resistance (0.6): states, realist scholars, and populations bearing enforcement costs resist. The temporal series share one grid {0, 15, 30, 45, 60, 76}: extractiveness rises as the machinery institutionalizes, suppression rises with enforcement capacity, and the theater ratio falls from the declaratory era, bottoms out when courts become active, then plateaus as the enforcement gap persists. No value is inferred from another metric; each is authored at every shared point.
 *
 * PERSPECTIVAL GAP:
 *   The same structure reads differently by seat: from the state seat it is non-consensual authority and the cost lands on autonomy; from the claimant seat it is protection and standing, with delays appearing as costs of access; from the tribunal seat it is coordination and the authority that makes coordination possible; from the advocate seat it is an opportunity structure and a source of legitimacy; from the population seat it is enforcement done in their name without their consent. Because the seats differ in power, exit, and beneficiary/victim position, the engine should compute materially different classifications from the same structural data; the divergence is the measurement.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the claimants (powerless, constrained), the tribunals (institutional, identity-locked), and the advocates (organized, mobile). Victims are state governments (institutional, constrained) and enforcement-exposed populations (powerless, trapped). Derived directionality should place advocates nearest the beneficiary end because mobility lets them arbitrage forums; tribunals at an intermediate position because identity-lock pulls a beneficiary toward the target end; claimants low-to-mid because their exit is constrained though the structure serves them; state governments high because they pay under constrained exit; and populations at the target extreme because they are powerless, trapped, and receive no standing. No overrides are declared: the derivation from declared beneficiaries/victims plus exit already expresses the structure. Identity-lock here is institutional, not personal: a tribunal cannot deny the bindingness premise without dissolving its own jurisdiction, while a state's sovereignty can survive inside the regime, so the state is constrained rather than identity-locked.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy asks whether the mandate has outlived its function. Under this reading the mandate is the protection of persons against their own state, and it remains live. The moderate theater ratio does not establish mandatrophy: the piton signature requires cost-asymmetry with no concentrated capturer, whereas here a concentrated interpretive class gains authority while states and exposed populations bear diffuse costs. The R5 consumer sees founding_problem_status=live with disappearance_verdict=world_rearranges, so no zombie flag arises. The classification blocks two misreadings: pure rope (ignoring the authority concentrated in tribunals and advocates and the costs imposed on populations) and pure snare (ignoring real remedies and real coordination). gain_flow names the tribunals because the extracted authority demonstrably accrues there, but the capture is partial: state budgets and non-enforcement bound it. fixing_cost is prohibitive: dismantling the arrangement requires the interpretive class to surrender its authority and requires states to accept the reputational cost of moving first.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_udhr_authority_reading_location,
    'This constraint is the binding_universalism_reading of the contested kernel udhr_authority. Where exactly does the disagreement with the sibling readings (aspirational_sovereignty_reading, customary_emergence_reading) reside, and what would change structurally if a sibling reading were adopted?',
    'Compare the readings at the authority-grounding element of the commitment system: aspirational_sovereignty_reading grounds obligation in state consent; customary_emergence_reading grounds it in state practice plus opinio juris; this reading grounds it in the persons-directed force of the declared rights. The text of the UDHR is shared; the readings differ over what makes it binding.',
    'If the aspirational reading were adopted, the autonomy cost imposed on states (and their effective extraction) would drop sharply and states would move toward the beneficiary end; if the customary reading were adopted, bindingness would be retained but agenda-setting authority would shift toward state practice, changing who is the agenda setter.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_udhr_authority_reading_location, conceptual, 'Kernel committer structure: this is the binding_universalism reading; the disagreement is located at authority grounding, not at the text.').

omega_variable(
    consent_independence_underdetermination,
    'Does the UDHR''s authority derive from consent-independent moral-legal force or from accumulated state acceptance?',
    'Compare state behavior toward non-consenting states (objections, reservations, non-ratification) with the enforcement actually applied, and analyze the UDHR and UN Charter text for the claimed source of obligation.',
    'If consent remains structurally necessary, this reading''s high extraction on state autonomy is aspirational rather than actual, and the constraint computes closer to scaffold or rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_independence_underdetermination, conceptual, 'Whether bindingness truly runs without consent.').

omega_variable(
    interpretive_class_capture,
    'Do the gains from non-consensual bindingness accrue to rights-holders, or to the interpretive class (tribunals, NGOs, scholars) that administers the regime?',
    'Track case outcomes and remedy delivery against the resources and authority flowing to administering institutions; compare claimant success rates with the material remedies actually received.',
    'If the interpretive class is the actual capturer, the constraint is snare-flavored at the payer seats; if remedies reach claimants, it is coordination with costs.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(interpretive_class_capture, empirical, 'Who captures the authority transferred from states.').

omega_variable(
    autonomy_cost_vs_coordination_price,
    'Is the cost imposed on state sovereignty genuine extraction, or the necessary price of credible commitment against internal predation?',
    'Compare human rights outcomes in states subject to strong versus weak binding institutions while controlling for domestic institutions, and examine whether the constraint constrains predatory states more than protective ones.',
    'If it mainly constrains predatory capacity, the sovereignty cost is coordination cost and extractiveness should be read lower; if it binds well-governed states equally while their populations gain little, it is extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(autonomy_cost_vs_coordination_price, empirical, 'Whether sovereignty costs are coordination or extraction.').

omega_variable(
    suppression_mechanism_state_compliance,
    'Is the compliance the constraint obtains structural (reputational, economic, coercive) or internalized (states and officials have accepted the norm''s authority)?',
    'Post-exit suppression trajectory: if states comply with judgments they could ignore cheaply, compliance is partly internalized; if compliance tracks enforcement capacity and reputational costs, it is structural.',
    'If internalized, effective suppression is lower than the coercive measure suggests and the constraint is closer to coordination; if structural, the extraction on state autonomy is enforced rather than accepted.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_state_compliance, empirical, 'Structural vs internalized compliance mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(udhr_authority__binding_universalism_reading, 0, 76).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(udhr_tr_t0, udhr_authority__binding_universalism_reading, theater_ratio, 0, 0.6).
narrative_ontology:measurement(udhr_tr_t15, udhr_authority__binding_universalism_reading, theater_ratio, 15, 0.47).
narrative_ontology:measurement(udhr_tr_t30, udhr_authority__binding_universalism_reading, theater_ratio, 30, 0.41).
narrative_ontology:measurement(udhr_tr_t45, udhr_authority__binding_universalism_reading, theater_ratio, 45, 0.44).
narrative_ontology:measurement(udhr_tr_t60, udhr_authority__binding_universalism_reading, theater_ratio, 60, 0.46).
narrative_ontology:measurement(udhr_tr_t76, udhr_authority__binding_universalism_reading, theater_ratio, 76, 0.45).

% Extraction over time
narrative_ontology:measurement(udhr_be_t0, udhr_authority__binding_universalism_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(udhr_be_t15, udhr_authority__binding_universalism_reading, base_extractiveness, 15, 0.45).
narrative_ontology:measurement(udhr_be_t30, udhr_authority__binding_universalism_reading, base_extractiveness, 30, 0.52).
narrative_ontology:measurement(udhr_be_t45, udhr_authority__binding_universalism_reading, base_extractiveness, 45, 0.57).
narrative_ontology:measurement(udhr_be_t60, udhr_authority__binding_universalism_reading, base_extractiveness, 60, 0.61).
narrative_ontology:measurement(udhr_be_t76, udhr_authority__binding_universalism_reading, base_extractiveness, 76, 0.64).

% Suppression requirement over time
narrative_ontology:measurement(udhr_su_t0, udhr_authority__binding_universalism_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(udhr_su_t15, udhr_authority__binding_universalism_reading, suppression_requirement, 15, 0.36).
narrative_ontology:measurement(udhr_su_t30, udhr_authority__binding_universalism_reading, suppression_requirement, 30, 0.44).
narrative_ontology:measurement(udhr_su_t45, udhr_authority__binding_universalism_reading, suppression_requirement, 45, 0.5).
narrative_ontology:measurement(udhr_su_t60, udhr_authority__binding_universalism_reading, suppression_requirement, 60, 0.55).
narrative_ontology:measurement(udhr_su_t76, udhr_authority__binding_universalism_reading, suppression_requirement, 76, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(udhr_authority__binding_universalism_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(udhr_authority__binding_universalism_reading, aspirational_sovereignty_reading).
narrative_ontology:affects_constraint(udhr_authority__binding_universalism_reading, customary_emergence_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel udhr_authority, decomposed per the Îµ-invariance principle into three readings of one persisting commitment. They share the UDHR text but assess the standing arrangement differently: aspirational_sovereignty_reading (authority requires state consent), binding_universalism_reading (this story: rights bind states regardless of consent), customary_emergence_reading (bindingness emerges through state practice and opinio juris). Their Îµ values differ because the arrangement under contest looks different from each reading: from the consent-based readings the non-consensual claim is the extraction, while from this reading it is the ground of protection.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
