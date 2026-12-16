% ============================================================================
% CONSTRAINT STORY: beta_designation_doctrine__severity_carve_out_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_beta_designation_doctrine__severity_carve_out_reading, []).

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
 *   constraint_id: beta_designation_doctrine__severity_carve_out_reading
 *   human_readable: Categorical Bar on Beta Designation in Critical Systems (Severity Carve-Out Reading)
 *   domain: technology_law/software_liability/consumer_protection
 *
 * SUMMARY:
 *   This constraint is the rule that a beta designation cannot allocate
 *   liability away in life-safety, financial, or other critical systems,
 *   regardless of testing status or disclosure. It is administered by courts
 *   and regulators, operationalized through technical standards that decide
 *   what counts as critical, and enforced in practice largely through private
 *   litigation financed by contingency fees and paid by insurers. Vendors and
 *   the operators who procure from them lose the ability to shift defect risk
 *   onto users through contract language, while open-source maintainers
 *   inherit the same exposure without the legal infrastructure. The people
 *   who use the systems receive the safety premium and, when something fails,
 *   the compensation the rule promises, though access to that compensation is
 *   uneven. The constraint has a genuine coordination function (a common
 *   assurance floor and a priceable liability baseline) and it imposes
 *   asymmetric costs on identifiable seats; the metrics are authored
 *   independently of the claimed type.
 *
 * KEY AGENTS:
 *   - software_vendors: Primary target (powerful/constrained) - lose the beta shield, carry liability exposure
 *   - critical_system_operators: Target (organized/constrained) - absorb validation cost and are co-defendants
 *   - open_source_maintainers: Target (moderate/trapped) - supply critical code without legal infrastructure
 *   - patients_and_depositors: Beneficiary (powerless/constrained) - receive safety and compensation, excluded from rulemaking
 *   - plaintiff_attorneys: Beneficiary (powerful/mobile) - the de facto enforcement engine, collects fees
 *   - product_liability_insurers: Dual beneficiary/payer (organized/constrained) - prices the risk, pays the claims
 *   - courts_and_regulators: Agenda setter (institutional/constrained) - classify systems and interpret the label's effect
 *   - standards_bodies: Agenda setter (organized/constrained) - define criticality and adequate testing
 *   - low_income_patients_without_legal_access: Excluded (powerless/trapped) - exposed but unable to reach the promised remedy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(beta_designation_doctrine__severity_carve_out_reading, 0.55).
domain_priors:suppression_score(beta_designation_doctrine__severity_carve_out_reading, 0.6).
domain_priors:theater_ratio(beta_designation_doctrine__severity_carve_out_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(beta_designation_doctrine__severity_carve_out_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(beta_designation_doctrine__severity_carve_out_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(beta_designation_doctrine__severity_carve_out_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(beta_designation_doctrine__severity_carve_out_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(beta_designation_doctrine__severity_carve_out_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(beta_designation_doctrine__severity_carve_out_reading, tangled_rope).
narrative_ontology:human_readable(beta_designation_doctrine__severity_carve_out_reading, "Categorical Bar on Beta Designation in Critical Systems (Severity Carve-Out Reading)").
narrative_ontology:topic_domain(beta_designation_doctrine__severity_carve_out_reading, "technology_law/software_liability/consumer_protection").

domain_priors:requires_active_enforcement(beta_designation_doctrine__severity_carve_out_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(beta_designation_doctrine__severity_carve_out_reading, '49212ec6-88c0-46b7-9a3b-9d4b420c050c').
narrative_ontology:cs_kernel_codification('49212ec6-88c0-46b7-9a3b-9d4b420c050c', fixed_text).
narrative_ontology:cs_authority_grounding('49212ec6-88c0-46b7-9a3b-9d4b420c050c', distributed).
narrative_ontology:cs_reading_relation('49212ec6-88c0-46b7-9a3b-9d4b420c050c', beta_designation_doctrine__expansive_shield_reading, forecloses).
narrative_ontology:cs_reading_relation('49212ec6-88c0-46b7-9a3b-9d4b420c050c', beta_designation_doctrine__narrow_warning_reading, influences).
narrative_ontology:cs_axiom('49212ec6-88c0-46b7-9a3b-9d4b420c050c', foundational, harm_severity_overrides_contractual_allocation).
narrative_ontology:cs_axiom_status(harm_severity_overrides_contractual_allocation, holdable).
narrative_ontology:cs_axiom_grounding('49212ec6-88c0-46b7-9a3b-9d4b420c050c', harm_severity_overrides_contractual_allocation, deontological).
narrative_ontology:cs_axiom('49212ec6-88c0-46b7-9a3b-9d4b420c050c', secondary, testing_status_does_not_discharge_critical_duty).
narrative_ontology:cs_axiom_status(testing_status_does_not_discharge_critical_duty, holdable).
narrative_ontology:cs_axiom_grounding('49212ec6-88c0-46b7-9a3b-9d4b420c050c', testing_status_does_not_discharge_critical_duty, empirically_contingent).
narrative_ontology:cs_reference_frame('49212ec6-88c0-46b7-9a3b-9d4b420c050c', non_waivable_duty_of_care_in_critical_systems).
narrative_ontology:cs_drift_state('49212ec6-88c0-46b7-9a3b-9d4b420c050c', contemporary_beta_ubiquity, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('49212ec6-88c0-46b7-9a3b-9d4b420c050c', '').
narrative_ontology:cs_kernel_id(beta_designation_doctrine__severity_carve_out_reading, beta_designation_doctrine).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(beta_designation_doctrine__severity_carve_out_reading, patients_and_depositors).
narrative_ontology:constraint_beneficiary(beta_designation_doctrine__severity_carve_out_reading, plaintiff_attorneys).
narrative_ontology:constraint_beneficiary(beta_designation_doctrine__severity_carve_out_reading, product_liability_insurers).
narrative_ontology:constraint_victim(beta_designation_doctrine__severity_carve_out_reading, software_vendors).
narrative_ontology:constraint_victim(beta_designation_doctrine__severity_carve_out_reading, critical_system_operators).
narrative_ontology:constraint_victim(beta_designation_doctrine__severity_carve_out_reading, open_source_maintainers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(beta_designation_doctrine__severity_carve_out_reading, product_liability_insurers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sell software into regulated domains. Once a system is classified as life-safety or financial, the beta label no longer reduces their exposure, so they must either invest in validation or carry the liability. They can leave a product line or a jurisdiction, but not the market, without losing revenue. They lobby for safe harbors, route disputes into arbitration clauses, and argue that liability without fault discourages innovation in exactly the domains where improvement matters most.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__severity_carve_out_reading, software_vendors, payer,
    powerful, biographical, constrained, global).

% Hospitals, banks, utilities, and transit agencies that run software on which other people's safety depends. They absorb slower deployment, vendor pass-through of validation costs, and are themselves named as defendants in the same suits. They cannot exit the function: a hospital cannot stop using its systems, so they take whatever assurance costs are passed to them and pass part of it onward to the people they serve.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__severity_carve_out_reading, critical_system_operators, payer,
    organized, biographical, constrained, national).

% Write and maintain code that ends up embedded in critical systems, usually without a legal department, indemnity, or insurance. The rule does not distinguish them from commercial vendors, and downstream users will not stop shipping their code. They have no practical way to obtain a warranty, and their only exit is to stop maintaining, which shifts the risk onto everyone still running the code.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__severity_carve_out_reading, open_source_maintainers, payer,
    moderate, biographical, trapped, global).

% Receive the safety premium and, if something fails, the compensation the rule promises. They cannot inspect the software, they do not draft the standards or the license terms, and they rarely appear in the proceedings that define what counts as a critical system. Their choice of provider is limited by need: a person does not shop for a different insulin pump ecosystem, and a depositor does not change banks over a terms-of-service clause.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__severity_carve_out_reading, patients_and_depositors, beneficiary,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(beta_designation_doctrine__severity_carve_out_reading, patients_and_depositors, excluded).

% Take cases on contingency and provide the only enforcement path most injured users can reach. They collect a share of recoveries and are the seat with both the resources and the incentive to litigate the meaning of the beta label into shape. They move between domains and cases freely, which makes them the most mobile party in the arrangement and the one whose priorities most directly shape which claims the rule actually delivers.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__severity_carve_out_reading, plaintiff_attorneys, beneficiary,
    powerful, biographical, mobile, national).

% Underwrite the risk and pay the claims. A clear rule that critical-domain defects are not disclaimable makes exposure priceable, which is good for their business, and they set premiums accordingly. They sit between the vendors who pay in and the claimants who are paid out, and they can decline a line of business, reprice it, or impose contractual safety requirements on the vendor as a condition of coverage.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__severity_carve_out_reading, product_liability_insurers, beneficiary,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(beta_designation_doctrine__severity_carve_out_reading, product_liability_insurers, payer).

% Decide whether a given system is critical and whether the beta label has any legal effect. They are bound by statute and precedent but hold real discretion over classification and over what evidence of validation counts as a defense. Their decisions expand or contract the rule's reach, and they are the seat that converts a principle about harm severity into the operational line between protected and unprotected software.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__severity_carve_out_reading, courts_and_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Write the technical standards for software lifecycle risk that define what counts as a critical system and what testing qualifies as adequate. Their membership is dominated by the larger vendors and by regulators who defer to them. They produce the documentation that courts and insurers rely on when they ask whether a vendor did enough, which makes them a quiet but decisive seat in how the rule is applied.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__severity_carve_out_reading, standards_bodies, agenda_setter,
    organized, generational, constrained, global).

% Carry the same exposure as anyone else but cannot reach the compensation the rule promises: no counsel, no discovery budget, often no record of which software was involved. They are the people for whom the rule is most needed and least operative, and their absence from both the rulemaking and the litigation is what makes the protection uneven in practice rather than uniform on paper.
narrative_ontology:constraint_stakeholder(beta_designation_doctrine__severity_carve_out_reading, low_income_patients_without_legal_access, excluded,
    powerless, biographical, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(beta_designation_doctrine__severity_carve_out_reading, patients_and_depositors).
narrative_ontology:fixing_cost_class(beta_designation_doctrine__severity_carve_out_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a single non-waivable assurance floor for software whose failure can kill people or destroy savings, so that a buyer in a critical domain does not have to parse a vendor's contractual language to know who bears the risk of a defect, and so that insurers, courts, and standards bodies can price and adjudicate against a stable baseline.
% TRANSFER_FUNCTION: Moves money and risk: liability exposure, insurance premiums, and validation cost flow from software vendors and critical-system operators toward injured users and their counsel; safety investment flows back to users as reduced hazard. Intermediaries (attorneys, insurers, compliance vendors) absorb a share of the monetary transfer.
% ABSENT_VOICES: Open-source maintainers who supply the code but not the legal resources; patients and depositors who never sit at the rulemaking table; developers in low-resource health systems who will be priced out of shipping anything at all; and injured users without counsel, who are the reason the rule exists and the least likely to invoke it.
% DISAPPEARANCE_RATIONALE: If the carve-out vanished overnight, vendors could reattach beta labels and disclaimers to life-safety and financial products within a release cycle. Insurers would reprice, arbitration clauses would absorb the resulting claims, and injured users would find their recovery contracted away. The current distribution of risk between vendors, operators, and users is held in place by this rule, so removing it reorganizes the market rather than leaving it unchanged.
% FOUNDING_PROBLEM: Software in critical systems can injure people who cannot inspect it, and a contractual label let the party with the information and the control externalize the consequences onto the party with neither.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the beneficiary set: regulators' premarket review requirements, technical standards on software lifecycle risk, independent patient-safety and medical-device recall research, and the vendors' own safety claims all presuppose that the problem is live. Vendors contest that testing and disclosure solve it; no party attests that it is dead.
narrative_ontology:disappearance_verdict(beta_designation_doctrine__severity_carve_out_reading, world_rearranges).
narrative_ontology:founding_problem_status(beta_designation_doctrine__severity_carve_out_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(beta_designation_doctrine__severity_carve_out_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(beta_designation_doctrine__severity_carve_out_reading, 'none', 1).
narrative_ontology:epsilon_provenance(beta_designation_doctrine__severity_carve_out_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(beta_designation_doctrine__severity_carve_out_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(beta_designation_doctrine__severity_carve_out_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(beta_designation_doctrine__severity_carve_out_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.55: the rule moves real value from vendors and insurers to claimants and their counsel, but it only bites on a subset of products and much of the transfer is contingent on injury, so it is not maximal. Suppression is 0.60 because the mechanism is genuinely coercive rather than persuasive: contract terms purporting to disclaim are voided in critical domains, arbitration is contested, and a vendor cannot opt out while remaining in the market. Theater is 0.22 and declining across the interval, because the beta label itself has lost most of its performative force while the assurance machinery around it has become more real. Accessibility collapse is 0.60: once the rule is understood, contracting around it is not viable in critical domains, though exiting the domain or restructuring the supply chain remains possible. Resistance is 0.55, driven by vendor lobbying, arbitration strategy, and open-source protest. The time series runs on one shared grid at seven points so that every tracked metric is authored at every examined point; the dip at t=10 reflects the arbitral expansion of the middle period, and the later rise reflects the statutory and regulatory hardening of the last decade.
 *
 * PERSPECTIVAL GAP:
 *   From the vendor seat the same structure reads as a taking of contractual freedom and an insurance premium by other means. From the patient or depositor seat it reads as the only thing standing between them and untested code. From the attorney seat it is a claim-generating asset. From the insurer seat it is an underwriting input. From the regulator seat it is a floor that must be defended against classification games. The engine computes these divergences from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Vendors, operators, and maintainers are the targets: they pay, they cannot exit the function, and the maintainers are trapped outright, so their directionality sits near the full-target end. Patients and depositors are beneficiaries with constrained exit, which pulls them toward the beneficiary end but not to zero, since they bear residual risk when the remedy is unreachable. Plaintiff attorneys are beneficiaries with mobile exit, the most beneficiary-side seat in the arrangement. Insurers sit near symmetric because they both collect premiums and pay claims. Courts and standards bodies are agenda setters that neither collect nor pay, near the middle.
 *
 * MANDATROPHY ANALYSIS:
 *   The rule's mandate - assurance of software whose failure harms people who cannot evaluate it - is live, and the arrangement is functional rather than theatrical, so this is not a degraded institution. The atrophy question belongs to the beta label itself, whose original mandate (a bounded testing disclosure) is largely dead in consumer software while the label persists as a marketing ritual; this reading is one way of refusing to let that dead mandate do legal work in critical domains. The classification as hybrid coordination-plus-extraction rather than pure extraction matters: reading the rule as nothing but a transfer to the trial bar would erase the assurance function, while reading it as pure coordination would erase the asymmetric cost borne by maintainers and small vendors and the intermediary capture documented in the omegas.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_beta_designation,
    'This constraint is one reading of the kernel beta_designation_doctrine; where do the sibling readings diverge structurally from it?',
    'Compare the three readings'' structural declarations: the expansive shield reading would place the vendor on the beneficiary side with users paying; the narrow warning reading keeps the vendor as payer but limits the transfer to a genuine testing window; this reading keeps the vendor as payer in critical domains regardless of duration or testing.',
    'If the expansive shield reading governs, this constraint''s extractiveness collapses toward zero for vendors and the directionality inverts; if the narrow warning reading governs, the transfer is time-bounded and the suppression machinery is weaker.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_beta_designation, conceptual, 'Committer structure: this story instantiates the severity carve-out reading; siblings are the expansive shield and narrow warning readings; the disagreement is located at the domain-scope element.').

omega_variable(
    critical_system_boundary,
    'What counts as a critical system for the carve-out?',
    'Compare regulatory classification lists (medical device classes, financial criticality designations, infrastructure sectors) against case-by-case adjudication of specific products.',
    'A narrow definition leaves most software under contractual allocation; a broad definition extends the carve-out to ordinary fintech and removes the beta mechanism across the industry, sharply raising extractiveness on vendors.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(critical_system_boundary, preference, 'The boundary of ''critical'' determines how much of the software economy the carve-out governs.').

omega_variable(
    testing_sufficiency_in_critical_domains,
    'Can testing and disclosure ever discharge the duty in critical domains, or is the carve-out categorical?',
    'Comparative defect-escape data for beta-tested versus formally validated critical software, plus judicial treatment of validation evidence as an affirmative defense.',
    'If testing can be sufficient, this reading collapses toward a warning-based rule; if not, the beta mechanism is unavailable in principle and the cost borne by vendors is structural rather than contingent.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(testing_sufficiency_in_critical_domains, empirical, 'Whether the categorical language is a principled bar or a rebuttable presumption.').

omega_variable(
    intermediary_capture_of_liability_transfer,
    'What share of the liability transfer is captured by attorneys, insurers, and compliance vendors rather than reaching injured users or reducing harm?',
    'Contingency-fee shares, insurer loss ratios, compliance-cost studies, and comparison of net recovery to actual damages.',
    'High capture would move the constraint toward pure extraction with the coordination story as cover; low capture would support the coordination reading and lower the effective burden on the governed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(intermediary_capture_of_liability_transfer, empirical, 'Whether the transfer reaches the beneficiaries or is absorbed by intermediaries.').

omega_variable(
    severity_as_natural_or_constructed_constraint,
    'Is the severity principle a natural constraint (harm is invariant to contract) or a constructed legal doctrine that distributes costs to identifiable beneficiaries?',
    'Examine whether the carve-out''s outcomes track harm severity independent of institutional context, or track the interests of the seats that litigate and underwrite it.',
    'If natural, the constraint is mountain-like and its extractiveness is incidental; if constructed, the beneficiary structure is load-bearing and the extractiveness is real.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(severity_as_natural_or_constructed_constraint, conceptual, 'Whether the carve-out reflects physical necessity or institutional choice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(beta_designation_doctrine__severity_carve_out_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(beta_tr_t0, beta_designation_doctrine__severity_carve_out_reading, theater_ratio, 0, 0.34).
narrative_ontology:measurement(beta_tr_t5, beta_designation_doctrine__severity_carve_out_reading, theater_ratio, 5, 0.31).
narrative_ontology:measurement(beta_tr_t10, beta_designation_doctrine__severity_carve_out_reading, theater_ratio, 10, 0.29).
narrative_ontology:measurement(beta_tr_t15, beta_designation_doctrine__severity_carve_out_reading, theater_ratio, 15, 0.27).
narrative_ontology:measurement(beta_tr_t20, beta_designation_doctrine__severity_carve_out_reading, theater_ratio, 20, 0.25).
narrative_ontology:measurement(beta_tr_t25, beta_designation_doctrine__severity_carve_out_reading, theater_ratio, 25, 0.23).
narrative_ontology:measurement(beta_tr_t30, beta_designation_doctrine__severity_carve_out_reading, theater_ratio, 30, 0.22).

% Extraction over time
narrative_ontology:measurement(beta_be_t0, beta_designation_doctrine__severity_carve_out_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(beta_be_t5, beta_designation_doctrine__severity_carve_out_reading, base_extractiveness, 5, 0.36).
narrative_ontology:measurement(beta_be_t10, beta_designation_doctrine__severity_carve_out_reading, base_extractiveness, 10, 0.34).
narrative_ontology:measurement(beta_be_t15, beta_designation_doctrine__severity_carve_out_reading, base_extractiveness, 15, 0.42).
narrative_ontology:measurement(beta_be_t20, beta_designation_doctrine__severity_carve_out_reading, base_extractiveness, 20, 0.47).
narrative_ontology:measurement(beta_be_t25, beta_designation_doctrine__severity_carve_out_reading, base_extractiveness, 25, 0.51).
narrative_ontology:measurement(beta_be_t30, beta_designation_doctrine__severity_carve_out_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(beta_su_t0, beta_designation_doctrine__severity_carve_out_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(beta_su_t5, beta_designation_doctrine__severity_carve_out_reading, suppression_requirement, 5, 0.44).
narrative_ontology:measurement(beta_su_t10, beta_designation_doctrine__severity_carve_out_reading, suppression_requirement, 10, 0.49).
narrative_ontology:measurement(beta_su_t15, beta_designation_doctrine__severity_carve_out_reading, suppression_requirement, 15, 0.52).
narrative_ontology:measurement(beta_su_t20, beta_designation_doctrine__severity_carve_out_reading, suppression_requirement, 20, 0.55).
narrative_ontology:measurement(beta_su_t25, beta_designation_doctrine__severity_carve_out_reading, suppression_requirement, 25, 0.58).
narrative_ontology:measurement(beta_su_t30, beta_designation_doctrine__severity_carve_out_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(beta_designation_doctrine__severity_carve_out_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(beta_designation_doctrine__severity_carve_out_reading, beta_designation_doctrine__expansive_shield_reading).
narrative_ontology:affects_constraint(beta_designation_doctrine__severity_carve_out_reading, beta_designation_doctrine__narrow_warning_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the beta designation doctrine. The three readings share a kernel but differ structurally: the expansive shield reading treats the label as a comprehensive waiver (vendor as beneficiary, users as payers, low suppression), the narrow warning reading treats it as bounded testing disclosure (vendor as payer during a genuine testing window, moderate extractiveness), and this reading removes the mechanism entirely in critical domains (vendor as payer regardless of duration or testing, higher suppression). Their extractiveness values differ by a wide margin, so they are separate stories rather than one story with a scope parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
