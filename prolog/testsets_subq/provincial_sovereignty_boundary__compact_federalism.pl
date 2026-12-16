% ============================================================================
% CONSTRAINT STORY: provincial_sovereignty_boundary__compact_federalism
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_provincial_sovereignty_boundary__compact_federalism, []).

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
 *   constraint_id: provincial_sovereignty_boundary__compact_federalism
 *   human_readable: Federal-Provincial Sovereignty Boundary (Compact of Sovereign Provinces Reading)
 *   domain: political_economy/federalism/resource_governance
 *
 * SUMMARY:
 *   The constraint is the boundary of authority between the federal order and
 *   the provincial order, read as a compact among sovereign provinces. On
 *   this reading the provinces are the founding parties, they keep whatever
 *   jurisdiction they did not delegate, federal power runs on provincial
 *   consent rather than the reverse, and a province that finds the union
 *   unbearable leaves by negotiation rather than by permission. The reading
 *   has an old lineage (Laurier and Bourassa in Quebec, the Judicial
 *   Committee of the Privy Council's provincial-rights era, western
 *   alienation movements) and it organizes contemporary politics: resource
 *   provinces invoke it against carbon pricing and clean-electricity
 *   regulation, 'sovereignty within a union' statutes codify it, and
 *   equalization is treated as a bargain to be reopened rather than a
 *   constitutional commitment. Structurally it claims that sovereignty is
 *   prior in the provinces and delegated, revocably, to the federal order.
 *
 * KEY AGENTS:
 *   - provincial_governments: Primary beneficiary and agenda setter (institutional/constrained) â assert residual sovereignty, administer resources, negotiate transfers
 *   - federal_government: Counterpart agenda setter (institutional/constrained) â administers transfers, federal backstops and the national market
 *   - resource_extraction_industry: Beneficiary (organized/mobile) â profits from provincial primacy over resource regulation
 *   - equalization_recipient_residents: Beneficiary (moderate/constrained) â depend on transfers whose status this reading makes negotiable
 *   - indigenous_nations: Target and excluded party (organized/identity_locked) â assert nationhood the compact frame does not seat
 *   - emissions_affected_populations: Target (moderate/trapped) â bear the climate consequences of provincial override
 *   - net_contributor_province_residents: Target (moderate/constrained) â fund transfers while hearing that they are the ones being extracted from
 *   - constitutional_courts: Analytical observer (institutional/analytical) â adjudicate the boundary
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(provincial_sovereignty_boundary__compact_federalism, 0.58).
domain_priors:suppression_score(provincial_sovereignty_boundary__compact_federalism, 0.55).
domain_priors:theater_ratio(provincial_sovereignty_boundary__compact_federalism, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__compact_federalism, extractiveness, 0.58).
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__compact_federalism, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__compact_federalism, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__compact_federalism, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__compact_federalism, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(provincial_sovereignty_boundary__compact_federalism, tangled_rope).
narrative_ontology:human_readable(provincial_sovereignty_boundary__compact_federalism, "Federal-Provincial Sovereignty Boundary (Compact of Sovereign Provinces Reading)").
narrative_ontology:topic_domain(provincial_sovereignty_boundary__compact_federalism, "political_economy/federalism/resource_governance").

domain_priors:requires_active_enforcement(provincial_sovereignty_boundary__compact_federalism).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(provincial_sovereignty_boundary__compact_federalism, '5ef2abcc-98ef-4d68-b50d-7259aa45d6d7').
narrative_ontology:cs_kernel_codification('5ef2abcc-98ef-4d68-b50d-7259aa45d6d7', fixed_text).
narrative_ontology:cs_authority_grounding('5ef2abcc-98ef-4d68-b50d-7259aa45d6d7', lineage).
narrative_ontology:cs_interpretation_layer_present('5ef2abcc-98ef-4d68-b50d-7259aa45d6d7').
narrative_ontology:cs_reading_relation('5ef2abcc-98ef-4d68-b50d-7259aa45d6d7', provincial_sovereignty_boundary__constitutional_subordination, forecloses).
narrative_ontology:cs_reading_relation('5ef2abcc-98ef-4d68-b50d-7259aa45d6d7', provincial_sovereignty_boundary__resource_sovereignty_primacy, influences).
narrative_ontology:cs_axiom('5ef2abcc-98ef-4d68-b50d-7259aa45d6d7', foundational, provinces_retain_residual_sovereignty).
narrative_ontology:cs_axiom_status(provinces_retain_residual_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('5ef2abcc-98ef-4d68-b50d-7259aa45d6d7', provinces_retain_residual_sovereignty, conventional).
narrative_ontology:cs_axiom('5ef2abcc-98ef-4d68-b50d-7259aa45d6d7', foundational, federal_authority_conditional_on_provincial_consent).
narrative_ontology:cs_axiom_status(federal_authority_conditional_on_provincial_consent, holdable).
narrative_ontology:cs_axiom_grounding('5ef2abcc-98ef-4d68-b50d-7259aa45d6d7', federal_authority_conditional_on_provincial_consent, conventional).
narrative_ontology:cs_axiom('5ef2abcc-98ef-4d68-b50d-7259aa45d6d7', secondary, exit_negotiated_not_federally_permitted).
narrative_ontology:cs_axiom_status(exit_negotiated_not_federally_permitted, holdable).
narrative_ontology:cs_axiom_grounding('5ef2abcc-98ef-4d68-b50d-7259aa45d6d7', exit_negotiated_not_federally_permitted, conventional).
narrative_ontology:cs_reference_frame('5ef2abcc-98ef-4d68-b50d-7259aa45d6d7', compact_of_sovereign_provinces).
narrative_ontology:cs_drift_state('5ef2abcc-98ef-4d68-b50d-7259aa45d6d7', post_patriation_constitutional_order, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('5ef2abcc-98ef-4d68-b50d-7259aa45d6d7', '').
narrative_ontology:cs_kernel_id(provincial_sovereignty_boundary__compact_federalism, provincial_sovereignty_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(provincial_sovereignty_boundary__compact_federalism, provincial_governments).
narrative_ontology:constraint_beneficiary(provincial_sovereignty_boundary__compact_federalism, resource_extraction_industry).
narrative_ontology:constraint_beneficiary(provincial_sovereignty_boundary__compact_federalism, equalization_recipient_residents).
narrative_ontology:constraint_victim(provincial_sovereignty_boundary__compact_federalism, indigenous_nations).
narrative_ontology:constraint_victim(provincial_sovereignty_boundary__compact_federalism, emissions_affected_populations).
narrative_ontology:constraint_victim(provincial_sovereignty_boundary__compact_federalism, net_contributor_province_residents).
narrative_ontology:constraint_vindicates(provincial_sovereignty_boundary__compact_federalism, substantial_provincial_consent_convention).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Provincial cabinets and legislatures administer the boundary from the provincial side: they license and tax natural resources under section 92A, run hospitals, schools and social programs, and negotiate equalization and transfer formulas with the federal order. They argue that authority not delegated in 1867 remains theirs, and several have legislated 'sovereignty within a union' statutes authorizing non-application of federal laws they deem intrusive. Resource royalties and federal transfers both flow through provincial treasuries. Exit from the federation is negotiable but not unilateral: leaving would require the federal order and other provinces at the same table.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__compact_federalism, provincial_governments, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(provincial_sovereignty_boundary__compact_federalism, provincial_governments, beneficiary).

% Parliament, the federal cabinet and departments administer the other side: they levy taxes, pay equalization out of a single Consolidated Revenue Fund, price carbon when provinces decline to, regulate interprovincial trade, and litigate jurisdictional disputes. It presents its authority as constitutional rather than delegated, yet negotiates nearly every major policy with provincial executives and depends on provincial administration to deliver most programs. It cannot expel a province or abandon a region.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__compact_federalism, federal_government, agenda_setter,
    institutional, generational, constrained, national).

% Oil, gas, mining and hydro companies operate under provincial licences, royalties and environmental reviews, so they prefer authority to sit with the provinces that own the resources. Provincial control shortens the distance between regulator and licensee and gives the industry a seat in provincial politics it lacks federally. Capital moves across provinces and across the border when royalty or regulatory regimes change.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__compact_federalism, resource_extraction_industry, beneficiary,
    organized, biographical, mobile, continental).

% Residents of provinces receiving equalization rely on fiscal-capacity transfers to fund comparable public services. Under the compact reading the transfer is a negotiated bargain among sovereign parties rather than an entitlement, so their services depend on intergovernmental bargaining in which their own government's sovereignty claims may be traded. They can move, but leaving is costly and does not change the arrangement.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__compact_federalism, equalization_recipient_residents, beneficiary,
    moderate, biographical, constrained, regional).

% First Nations, MÃ©tis and Inuit governments hold treaty rights, title claims and nation-to-nation relationships that predate and cross provincial boundaries. Provincial sovereignty claims assert jurisdiction over their territories while the compact's frame treats provinces as the founding parties, leaving them outside the room where the bargain is described. They litigate, negotiate and legislate within a system whose foundational account does not include them; exiting the arrangement would mean abandoning claims inseparable from who they are and where they live.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__compact_federalism, indigenous_nations, payer,
    organized, civilizational, identity_locked, continental).
narrative_ontology:stakeholder_secondary_role(provincial_sovereignty_boundary__compact_federalism, indigenous_nations, excluded).

% People and communities exposed to the consequences of emissions that a provincially vetoed climate policy allows: they breathe the air, farm the land, and carry the costs of warming and extreme weather. Under a provincial-override reading they have no direct standing in the intergovernmental process that sets climate policy, and their exposure cannot be exited by changing jurisdictions because the atmosphere is shared.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__compact_federalism, emissions_affected_populations, payer,
    moderate, generational, trapped, global).

% Residents of provinces with fiscal capacity above the equalization threshold pay into the transfer system, and their governments tell them they subsidize other regions while their resource revenues are constrained by federal policy. They also benefit from the internal market, a shared currency and the stability transfers buy, so their position is mixed. They can move, but the fiscal arrangement follows their province.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__compact_federalism, net_contributor_province_residents, payer,
    moderate, biographical, constrained, regional).

% Provincial superior courts, courts of appeal and the Supreme Court of Canada adjudicate the boundary through references, taxation disputes, resource cases, carbon pricing and secession questions. They read the 1867 and 1982 texts, the historical record and constitutional conventions, and their judgments define what provinces can actually do regardless of political rhetoric. Judges are appointed, not elected, and their institution is part of the arrangement they interpret.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__compact_federalism, constitutional_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(provincial_sovereignty_boundary__compact_federalism, provincial_governments).
narrative_ontology:fixing_cost_class(provincial_sovereignty_boundary__compact_federalism, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sustains a continental-scale union of provinces with a common currency, internal market, shared citizenship and redistributive transfers, while letting regional governments tailor law to local economies, legal traditions and languages.
% TRANSFER_FUNCTION: Moves tax revenue between provinces through equalization and transfers; moves resource rents from Crown-owned resources to provincial treasuries and the extraction industry; moves regulatory authority from the federal order to the provincial order wherever the sovereignty claim succeeds.
% ABSENT_VOICES: Indigenous nations, whose treaties and title predate the compact and cross its boundaries, are not seated in the two-party federal-provincial room; municipal governments and internal linguistic minorities also lack a seat at that table and would contest both the provinces-as-sovereign framing and the distribution it produces.
% DISAPPEARANCE_RATIONALE: If the compact reading and the provincial sovereignty claims built on it vanished overnight, resource regulation, equalization bargaining, climate policy and amendment practice would all shift toward the federal order; provincial governments would lose their principal constitutional argument and Indigenous and municipal claims would face a different interlocutor. The institutions carrying the claim (provincial legislatures, premiers' councils, sovereignty statutes) are real, so their disappearance would be felt.
% FOUNDING_PROBLEM: The 1867 union had to join colonies with distinct legal systems, economies, languages and churches into one polity capable of defence and a common market, without abolishing the local self-government those colonies already exercised.
% FOUNDING_PROBLEM_CORROBORATION: Courts attest the problem historically while rejecting the compact as legal doctrine: the Supreme Court addressed it in the Patriation Reference (1981), the Quebec Veto Reference (1982) and the Secession Reference (1998), and Parliament legislated the Clarity Act (2000). Historians divide between compact and parliamentary-sovereignty accounts of 1867. Provincial governments in Quebec, Alberta and Saskatchewan attest the problem is still live. No party outside the provincial governments attests that the compact theory is currently authoritative constitutional law.
narrative_ontology:disappearance_verdict(provincial_sovereignty_boundary__compact_federalism, world_rearranges).
narrative_ontology:founding_problem_status(provincial_sovereignty_boundary__compact_federalism, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(provincial_sovereignty_boundary__compact_federalism, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(provincial_sovereignty_boundary__compact_federalism, 'none', 1).
narrative_ontology:epsilon_provenance(provincial_sovereignty_boundary__compact_federalism, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(provincial_sovereignty_boundary__compact_federalism_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(provincial_sovereignty_boundary__compact_federalism, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(provincial_sovereignty_boundary__compact_federalism_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   I claim tangled_rope because both structural features are present and independently evidenced: a genuine coordination function (currency, internal market, transfers that stabilize provincial finances, decentralized self-government for regionally distinct economies) and asymmetric extraction (resource rents concentrated in provincial treasuries and the extraction industry, provincial override of climate policy whose costs fall on unrepresented populations, and a transfer regime whose beneficiaries are told it is revocable). Extractiveness is 0.58 at the interval end: substantial but not total, because the union really does deliver the coordination it claims. Suppression is 0.55: the arrangement forecloses unilateral secession, constrains provincial policy through federal backstops, and leaves Indigenous and municipal voices outside the intergovernmental process. Accessibility collapse is 0.45, not higher, because alternatives remain available: constitutional amendment is hard but exists (7/50 or unanimity), asymmetric federalism, the notwithstanding clause, and litigation all remain live. Resistance is 0.55: federal pushback, Indigenous contestation and internal dissent all press against provincial sovereignty claims. Theater is 0.48: as the courts narrowed what provinces may actually do, performative assertion grew (sovereignty statutes rarely invoked, equalization referendums, first ministers' communiquÃ©s), so a rising share of the activity maintains the claim rather than exercising it. The temporal series run on one shared grid: post-referendum enforcement peaked around 2000 with the Clarity Act, relaxed during the open-federalism period, and rose again with carbon pricing litigation and sovereignty statutes, while the theater ratio climbed steadily as substantive discretion narrowed. Claim and metrics are authored independently: the claim states what I believe the structure is, the metrics what I believe its operation measures.
 *
 * PERSPECTIVAL GAP:
 *   The same arrangement computes differently by seat. A provincial cabinet experiences the union as a delegating instrument and itself as the residual sovereign; a resident of a recipient province experiences it as the fiscal lifeline whose revocability is the real threat; an Indigenous nation experiences a compact that never seated it; a net contributor's resident experiences paying for others' autonomy while being told they are the extracted party; a court experiences an enforceable constitutional order in which neither sovereign's rhetoric binds. Power levels are similar across several of these seats, so the divergence is carried by exit options and beneficiary/victim position rather than by rank.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where value demonstrably flows: provincial governments capture resource rents and autonomy, the extraction industry captures regulatory proximity, and recipient residents capture transfers. Their derived directionality sits toward the beneficiary end. Victims are declared where costs demonstrably land: Indigenous nations lose jurisdiction over their territories and a seat at the table, emissions-affected populations absorb the climate costs of override, and net-contributor residents bear the transfer burden. Their directionality sits toward the target end, amplified for the identity-locked and trapped seats. The federal government is deliberately in neither array: it is both extractor and extracted-from, and its symmetric position is better described structurally than by forcing it into one list. No directionality overrides are authored because the override mechanism operates per power atom, and several seats share atoms (institutional covers the federal government, provincial governments and courts; moderate covers three resident groups); an atom-level correction would misassign across seats that genuinely differ, while the beneficiary/victim declarations plus exit options already differentiate them.
 *
 * MANDATROPHY ANALYSIS:
 *   The compact reading's mandate is genuinely ambiguous, which is why the claimed structure is hybrid rather than either pure form. If the founding problem (regional accommodation in a diverse union) is live, the reading remains functional coordination; if it is dead (a single national citizenry with one currency and a rights constitution), the reading persists to serve rent capture and regional grievance. The classification keeps both visible: a pure rope framing (compact as coordination) would erase the rent concentration and the exclusion of Indigenous and unrepresented populations, while a pure snare framing would erase real decentralized self-government and real fiscal stabilization. The R5 mismatch check: founding_problem_status is contested rather than dead, so no capture/zombie flag is raised against the world_rearranges verdict. Fixing cost is prohibitive because amendment requires 7/50 or unanimity and would reopen every other bargain in the union.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_compact_federalism,
    'This constraint is one reading of the provincial_sovereignty_boundary kernel; where exactly do the readings diverge structurally?',
    'Compare structural elements across readings of the same kernel: whether sovereignty is prior in the provinces or in the constitution, whether exit is negotiated or permitted, and whether resource ownership is a ground of sovereignty or a specific statutory power.',
    'If divergence lies in the source of authority, the readings are incompatible framings of one text; if it lies only in the scope of resource powers, they can coexist as complementary applications.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_compact_federalism, conceptual, 'Locates the disagreement among readings of the provincial sovereignty kernel: origin of authority, exit conditions, and resource-control status.').

omega_variable(
    equalization_legal_status,
    'Is equalization a binding constitutional commitment or a political bargain renegotiable at will?',
    'Read section 36 of the Constitution Act 1982 against actual practice: the principle is declared, no province is entitled to a payment, and the formula is renewed by federal statute every five years after intergovernmental negotiation.',
    'If binding, the negotiability premise of this reading is constrained by justiciable obligations; if a bargain, the transfer leg is as contingent as the resource leg is autonomous.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(equalization_legal_status, empirical, 'Constitutional commitment vs. political bargain in the equalization regime.').

omega_variable(
    coordination_extraction_boundary,
    'How much of the provincial sovereignty claim is genuine local self-government coordinating regionally distinct economies, and how much is rent capture by provincial governments and resource industries?',
    'Comparative data on provincial royalty levels, service quality and regulatory capture; natural experiments where a province changes royalty regimes or invokes sovereignty statutes against federal policy.',
    'If mostly coordination, the arrangement is a legitimate federal bargain and renegotiation is well-founded; if mostly capture, the sovereignty claim is cover for extraction and the case for federal oversight or redistribution strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, preference, 'Shares genuine regional self-government and rent capture in the provincial sovereignty claim.').

omega_variable(
    indigenous_third_order,
    'Does the compact''s two-party framing misclassify the arrangement by omitting treaty nations as a third order of government?',
    'Section 35 jurisprudence, treaty negotiations and the UN Declaration Act''s implementation record; compare classifications under two-order and three-order models.',
    'If a third order is structurally present, the beneficiary/victim split changes substantially: Indigenous nations move from excluded payers to a party with sovereignty claims of its own, and the compact''s founding account becomes incomplete rather than merely contested.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(indigenous_third_order, conceptual, 'Whether treaty nations constitute a third order of government the two-order compact omits.').

omega_variable(
    duress_threshold,
    'What structural conditions count as ''duress'' sufficient to open exit negotiations?',
    'Examine the Secession Reference''s four principles and the Clarity Act''s criteria against historical cases (Quebec 1980/1995, western alienation, current equalization grievances) to see which conditions courts and governments have treated as sufficient.',
    'A narrow threshold makes exit an elite bargaining chip; a broad threshold makes it a live constraint on federal authority. The classification of provincial governments'' exit options depends on which threshold the structure actually implements.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(duress_threshold, preference, 'The undefined duress threshold that determines when exit becomes negotiable.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(provincial_sovereignty_boundary__compact_federalism, 1982, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prov_tr_t1982, provincial_sovereignty_boundary__compact_federalism, theater_ratio, 1982, 0.22).
narrative_ontology:measurement(prov_tr_t1995, provincial_sovereignty_boundary__compact_federalism, theater_ratio, 1995, 0.3).
narrative_ontology:measurement(prov_tr_t2000, provincial_sovereignty_boundary__compact_federalism, theater_ratio, 2000, 0.33).
narrative_ontology:measurement(prov_tr_t2012, provincial_sovereignty_boundary__compact_federalism, theater_ratio, 2012, 0.36).
narrative_ontology:measurement(prov_tr_t2018, provincial_sovereignty_boundary__compact_federalism, theater_ratio, 2018, 0.41).
narrative_ontology:measurement(prov_tr_t2022, provincial_sovereignty_boundary__compact_federalism, theater_ratio, 2022, 0.45).
narrative_ontology:measurement(prov_tr_t2026, provincial_sovereignty_boundary__compact_federalism, theater_ratio, 2026, 0.48).

% Extraction over time
narrative_ontology:measurement(prov_be_t1982, provincial_sovereignty_boundary__compact_federalism, base_extractiveness, 1982, 0.4).
narrative_ontology:measurement(prov_be_t1995, provincial_sovereignty_boundary__compact_federalism, base_extractiveness, 1995, 0.47).
narrative_ontology:measurement(prov_be_t2000, provincial_sovereignty_boundary__compact_federalism, base_extractiveness, 2000, 0.5).
narrative_ontology:measurement(prov_be_t2012, provincial_sovereignty_boundary__compact_federalism, base_extractiveness, 2012, 0.51).
narrative_ontology:measurement(prov_be_t2018, provincial_sovereignty_boundary__compact_federalism, base_extractiveness, 2018, 0.55).
narrative_ontology:measurement(prov_be_t2022, provincial_sovereignty_boundary__compact_federalism, base_extractiveness, 2022, 0.57).
narrative_ontology:measurement(prov_be_t2026, provincial_sovereignty_boundary__compact_federalism, base_extractiveness, 2026, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(prov_su_t1982, provincial_sovereignty_boundary__compact_federalism, suppression_requirement, 1982, 0.38).
narrative_ontology:measurement(prov_su_t1995, provincial_sovereignty_boundary__compact_federalism, suppression_requirement, 1995, 0.48).
narrative_ontology:measurement(prov_su_t2000, provincial_sovereignty_boundary__compact_federalism, suppression_requirement, 2000, 0.55).
narrative_ontology:measurement(prov_su_t2012, provincial_sovereignty_boundary__compact_federalism, suppression_requirement, 2012, 0.47).
narrative_ontology:measurement(prov_su_t2018, provincial_sovereignty_boundary__compact_federalism, suppression_requirement, 2018, 0.52).
narrative_ontology:measurement(prov_su_t2022, provincial_sovereignty_boundary__compact_federalism, suppression_requirement, 2022, 0.56).
narrative_ontology:measurement(prov_su_t2026, provincial_sovereignty_boundary__compact_federalism, suppression_requirement, 2026, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(provincial_sovereignty_boundary__compact_federalism, enforcement_mechanism).
narrative_ontology:affects_constraint(provincial_sovereignty_boundary__compact_federalism, provincial_sovereignty_boundary__constitutional_subordination).
narrative_ontology:affects_constraint(provincial_sovereignty_boundary__compact_federalism, provincial_sovereignty_boundary__resource_sovereignty_primacy).

% DUAL FORMULATION NOTE:
% Family decomposition of the provincial_sovereignty_boundary kernel: this story is the compact reading; the siblings are constitutional_subordination (authority derives from the federal constitution) and resource_sovereignty_primacy (section 92A ownership grounds territorial sovereignty). They share the constitutional text but carry different extractiveness because the extraction each describes runs in different directions; they are linked rather than merged because a single story would make extractiveness observer-dependent.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
