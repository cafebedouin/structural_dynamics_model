% ============================================================================
% CONSTRAINT STORY: provincial_sovereignty_boundary__resource_sovereignty_primacy
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-06
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_provincial_sovereignty_boundary__resource_sovereignty_primacy, []).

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
 *   constraint_id: provincial_sovereignty_boundary__resource_sovereignty_primacy
 *   human_readable: Provincial Resource Ownership as Territorial Sovereignty (s.92A)
 *   domain: political_economy/federalism/resource_governance
 *
 * SUMMARY:
 *   Section 92A of the Constitution Act, 1982 gives provincial legislatures
 *   jurisdiction over non-renewable natural resources, forestry resources,
 *   and electrical energy generated from them, while s.92A(3) expressly
 *   preserves several federal heads of power over the same subject matter.
 *   This constraint is the resource_sovereignty_primacy reading of the
 *   provincial sovereignty boundary kernel. It holds that provincial Crown
 *   ownership of land and resources is an attribute of territorial
 *   sovereignty rather than a statutory delegation, that federal climate and
 *   fiscal instruments operating on the resource base are therefore exactions
 *   without consent rather than ordinary national policy, and that a
 *   province's ultimate power to withdraw is constitutional rather than
 *   negotiated. The reading is a real public position, articulated by
 *   provincial premiers and attorneys general, by resource industry
 *   associations, and by some constitutional scholars; it is contested by the
 *   federal government, by courts applying s.92A(3), by Indigenous nations
 *   whose title claims are independent of the s.92A allocation, and by other
 *   provinces whose interests differ. Other readings of the same kernel are
 *   separate constraints, described in commentary.kernel_context.
 *
 * KEY AGENTS:
 *   - resource_owning_provincial_governments: Primary agenda setter and revenue collector (institutional/constrained) - administers tenure and royalties, advances the sovereignty claim
 *   - extractive_industry_operators: Beneficiary (organized/mobile) - holds licences, pays royalties, gains timeline certainty from single-regulator primacy
 *   - indigenous_nations_unceded_territory: Cost-bearer (organized/constrained) - holds unextinguished title, receives accommodation payments, does not own the revenue
 *   - fiscal_capacity_poor_provinces: Cost-bearer (institutional/constrained) - small resource base, dependent on transfers, ambiguous net position
 *   - federal_crown_governments: Competing agenda setter (institutional/constrained) - administers carbon pricing, assessment, equalization, export permitting
 *   - constitutional_courts: Analytical observer (institutional/analytical) - adjudicates the boundary, binds both institutional seats
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(provincial_sovereignty_boundary__resource_sovereignty_primacy, 0.56).
domain_priors:suppression_score(provincial_sovereignty_boundary__resource_sovereignty_primacy, 0.55).
domain_priors:theater_ratio(provincial_sovereignty_boundary__resource_sovereignty_primacy, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__resource_sovereignty_primacy, extractiveness, 0.56).
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__resource_sovereignty_primacy, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__resource_sovereignty_primacy, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__resource_sovereignty_primacy, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__resource_sovereignty_primacy, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(provincial_sovereignty_boundary__resource_sovereignty_primacy, tangled_rope).
narrative_ontology:human_readable(provincial_sovereignty_boundary__resource_sovereignty_primacy, "Provincial Resource Ownership as Territorial Sovereignty (s.92A)").
narrative_ontology:topic_domain(provincial_sovereignty_boundary__resource_sovereignty_primacy, "political_economy/federalism/resource_governance").

domain_priors:requires_active_enforcement(provincial_sovereignty_boundary__resource_sovereignty_primacy).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(provincial_sovereignty_boundary__resource_sovereignty_primacy, 'a42fc9b1-4f5b-4c94-8880-67627ecdcacf').
narrative_ontology:cs_kernel_codification('a42fc9b1-4f5b-4c94-8880-67627ecdcacf', formalized).
narrative_ontology:cs_authority_grounding('a42fc9b1-4f5b-4c94-8880-67627ecdcacf', lineage).
narrative_ontology:cs_interpretation_layer_present('a42fc9b1-4f5b-4c94-8880-67627ecdcacf').
narrative_ontology:cs_reading_relation('a42fc9b1-4f5b-4c94-8880-67627ecdcacf', provincial_sovereignty_boundary__constitutional_subordination, forecloses).
narrative_ontology:cs_reading_relation('a42fc9b1-4f5b-4c94-8880-67627ecdcacf', provincial_sovereignty_boundary__compact_federalism, influences).
narrative_ontology:cs_axiom('a42fc9b1-4f5b-4c94-8880-67627ecdcacf', foundational, resource_ownership_entails_territorial_sovereignty).
narrative_ontology:cs_axiom_status(resource_ownership_entails_territorial_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('a42fc9b1-4f5b-4c94-8880-67627ecdcacf', resource_ownership_entails_territorial_sovereignty, conventional).
narrative_ontology:cs_axiom('a42fc9b1-4f5b-4c94-8880-67627ecdcacf', secondary, federal_climate_fiscal_instruments_lack_provincial_consent).
narrative_ontology:cs_axiom_status(federal_climate_fiscal_instruments_lack_provincial_consent, holdable).
narrative_ontology:cs_axiom_grounding('a42fc9b1-4f5b-4c94-8880-67627ecdcacf', federal_climate_fiscal_instruments_lack_provincial_consent, empirically_contingent).
narrative_ontology:cs_axiom('a42fc9b1-4f5b-4c94-8880-67627ecdcacf', secondary, unilateral_exit_is_reserved_constitutional_right).
narrative_ontology:cs_axiom_status(unilateral_exit_is_reserved_constitutional_right, holdable).
narrative_ontology:cs_axiom_grounding('a42fc9b1-4f5b-4c94-8880-67627ecdcacf', unilateral_exit_is_reserved_constitutional_right, deontological).
narrative_ontology:cs_reference_frame('a42fc9b1-4f5b-4c94-8880-67627ecdcacf', provincial_crown_ownership_primacy).
narrative_ontology:cs_drift_state('a42fc9b1-4f5b-4c94-8880-67627ecdcacf', contemporary_climate_and_fiscal_conflict, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('a42fc9b1-4f5b-4c94-8880-67627ecdcacf', '').
narrative_ontology:cs_kernel_id(provincial_sovereignty_boundary__resource_sovereignty_primacy, provincial_sovereignty_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(provincial_sovereignty_boundary__resource_sovereignty_primacy, resource_owning_provincial_governments).
narrative_ontology:constraint_beneficiary(provincial_sovereignty_boundary__resource_sovereignty_primacy, extractive_industry_operators).
narrative_ontology:constraint_victim(provincial_sovereignty_boundary__resource_sovereignty_primacy, indigenous_nations_unceded_territory).
narrative_ontology:constraint_victim(provincial_sovereignty_boundary__resource_sovereignty_primacy, fiscal_capacity_poor_provinces).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers tenure, licensing, and royalty regimes over oil, gas, minerals, forests, and hydro within its borders and collects the resulting revenue. Holds that this authority is an attribute of Crown ownership in right of the province, not a delegation from Ottawa, and that federal climate and fiscal instruments applied to the resource base are charges imposed without consent. Its leverage is real but bounded: it can litigate, refuse permits, withhold cooperation, or press constitutional argument, while its fiscal life still runs through federal transfers and federally administered markets. Some officeholders treat withdrawal from the federation as a live reserve power; others treat that as rhetoric.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__resource_sovereignty_primacy, resource_owning_provincial_governments, agenda_setter,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(provincial_sovereignty_boundary__resource_sovereignty_primacy, resource_owning_provincial_governments, beneficiary).

% Holds project licences issued by provinces, pays royalties and taxes to provincial treasuries, and depends on provincial control of approvals to shorten timelines and reduce conditions. Argues publicly for provincial primacy on the ground that a single regulator produces predictable process. Its capital is mobile enough to shift to other jurisdictions when timelines lengthen, which limits how much of any cost it absorbs, and it simultaneously faces federal carbon pricing, assessment, and fisheries regulation where those apply.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__resource_sovereignty_primacy, extractive_industry_operators, beneficiary,
    organized, biographical, mobile, national).

% Holds unextinguished title and rights over much of the land whose resources are licensed, is consulted on projects, and receives accommodation payments and benefit agreements, but does not set royalty rates or own the revenue stream. Bears cumulative effects on land, water, and food sources across project cycles. Remedies run through courts, negotiation, and direct refusal of access, all slow and costly; nations differ widely in strategy and in outcome, and consent standards applied to them are set by the same governments that collect the rent.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__resource_sovereignty_primacy, indigenous_nations_unceded_territory, payer,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(provincial_sovereignty_boundary__resource_sovereignty_primacy, indigenous_nations_unceded_territory, excluded).

% Holds little resource revenue and depends on equalization and federal transfers for a large share of its budget. Bears the instability of a federation whose fiscal capacity is distributed unevenly, and has little leverage in the disputes that set the rules. It also receives transfers funded in part by the resource-rich provinces, so its net position is genuinely ambiguous and its governments say different things depending on whether they are speaking about transfers or about autonomy.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__resource_sovereignty_primacy, fiscal_capacity_poor_provinces, payer,
    institutional, generational, constrained, regional).

% Administers carbon pricing, project assessment, fisheries and navigable waters, export permitting, and the equalization formula. Justifies each as a problem with no provincial boundary that the Constitution assigns in part to Ottawa, citing s.92A(3) itself and the peace, order and good government power. Must defend every exercise against provincial challenge in court, and has been forced to amend statutes after losing references. Does not collect resource royalties and does not own the resource base under dispute.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__resource_sovereignty_primacy, federal_crown_governments, agenda_setter,
    institutional, generational, constrained, national).

% Hear references and appeals that decide where the line between provincial ownership and federal jurisdiction falls. Collect no revenue and manage no resources; issue written reasons that bind both of the other institutional seats. Depend on the parties to bring cases and on the constitutional text as the members of the court interpret it, and their past holdings are the principal constraint on how fast either side's claim can move.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__resource_sovereignty_primacy, constitutional_courts, observer,
    institutional, civilizational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(provincial_sovereignty_boundary__resource_sovereignty_primacy, resource_owning_provincial_governments).
narrative_ontology:fixing_cost_class(provincial_sovereignty_boundary__resource_sovereignty_primacy, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates authority over one shared physical resource base between two orders of government so that a project answers to one licensing regime, one royalty schedule, and one inspector rather than competing regulators; and attaches revenue to the government closest to the resource, reducing reliance on negotiated transfers and giving the manager an incentive to sustain the base.
% TRANSFER_FUNCTION: Moves resource rent (royalties, tenure fees, corporate taxes) from extractive operators to provincial treasuries; moves regulatory authority from the federal Crown to provinces for the matters in s.92A(1); and shifts land, water, and cumulative-effects costs onto Indigenous nations and local residents who do not receive the rent.
% ABSENT_VOICES: Indigenous nations whose title is not extinguished by the s.92A allocation are frequently outside royalty-setting and tenure decisions even where they are consulted; they would say the ownership premise itself is incomplete rather than that consultation was inadequate. Also absent from the revenue conversation are residents of provinces without a resource base, who bear the fiscal asymmetry without a seat at the table, and future residents who bear reclamation and climate costs.
% DISAPPEARANCE_RATIONALE: If provincial ownership under s.92A vanished overnight, Crown land tenure, royalty schedules, the equalization formula's treatment of resource revenue, and every project approval in the country would have to be re-established by someone; provincial treasuries would lose a major revenue base and the federal government would have to build a resource administration it does not currently possess. The physical resource would not change, but the arrangements built around it would have to be rebuilt.
% FOUNDING_PROBLEM: At Confederation resources were held by the federal Crown in the Prairie provinces while the original provinces kept theirs; after decades of grievance the federal government transferred resources back in 1930. Provincial control was then constrained by federal paramountcy over energy in the 1970s (price and export controls, the National Energy Program), which provincial governments experienced as confiscation. Section 92A was the constitutional response, entrenching provincial management of non-renewable resources, forestry, and electrical energy generation.
% FOUNDING_PROBLEM_CORROBORATION: The origin narrative is corroborated outside the benefiting parties by the documentary record of the 1930 transfer agreements and the 1981-82 constitutional negotiations, and by constitutional historians who are not provincial officials. Its current status is disputed: provincial governments attest the problem is live in the form of federal carbon pricing and assessment, while the federal government and courts attest that s.92A settled the management question and that current federal instruments fall within heads of power preserved by s.92A(3). No one outside the benefiting parties attests that the problem remains what it was in 1981.
narrative_ontology:disappearance_verdict(provincial_sovereignty_boundary__resource_sovereignty_primacy, world_rearranges).
narrative_ontology:founding_problem_status(provincial_sovereignty_boundary__resource_sovereignty_primacy, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(provincial_sovereignty_boundary__resource_sovereignty_primacy, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(provincial_sovereignty_boundary__resource_sovereignty_primacy, 'none', 1).
narrative_ontology:epsilon_provenance(provincial_sovereignty_boundary__resource_sovereignty_primacy, 0.56, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(provincial_sovereignty_boundary__resource_sovereignty_primacy_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(provincial_sovereignty_boundary__resource_sovereignty_primacy, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(provincial_sovereignty_boundary__resource_sovereignty_primacy_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.56 because the arrangement moves substantial resource rent and regulatory authority to provinces while a real share of the cost - land use, cumulative effects, reclamation, fiscal volatility - falls on parties who are consulted but not seated at the revenue table. It is not higher because the arrangement also produces genuine coordination: one regulator per project, a revenue base attached to the government closest to the resource, and a working though contested accommodation process on title. Suppression is 0.55: enforcement runs through courts, permit necessity, injunctions against access blockades, and the practical dependence of operators on provincial licences, so it is active rather than implicit. Theater is 0.30: the administrative apparatus mostly does real work - permits are granted and refused and revenue is collected - but a growing share of activity is the rhetorical restatement of constitutional principle in legislative resolutions and press conferences that changes nothing by itself. Accessibility collapse is 0.50 because exits exist (litigation, negotiation, capital relocation, secession movements) but none is cheap. Resistance is 0.45 because Indigenous nations, the federal government, and climate litigants actively contest the arrangement. Claimed type is tangled_rope: a genuine coordination function and an asymmetric distribution run through the same structure, and the structure requires active enforcement. The measurement series runs on one shared grid at t = 0, 8, 16, 24, 32, 40, spanning the post-war consolidation of provincial management through patriation, the royalty boom, and the contemporary climate and fiscal conflict; the suppression series is authored because the interval's story is one of enforcement capacity being built up and repeatedly deployed, not a static enforcement picture. The final point of each series is the base_properties scalar.
 *
 * PERSPECTIVAL GAP:
 *   From the provincial government seat, s.92A recognizes an ownership that predates the Constitution Act, 1982, and federal policy is a unilateral charge on that property; from the federal seat, the same instruments address a problem with no provincial boundary and are authorized by the text of s.92A(3) and the peace, order and good government power; from the Indigenous seat, both governments are claimants to a title neither holds cleanly, and the dispute between them is a dispute about who extracts from it; from the resource-poor province seat, the regime is a source of interregional fiscal inequality that equalization only partly offsets. Those seats differ sharply in exit options, which is why the engine should compute them differently: the provincial government has near-arbitrage leverage in negotiations that the Indigenous seat lacks, and the federal government has statutory authority that the resource-poor province can neither use nor resist.
 *
 * DIRECTIONALITY LOGIC:
 *   The resource-owning provincial governments collect royalties and set the rules, so their structural relationship to this constraint is on the beneficiary side, though not at the extreme: they are bound by federal powers they cannot repeal. Extractive operators pay royalties but gain regulatory certainty and can relocate capital, which places them nearer the beneficiary end than their formal status as payers would suggest. Indigenous nations bear costs without ownership and have slow, costly remedies, so they sit toward the target end. Resource-poor provinces bear the fiscal asymmetry with little leverage, also toward the target end, though the equalization transfers they receive complicate the sign of their net position. The federal government is a competing administrator rather than a target in this reading's structure, so it is declared as neither beneficiary nor victim and its directionality falls to the engine's fallback; no override is authored because overrides are keyed by power atom and both the federal and provincial governments are institutional, so a single override could not distinguish them.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - federal paramountcy over resource revenue and regulation, crystallized in the 1970s energy conflicts - is substantially addressed by s.92A on its face. Whether the mandate is now exceeded depends on which reading is correct. If s.92A is shared jurisdiction as the courts have read it, then the sovereignty-primacy apparatus is an over-extended mandate maintained by electoral incentive and revenue dependency; if the sovereignty reading is correct, then the federal instruments are the overreach and the mandate is not merely live but unfulfilled. The classification does not adjudicate that question: founding_problem_status is contested rather than dead precisely because the parties dispute it, and the mismatch consumer should read no capture flag from a contested status paired with a world_rearranges verdict.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_framing_underdetermination,
    'Is the provincial sovereignty boundary best framed by the constitutional text''s division of powers, by ownership of the resource base, or by the political practice of who actually administers it?',
    'Compare cases where ownership and jurisdiction diverge - offshore resources, where provincial ownership claims were resolved by reference and then by political accord - to see which element the courts actually track.',
    'If courts track the text rather than ownership, this reading''s foundational axiom is weakened and the extractiveness it experiences is higher than authored; if they track ownership plus practice, the reading is substantially correct.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_framing_underdetermination, conceptual, 'Which framing of the kernel the institutional record actually follows.').

omega_variable(
    s92a_scope_absolute_or_shared,
    'Does s.92A ground general territorial sovereignty, or only resource-management authority subject to the federal heads of power preserved in s.92A(3)?',
    'Textual analysis of s.92A(3) plus the pattern of outcomes in references where provincial resource laws were found inoperative against federal statutes.',
    'If shared, the sovereignty premise is a claim about ownership that does not translate into exclusive jurisdiction, federal instruments are not exactions, and both the claimed type and the beneficiary structure would be reclassified.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(s92a_scope_absolute_or_shared, empirical, 'Whether s.92A is exclusive or shared jurisdiction.').

omega_variable(
    indigenous_title_redistribution,
    'Is provincial Crown ownership subject to unextinguished Aboriginal title, and how much of the resource base does that remove from the provincial revenue structure?',
    'Title declarations and agreements (Tsilhqot''in, modern treaties, ongoing negotiations) measured against the royalty base they affect.',
    'If title is extensive, the province is not the sole owner and the beneficiary set shrinks; the Indigenous seat moves from cost-bearer toward co-owner, which changes its directionality substantially.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(indigenous_title_redistribution, empirical, 'How title claims redistribute ownership and revenue.').

omega_variable(
    fiscal_incidence_of_have_not_provinces,
    'Are resource-poor provinces net payers or net beneficiaries of the resource-sovereignty arrangement, once equalization, transfers, and consumer price effects are counted?',
    'Net fiscal incidence accounting per province across several years.',
    'If net beneficiaries, they sit nearer the beneficiary end and the victim declaration is wrong; if net payers, the declaration stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(fiscal_incidence_of_have_not_provinces, empirical, 'Net fiscal position of non-resource provinces.').

omega_variable(
    exit_right_status,
    'Is unilateral provincial exit a constitutional right, a revolutionary fact, or an open question?',
    'The Secession Reference framework and subsequent political practice, read against the Constitution Acts, which contain no exit procedure.',
    'If exit is not a right, this reading''s exit axiom is a preference rather than a constitutional claim, and suppression should be read as higher than the arrangement admits.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exit_right_status, conceptual, 'Status of the unilateral exit claim.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(provincial_sovereignty_boundary__resource_sovereignty_primacy, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prov_tr_t0, provincial_sovereignty_boundary__resource_sovereignty_primacy, theater_ratio, 0, 0.12).
narrative_ontology:measurement(prov_tr_t8, provincial_sovereignty_boundary__resource_sovereignty_primacy, theater_ratio, 8, 0.15).
narrative_ontology:measurement(prov_tr_t16, provincial_sovereignty_boundary__resource_sovereignty_primacy, theater_ratio, 16, 0.18).
narrative_ontology:measurement(prov_tr_t24, provincial_sovereignty_boundary__resource_sovereignty_primacy, theater_ratio, 24, 0.22).
narrative_ontology:measurement(prov_tr_t32, provincial_sovereignty_boundary__resource_sovereignty_primacy, theater_ratio, 32, 0.26).
narrative_ontology:measurement(prov_tr_t40, provincial_sovereignty_boundary__resource_sovereignty_primacy, theater_ratio, 40, 0.3).

% Extraction over time
narrative_ontology:measurement(prov_be_t0, provincial_sovereignty_boundary__resource_sovereignty_primacy, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(prov_be_t8, provincial_sovereignty_boundary__resource_sovereignty_primacy, base_extractiveness, 8, 0.48).
narrative_ontology:measurement(prov_be_t16, provincial_sovereignty_boundary__resource_sovereignty_primacy, base_extractiveness, 16, 0.42).
narrative_ontology:measurement(prov_be_t24, provincial_sovereignty_boundary__resource_sovereignty_primacy, base_extractiveness, 24, 0.46).
narrative_ontology:measurement(prov_be_t32, provincial_sovereignty_boundary__resource_sovereignty_primacy, base_extractiveness, 32, 0.52).
narrative_ontology:measurement(prov_be_t40, provincial_sovereignty_boundary__resource_sovereignty_primacy, base_extractiveness, 40, 0.56).

% Suppression requirement over time
narrative_ontology:measurement(prov_su_t0, provincial_sovereignty_boundary__resource_sovereignty_primacy, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(prov_su_t8, provincial_sovereignty_boundary__resource_sovereignty_primacy, suppression_requirement, 8, 0.35).
narrative_ontology:measurement(prov_su_t16, provincial_sovereignty_boundary__resource_sovereignty_primacy, suppression_requirement, 16, 0.4).
narrative_ontology:measurement(prov_su_t24, provincial_sovereignty_boundary__resource_sovereignty_primacy, suppression_requirement, 24, 0.45).
narrative_ontology:measurement(prov_su_t32, provincial_sovereignty_boundary__resource_sovereignty_primacy, suppression_requirement, 32, 0.5).
narrative_ontology:measurement(prov_su_t40, provincial_sovereignty_boundary__resource_sovereignty_primacy, suppression_requirement, 40, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(provincial_sovereignty_boundary__resource_sovereignty_primacy, resource_allocation).
narrative_ontology:affects_constraint(provincial_sovereignty_boundary__resource_sovereignty_primacy, provincial_sovereignty_boundary__constitutional_subordination).
narrative_ontology:affects_constraint(provincial_sovereignty_boundary__resource_sovereignty_primacy, provincial_sovereignty_boundary__compact_federalism).

% DUAL FORMULATION NOTE:
% These three constraints are readings of one kernel, not stages of one process: the same constitutional text and the same institutional facts are taken to mean territorial sovereignty, federal subordination, or compact among sovereigns. They are linked so that contamination analysis can propagate between them, but no reading is upstream evidence for another - each is an alternative interpretation of the same base material, and each carries its own extractiveness, beneficiary structure, and victim set.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
