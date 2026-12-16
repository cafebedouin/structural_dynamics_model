% ============================================================================
% CONSTRAINT STORY: one_country_two_systems_framework__autonomy_primacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_one_country_two_systems_framework__autonomy_primacy_reading, []).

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
 *   constraint_id: one_country_two_systems_framework__autonomy_primacy_reading
 *   human_readable: One Country, Two Systems - Autonomy Primacy Reading (treaty-guaranteed autonomy, judicial independence, enforceable civil liberties)
 *   domain: constitutional_law/political_systems/state_sovereignty
 *
 * SUMMARY:
 *   Hong Kong passed from British to PRC sovereignty in 1997 under the
 *   Sino-British Joint Declaration (1984) and the Basic Law (1990), which
 *   promised a high degree of autonomy for fifty years. This constraint
 *   models the autonomy_primacy_reading of the
 *   one_country_two_systems_framework kernel: that the promised autonomy,
 *   judicial independence, and civil liberties are treaty-guaranteed and
 *   internationally enforceable, and that mainland intervention through
 *   repeated NPCSC interpretations, Annex III legislation (the 2020 National
 *   Security Law), the 2021 electoral overhaul, and the 2024 Article 23
 *   ordinance are breaches rather than legitimate exercises of retained
 *   sovereignty. The reading also holds that most residents experience little
 *   coercive pressure in daily life, that courts still constrain the
 *   executive in some domains, and that a democratic reform pathway remains
 *   live. Assumption stated explicitly: the interval 0 to 30 abstracts 1997
 *   to 2024 (T=0 handover, T=30 post-Article-23), and every metric is this
 *   reading assessment of the standing arrangement under contest - not of the
 *   arrangement the reading would prefer.
 *
 * KEY AGENTS:
 *   - prc_central_authority: agenda setter and principal collector (institutional power / arbitrage exit) - holds sovereignty and all unilateral levers
 *   - hong_kong_sar_government: local administrator (institutional / constrained) - implements the security and electoral agenda
 *   - hong_kong_court_of_final_appeal: constrained adjudicator (institutional / constrained) - common-law review under NPCSC interpretation
 *   - pro_democracy_activists: primary target (powerless / identity_locked) - prosecuted, screened out, or exiled
 *   - independent_journalists: primary target (powerless / trapped) - closed outlets, asset freezes, custody
 *   - civil_society_organizations: primary target (organized / constrained) - dissolve or shrink
 *   - hong_kong_residents: beneficiary with secondary cost bearing (powerless / constrained) - everyday continuity, reduced political voice
 *   - pro_establishment_business_elite: beneficiary (powerful / arbitrage) - stable legal order and political access
 *   - uk_signatory_government: observer (institutional / constrained) - treaty co-signatory without enforcement
 *   - foreign_common_law_judges: excluded (institutional / mobile) - withdrew from meaningful adjudication
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(one_country_two_systems_framework__autonomy_primacy_reading, 0.74).
domain_priors:suppression_score(one_country_two_systems_framework__autonomy_primacy_reading, 0.8).
domain_priors:theater_ratio(one_country_two_systems_framework__autonomy_primacy_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(one_country_two_systems_framework__autonomy_primacy_reading, extractiveness, 0.74).
narrative_ontology:constraint_metric(one_country_two_systems_framework__autonomy_primacy_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(one_country_two_systems_framework__autonomy_primacy_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(one_country_two_systems_framework__autonomy_primacy_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(one_country_two_systems_framework__autonomy_primacy_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(one_country_two_systems_framework__autonomy_primacy_reading, tangled_rope).
narrative_ontology:human_readable(one_country_two_systems_framework__autonomy_primacy_reading, "One Country, Two Systems - Autonomy Primacy Reading (treaty-guaranteed autonomy, judicial independence, enforceable civil liberties)").
narrative_ontology:topic_domain(one_country_two_systems_framework__autonomy_primacy_reading, "constitutional_law/political_systems/state_sovereignty").

domain_priors:requires_active_enforcement(one_country_two_systems_framework__autonomy_primacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(one_country_two_systems_framework__autonomy_primacy_reading, 'b9a4c6e9-0e47-48ed-8831-b838a06c201c').
narrative_ontology:cs_kernel_codification('b9a4c6e9-0e47-48ed-8831-b838a06c201c', fixed_text).
narrative_ontology:cs_authority_grounding('b9a4c6e9-0e47-48ed-8831-b838a06c201c', lineage).
narrative_ontology:cs_interpretation_layer_present('b9a4c6e9-0e47-48ed-8831-b838a06c201c').
narrative_ontology:cs_reading_relation('b9a4c6e9-0e47-48ed-8831-b838a06c201c', one_country_two_systems_framework__sovereignty_primacy_reading, coexists_with).
narrative_ontology:cs_reading_relation('b9a4c6e9-0e47-48ed-8831-b838a06c201c', one_country_two_systems_framework__balanced_coexistence_reading, influences).
narrative_ontology:cs_axiom('b9a4c6e9-0e47-48ed-8831-b838a06c201c', foundational, joint_declaration_autonomy_obligations_remain_binding).
narrative_ontology:cs_axiom_status(joint_declaration_autonomy_obligations_remain_binding, holdable).
narrative_ontology:cs_axiom_grounding('b9a4c6e9-0e47-48ed-8831-b838a06c201c', joint_declaration_autonomy_obligations_remain_binding, conventional).
narrative_ontology:cs_axiom('b9a4c6e9-0e47-48ed-8831-b838a06c201c', secondary, basic_law_judicial_review_binds_the_executive).
narrative_ontology:cs_axiom_status(basic_law_judicial_review_binds_the_executive, holdable).
narrative_ontology:cs_axiom_grounding('b9a4c6e9-0e47-48ed-8831-b838a06c201c', basic_law_judicial_review_binds_the_executive, conventional).
narrative_ontology:cs_reference_frame('b9a4c6e9-0e47-48ed-8831-b838a06c201c', treaty_guaranteed_autonomy_framework).
narrative_ontology:cs_drift_state('b9a4c6e9-0e47-48ed-8831-b838a06c201c', post_national_security_and_electoral_overhaul, gap(axiom_overriding, severe, false)).
narrative_ontology:cs_created_at('b9a4c6e9-0e47-48ed-8831-b838a06c201c', '').
narrative_ontology:cs_kernel_id(one_country_two_systems_framework__autonomy_primacy_reading, one_country_two_systems_framework).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(one_country_two_systems_framework__autonomy_primacy_reading, prc_central_authority).
narrative_ontology:constraint_beneficiary(one_country_two_systems_framework__autonomy_primacy_reading, pro_establishment_business_elite).
narrative_ontology:constraint_beneficiary(one_country_two_systems_framework__autonomy_primacy_reading, hong_kong_residents).
narrative_ontology:constraint_victim(one_country_two_systems_framework__autonomy_primacy_reading, pro_democracy_activists).
narrative_ontology:constraint_victim(one_country_two_systems_framework__autonomy_primacy_reading, independent_journalists).
narrative_ontology:constraint_victim(one_country_two_systems_framework__autonomy_primacy_reading, civil_society_organizations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(one_country_two_systems_framework__autonomy_primacy_reading, hong_kong_residents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds sovereignty over the territory and administers the constitutional order through the NPCSC power to interpret the Basic Law, through Annex III legislation including the 2020 National Security Law, and through the electoral design imposed in 2021. Its position is that the Joint Declaration is a historical instrument whose post-1997 provisions do not constrain internal governance, and that national security and territorial integrity are prior to any autonomy arrangement. It can act unilaterally on any of those levers, so its own exposure to the arrangement is close to nil.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__autonomy_primacy_reading, prc_central_authority, agenda_setter,
    institutional, generational, arbitrage, national).

% Administers the territory under the Basic Law and is accountable to the central government, which appoints the chief executive after a small-circle committee election. It drafts and enforces national-security prosecutions, licenses media and professions, and must deliver Article 23 offences. Its autonomy is delegated and its room for independent policy is narrow, while it carries the public legitimacy cost of decisions it did not author.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__autonomy_primacy_reading, hong_kong_sar_government, agenda_setter,
    institutional, biographical, constrained, regional).

% Adjudicates under the common law as the final appellate court, except that the NPCSC may interpret Basic Law provisions on central matters or on matters the courts refer to it. It has ruled for the government on national-security bail and against it on some procedural and liberty points, and it accepts that the executive determines many national-security questions. Judges are appointed by the chief executive on the recommendation of a commission, and several overseas judges have resigned.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__autonomy_primacy_reading, hong_kong_court_of_final_appeal, agenda_setter,
    institutional, biographical, constrained, regional).

% Live under a separate currency, customs area, and common-law commercial system, with daily administration largely distinct from the mainland. Most are not prosecuted, and property, contract, and movement remain comparatively secure, but their electoral choices were narrowed by the 2021 overhaul, and those with BN(O) status or exportable skills face a live decision about leaving. They had no vote on the 1984 settlement that fixed their constitutional future.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__autonomy_primacy_reading, hong_kong_residents, beneficiary,
    powerless, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(one_country_two_systems_framework__autonomy_primacy_reading, hong_kong_residents, payer).

% Organisers, former legislators, and candidates who sought universal suffrage and opposed national-security legislation. Dozens face prosecution over an unofficial primary, many others are screened out by a candidate vetting committee, and some are in exile. Leaving would mean abandoning the political community that defines them; staying means trial, custody, or organisational bans.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__autonomy_primacy_reading, pro_democracy_activists, payer,
    powerless, biographical, identity_locked, regional).

% Reporters and editors at outlets that have closed, or at publicly funded media now under editorial control. Sedition and collusion charges, asset freezes, and licence conditions define their exposure, and several editors are in custody awaiting trial. Practising the profession locally is close to impossible, and departure ends their relationship with the local audience.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__autonomy_primacy_reading, independent_journalists, payer,
    powerless, biographical, trapped, regional).

% Unions, teachers associations, human-rights groups, and faith-linked bodies that have dissolved, disaffiliated, or narrowed their activities since 2020. Registration, funding, and premises are conditional on not being judged to endanger national security, so the organisation survives by making itself smaller. The alternative is dissolution or relocating activity abroad.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__autonomy_primacy_reading, civil_society_organizations, payer,
    organized, biographical, constrained, regional).

% Developers, financiers, and professional firms that gained legislative and policy access after the 2021 overhaul and whose asset values rest on the central government stability guarantee. Their capital is diversified across jurisdictions and they can reallocate if conditions change; they collect the returns of a stable legal order without bearing its political costs.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__autonomy_primacy_reading, pro_establishment_business_elite, beneficiary,
    powerful, biographical, arbitrage, global).

% Co-signatory of the 1984 Joint Declaration, which it treats as a continuing obligation, and publisher of periodic implementation reports. Its instruments are diplomatic protest, legal advocacy, sanctions, and the BN(O) migration route; none compels the PRC to change practice. Its seat is declaratory rather than operative.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__autonomy_primacy_reading, uk_signatory_government, observer,
    institutional, generational, constrained, global).

% Judges from the UK, Australia, and Canada who sat on the final appellate court and gave its constitutional jurisprudence external credibility. As national-security legislation narrowed the cases they could meaningfully hear, several resigned or declined to renew, and overseas barristers were barred from security cases by interpretation. They can leave, and their departure signals the judiciary position to external courts and investors.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__autonomy_primacy_reading, foreign_common_law_judges, excluded,
    institutional, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(one_country_two_systems_framework__autonomy_primacy_reading, prc_central_authority).
narrative_ontology:fixing_cost_class(one_country_two_systems_framework__autonomy_primacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single sovereign territory with a distinct common-law commercial system, separate customs area, currency, and international financial role, letting foreign and mainland capital transact through a trusted legal platform while the sovereignty transition is administered without disruption to property and contract.
% TRANSFER_FUNCTION: Moves constitutional decision authority from Hong Kong local institutions to the PRC central government (through NPCSC interpretation, Annex III legislation, and candidate vetting), and moves the returns of the Hong Kong financial and property economy toward Beijing-aligned commercial elites; residents contribute labour and capital under terms they no longer select.
% ABSENT_VOICES: The Hong Kong electorate is largely absent from the room after the 2021 overhaul (screened candidates, reduced directly elected seats), as are independent media outlets that have closed, civil-society organisations that have dissolved, and overseas judges who have resigned. They would argue that the 1984 settlement was premised on a high degree of autonomy and that a framework without local consent is not the arrangement the treaty promised.
% DISAPPEARANCE_RATIONALE: The separate currency, customs area, common-law courts, and international financial functions are institutional arrangements that depend on the framework legal continuity; overnight disappearance would force integration into mainland administrative and legal systems and relocate the financial functions that rely on them. If only the autonomy guarantee vanished while the framework remained, the high-degree-of-autonomy provisions would be replaced by direct central administration, and the international business and legal community that treats the territory as common-law would reprice it.
% FOUNDING_PROBLEM: How to resume sovereignty over Hong Kong after the 1997 expiry of the New Territories lease without destroying the market economy, common-law legal system, and international financial role that made the territory valuable to the PRC, and while offering a model that might be attractive to Taiwan.
% FOUNDING_PROBLEM_CORROBORATION: The PRC central authority attests the problem is live and being solved on its own terms (sovereignty resumed, prosperity maintained, patriots governing Hong Kong). Outside the beneficiary set, the UK government reports on the Joint Declaration, UN human rights treaty bodies, the Hong Kong Bar Association, and independent legal scholarship attest that the autonomy half of the founding problem has been substantially abandoned since 2020 while the economic-coordination half continues. No party attests both halves as satisfied.
narrative_ontology:disappearance_verdict(one_country_two_systems_framework__autonomy_primacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(one_country_two_systems_framework__autonomy_primacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(one_country_two_systems_framework__autonomy_primacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(one_country_two_systems_framework__autonomy_primacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(one_country_two_systems_framework__autonomy_primacy_reading, 0.74, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(one_country_two_systems_framework__autonomy_primacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(one_country_two_systems_framework__autonomy_primacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(one_country_two_systems_framework__autonomy_primacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The constraint is claimed as tangled_rope because a genuine coordination function survives (separate currency and customs area, common-law commercial adjudication, a functioning international financial platform) while asymmetric extraction is concentrated on political actors and requires active enforcement. The metrics describe the post-2020 operation: extractiveness 0.74 because the franchise, media, and civil society have been reorganised by central authority; suppression 0.80 because persistence now rests on national-security prosecution, candidate vetting, and licence control rather than participant consent; theater 0.55 because the formal autonomy machinery (Basic Law courts, separate currency, high-degree-of-autonomy language) continues to run while the substantive autonomy it was meant to secure is administered centrally; accessibility collapse 0.62 because political alternatives have closed even though migration exits remain open; resistance 0.55 reflects the 2019 mobilisation, continuing litigation, emigration, and diaspora advocacy. The series runs on one shared grid (0, 6, 12, 18, 24, 30) so every metric is authored at every point; the trajectory shows extraction and suppression rising together, with theatre accelerating after 2014 and again after 2020.
 *
 * PERSPECTIVAL GAP:
 *   From the central authority seat the arrangement is coordination: sovereignty resumed, the territory prosperous, two systems implemented under one country with national security as a precondition for stability. From the activist and journalist seats the same structure is extraction: political rights the treaty promised have been removed through criminal law and electoral design. From the business elite seat it is a stable platform whose returns do not depend on which reading is true. From the UK seat it is a treaty being breached without remedy. The engine computes these per-seat classifications from the structural data; the authored claimed_type does not adjudicate the gap.
 *
 * DIRECTIONALITY LOGIC:
 *   The PRC central authority is declared a beneficiary (it collects the authority the arrangement transfers) with arbitrage exit (unilateral competence), so it sits at the beneficiary end. The pro-establishment business elite is a beneficiary with arbitrage exit. Residents are beneficiaries with constrained exit and a secondary cost-bearing position (political voice). Activists, journalists, and civil-society organisations are declared victims with identity-locked, trapped, and constrained exits respectively, so they sit at the target end. The SAR government, the Court of Final Appeal, the UK government, and the overseas judges are neither beneficiaries nor victims; the derivation gives them the power-atom fallback. No directionality overrides are used: overrides are keyed to power atoms, and the institutional atom covers seats on opposite sides of this constraint (the central authority and the Court of Final Appeal share the atom with opposite positions), so an override for one would corrupt the other.
 *
 * MANDATROPHY ANALYSIS:
 *   From the sovereignty-primacy seat the autonomy mandate is atrophied: the autonomy provisions are maintained theatrically while the real function is sovereignty administration. From this reading seat the opposite holds - the autonomy mandate is live and the autonomy machinery is being hollowed out by an external principal, so what looks like inert ceremony from Beijing looks like active suppression from Hong Kong. The tangled_rope claim encodes the two-sided structure: a real coordination function that survives, plus active extraction that the coordination story partly covers. The classification prevents two errors - calling it a rope because coordination is genuine, and calling it a pure snare because the legal system does real coordinating work. The R5 mismatch check is not triggered: founding_problem_status is contested, not dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    joint_declaration_continuing_legal_force,
    'Is the Sino-British Joint Declaration a continuing source of legal obligation over Hong Kong post-1997 governance, or a historical instrument whose commitments about internal affairs ceased with the handover?',
    'Authoritative international-law determination (UN treaty-body views, state practice of the parties, or adjudication if any forum ever had jurisdiction), plus textual analysis of the Joint Declaration body and annexes.',
    'If historical, this reading treaty-enforceability premise fails and the sovereignty_primacy_reading structure describes the standing arrangement; if continuing, post-2020 legislation is a treaty breach and the arrangement is a pure extraction at the treaty level.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(joint_declaration_continuing_legal_force, conceptual, 'Kernel committer question: treaty continuity versus historical instrument.').

omega_variable(
    sibling_reading_structural_delta,
    'This constraint is one reading (autonomy_primacy_reading) of kernel one_country_two_systems_framework; what changes structurally under the sibling readings?',
    'Generate and compare the sibling constraints (sovereignty_primacy_reading, balanced_coexistence_reading) under the same epsilon-invariance discipline and diff their structural fields.',
    'Under sovereignty primacy the central authority would be a coordinator rather than a collecting seat and the activists would be a security-risk seat; under balanced coexistence the beneficiary and victim sets would split by negotiation outcome. The disagreement is located at the autonomy-sovereignty allocation, not at the facts of the post-2020 legislation.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Where the sibling readings diverge structurally from this one.').

omega_variable(
    civil_liberties_epsilon_concentration,
    'Is the pressure experienced by ordinary residents low, with high extraction concentrated on political actors, or is it general across the population?',
    'Prosecution statistics, emigration flows (BN(O) visas granted), survey evidence of self-censorship, and press-freedom indices compared against non-political legal protections (property, contract, movement).',
    'If concentrated, the claimed target set (activists, journalists, civil society) is right and residents stay on the benefit side; if general, residents move to the target set and extractiveness rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(civil_liberties_epsilon_concentration, empirical, 'Concentrated versus general coercion.').

omega_variable(
    judicial_review_residual_capacity,
    'Can the courts still constrain the executive in non-security domains, and did they in national-security cases (bail standards, procedural fairness, liberty claims)?',
    'Systematic case-law analysis of post-2020 Court of Final Appeal and High Court judgments, plus counts of rights claims won versus lost.',
    'If meaningful, this reading judicial-independence element retains support and accessibility collapse is lower; if not, the constraint computes as more extractive and the courts are a transmission belt.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(judicial_review_residual_capacity, empirical, 'Residual judicial check capacity.').

omega_variable(
    international_enforcement_mechanism_availability,
    'What mechanism, if any, could enforce treaty-guaranteed autonomy against the sovereign?',
    'Inventory of available levers (diplomacy, UN human rights mechanisms, BN(O) migration, sanctions, financial-centre status) and assessment of which have changed PRC behaviour to date.',
    'If none, internationally enforceable is aspirational and the suppression measure understates the real coercive weight; if some, the reading gains a cooperative component.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(international_enforcement_mechanism_availability, conceptual, 'Whether the treaty guarantee has any enforcement path.').

omega_variable(
    democratic_reform_pathway_status,
    'Is the democratic reform pathway still live after the 2021 electoral overhaul and the 2024 Article 23 legislation?',
    'Analysis of the electoral system candidate vetting, seat composition, and any subsequent reform proposals.',
    'If closed, this reading fourth element is falsified and the drift magnitude is confirmed as severe; if open, the constraint extractiveness is partly reversible.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(democratic_reform_pathway_status, empirical, 'Whether reform remains possible.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(one_country_two_systems_framework__autonomy_primacy_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(one__tr_t0, one_country_two_systems_framework__autonomy_primacy_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(one__tr_t6, one_country_two_systems_framework__autonomy_primacy_reading, theater_ratio, 6, 0.15).
narrative_ontology:measurement(one__tr_t12, one_country_two_systems_framework__autonomy_primacy_reading, theater_ratio, 12, 0.24).
narrative_ontology:measurement(one__tr_t18, one_country_two_systems_framework__autonomy_primacy_reading, theater_ratio, 18, 0.34).
narrative_ontology:measurement(one__tr_t24, one_country_two_systems_framework__autonomy_primacy_reading, theater_ratio, 24, 0.46).
narrative_ontology:measurement(one__tr_t30, one_country_two_systems_framework__autonomy_primacy_reading, theater_ratio, 30, 0.55).

% Extraction over time
narrative_ontology:measurement(one__be_t0, one_country_two_systems_framework__autonomy_primacy_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(one__be_t6, one_country_two_systems_framework__autonomy_primacy_reading, base_extractiveness, 6, 0.46).
narrative_ontology:measurement(one__be_t12, one_country_two_systems_framework__autonomy_primacy_reading, base_extractiveness, 12, 0.54).
narrative_ontology:measurement(one__be_t18, one_country_two_systems_framework__autonomy_primacy_reading, base_extractiveness, 18, 0.62).
narrative_ontology:measurement(one__be_t24, one_country_two_systems_framework__autonomy_primacy_reading, base_extractiveness, 24, 0.7).
narrative_ontology:measurement(one__be_t30, one_country_two_systems_framework__autonomy_primacy_reading, base_extractiveness, 30, 0.74).

% Suppression requirement over time
narrative_ontology:measurement(one__su_t0, one_country_two_systems_framework__autonomy_primacy_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(one__su_t6, one_country_two_systems_framework__autonomy_primacy_reading, suppression_requirement, 6, 0.34).
narrative_ontology:measurement(one__su_t12, one_country_two_systems_framework__autonomy_primacy_reading, suppression_requirement, 12, 0.42).
narrative_ontology:measurement(one__su_t18, one_country_two_systems_framework__autonomy_primacy_reading, suppression_requirement, 18, 0.56).
narrative_ontology:measurement(one__su_t24, one_country_two_systems_framework__autonomy_primacy_reading, suppression_requirement, 24, 0.72).
narrative_ontology:measurement(one__su_t30, one_country_two_systems_framework__autonomy_primacy_reading, suppression_requirement, 30, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(one_country_two_systems_framework__autonomy_primacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(one_country_two_systems_framework__autonomy_primacy_reading, one_country_two_systems_framework__sovereignty_primacy_reading).
narrative_ontology:affects_constraint(one_country_two_systems_framework__autonomy_primacy_reading, one_country_two_systems_framework__balanced_coexistence_reading).

% DUAL FORMULATION NOTE:
% one_country_two_systems_framework decomposes into three readings produced by the same kernel texts (Joint Declaration plus Basic Law): autonomy_primacy, sovereignty_primacy, and balanced_coexistence. They share the kernel and the factual record but differ in what grounds authority over the allocation (treaty guarantee versus sovereign delegation versus negotiated balance), which changes the beneficiary and victim sets and the authored extractiveness. This story links to both siblings via affects_constraints.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
