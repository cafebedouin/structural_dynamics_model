% ============================================================================
% CONSTRAINT STORY: border_normative_status__qualified_sovereignty
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_border_normative_status__qualified_sovereignty, []).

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
 *   constraint_id: border_normative_status__qualified_sovereignty
 *   human_readable: Border Control under Qualified Sovereignty: Authority Bounded by Proportionality and Human Rights
 *   domain: political philosophy / international law / migration studies
 *
 * SUMMARY:
 *   The constraint is the normative status of territorial border control as
 *   qualified sovereignty: states retain authority to exclude, detain, and
 *   remove, but under human rights law that authority must be justified by
 *   legitimate state interests and exercised proportionately. The epsilon
 *   referent is the standing arrangement under contest, meaning the operative
 *   admission, detention, and externalization regime as this reading sees it,
 *   not the rights-consistent regime the reading endorses. The story is one
 *   reading of the kernel border_normative_status; siblings
 *   sovereignty_primary and freedom_primary are separate constraints linked
 *   via network.affects_constraints. The arrangement coordinates genuine
 *   goods (jurisdictional allocation, screening, protection determination)
 *   while distributing costs asymmetrically: migrants, asylum seekers,
 *   displaced citizens, and undocumented workers bear mobility loss,
 *   detention, and labor vulnerability, while state authorities and residents
 *   collect control, security, and labor-market benefits. The reading also
 *   imposes an adjudication burden on states, since every exclusion must be
 *   defended as necessary and proportionate.
 *
 * KEY AGENTS:
 *   - territorial_state_authorities: agenda-setting beneficiary (institutional/arbitrage) - collects authority and control, bears the justification burden
 *   - receiving_state_residents: beneficiary (organized/mobile) - collects security, services, and labor-market goods
 *   - excluded_migrants: target (powerless/trapped) - bears exclusion, pushback, and return risk
 *   - asylum_seekers: target (powerless/trapped) - bears detention and thin protection
 *   - displaced_citizens: target (powerless/constrained) - bears administrative barriers to return
 *   - undocumented_resident_workers: target (powerless/constrained) - bears deportability discipline
 *   - border_enforcement_agencies: enforcing seat (organized/constrained) - implements rules and absorbs compliance and litigation cost
 *   - human_rights_tribunals: adjudicating seat (institutional/analytical) - interprets proportionality and non-refoulement limits
 *   - sending_state_governments: excluded seat (organized/constrained) - affected by receiving-state rules but not seated in making them
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(border_normative_status__qualified_sovereignty, 0.58).
domain_priors:suppression_score(border_normative_status__qualified_sovereignty, 0.72).
domain_priors:theater_ratio(border_normative_status__qualified_sovereignty, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(border_normative_status__qualified_sovereignty, extractiveness, 0.58).
narrative_ontology:constraint_metric(border_normative_status__qualified_sovereignty, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(border_normative_status__qualified_sovereignty, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(border_normative_status__qualified_sovereignty, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(border_normative_status__qualified_sovereignty, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(border_normative_status__qualified_sovereignty, tangled_rope).
narrative_ontology:human_readable(border_normative_status__qualified_sovereignty, "Border Control under Qualified Sovereignty: Authority Bounded by Proportionality and Human Rights").
narrative_ontology:topic_domain(border_normative_status__qualified_sovereignty, "political philosophy / international law / migration studies").

domain_priors:requires_active_enforcement(border_normative_status__qualified_sovereignty).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(border_normative_status__qualified_sovereignty, '79c704aa-bddd-4dfc-9e00-3c6221c5e2ae').
narrative_ontology:cs_kernel_codification('79c704aa-bddd-4dfc-9e00-3c6221c5e2ae', distributed).
narrative_ontology:cs_authority_grounding('79c704aa-bddd-4dfc-9e00-3c6221c5e2ae', distributed).
narrative_ontology:cs_reading_relation('79c704aa-bddd-4dfc-9e00-3c6221c5e2ae', border_normative_status__sovereignty_primary, influences).
narrative_ontology:cs_reading_relation('79c704aa-bddd-4dfc-9e00-3c6221c5e2ae', border_normative_status__freedom_primary, coexists_with).
narrative_ontology:cs_axiom('79c704aa-bddd-4dfc-9e00-3c6221c5e2ae', foundational, border_control_conditioned_on_proportionality).
narrative_ontology:cs_axiom_status(border_control_conditioned_on_proportionality, holdable).
narrative_ontology:cs_axiom_grounding('79c704aa-bddd-4dfc-9e00-3c6221c5e2ae', border_control_conditioned_on_proportionality, deontological).
narrative_ontology:cs_axiom('79c704aa-bddd-4dfc-9e00-3c6221c5e2ae', foundational, justification_burden_rests_with_the_state).
narrative_ontology:cs_axiom_status(justification_burden_rests_with_the_state, holdable).
narrative_ontology:cs_axiom_grounding('79c704aa-bddd-4dfc-9e00-3c6221c5e2ae', justification_burden_rests_with_the_state, conventional).
narrative_ontology:cs_axiom('79c704aa-bddd-4dfc-9e00-3c6221c5e2ae', secondary, citizens_entry_right_limits_exclusion).
narrative_ontology:cs_axiom_status(citizens_entry_right_limits_exclusion, holdable).
narrative_ontology:cs_axiom_grounding('79c704aa-bddd-4dfc-9e00-3c6221c5e2ae', citizens_entry_right_limits_exclusion, deontological).
narrative_ontology:cs_reference_frame('79c704aa-bddd-4dfc-9e00-3c6221c5e2ae', proportionality_bounded_sovereignty).
narrative_ontology:cs_drift_state('79c704aa-bddd-4dfc-9e00-3c6221c5e2ae', contemporary_externalization_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('79c704aa-bddd-4dfc-9e00-3c6221c5e2ae', '').
narrative_ontology:cs_kernel_id(border_normative_status__qualified_sovereignty, border_normative_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(border_normative_status__qualified_sovereignty, territorial_state_authorities).
narrative_ontology:constraint_beneficiary(border_normative_status__qualified_sovereignty, receiving_state_residents).
narrative_ontology:constraint_victim(border_normative_status__qualified_sovereignty, excluded_migrants).
narrative_ontology:constraint_victim(border_normative_status__qualified_sovereignty, asylum_seekers).
narrative_ontology:constraint_victim(border_normative_status__qualified_sovereignty, displaced_citizens).
narrative_ontology:constraint_victim(border_normative_status__qualified_sovereignty, undocumented_resident_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(border_normative_status__qualified_sovereignty, border_enforcement_agencies).
narrative_ontology:constraint_vindicates(border_normative_status__qualified_sovereignty, non_refoulement_principle).
narrative_ontology:constraint_vindicates(border_normative_status__qualified_sovereignty, proportionality_review_norm).
narrative_ontology:constraint_vindicates(border_normative_status__qualified_sovereignty, right_of_return_for_citizens).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Governments of receiving states legislate admission rules, set visa policy, authorize detention and removal, and sometimes externalize enforcement to third countries or private carriers. They claim authority from territorial sovereignty; under human rights law they must defend exclusion measures as serving a legitimate interest, necessary and proportionate. They collect legitimacy, fiscal capacity, security, and labor-market control, and they carry the burden of justifying measures in domestic and international litigation.
narrative_ontology:constraint_stakeholder(border_normative_status__qualified_sovereignty, territorial_state_authorities, agenda_setter,
    institutional, generational, arbitrage, national).

% Coast guards, immigration officers, border police, and detention administrators implement admission, detention, and removal at checkpoints, airports, and maritime frontiers. They exercise wide discretion under conflicting directives, are subject to legal limits and liability, and absorb the compliance, litigation, and moral costs of enforcement while being evaluated on security and throughput.
narrative_ontology:constraint_stakeholder(border_normative_status__qualified_sovereignty, border_enforcement_agencies, agenda_setter,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(border_normative_status__qualified_sovereignty, border_enforcement_agencies, payer).

% Citizens and settled residents who gain from controlled entry: security, predictable labor markets, services staffed in part by migrants, and the political goods of membership. They also bear surveillance, price effects, and the political costs of exclusion, and their electoral coalitions set the level of enforcement.
narrative_ontology:constraint_stakeholder(border_normative_status__qualified_sovereignty, receiving_state_residents, beneficiary,
    organized, biographical, mobile, national).

% People turned away at the frontier, denied visas, or pushed back without individual assessment. They bear blocked mobility, smuggling debt, family separation, and risk of violence in transit or on return. They have no vote, rarely have standing, and depend on legal aid or humanitarian actors to be heard at all.
narrative_ontology:constraint_stakeholder(border_normative_status__qualified_sovereignty, excluded_migrants, payer,
    powerless, biographical, trapped, national).

% People who reach the border or interior and claim protection. They are screened, detained, or transferred offshore; non-refoulement protects them in principle, but expedited procedures, scarce counsel, and externalized processing leave the protection thin. They bear waiting, detention, uncertainty, and possible return to danger.
narrative_ontology:constraint_stakeholder(border_normative_status__qualified_sovereignty, asylum_seekers, payer,
    powerless, biographical, trapped, national).

% Citizens displaced from their state by conflict, disaster, or state action, or left abroad without functioning documents. Their own state's border administration and consular practice shape whether they can return; some face citizenship stripping or refusal of entry documents. They are owed a right to enter their own country yet often meet the same administrative machinery as non-citizens.
narrative_ontology:constraint_stakeholder(border_normative_status__qualified_sovereignty, displaced_citizens, payer,
    powerless, biographical, constrained, regional).

% People living and working inside the territory without status, subject to interior enforcement, detention, and removal. Their labor is available at a discount because deportability disciplines it; they pay taxes in some cases and depend on informal networks. Return is possible in principle but means abandoning work, family, and community.
narrative_ontology:constraint_stakeholder(border_normative_status__qualified_sovereignty, undocumented_resident_workers, payer,
    powerless, biographical, constrained, national).

% Regional courts and UN treaty bodies that hear individual complaints and set the proportionality and non-refoulement standards states must meet. They do not control borders; they review decisions, issue binding or quasi-binding judgments, and depend on state compliance. Their authority is interpretive and their docket covers a tiny fraction of decisions.
narrative_ontology:constraint_stakeholder(border_normative_status__qualified_sovereignty, human_rights_tribunals, agenda_setter,
    institutional, generational, analytical, global).

% Governments of migrant-origin states whose citizens are excluded, detained, or deported. They negotiate readmission agreements, advocate for diaspora rights, depend on remittances, and are sometimes complicit in externalization. They are affected by receiving states' rules but are not seated when those rules are made, except where readmission cooperation is needed.
narrative_ontology:constraint_stakeholder(border_normative_status__qualified_sovereignty, sending_state_governments, excluded,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(border_normative_status__qualified_sovereignty, territorial_state_authorities).
narrative_ontology:fixing_cost_class(border_normative_status__qualified_sovereignty, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates territorial jurisdiction among states, manages entry and residence, screens for security and public-health risks, identifies people in need of protection, and coordinates labor supply and membership.
% TRANSFER_FUNCTION: Moves discretion, security, labor supply, and political legitimacy toward receiving-state authorities, residents, and employers; moves mobility, risk, debt, detention time, and labor vulnerability onto migrants, asylum seekers, displaced citizens, and undocumented workers.
% ABSENT_VOICES: Excluded migrants and asylum seekers subject to expedited removal or offshore processing have no vote and limited standing; sending-state governments are not seated in receiving-state rule-making; would-be migrants who never reach a border are absent entirely. They would object that the justification burden is not applied to them individually and that externalization is designed to keep them outside the jurisdiction of review.
% DISAPPEARANCE_RATIONALE: Entry, asylum determination, labor markets, and membership would reorganize immediately: states would lose a core attribute of territorial jurisdiction, protection claims would need a replacement institution, and migrants would gain mobility while losing some screening and anti-trafficking functions. The world would not stay the same; the rearrangement would be fast and large.
% FOUNDING_PROBLEM: How to allocate jurisdiction and movement among political communities, prevent conflict over entry, and offer protection to people fleeing violence, when human movement crosses territories that are not the mover's own.
% FOUNDING_PROBLEM_CORROBORATION: UNHCR and human rights tribunals attest that protection needs are live while the exclusionary architecture has outgrown the founding rationale; sending-state governments and migration researchers document labor and remittance dependencies; sovereignty-first governments attest that the security and self-determination problem remains live. The state authorities that benefit are not the only attestors, and the attestations disagree.
narrative_ontology:disappearance_verdict(border_normative_status__qualified_sovereignty, world_rearranges).
narrative_ontology:founding_problem_status(border_normative_status__qualified_sovereignty, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(border_normative_status__qualified_sovereignty, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(border_normative_status__qualified_sovereignty, 'none', 1).
narrative_ontology:epsilon_provenance(border_normative_status__qualified_sovereignty, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(border_normative_status__qualified_sovereignty_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(border_normative_status__qualified_sovereignty, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(border_normative_status__qualified_sovereignty_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics describe the operative arrangement, not the reading's ideal. Extractiveness is 0.58 because the arrangement both coordinates and extracts, with extraction decoupled from marginal coordination cost and rising over the interval; suppression is 0.72 because persistence relies on detention, pushback, visa denial, and externalization rather than consent; theater is 0.35 because security and humanitarian review are partly real and partly performative; accessibility collapse is 0.55 because legal pathways and alternative protection channels exist but are narrow; resistance is 0.50 because migrants, advocates, and courts actively contest the regime while sovereignty-first coalitions contest its limits. The interval is read as thirty years (c. 1995-2025) and all three tracked metrics share the grid t = 0, 6, 12, 18, 24, 30 so that no metric is sampled where another is not authored: extraction and suppression rise with securitization and externalization, and theater rises as review becomes proceduralized. Claim and metrics are authored independently: tangled_rope is the claim; the engine may compute a different seat profile.
 *
 * PERSPECTIVAL GAP:
 *   From the state seat the arrangement is a legitimate jurisdictional and security institution whose burdens are justified by self-determination and public order; from the excluded migrant's seat the same arrangement is a coercive barrier applied without individualized justification; from residents' seats it is mostly background security and economic structure. Qualified sovereignty is supposed to bring state and migrant together in adjudication, but adjudication is slow, discretionary, and unequal in resources. The engine computes per-seat classifications from the structural data: the powerless trapped migrant should sit far toward the target pole, the institutional state far toward the beneficiary pole, and the tribunal seat in an analytical position.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the state authorities (they collect discretion, legitimacy, fiscal capacity, and control over movement) and receiving-state residents (security, labor-market and service benefits). Targets are excluded migrants, asylum seekers, displaced citizens, and undocumented workers: they bear exclusion, detention, labor discipline, and return risk with trapped or constrained exit options. The state is not a pure beneficiary, because proportionality review imposes a justification burden on it, but that burden is procedural while the migrants' costs are material, so the derivation should still place the state near the beneficiary end; no directionality override is declared because the structural declaration already captures the asymmetry. Tribunals neither collect nor pay; their institutional power is real but their exit option is analytical.
 *
 * MANDATROPHY ANALYSIS:
 *   The claim/metric split is where mandatrophy shows: if the coordination function decays (screening and protection become performance) while exclusion persists, the computed profile drifts toward snare; if proportionality review becomes ritual while enforcement continues, it drifts toward piton. The story claims tangled_rope because both functions are presently real: protection determination, jurisdictional allocation, and labor coordination coexist with asymmetric extraction. The R5 interview is unresolved (founding_problem_status = contested): the founding problem of allocating jurisdiction and protecting the displaced remains live for some seats and is declared dead by others, which is precisely the disagreement the kernel records.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the border_normative_status readings lie, and what would a sibling reading change structurally?',
    'Side-by-side reading of the three family constraints (sovereignty_primary, qualified_sovereignty, freedom_primary), each authored against the same standing arrangement with its own epsilon and beneficiary/victim structure.',
    'Adopting sovereignty_primary would place the state at the beneficiary pole and shrink or dissolve the migrant victim set; adopting freedom_primary would make the border itself presumptively wrongful, raise epsilon, and move the state toward the target pole as extractor. This reading''s epsilon stays indexed to the standing arrangement, never to its endorsed alternative.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading of kernel border_normative_status; the omega records the sibling structure and the location of disagreement.').

omega_variable(
    proportionality_review_determinacy,
    'Does proportionality review actually constrain border measures, or does the margin of appreciation absorb the adjudication burden?',
    'Outcome analysis of proportionality and non-refoulement challenges before regional and domestic courts: success rates, remedies ordered, compliance, and the share of decisions receiving any individualized review.',
    'If review is largely deferential, the qualified-sovereignty reading converges in practice toward sovereignty_primary and effective suppression is higher than the structural measure suggests; if review bites, extraction is bounded and the reading is structurally distinct from both siblings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(proportionality_review_determinacy, empirical, 'Whether the proportionality standard is determinate in practice.').

omega_variable(
    externalization_scope,
    'Do border controls exercised beyond the territory (offshore processing, maritime pushback, carrier sanctions, third-country arrangements) fall within the same human rights obligations?',
    'Jurisdictional rulings and state practice: compare cases where courts found jurisdiction (interception on the high seas, effective control) with arrangements explicitly designed to avoid jurisdiction.',
    'If externalized control escapes review, the victim set expands and the reading''s protections are hollowed out; if it is captured, the state''s arbitrage exit narrows and the adjudication burden grows.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(externalization_scope, empirical, 'Whether the normative obligations follow border control offshore.').

omega_variable(
    displaced_citizens_scope,
    'Are displaced citizens governed by border control authority or by a right of return that places them outside it?',
    'Compare state practice on consular documents, re-entry, citizenship stripping, and readmission with the ICCPR 12(4) right to enter one''s own country.',
    'If citizens are outside border authority, they belong to a different constraint (citizenship policy) and not this victim set; if inside, the adjudication burden extends to citizen exclusions and the victim set grows as the expected structural delta suggests.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(displaced_citizens_scope, conceptual, 'How displaced citizens are situated relative to border authority.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(border_normative_status__qualified_sovereignty, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bord_tr_t0, border_normative_status__qualified_sovereignty, theater_ratio, 0, 0.18).
narrative_ontology:measurement(bord_tr_t6, border_normative_status__qualified_sovereignty, theater_ratio, 6, 0.22).
narrative_ontology:measurement(bord_tr_t12, border_normative_status__qualified_sovereignty, theater_ratio, 12, 0.26).
narrative_ontology:measurement(bord_tr_t18, border_normative_status__qualified_sovereignty, theater_ratio, 18, 0.3).
narrative_ontology:measurement(bord_tr_t24, border_normative_status__qualified_sovereignty, theater_ratio, 24, 0.33).
narrative_ontology:measurement(bord_tr_t30, border_normative_status__qualified_sovereignty, theater_ratio, 30, 0.35).

% Extraction over time
narrative_ontology:measurement(bord_be_t0, border_normative_status__qualified_sovereignty, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(bord_be_t6, border_normative_status__qualified_sovereignty, base_extractiveness, 6, 0.47).
narrative_ontology:measurement(bord_be_t12, border_normative_status__qualified_sovereignty, base_extractiveness, 12, 0.51).
narrative_ontology:measurement(bord_be_t18, border_normative_status__qualified_sovereignty, base_extractiveness, 18, 0.55).
narrative_ontology:measurement(bord_be_t24, border_normative_status__qualified_sovereignty, base_extractiveness, 24, 0.57).
narrative_ontology:measurement(bord_be_t30, border_normative_status__qualified_sovereignty, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(bord_su_t0, border_normative_status__qualified_sovereignty, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(bord_su_t6, border_normative_status__qualified_sovereignty, suppression_requirement, 6, 0.55).
narrative_ontology:measurement(bord_su_t12, border_normative_status__qualified_sovereignty, suppression_requirement, 12, 0.6).
narrative_ontology:measurement(bord_su_t18, border_normative_status__qualified_sovereignty, suppression_requirement, 18, 0.65).
narrative_ontology:measurement(bord_su_t24, border_normative_status__qualified_sovereignty, suppression_requirement, 24, 0.69).
narrative_ontology:measurement(bord_su_t30, border_normative_status__qualified_sovereignty, suppression_requirement, 30, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(border_normative_status__qualified_sovereignty, resource_allocation).
narrative_ontology:affects_constraint(border_normative_status__qualified_sovereignty, border_normative_status__sovereignty_primary).
narrative_ontology:affects_constraint(border_normative_status__qualified_sovereignty, border_normative_status__freedom_primary).

% DUAL FORMULATION NOTE:
% The border_normative_status kernel decomposes into three readings with distinct epsilon referents over the same standing arrangement: sovereignty_primary (border as collective self-determination; the state is the beneficiary and migration limits are incidental), qualified_sovereignty (border authority bounded by proportionality; migrants and displaced people bear extraction while states bear adjudication), and freedom_primary (border as presumptively wrongful restriction; high epsilon and the state as extractor). They are linked as a family, not authored as one story with a measurement parameter: changing the reading changes the beneficiary/victim structure and epsilon, so each is a separate constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
