% ============================================================================
% CONSTRAINT STORY: federation_membership__sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_federation_membership__sovereignty_reading, []).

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
 *   constraint_id: federation_membership__sovereignty_reading
 *   human_readable: Conditional Treaty Membership with Retained National Border Competence
 *   domain: political_economy/federalism/migration_policy
 *
 * SUMMARY:
 *   Federation membership is organized as a conditional treaty among states.
 *   The treaty commits the parties to common market rules and to open
 *   internal circulation, while each member government retains legal
 *   competence over admission, residence, and removal at its borders. Free
 *   movement is a negotiated policy inside that frame: expanded by directive
 *   and regulation, narrowed by safeguard clauses, temporary controls,
 *   welfare-eligibility conditions, and posted-worker rules, and renegotiated
 *   when political coalitions change. This story measures the arrangement as
 *   it operates on those governed by it. Mobile citizens and frontier workers
 *   move under conditions set elsewhere. Interior ministries administer the
 *   regime and hold the discretion to stop people. Local labor markets
 *   receive the protection that restriction is justified by. Employers
 *   recruit across the same lines. The treaty's coordination function is real
 *   (mutual recognition, social-insurance portability, cross-border
 *   services), and the extraction is equally real: mobility is conditional,
 *   revocable, and enforced.
 *
 * KEY AGENTS:
 *   - member_state_governments: agenda setters (institutional/arbitrage) - hold border competence and negotiate the terms of mobility
 *   - national_interior_ministries: agenda setters and beneficiaries (institutional/constrained) - administer checks, residence, and removal; receive budget and discretion
 *   - federation_court_and_commission: agenda setters with delegated authority (institutional/constrained) - interpret the mobility provisions without enforcement capacity of their own
 *   - local_incumbent_workforce: beneficiaries (moderate/constrained) - receive the labor-market protection the restriction is justified by
 *   - mobile_federation_citizens: primary payers (moderate/constrained) - bear conditional residence, welfare limits, and return risk
 *   - cross_border_commuters: payers (powerless/constrained) - depend on the crossing for their livelihood
 *   - third_country_nationals: payers and excluded (powerless/trapped) - outside the treaty's protection, subject to detention and removal
 *   - migrant_dependent_employers: dual payers and beneficiaries (powerful/mobile) - lose labor supply, gain from vulnerable status
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(federation_membership__sovereignty_reading, 0.72).
domain_priors:suppression_score(federation_membership__sovereignty_reading, 0.76).
domain_priors:theater_ratio(federation_membership__sovereignty_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(federation_membership__sovereignty_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(federation_membership__sovereignty_reading, suppression_requirement, 0.76).
narrative_ontology:constraint_metric(federation_membership__sovereignty_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(federation_membership__sovereignty_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(federation_membership__sovereignty_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(federation_membership__sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(federation_membership__sovereignty_reading, "Conditional Treaty Membership with Retained National Border Competence").
narrative_ontology:topic_domain(federation_membership__sovereignty_reading, "political_economy/federalism/migration_policy").

domain_priors:requires_active_enforcement(federation_membership__sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(federation_membership__sovereignty_reading, '0be43694-722d-43df-a52b-d2a7e5a6e029').
narrative_ontology:cs_kernel_codification('0be43694-722d-43df-a52b-d2a7e5a6e029', fixed_text).
narrative_ontology:cs_authority_grounding('0be43694-722d-43df-a52b-d2a7e5a6e029', lineage).
narrative_ontology:cs_interpretation_layer_present('0be43694-722d-43df-a52b-d2a7e5a6e029').
narrative_ontology:cs_reading_relation('0be43694-722d-43df-a52b-d2a7e5a6e029', federation_membership__integration_reading, coexists_with).
narrative_ontology:cs_axiom('0be43694-722d-43df-a52b-d2a7e5a6e029', foundational, border_control_is_retained_national_competence).
narrative_ontology:cs_axiom_status(border_control_is_retained_national_competence, holdable).
narrative_ontology:cs_axiom_grounding('0be43694-722d-43df-a52b-d2a7e5a6e029', border_control_is_retained_national_competence, conventional).
narrative_ontology:cs_axiom('0be43694-722d-43df-a52b-d2a7e5a6e029', foundational, free_movement_is_revocable_negotiated_policy).
narrative_ontology:cs_axiom_status(free_movement_is_revocable_negotiated_policy, holdable).
narrative_ontology:cs_axiom_grounding('0be43694-722d-43df-a52b-d2a7e5a6e029', free_movement_is_revocable_negotiated_policy, instrumental).
narrative_ontology:cs_reference_frame('0be43694-722d-43df-a52b-d2a7e5a6e029', national_border_competence_as_treaty_norm).
narrative_ontology:cs_drift_state('0be43694-722d-43df-a52b-d2a7e5a6e029', contemporary_supranational_interpretation, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('0be43694-722d-43df-a52b-d2a7e5a6e029', '').
narrative_ontology:cs_kernel_id(federation_membership__sovereignty_reading, federation_membership).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(federation_membership__sovereignty_reading, local_incumbent_workforce).
narrative_ontology:constraint_beneficiary(federation_membership__sovereignty_reading, national_interior_ministries).
narrative_ontology:constraint_victim(federation_membership__sovereignty_reading, mobile_federation_citizens).
narrative_ontology:constraint_victim(federation_membership__sovereignty_reading, cross_border_commuters).
narrative_ontology:constraint_victim(federation_membership__sovereignty_reading, third_country_nationals).
narrative_ontology:constraint_victim(federation_membership__sovereignty_reading, migrant_dependent_employers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(federation_membership__sovereignty_reading, migrant_dependent_employers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Are the treaty parties. They hold the legal competence to admit, refuse, and remove persons at the border, and they negotiate the terms on which free movement is granted, narrowed, or suspended. They can use safeguard clauses, opt-outs, and treaty revision, and they answer to national electorates for the mobility regime.
narrative_ontology:constraint_stakeholder(federation_membership__sovereignty_reading, member_state_governments, agenda_setter,
    institutional, generational, arbitrage, national).

% Administer the border regime: they issue residence decisions, run checks and databases, staff removal systems, and receive the budget and discretionary authority the regime produces. They are bound by treaty and by court review, but they are the seat that converts restricted mobility into institutional resources.
narrative_ontology:constraint_stakeholder(federation_membership__sovereignty_reading, national_interior_ministries, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(federation_membership__sovereignty_reading, national_interior_ministries, beneficiary).

% Interpret and enforce the treaty's mobility provisions. The court can hold national measures disproportionate and the commission can open infringement proceedings, but neither commands border police, and their authority depends on member-state compliance and can be reversed by treaty amendment.
narrative_ontology:constraint_stakeholder(federation_membership__sovereignty_reading, federation_court_and_commission, agenda_setter,
    institutional, generational, constrained, continental).

% Works in the receiving labor market whose protection is the stated justification for restriction. Benefits from a tighter labor supply and from the political attention the regime brings to local wages, though the size of that benefit is contested; they are tied to the region they live in.
narrative_ontology:constraint_stakeholder(federation_membership__sovereignty_reading, local_incumbent_workforce, beneficiary,
    moderate, biographical, constrained, regional).

% Have moved or want to move across member states for work, family, or residence. Their right is real but conditional: residence can be reviewed, welfare access can be limited, and return can be required. They can litigate and move again, but they cannot opt out of the gate.
narrative_ontology:constraint_stakeholder(federation_membership__sovereignty_reading, mobile_federation_citizens, payer,
    moderate, biographical, constrained, continental).

% Cross the border daily or weekly for work. Their livelihood depends on checkpoints, paperwork, and tax and social-insurance coordination staying open; they have little political voice in either state and no practical alternative to the crossing.
narrative_ontology:constraint_stakeholder(federation_membership__sovereignty_reading, cross_border_commuters, payer,
    powerless, biographical, constrained, regional).

% Fall outside the treaty's mobility protections: family members of citizens, resident workers, and applicants whose status depends on national law and administrative discretion. They bear detention, refusal, and removal risk, cannot vote in the state that decides their status, and have no other federation to appeal to.
narrative_ontology:constraint_stakeholder(federation_membership__sovereignty_reading, third_country_nationals, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(federation_membership__sovereignty_reading, third_country_nationals, excluded).

% Recruit in labor-intensive sectors that depend on cross-border and third-country labor. Restrictions contract their labor supply and raise recruitment costs, while the vulnerability that restricted status produces lowers some of their labor costs; capital can relocate, workers cannot.
narrative_ontology:constraint_stakeholder(federation_membership__sovereignty_reading, migrant_dependent_employers, payer,
    powerful, biographical, mobile, regional).
narrative_ontology:stakeholder_secondary_role(federation_membership__sovereignty_reading, migrant_dependent_employers, beneficiary).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Recognizes qualifications, coordinates social insurance, and allocates access to labor markets and welfare across member states, so that cross-border work, services, and residence follow agreed rules rather than ad hoc bargaining; border control is the gate that allocates access to those systems.
% TRANSFER_FUNCTION: Moves labor and tax contributions from mobile workers into host-state labor markets and welfare systems, and moves discretionary authority and enforcement resources to national interior ministries; the restrictions themselves move opportunity from mobile citizens toward incumbent labor and toward employers able to use vulnerable status.
% ABSENT_VOICES: Third-country nationals, would-be entrants outside the federation, and resident non-citizens who cannot vote in the host state are not in the treaty conversation; mobile citizens who have moved are represented only indirectly through institutions they cannot instruct. They would argue that border legitimacy is asserted over them rather than consented to by them.
% DISAPPEARANCE_RATIONALE: If the border competence vanished overnight, admission, residence, and removal would have no national administrator; welfare eligibility and labor-market access would have to be reallocated by some other authority; mobile citizens would move without permits; interior ministries would lose their mandate and budget; incumbent labor would lose the protection the restriction is justified by. The treaty would have to be renegotiated around a different allocation of authority.
% FOUNDING_PROBLEM: Coordinating economic life among states that had fought each other: how to make cross-border trade, work, and residence orderly without dissolving the member governments' control over who enters and who belongs.
% FOUNDING_PROBLEM_CORROBORATION: Member-state governments attest the coordination problem is still live and that border competence is part of its solution. Federation court jurisprudence and independent legal scholars attest that the mobility regime has become a structural feature whose restriction now serves distributional and political purposes rather than the original coordination problem. Historians of the federation note that peace among members is settled independently of the border regime; no party outside the benefiting seats attests that the current restriction is required to solve the founding problem.
narrative_ontology:disappearance_verdict(federation_membership__sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(federation_membership__sovereignty_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(federation_membership__sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(federation_membership__sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(federation_membership__sovereignty_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(federation_membership__sovereignty_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(federation_membership__sovereignty_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(federation_membership__sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled rope: the treaty framework performs a genuine coordination function (mutual recognition of qualifications, social-insurance portability, cross-border service provision), and the same framework carries an asymmetric extraction (mobility is conditional and enforced) that requires active administration to hold. Extractiveness is authored at 0.72 because mobility restriction is a real cost to people whose lives are already distributed across member states, and the cost is higher for those without a treaty nationality. Suppression at 0.76 reflects the coercive machinery (checks, databases, detention, return decisions), not merely legal form. Theater at 0.38: enforcement is real, but a visible share of border activity is performative (checks that produce little, political staging of control), and the series shows it rising as controls have become permanent. Accessibility collapse at 0.55: exits exist (residence through other routes, nationality, posted work) but are narrow and conditional. Resistance at 0.58: litigation, advocacy, employers, and the federation institutions push back, but no coalition has removed the arrangement. Claim and metrics are authored independently: the metrics describe a substantially extractive arrangement while the claim says coordination and extraction are fused. All three tracked metrics are authored at every point of a single six-point grid (0, 8, 16, 24, 32, 40); T=0 marks the codification of the mobility regime and T=40 the contemporary period.
 *
 * PERSPECTIVAL GAP:
 *   From the member-state government's seat, the arrangement is legitimate treaty coordination that preserves self-government: the mobility regime is a policy the parties made and can unmake. From the interior ministry's seat it is a mandate, a budget, and a professional obligation. From the mobile citizen's seat, the same treaty is a conditional permission: the rights are real, but they are exercised against a gate that can close, administered by officials who do not answer to the mover. From the local incumbent's seat, the gate is protection. From the employer's seat, it is a supply constraint. From the federation court's seat, it is an incomplete legal order whose gaps the court tries to fill without police of its own. These are the same constraint seen from structurally different positions; the engine computes per-seat types from the declarations.
 *
 * DIRECTIONALITY LOGIC:
 *   The derivation runs from the declared beneficiary and victim sets. Interior ministries and local incumbent labor are beneficiaries: the restriction protects the labor market the one is justified by and hands the other the discretionary authority to admit and remove; both sit near the beneficiary end. Mobile citizens, frontier commuters, and third-country nationals are the targets: they bear the conditions, the paperwork, the welfare exclusions, and the removal risk; third-country nationals are trapped with no alternative status and sit nearest the full-target end, while mobile citizens with treaty nationality have constrained exit and sit somewhat below. Migrant-dependent employers are declared victims because restriction contracts their labor supply, but they also capture gains from vulnerable status, so their position is genuinely dual and the derivation should not be read as saying they are pure losers. The federation institutions are neither: they sit as administrators whose interpretive authority is delegated, and the engine places them by the canonical fallback for institutional power unless structural data moves them.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two misreadings. Reading the arrangement as pure coordination (a rope) would take the treaty's market functions at face value and miss that the mobility it promises is conditional and enforced against the people who rely on it: the extraction is not a side effect, it is administered. Reading it as a pure snare would miss that the coordination is real and that the payers are not all trapped outsiders: member-state governments can renegotiate, employers can relocate, mobile citizens can litigate and return. The kernel decomposition does the rest of the work: the integration reading measures the same treaty as a constitutional order in which the border is a residual exception; this reading measures it as a conditional treaty in which the border is constitutive. Those are different constraints with different extractiveness, not one constraint with a measurement parameter. The genealogy interview is answered contestably: the founding coordination problem is attested live by the member governments and attested solved by the court's jurisprudence and by scholars outside the benefiting seats; the disappearance verdict is world_rearranges, so the mismatch consumer sees contested against world_rearranges rather than the dead-against-world_rearranges capture flag.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is the sovereignty reading of the federation_membership kernel; where is the disagreement with the integration reading located structurally?',
    'Compare the readings'' structural declarations: whether border competence is a retained competence the treaty preserves or a delegated function its own logic supersedes. Treaty text, travaux preparatoires, court jurisprudence, and member-state practice under safeguard clauses bear on the question.',
    'If the kernel''s structure is integrationist, this reading''s high extractiveness measures a residual restriction rather than the arrangement''s core, and the victim set shrinks to those outside the supranational right.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel reading location: sovereignty versus integration.').

omega_variable(
    labor_market_incidence,
    'Do local incumbent workers capture the protection that restriction is said to deliver, or do employers and capital capture it?',
    'Wage and employment studies across receiving regions with varying restriction intensity, plus incidence analysis of who gains from a restricted labor supply.',
    'If employers capture the gains, the beneficiary declaration moves from local labor to labor-intensive employers and the directionality of the payer seats changes.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(labor_market_incidence, empirical, 'Incidence of the labor-market benefit from mobility restriction.').

omega_variable(
    victim_status_of_mobile_citizens,
    'Are mobile citizens who exercise movement rights victims of the arrangement or its beneficiaries?',
    'Compare wages, welfare access, housing, and return outcomes for movers with non-movers, and track post-restriction trajectories for those whose residence conditions changed.',
    'If mobility is net-beneficial, the victim set narrows to those refused or removed, and the effective extraction for this seat falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_status_of_mobile_citizens, empirical, 'Whether mobile citizens bear net costs or capture net gains.').

omega_variable(
    border_competence_delegation,
    'Is border control a retained competence the treaty cannot displace, or a delegated function subject to proportionality review?',
    'Treaty text preserving national competence for public policy, court holdings balancing that competence against mobility rights, and member-state practice when controls are restored.',
    'If it is a delegated function, the sovereignty reading''s core claim is normatively overridden and the suppression metric describes coercion that the legal order itself no longer authorizes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(border_competence_delegation, conceptual, 'Whether border control is retained or delegated authority.').

omega_variable(
    gain_flow_attribution,
    'Which seat, if any, captures the extraction produced by restricted mobility?',
    'Trace the incidence of restriction across interior-ministry budgets and authority, incumbent wages, and employer labor costs; the receipt surface is left unauthored until one seat is demonstrated to capture.',
    'If a single seat captures, the receipt surface names it and the arrangement reads as capture rather than diffuse persistence; if none does, the arrangement''s persistence is inertial.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_flow_attribution, empirical, 'Attribution of the gains from mobility restriction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(federation_membership__sovereignty_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fede_tr_t0, federation_membership__sovereignty_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(fede_tr_t8, federation_membership__sovereignty_reading, theater_ratio, 8, 0.22).
narrative_ontology:measurement(fede_tr_t16, federation_membership__sovereignty_reading, theater_ratio, 16, 0.26).
narrative_ontology:measurement(fede_tr_t24, federation_membership__sovereignty_reading, theater_ratio, 24, 0.31).
narrative_ontology:measurement(fede_tr_t32, federation_membership__sovereignty_reading, theater_ratio, 32, 0.35).
narrative_ontology:measurement(fede_tr_t40, federation_membership__sovereignty_reading, theater_ratio, 40, 0.38).

% Extraction over time
narrative_ontology:measurement(fede_be_t0, federation_membership__sovereignty_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(fede_be_t8, federation_membership__sovereignty_reading, base_extractiveness, 8, 0.58).
narrative_ontology:measurement(fede_be_t16, federation_membership__sovereignty_reading, base_extractiveness, 16, 0.63).
narrative_ontology:measurement(fede_be_t24, federation_membership__sovereignty_reading, base_extractiveness, 24, 0.68).
narrative_ontology:measurement(fede_be_t32, federation_membership__sovereignty_reading, base_extractiveness, 32, 0.7).
narrative_ontology:measurement(fede_be_t40, federation_membership__sovereignty_reading, base_extractiveness, 40, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(fede_su_t0, federation_membership__sovereignty_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(fede_su_t8, federation_membership__sovereignty_reading, suppression_requirement, 8, 0.62).
narrative_ontology:measurement(fede_su_t16, federation_membership__sovereignty_reading, suppression_requirement, 16, 0.68).
narrative_ontology:measurement(fede_su_t24, federation_membership__sovereignty_reading, suppression_requirement, 24, 0.72).
narrative_ontology:measurement(fede_su_t32, federation_membership__sovereignty_reading, suppression_requirement, 32, 0.75).
narrative_ontology:measurement(fede_su_t40, federation_membership__sovereignty_reading, suppression_requirement, 40, 0.76).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(federation_membership__sovereignty_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(federation_membership__sovereignty_reading, federation_membership__integration_reading).

% DUAL FORMULATION NOTE:
% The federation_membership kernel decomposes into structurally distinct readings. This story is the sovereignty reading (border competence retained, free movement a negotiated policy); the sibling is the integration reading (membership irreversible, free movement a constitutional right). The readings share the same treaty object but author different extractiveness because the same mobility regime extracts differently depending on whether the border is a residual exception or the constitutive rule.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
