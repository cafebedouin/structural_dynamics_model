% ============================================================================
% CONSTRAINT STORY: unconditional_income_support__universality_paradox_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_unconditional_income_support__universality_paradox_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: unconditional_income_support__universality_paradox_reading
 *   human_readable: Unconditional Income Support as Cross-Ideological Trojan Horse
 *   domain: political_economy/social_policy
 *
 * SUMMARY:
 *   Unconditional income support is a policy vehicle that draws advocates
 *   from opposed ideological traditions at once: one side reads it as
 *   destigmatizing, autonomy-enabling, and work-requirement-abolishing; the
 *   other reads it as a way to shrink the administrative welfare state by
 *   replacing programs with a single check. This constraint is the
 *   universality_paradox_reading of the unconditional_income_support kernel.
 *   Its claim is that the cross-ideological appeal is sustained by leaving
 *   the implementation path unspecified, that the available paths (a
 *   universal grant with progressive taxing-back, a negative income tax with
 *   phase-outs, and consolidation of targeted programs into a universal
 *   check) produce convergent net fiscal outcomes once taxing-back is
 *   counted, and that convergence means the design label explains less than
 *   the political conflict implies. The claim is tangled_rope: a genuine
 *   coordination function (a floor without gatekeeping) is entangled with a
 *   genuine asymmetry (targeted recipients bear the consolidation cost while
 *   coalition actors capture the rhetorical benefit). The metrics are
 *   authored independently of that claim and describe moderate extraction,
 *   substantial performative debate, and rising suppression requirement;
 *   where the engine's computed type diverges from the claim, that divergence
 *   is the measurement this corpus exists to take.
 *
 * KEY AGENTS:
 *   - political_entrepreneurs: coalition builders (powerful/mobile) - convert the ambiguity into political capital; named receipt seat
 *   - policy_designers: designers and administrators of taxing-back mechanisms (organized/constrained) - keep the financing path open
 *   - market_liberal_policy_network: consolidation-oriented advocacy network (organized/mobile) - benefits from the ambiguity
 *   - social_democratic_policy_network: unconditionality advocacy network (organized/mobile) - benefits from the ambiguity
 *   - universal_transfer_recipients: dual-positioned grant recipients (moderate/constrained) - receive the floor and pay for it
 *   - targeted_program_recipients: primary target of consolidation (powerless/constrained) - bear the net loss
 *   - disability_service_users: excluded service users (powerless/trapped) - need services a cash grant does not replace
 *   - policy_evaluation_researchers: analytical observers (analytical/analytical) - measure incidence convergence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(unconditional_income_support__universality_paradox_reading, 0.35).
domain_priors:suppression_score(unconditional_income_support__universality_paradox_reading, 0.44).
domain_priors:theater_ratio(unconditional_income_support__universality_paradox_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(unconditional_income_support__universality_paradox_reading, extractiveness, 0.35).
narrative_ontology:constraint_metric(unconditional_income_support__universality_paradox_reading, suppression_requirement, 0.44).
narrative_ontology:constraint_metric(unconditional_income_support__universality_paradox_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(unconditional_income_support__universality_paradox_reading, accessibility_collapse, 0.46).
narrative_ontology:constraint_metric(unconditional_income_support__universality_paradox_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(unconditional_income_support__universality_paradox_reading, tangled_rope).
narrative_ontology:human_readable(unconditional_income_support__universality_paradox_reading, "Unconditional Income Support as Cross-Ideological Trojan Horse").
narrative_ontology:topic_domain(unconditional_income_support__universality_paradox_reading, "political_economy/social_policy").

domain_priors:requires_active_enforcement(unconditional_income_support__universality_paradox_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(unconditional_income_support__universality_paradox_reading, 'f6ba598b-ef77-4b3a-9cc5-b4d67e7cb853').
narrative_ontology:cs_kernel_codification('f6ba598b-ef77-4b3a-9cc5-b4d67e7cb853', distributed).
narrative_ontology:cs_authority_grounding('f6ba598b-ef77-4b3a-9cc5-b4d67e7cb853', distributed).
narrative_ontology:cs_reading_relation('f6ba598b-ef77-4b3a-9cc5-b4d67e7cb853', unconditional_income_support__freedom_floor_reading, influences).
narrative_ontology:cs_reading_relation('f6ba598b-ef77-4b3a-9cc5-b4d67e7cb853', unconditional_income_support__dependency_trap_reading, coexists_with).
narrative_ontology:cs_axiom('f6ba598b-ef77-4b3a-9cc5-b4d67e7cb853', foundational, net_incidence_converges_across_designs).
narrative_ontology:cs_axiom_status(net_incidence_converges_across_designs, holdable).
narrative_ontology:cs_axiom_grounding('f6ba598b-ef77-4b3a-9cc5-b4d67e7cb853', net_incidence_converges_across_designs, empirically_contingent).
narrative_ontology:cs_axiom('f6ba598b-ef77-4b3a-9cc5-b4d67e7cb853', foundational, coalition_stability_requires_unspecified_implementation).
narrative_ontology:cs_axiom_status(coalition_stability_requires_unspecified_implementation, holdable).
narrative_ontology:cs_axiom_grounding('f6ba598b-ef77-4b3a-9cc5-b4d67e7cb853', coalition_stability_requires_unspecified_implementation, conventional).
narrative_ontology:cs_axiom('f6ba598b-ef77-4b3a-9cc5-b4d67e7cb853', secondary, cross_ideological_support_indicates_shared_normative_commitment).
narrative_ontology:cs_axiom_status(cross_ideological_support_indicates_shared_normative_commitment, overridden).
narrative_ontology:cs_axiom_grounding('f6ba598b-ef77-4b3a-9cc5-b4d67e7cb853', cross_ideological_support_indicates_shared_normative_commitment, empirically_contingent).
narrative_ontology:cs_reference_frame('f6ba598b-ef77-4b3a-9cc5-b4d67e7cb853', universal_grant_with_progressive_taxing_back).
narrative_ontology:cs_drift_state('f6ba598b-ef77-4b3a-9cc5-b4d67e7cb853', contemporary_pilot_and_consolidation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('f6ba598b-ef77-4b3a-9cc5-b4d67e7cb853', '').
narrative_ontology:cs_kernel_id(unconditional_income_support__universality_paradox_reading, unconditional_income_support).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(unconditional_income_support__universality_paradox_reading, political_entrepreneurs).
narrative_ontology:constraint_beneficiary(unconditional_income_support__universality_paradox_reading, policy_designers).
narrative_ontology:constraint_beneficiary(unconditional_income_support__universality_paradox_reading, market_liberal_policy_network).
narrative_ontology:constraint_beneficiary(unconditional_income_support__universality_paradox_reading, social_democratic_policy_network).
narrative_ontology:constraint_victim(unconditional_income_support__universality_paradox_reading, targeted_program_recipients).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(unconditional_income_support__universality_paradox_reading, universal_transfer_recipients).
narrative_ontology:constraint_victim(unconditional_income_support__universality_paradox_reading, universal_transfer_recipients).
narrative_ontology:constraint_vindicates(unconditional_income_support__universality_paradox_reading, taxing_back_convergence_hypothesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Build coalitions around a popular transfer without committing to a financing path. They can court left-leaning voters with unconditionality and right-leaning donors with administrative consolidation in the same vehicle. Their advantage is the open specification: they can endorse the idea without owning a distributional bill, and they move to another coalition if this one closes.
narrative_ontology:constraint_stakeholder(unconditional_income_support__universality_paradox_reading, political_entrepreneurs, beneficiary,
    powerful, biographical, mobile, national).

% Turn the open promise into draft statutes and pilot parameters. Taxing-back schedules, benefit offsets, and phase-out rates let the same headline grant be financed at very different effective costs, so they can produce a proposal that meets a coalition's headline number while shifting who pays. They administer the ambiguity: every specification is a political choice they can postpone.
narrative_ontology:constraint_stakeholder(unconditional_income_support__universality_paradox_reading, policy_designers, agenda_setter,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(unconditional_income_support__universality_paradox_reading, policy_designers, beneficiary).

% Promotes cash transfers as a route to a smaller administrative welfare state: one check replaces a thicket of programs, agencies, and eligibility workers. It can ally with unconditionality advocates on the headline while its preferred financing is consolidation of existing programs; the open specification lets it stay in the coalition without defending that path publicly.
narrative_ontology:constraint_stakeholder(unconditional_income_support__universality_paradox_reading, market_liberal_policy_network, beneficiary,
    organized, generational, mobile, national).

% Promotes unconditionality to reduce stigma, remove work requirements, and strengthen workers' exit options. It can ally with cash-transfer advocates on the headline while opposing benefit consolidation. Because the vehicle leaves the financing path open, its preferred design (a generous grant financed by progressive taxation) and the consolidation design can both be described as universal income.
narrative_ontology:constraint_stakeholder(unconditional_income_support__universality_paradox_reading, social_democratic_policy_network, beneficiary,
    organized, generational, mobile, national).

% Receive the universal grant and pay for it through the tax schedule that finances it: high earners pay back most of it, low earners keep more. They gain simplicity and lose stigma, and they also lose other programs when those are consolidated to fund the grant. Their net position depends on the financing path, not on the headline.
narrative_ontology:constraint_stakeholder(unconditional_income_support__universality_paradox_reading, universal_transfer_recipients, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(unconditional_income_support__universality_paradox_reading, universal_transfer_recipients, payer).

% Receive means-tested benefits that a universal vehicle proposes to consolidate. Their transfers are the line item that makes the universal headline affordable, so they bear the cost of the swap while receiving the same or a smaller net amount. They have little organized voice, and their programs are the first placed on the table when a universal design is costed.
narrative_ontology:constraint_stakeholder(unconditional_income_support__universality_paradox_reading, targeted_program_recipients, payer,
    powerless, immediate, constrained, national).

% Need specific services (assistance, equipment, support workers) that a cash grant does not replace, and their programs are means-tested, so they are exposed when universality is used to justify consolidation. They are rarely at the negotiating table; their objection arrives through advocacy organizations or not at all.
narrative_ontology:constraint_stakeholder(unconditional_income_support__universality_paradox_reading, disability_service_users, excluded,
    powerless, immediate, trapped, national).

% Model the incidence of alternative designs: microsimulation of gross transfers, offsets, phase-outs, and tax financing. They find that net distribution across universal, negative-income-tax, and targeted designs is often similar once taxing-back is counted, which means the design label explains less than the political debate implies. They can publish incidence tables, but they do not set the agenda.
narrative_ontology:constraint_stakeholder(unconditional_income_support__universality_paradox_reading, policy_evaluation_researchers, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(unconditional_income_support__universality_paradox_reading, political_entrepreneurs).
narrative_ontology:fixing_cost_class(unconditional_income_support__universality_paradox_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a floor of income without categorical gatekeeping: it handles care work, disability, irregular employment, and market shocks with a single instrument, reduces stigma and administrative churn, and gives workers a bargaining position outside the labor market. It also coordinates the political problem of sustaining a transfer that reaches everyone, which is easier to defend than one that reaches a minority.
% TRANSFER_FUNCTION: Moves cash from taxpayers to residents (gross), then back through the tax schedule (net). The political vehicle also moves resources from targeted programs to a universal grant when the grant is financed through consolidation, and moves rhetorical credit from the policy to the coalition that enacts it.
% ABSENT_VOICES: Disability service users and targeted program recipients would object that a cash floor does not replace specific services and that universality is used to justify cuts. They are present only through advocacy proxies, if at all; fiscal analysts who publish incidence tables are also outside the negotiating room.
% DISAPPEARANCE_RATIONALE: The coalition, the administrative machinery, and the rhetorical vehicle would rearrange immediately; the net transfer itself might be re-established through a different design, which is the reading's point: the fiscal outcome is convergent while the political arrangement is load-bearing. Recipients who lose targeted benefits would have no automatic replacement.
% FOUNDING_PROBLEM: The categorical welfare state was built around eligibility gatekeeping, and its failures were stigma, exclusion errors, administrative burden, churn, and the political fragility of programs that serve a minority. The universal transfer was proposed as a floor that reaches everyone without a gatekeeper.
% FOUNDING_PROBLEM_CORROBORATION: The advocacy coalitions attest the founding problem is still live and the universal vehicle is the answer. Policy evaluation researchers, targeted program recipients, and disability service users attest that the enacted vehicles no longer track it: financing through consolidation recreates the losses the floor was meant to prevent. No beneficiary of the ambiguity is an independent witness to its own genealogy.
narrative_ontology:disappearance_verdict(unconditional_income_support__universality_paradox_reading, world_rearranges).
narrative_ontology:founding_problem_status(unconditional_income_support__universality_paradox_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(unconditional_income_support__universality_paradox_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(unconditional_income_support__universality_paradox_reading, 'none', 1).
narrative_ontology:epsilon_provenance(unconditional_income_support__universality_paradox_reading, 0.35, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(unconditional_income_support__universality_paradox_reading_tests).
:- end_tests(unconditional_income_support__universality_paradox_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored moderate-low (0.35) because the reading's own incidence claim is convergence: net distribution across designs is similar, so the vehicle is not primarily a rent-extraction machine; what it extracts is political, through consolidation financing and ambiguity. Suppression (0.44) is higher than raw fiscal extraction because the universal framing puts targeted programs on the defensive: opposing a universal benefit carries a stigma cost that opposing a targeted program does not. Theater (0.55) is the highest base metric: the design-label debate is largely performative relative to the incidence tables. Accessibility collapse (0.46) is moderate: negative income tax, targeted expansion, and service-provision alternatives remain available but the universal framing crowds them politically. Resistance (0.5) comes from targeted-program advocates, disability service users, and fiscal analysts. Measurements run on a single shared time grid (0, 6, 12, 18, 24, 30) so every tracked metric is authored at every examined point; the trajectory shows gradual accumulation of ambiguity rent and theatrical debate as the vehicle moved from proposal to pilots to consolidation-oriented legislation, with suppression requirement rising as distributional questions had to be kept off the table.
 *
 * PERSPECTIVAL GAP:
 *   From the coalition seats the vehicle is a coordination success: it assembles a majority for a floor that no single ideological bloc could pass alone. From the targeted-recipient seat the same vehicle is a transfer away from them, since their programs are the financing line that makes the headline grant affordable. The universal recipient sits between: they gain simplicity and lose programs. The researchers see convergence and conclude the debate is not about incidence. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (political entrepreneurs, policy designers, both advocacy networks) are declared because each converts the unspecified implementation into political or rhetorical resources; mobile exit keeps their directionality near the beneficiary end. Targeted program recipients are the declared victims: constrained, powerless, and exposed to consolidation, so their directionality sits near the target end. The dual seat (universal transfer recipients) is neither declared beneficiary nor victim: they receive the grant and pay for it, so the derivation from a beneficiary role alone would overstate their position; a moderate-power override sets them symmetric at 0.5 because their net position depends on the financing path. Disability service users are excluded rather than targeted: their objection is about service specificity, not the cash amount. Researchers are analytical: they neither collect nor pay.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the universal vehicle is a rope (genuine coordination), a snare (extraction wearing a coordination story), or a tangled rope (both through the same structure). Reading it as a pure rope would mistake the coalition's coordination success for the recipients' benefit; reading it as a pure snare would miss that the floor is real and the convergence finding is real. The tangled reading keeps both: the same unspecified implementation that assembles the coalition also finances it from targeted programs. The R5 mismatch check is left contested rather than dead: the founding problem (stigma, churn, exclusion) is attested live by the coalitions, while researchers and recipients attest that enacted vehicles no longer track it. Declaring the problem dead would assert a zombie status the reading has not established; declaring it live would accept the coalition's own genealogy.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its siblings located: in the normative justification of unconditionality or in the empirical incidence of the transfer?',
    'Microsimulation of gross transfer, taxing-back, and consolidation across the three readings'' preferred designs, separating normative claims from incidence claims.',
    'If the disagreement is empirical, one reading can be superseded by incidence evidence; if normative, the family remains a values dispute and no reading is displaced.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is the universality_paradox_reading of the unconditional_income_support kernel; the omega records where the disagreement with freedom_floor_reading and dependency_trap_reading is located, since each sibling would change the beneficiary/victim structure (autonomy benefit vs incentive distortion) rather than the kernel itself.').

omega_variable(
    taxing_back_convergence_robustness,
    'Do net distributional outcomes actually converge across universal, negative-income-tax, and targeted designs once taxing-back and program consolidation are counted?',
    'Microsimulation with consistent behavioral and take-up assumptions across designs, compared against the incidence of enacted programs.',
    'If convergence holds, the design label explains little and the political ambiguity is the real object; if it fails, this reading collapses into one of its siblings'' distributional claims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(taxing_back_convergence_robustness, empirical, 'Robustness of the incidence-convergence premise the reading rests on.').

omega_variable(
    ambiguity_stability,
    'Is the cross-ideological ambiguity stable, or does it collapse once an implementation path is specified?',
    'Compare coalition composition before and after a concrete financing path is published or voted on.',
    'If unstable, the arrangement is transitional rather than persisting; if stable, ambiguity is a durable coordination device and the claimed type is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ambiguity_stability, empirical, 'Whether the ambiguity is load-bearing or merely a proposal-stage artifact.').

omega_variable(
    program_consolidation_incidence,
    'When universal grants are financed through consolidation of targeted programs, who bears the net loss?',
    'Distributional analysis of enacted consolidation packages and benefit-offset schedules.',
    'If targeted recipients bear the loss, the victim structure is confirmed and the arrangement is more extractive than the headline grant suggests; if not, the Trojan-horse reading overstates the harm.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(program_consolidation_incidence, empirical, 'Whether the consolidation financing path actually transfers from targeted recipients.').

omega_variable(
    coalition_beneficiary_identification,
    'Who captures the ambiguity rent: political entrepreneurs, policy designers, or the ideological networks?',
    'Trace campaign, appointment, and drafting records to see which seat converts the ambiguity into resources.',
    'Determines gain_flow: if the rent is diffuse across networks, naming the entrepreneurial seat is wrong; if concentrated, it is confirmed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coalition_beneficiary_identification, empirical, 'Identification of the seat that receives the extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(unconditional_income_support__universality_paradox_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(unco_tr_t0, unconditional_income_support__universality_paradox_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(unco_tr_t6, unconditional_income_support__universality_paradox_reading, theater_ratio, 6, 0.35).
narrative_ontology:measurement(unco_tr_t12, unconditional_income_support__universality_paradox_reading, theater_ratio, 12, 0.42).
narrative_ontology:measurement(unco_tr_t18, unconditional_income_support__universality_paradox_reading, theater_ratio, 18, 0.47).
narrative_ontology:measurement(unco_tr_t24, unconditional_income_support__universality_paradox_reading, theater_ratio, 24, 0.51).
narrative_ontology:measurement(unco_tr_t30, unconditional_income_support__universality_paradox_reading, theater_ratio, 30, 0.55).

% Extraction over time
narrative_ontology:measurement(unco_be_t0, unconditional_income_support__universality_paradox_reading, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(unco_be_t6, unconditional_income_support__universality_paradox_reading, base_extractiveness, 6, 0.24).
narrative_ontology:measurement(unco_be_t12, unconditional_income_support__universality_paradox_reading, base_extractiveness, 12, 0.27).
narrative_ontology:measurement(unco_be_t18, unconditional_income_support__universality_paradox_reading, base_extractiveness, 18, 0.3).
narrative_ontology:measurement(unco_be_t24, unconditional_income_support__universality_paradox_reading, base_extractiveness, 24, 0.33).
narrative_ontology:measurement(unco_be_t30, unconditional_income_support__universality_paradox_reading, base_extractiveness, 30, 0.35).

% Suppression requirement over time
narrative_ontology:measurement(unco_su_t0, unconditional_income_support__universality_paradox_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(unco_su_t6, unconditional_income_support__universality_paradox_reading, suppression_requirement, 6, 0.31).
narrative_ontology:measurement(unco_su_t12, unconditional_income_support__universality_paradox_reading, suppression_requirement, 12, 0.34).
narrative_ontology:measurement(unco_su_t18, unconditional_income_support__universality_paradox_reading, suppression_requirement, 18, 0.37).
narrative_ontology:measurement(unco_su_t24, unconditional_income_support__universality_paradox_reading, suppression_requirement, 24, 0.4).
narrative_ontology:measurement(unco_su_t30, unconditional_income_support__universality_paradox_reading, suppression_requirement, 30, 0.44).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(unconditional_income_support__universality_paradox_reading, resource_allocation).
narrative_ontology:affects_constraint(unconditional_income_support__universality_paradox_reading, unconditional_income_support__freedom_floor_reading).
narrative_ontology:affects_constraint(unconditional_income_support__universality_paradox_reading, unconditional_income_support__dependency_trap_reading).

% DUAL FORMULATION NOTE:
% This story is one reading of the unconditional_income_support kernel. The sibling readings are separate constraints with their own epsilon and beneficiary/victim structure: freedom_floor_reading (autonomy floor) and dependency_trap_reading (incentive distortion). They are linked as a constraint family, not folded into one story with a perspective parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(unconditional_income_support__universality_paradox_reading, moderate, 0.5).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
