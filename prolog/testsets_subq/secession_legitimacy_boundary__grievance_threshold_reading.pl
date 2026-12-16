% ============================================================================
% CONSTRAINT STORY: secession_legitimacy_boundary__grievance_threshold_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_secession_legitimacy_boundary__grievance_threshold_reading, []).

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
 *   constraint_id: secession_legitimacy_boundary__grievance_threshold_reading
 *   human_readable: Secession Legitimacy Boundary (Grievance Threshold Reading)
 *   domain: political_economy/federalism/resource_politics
 *
 * SUMMARY:
 *   A resource-heterogeneous federation prohibits unilateral exit and
 *   enforces the prohibition through courts and emergency powers, while
 *   resource revenue and permitting authority flow to the center and to
 *   net-recipient provinces and environmental burdens settle on local
 *   communities and treaty nations. This story is the grievance-threshold
 *   reading of the secession legitimacy boundary: legitimacy turns on whether
 *   federal actions have crossed a threshold of structural injustice,
 *   demonstrable by objective evidence, regardless of what the constitutional
 *   text says. The standing arrangement under contest is assessed as a
 *   tangled rope: the union genuinely coordinates (common market, defense,
 *   redistribution, adjudication) and also extracts asymmetrically from the
 *   seats that bear the burdens, holding them in by active enforcement. The
 *   reading is not itself the constraint; the metrics describe the
 *   arrangement under contest, not the reading's preferred alternative.
 *
 * KEY AGENTS:
 *   - federal_center_institutions: primary agenda-setter (institutional/arbitrage) - administers the union, collects resource and fiscal flows, enforces the exit prohibition
 *   - resource_bearing_region: primary target (organized/constrained) - net fiscal contributor and the secession claimant under the threshold argument
 *   - environmental_burden_communities: target (powerless/trapped) - bear the extraction's environmental costs; strongest threshold evidence, weakest representation
 *   - treaty_holder_nations: target and excluded seat (organized/constrained) - treaty rights infringed by both orders; no consent role in the threshold framework
 *   - regional_secession_movement: target (organized/constrained) - organizes exit campaigns and bears injunctions and prosecution
 *   - resource_extraction_corporations: beneficiary (powerful/arbitrage) - hold permits and gain from market unity
 *   - fiscal_transfer_recipient_provinces: beneficiary (organized/constrained) - depend on transfers funded by resource revenue
 *   - constitutional_court: agenda-setter and analytical observer (institutional) - adjudicates legality, not legitimacy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(secession_legitimacy_boundary__grievance_threshold_reading, 0.66).
domain_priors:suppression_score(secession_legitimacy_boundary__grievance_threshold_reading, 0.78).
domain_priors:theater_ratio(secession_legitimacy_boundary__grievance_threshold_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(secession_legitimacy_boundary__grievance_threshold_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(secession_legitimacy_boundary__grievance_threshold_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(secession_legitimacy_boundary__grievance_threshold_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(secession_legitimacy_boundary__grievance_threshold_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(secession_legitimacy_boundary__grievance_threshold_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(secession_legitimacy_boundary__grievance_threshold_reading, tangled_rope).
narrative_ontology:human_readable(secession_legitimacy_boundary__grievance_threshold_reading, "Secession Legitimacy Boundary (Grievance Threshold Reading)").
narrative_ontology:topic_domain(secession_legitimacy_boundary__grievance_threshold_reading, "political_economy/federalism/resource_politics").

domain_priors:requires_active_enforcement(secession_legitimacy_boundary__grievance_threshold_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(secession_legitimacy_boundary__grievance_threshold_reading, '35c310f0-8bf1-4f59-9b0c-1991116c2c9d').
narrative_ontology:cs_kernel_codification('35c310f0-8bf1-4f59-9b0c-1991116c2c9d', distributed).
narrative_ontology:cs_authority_grounding('35c310f0-8bf1-4f59-9b0c-1991116c2c9d', distributed).
narrative_ontology:cs_reading_relation('35c310f0-8bf1-4f59-9b0c-1991116c2c9d', secession_legitimacy_boundary__constitutional_impossibility_reading, forecloses).
narrative_ontology:cs_reading_relation('35c310f0-8bf1-4f59-9b0c-1991116c2c9d', secession_legitimacy_boundary__popular_sovereignty_reading, coexists_with).
narrative_ontology:cs_reading_relation('35c310f0-8bf1-4f59-9b0c-1991116c2c9d', secession_legitimacy_boundary__treaty_primacy_reading, influences).
narrative_ontology:cs_axiom('35c310f0-8bf1-4f59-9b0c-1991116c2c9d', foundational, legitimacy_independent_of_constitutional_text).
narrative_ontology:cs_axiom_status(legitimacy_independent_of_constitutional_text, holdable).
narrative_ontology:cs_axiom_grounding('35c310f0-8bf1-4f59-9b0c-1991116c2c9d', legitimacy_independent_of_constitutional_text, deontological).
narrative_ontology:cs_axiom('35c310f0-8bf1-4f59-9b0c-1991116c2c9d', foundational, grievance_threshold_requires_objective_demonstration).
narrative_ontology:cs_axiom_status(grievance_threshold_requires_objective_demonstration, holdable).
narrative_ontology:cs_axiom_grounding('35c310f0-8bf1-4f59-9b0c-1991116c2c9d', grievance_threshold_requires_objective_demonstration, empirically_contingent).
narrative_ontology:cs_axiom('35c310f0-8bf1-4f59-9b0c-1991116c2c9d', secondary, victim_set_contingent_on_threshold_crossing).
narrative_ontology:cs_axiom_status(victim_set_contingent_on_threshold_crossing, holdable).
narrative_ontology:cs_axiom_grounding('35c310f0-8bf1-4f59-9b0c-1991116c2c9d', victim_set_contingent_on_threshold_crossing, empirically_contingent).
narrative_ontology:cs_reference_frame('35c310f0-8bf1-4f59-9b0c-1991116c2c9d', rebuttable_presumption_of_union_legitimacy).
narrative_ontology:cs_drift_state('35c310f0-8bf1-4f59-9b0c-1991116c2c9d', contemporary_resource_federation_crisis, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('35c310f0-8bf1-4f59-9b0c-1991116c2c9d', '').
narrative_ontology:cs_kernel_id(secession_legitimacy_boundary__grievance_threshold_reading, secession_legitimacy_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(secession_legitimacy_boundary__grievance_threshold_reading, federal_center_institutions).
narrative_ontology:constraint_beneficiary(secession_legitimacy_boundary__grievance_threshold_reading, resource_extraction_corporations).
narrative_ontology:constraint_beneficiary(secession_legitimacy_boundary__grievance_threshold_reading, fiscal_transfer_recipient_provinces).
narrative_ontology:constraint_victim(secession_legitimacy_boundary__grievance_threshold_reading, resource_bearing_region).
narrative_ontology:constraint_victim(secession_legitimacy_boundary__grievance_threshold_reading, environmental_burden_communities).
narrative_ontology:constraint_victim(secession_legitimacy_boundary__grievance_threshold_reading, treaty_holder_nations).
narrative_ontology:constraint_victim(secession_legitimacy_boundary__grievance_threshold_reading, regional_secession_movement).
narrative_ontology:constraint_vindicates(secession_legitimacy_boundary__grievance_threshold_reading, territorial_integrity_norm).
narrative_ontology:constraint_vindicates(secession_legitimacy_boundary__grievance_threshold_reading, union_perpetuity_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the union: collects federal taxes and resource royalties, issues extraction permits, runs equalization transfers, and enforces the prohibition on unilateral exit through the courts, police, and emergency powers. Its jurisdiction over land and resources depends on no constituent government being able to leave, and its officials would have to concede that the threshold is met before any exit claim could proceed.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__grievance_threshold_reading, federal_center_institutions, agenda_setter,
    institutional, generational, arbitrage, national).

% Hold permits under federal and provincial regimes, operate pipelines and mines across provincial boundaries, and export through federally regulated corridors. A unified market with a single permitting authority lowers their political and legal risk; a negotiated secession would force re-permitting. They do not run the arrangement, but the revenue it moves passes through them, and they can move capital elsewhere while the region cannot.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__grievance_threshold_reading, resource_extraction_corporations, beneficiary,
    powerful, biographical, arbitrage, global).

% Receive equalization and program transfers funded substantially by resource revenue from other regions. They are net beneficiaries of the no-exit arrangement: secession by a net contributor would shrink the pool they depend on, so their governments are predictable allies of the center in any exit negotiation, and they have little independent standing to concede a threshold.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__grievance_threshold_reading, fiscal_transfer_recipient_provinces, beneficiary,
    organized, generational, constrained, national).

% Hosts much of the resource base. Royalties and tax flows move out while environmental and land-use decisions are made federally or jointly; its government argues that the resulting burden is structural injustice rather than ordinary redistribution. Its lawful paths are constitutional amendment or litigation, both of which it has pursued and lost; secession is prohibited by the text it says should not be dispositive.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__grievance_threshold_reading, resource_bearing_region, payer,
    organized, generational, constrained, regional).

% Live near extraction sites, tailings, and downstream watersheds. They bear the exposure, land loss, and health burden while receiving little of the revenue, and they hold no seat in the negotiation between the center and the provincial government over whether the threshold is crossed. Their grievance is the clearest evidence the threshold reading would recognize, but secession would not automatically remedy it, since the same communities would live under whatever resource regime the new government writes.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__grievance_threshold_reading, environmental_burden_communities, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(secession_legitimacy_boundary__grievance_threshold_reading, environmental_burden_communities, excluded).

% Hold treaty rights to lands and waters that both federal and provincial authorities have been found to infringe. Their structural-injustice claims predate the union's resource regime. Under the threshold framework their experience counts as evidence for someone else's secession claim, but they are not asked to consent, and they would object that a boundary between two settler governments is being redrawn across their territories.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__grievance_threshold_reading, treaty_holder_nations, payer,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(secession_legitimacy_boundary__grievance_threshold_reading, treaty_holder_nations, excluded).

% Organizes referendums, litigation, and civic campaigns for exit. It bears the suppression side of the arrangement: injunctions, surveillance, and prosecution for organizing a vote the text says is unlawful. It invokes the threshold argument to convert its grievance into a legitimacy claim, and it is internally divided about whether the burden communities would fare any better after secession.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__grievance_threshold_reading, regional_secession_movement, payer,
    organized, biographical, constrained, regional).

% Adjudicates whether exit is lawful. It has held that unilateral secession is not a constitutional option while leaving open whether a negotiated exit could be. Under the grievance reading its text-based determinations settle legality but not legitimacy; it would have to decide whether it can assess the threshold evidence at all, and its institutional position favors keeping that question inside its own procedure.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__grievance_threshold_reading, constitutional_court, agenda_setter,
    institutional, generational, analytical, national).
narrative_ontology:stakeholder_secondary_role(secession_legitimacy_boundary__grievance_threshold_reading, constitutional_court, observer).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(secession_legitimacy_boundary__grievance_threshold_reading, federal_center_institutions).
narrative_ontology:fixing_cost_class(secession_legitimacy_boundary__grievance_threshold_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a continental-scale framework for internal free movement, common defense, monetary union, interregional redistribution, and adjudication of disputes between constituent governments; resource permitting and fiscal transfers are administered through the same structure, so the union solves a real collective-action problem at the same time that it distributes its costs unevenly.
% TRANSFER_FUNCTION: Moves resource revenue, taxing authority, and regulatory jurisdiction from resource-bearing regions upward to the federal center, then outward to net-recipient provinces and to extraction capital through permits; environmental and social burdens move downward to local communities and to treaty nations, who receive no corresponding transfer.
% ABSENT_VOICES: Communities bearing the environmental burden, treaty nations, and future generations are not seated where the threshold would be assessed. They would object that the boundary is being negotiated between the center and a provincial government over their heads, and that secession could reproduce the same extraction at a smaller scale.
% DISAPPEARANCE_RATIONALE: Removing the exit prohibition would immediately reopen constitutional bargaining over resource revenue sharing, equalization, and treaty relationships. Fiscal recipients would lose transfers, the center would lose jurisdiction over resources, and capital would face renegotiated permits. Even if no region actually seceded, the bargaining position of every constituent government would shift.
% FOUNDING_PROBLEM: Hold a resource-heterogeneous federation together against the credible threat of exit by wealthy regions, so that redistribution, common defense, and a single market can be organized across a large territory.
% FOUNDING_PROBLEM_CORROBORATION: The federal center attests the problem is still live, citing market integrity, defense, and minority protection. Outside the benefiting parties: the resource-bearing region's government and independent fiscal analysts document net outflow; environmental health studies and treaty litigation records corroborate structural burdens; constitutional historians note that the exit question was settled by war and judicial doctrine rather than by consent. None of these corroborate that the arrangement still solves the problem it claims to solve.
narrative_ontology:disappearance_verdict(secession_legitimacy_boundary__grievance_threshold_reading, world_rearranges).
narrative_ontology:founding_problem_status(secession_legitimacy_boundary__grievance_threshold_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(secession_legitimacy_boundary__grievance_threshold_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(secession_legitimacy_boundary__grievance_threshold_reading, 'none', 1).
narrative_ontology:epsilon_provenance(secession_legitimacy_boundary__grievance_threshold_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(secession_legitimacy_boundary__grievance_threshold_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(secession_legitimacy_boundary__grievance_threshold_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(secession_legitimacy_boundary__grievance_threshold_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate-high (0.66): resource and fiscal flows out of the bearing region are documented, but the union also delivers real services, so the flows remain contested as fair pricing. Suppression is high (0.78): the persistence of the no-exit rule depends on enforcement rather than consent, and enforcement capacity has grown with each referendum crisis. Theater is moderate (0.38): the legal arguments are real, but a growing share of union activity defends jurisdiction rather than delivering coordination. Accessibility collapse is moderate (0.45): amendment, litigation, autonomy negotiation, and internal reform remain available, though slow and repeatedly defeated. Resistance is 0.55: the region and the movement actively contest, the burden communities contest intermittently, and the treaty nations contest through a separate legal track. The three tracked metrics share one time grid, so no value is backfilled.
 *
 * PERSPECTIVAL GAP:
 *   The center's seat sees a functioning union with a hypothetical exit clause; the resource-bearing region's seat sees a transfer mechanism with no exit; the burden communities see a negotiation between two governments, neither of which represents them; the court sees a legal question it can answer and a legitimacy question it cannot. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the federal center (jurisdiction and revenue), extraction capital (permits and market unity), and net-recipient provinces (transfers). Targets: the resource-bearing region (net outflow, constrained exit), burden communities (burden without revenue, trapped), treaty nations (infringed rights, constrained remedies), and the secession movement (suppression). The court is neither: it administers the boundary and observes it. If the threshold is objectively established, the victim seats move toward the full-target end; if it is not, they are ordinary participants in a beneficial union. Receipts are split in practice - the center holds the jurisdictional and fiscal receipt, capital captures the resource rents, and recipient provinces capture the transfers - and the center is named as the primary seat because the exit prohibition directly protects its jurisdiction.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (holding a federation together against exit) may be dead while the arrangement persists: the exit question was settled by war and judicial doctrine rather than ongoing consent, and the arrangement now performs jurisdiction maintenance. The R5 status is contested rather than dead because the center can still point to live coordination functions and the evidence of threshold crossing is disputed. This avoids two errors: labeling the union pure extraction, which would ignore real coordination, and labeling it pure coordination, which would ignore the documented asymmetric burdens. If the threshold were later objectively established and the exit still refused, the disagreement between a dead founding problem and a rearranging world would be the capture signal.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This is one reading of the secession legitimacy kernel: where does the disagreement among readings actually live, and does it change structural facts or only the justification offered?',
    'Cross-story comparison at the kernel level: this reading locates legitimacy in demonstrable structural injustice; sibling readings locate it in constitutional text, in majority will, or in treaty-holder consent. Resolution comes from comparing the compiled structural outputs, not from within this story.',
    'If the readings converge on the same operational test in practice, the decomposition collapses into one constraint; if they diverge, the kernel is genuinely contested and no reading should be treated as the baseline.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-frame omega: this story is the grievance-threshold reading of the secession-legitimacy kernel.').

omega_variable(
    threshold_determinacy,
    'Is there a measurable threshold of structural injustice that can be objectively demonstrated, or is the threshold an open standard that lets the adjudicator reach whichever outcome it prefers?',
    'Fix an ex ante evidentiary protocol (net fiscal incidence, environmental exposure data, adjudicated rights findings) and test whether independent assessors converge on the same threshold verdict.',
    'If the threshold is indeterminate, the reading collapses operationally into whoever adjudicates it, becoming a court-centered or majority-centered reading in disguise; if determinate, it is a genuinely distinct criterion of legitimacy.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(threshold_determinacy, empirical, 'Whether the grievance threshold can be objectively assessed.').

omega_variable(
    victim_set_conditionality,
    'Has the threshold actually been crossed, so that the declared victim set exists in fact rather than only in claim?',
    'Independent audit of the burden evidence: fiscal incidence studies, environmental exposure data, treaty-compliance findings, and adjudicated rights violations.',
    'If the threshold is not crossed, the declared victims are parties with grievances inside a legitimate union and the arrangement''s extraction is the ordinary cost of coordination; if crossed, the same arrangement is extractive for those seats and their directionality moves to the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_conditionality, empirical, 'Whether the burden-of-proof gate has been satisfied.').

omega_variable(
    extraction_burden_of_proof,
    'Do net fiscal flows and permitting authority demonstrate extraction from the resource-bearing region, or do they fairly price the services the union provides?',
    'Independent fiscal-incidence analysis netting transfers against services received, compared with the autonomy the region would actually exercise outside the union.',
    'If the flows are fair pricing, the region is a beneficiary of the arrangement and the secession claim lacks an extraction basis; if they are extraction, the question shifts to whether the extraction is structural injustice or ordinary redistribution.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_burden_of_proof, empirical, 'Whether resource-region fiscal outflows constitute extraction.').

omega_variable(
    exit_remedy_or_reproduction,
    'Would secession remedy the structural injustice, or reproduce it within the new borders?',
    'Compare the internal distribution of the seceding region: if the same communities bear the same burdens under the new government, exit is a transfer of jurisdiction rather than a remedy.',
    'If secession reproduces the injustice, the threshold argument legitimates a change of extractor rather than an end to extraction, and the victim seats should keep their classification after exit.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(exit_remedy_or_reproduction, preference, 'Whether exit is a remedy for the declared victims or merely a change of sovereign.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(secession_legitimacy_boundary__grievance_threshold_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sece_tr_t0, secession_legitimacy_boundary__grievance_threshold_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(sece_tr_t5, secession_legitimacy_boundary__grievance_threshold_reading, theater_ratio, 5, 0.16).
narrative_ontology:measurement(sece_tr_t10, secession_legitimacy_boundary__grievance_threshold_reading, theater_ratio, 10, 0.22).
narrative_ontology:measurement(sece_tr_t15, secession_legitimacy_boundary__grievance_threshold_reading, theater_ratio, 15, 0.27).
narrative_ontology:measurement(sece_tr_t20, secession_legitimacy_boundary__grievance_threshold_reading, theater_ratio, 20, 0.3).
narrative_ontology:measurement(sece_tr_t25, secession_legitimacy_boundary__grievance_threshold_reading, theater_ratio, 25, 0.34).
narrative_ontology:measurement(sece_tr_t30, secession_legitimacy_boundary__grievance_threshold_reading, theater_ratio, 30, 0.38).

% Extraction over time
narrative_ontology:measurement(sece_be_t0, secession_legitimacy_boundary__grievance_threshold_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(sece_be_t5, secession_legitimacy_boundary__grievance_threshold_reading, base_extractiveness, 5, 0.41).
narrative_ontology:measurement(sece_be_t10, secession_legitimacy_boundary__grievance_threshold_reading, base_extractiveness, 10, 0.48).
narrative_ontology:measurement(sece_be_t15, secession_legitimacy_boundary__grievance_threshold_reading, base_extractiveness, 15, 0.53).
narrative_ontology:measurement(sece_be_t20, secession_legitimacy_boundary__grievance_threshold_reading, base_extractiveness, 20, 0.57).
narrative_ontology:measurement(sece_be_t25, secession_legitimacy_boundary__grievance_threshold_reading, base_extractiveness, 25, 0.62).
narrative_ontology:measurement(sece_be_t30, secession_legitimacy_boundary__grievance_threshold_reading, base_extractiveness, 30, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(sece_su_t0, secession_legitimacy_boundary__grievance_threshold_reading, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(sece_su_t5, secession_legitimacy_boundary__grievance_threshold_reading, suppression_requirement, 5, 0.44).
narrative_ontology:measurement(sece_su_t10, secession_legitimacy_boundary__grievance_threshold_reading, suppression_requirement, 10, 0.47).
narrative_ontology:measurement(sece_su_t15, secession_legitimacy_boundary__grievance_threshold_reading, suppression_requirement, 15, 0.52).
narrative_ontology:measurement(sece_su_t20, secession_legitimacy_boundary__grievance_threshold_reading, suppression_requirement, 20, 0.64).
narrative_ontology:measurement(sece_su_t25, secession_legitimacy_boundary__grievance_threshold_reading, suppression_requirement, 25, 0.71).
narrative_ontology:measurement(sece_su_t30, secession_legitimacy_boundary__grievance_threshold_reading, suppression_requirement, 30, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(secession_legitimacy_boundary__grievance_threshold_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(secession_legitimacy_boundary__grievance_threshold_reading, secession_legitimacy_boundary__constitutional_impossibility_reading).
narrative_ontology:affects_constraint(secession_legitimacy_boundary__grievance_threshold_reading, secession_legitimacy_boundary__popular_sovereignty_reading).
narrative_ontology:affects_constraint(secession_legitimacy_boundary__grievance_threshold_reading, secession_legitimacy_boundary__treaty_primacy_reading).

% DUAL FORMULATION NOTE:
% One kernel, four readings: the same standing arrangement (union exit prohibition) assessed from different criteria of legitimacy. This reading assesses it by demonstrated structural injustice. The family is linked so that degradation of one reading's purity propagates as diagnostic information to the others, never as shared epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
