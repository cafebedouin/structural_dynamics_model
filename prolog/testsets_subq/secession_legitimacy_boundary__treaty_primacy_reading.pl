% ============================================================================
% CONSTRAINT STORY: secession_legitimacy_boundary__treaty_primacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_secession_legitimacy_boundary__treaty_primacy_reading, []).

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
 *   constraint_id: secession_legitimacy_boundary__treaty_primacy_reading
 *   human_readable: Treaty Primacy Boundary on Secession Legitimacy
 *   domain: political_economy/federalism/resource_politics
 *
 * SUMMARY:
 *   Canada's secession-legitimacy boundary determines who must agree before a
 *   province can leave. This story is the treaty-primacy reading of that
 *   boundary: it holds that the treaties made between the Crown and
 *   Indigenous nations predate and supersede both federal and provincial
 *   authority, so neither order may unilaterally alter a treaty relationship
 *   and no secession claim is legitimate without treaty-holder consent. The
 *   constraint classified here is the standing arrangement under contest,
 *   assessed from this reading's seat: the framework in which the secession
 *   question is negotiated between the federal and provincial Crowns while
 *   treaty nations are at most consulted. epsilon is authored for that
 *   standing arrangement as this reading sees it, not for the
 *   consent-respecting arrangement the reading would put in place. The
 *   sibling readings of the same kernel (constitutional_impossibility,
 *   popular_sovereignty, grievance_threshold) are separate constraints with
 *   separate epsilon values and separate victim sets; this file is one
 *   reading only and does not average over them.
 *
 * KEY AGENTS:
 *   - federal_crown: Agenda setter and beneficiary (institutional/arbitrage) - administers the Clarity Act framework and holds Crown title underlying treaty lands; bears none of the arrangement's material cost.
 *   - provincial_crowns: Agenda setter with beneficiary position (institutional/mobile) - run referendum machinery and would be the acquiring state in a secession; share the bilateral table.
 *   - quebec_sovereignty_movement: Beneficiary of the bilateral frame (organized/constrained) - its referendum claim has standing only inside a process it does not control.
 *   - indigenous_treaty_nations: Primary target (organized/constrained) - treaty holders whose consent is not required and whose relationships predate both Crowns.
 *   - metis_nations: Target by extension (organized/constrained) - rights holders outside most historic treaties, still proving their rights in court.
 *   - inuit_peoples: Structurally excluded (organized/constrained) with payer exposure - affected by boundary changes, named by neither the consent criterion nor the bilateral process.
 *   - canadian_supreme_court: Analytical seat (institutional/analytical) - adjudicates the rules and sets the range of options without enforcing outcomes.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(secession_legitimacy_boundary__treaty_primacy_reading, 0.68).
domain_priors:suppression_score(secession_legitimacy_boundary__treaty_primacy_reading, 0.74).
domain_priors:theater_ratio(secession_legitimacy_boundary__treaty_primacy_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(secession_legitimacy_boundary__treaty_primacy_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(secession_legitimacy_boundary__treaty_primacy_reading, suppression_requirement, 0.74).
narrative_ontology:constraint_metric(secession_legitimacy_boundary__treaty_primacy_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(secession_legitimacy_boundary__treaty_primacy_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(secession_legitimacy_boundary__treaty_primacy_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(secession_legitimacy_boundary__treaty_primacy_reading, tangled_rope).
narrative_ontology:human_readable(secession_legitimacy_boundary__treaty_primacy_reading, "Treaty Primacy Boundary on Secession Legitimacy").
narrative_ontology:topic_domain(secession_legitimacy_boundary__treaty_primacy_reading, "political_economy/federalism/resource_politics").

domain_priors:requires_active_enforcement(secession_legitimacy_boundary__treaty_primacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(secession_legitimacy_boundary__treaty_primacy_reading, '251e573d-0ede-4abc-967b-cdd5c0949433').
narrative_ontology:cs_kernel_codification('251e573d-0ede-4abc-967b-cdd5c0949433', fixed_text).
narrative_ontology:cs_authority_grounding('251e573d-0ede-4abc-967b-cdd5c0949433', lineage).
narrative_ontology:cs_interpretation_layer_present('251e573d-0ede-4abc-967b-cdd5c0949433').
narrative_ontology:cs_reading_relation('251e573d-0ede-4abc-967b-cdd5c0949433', secession_legitimacy_boundary__constitutional_impossibility_reading, influences).
narrative_ontology:cs_reading_relation('251e573d-0ede-4abc-967b-cdd5c0949433', secession_legitimacy_boundary__popular_sovereignty_reading, forecloses).
narrative_ontology:cs_reading_relation('251e573d-0ede-4abc-967b-cdd5c0949433', secession_legitimacy_boundary__grievance_threshold_reading, influences).
narrative_ontology:cs_axiom('251e573d-0ede-4abc-967b-cdd5c0949433', foundational, treaty_relationships_precede_crown_authority).
narrative_ontology:cs_axiom_status(treaty_relationships_precede_crown_authority, holdable).
narrative_ontology:cs_axiom_grounding('251e573d-0ede-4abc-967b-cdd5c0949433', treaty_relationships_precede_crown_authority, conventional).
narrative_ontology:cs_axiom('251e573d-0ede-4abc-967b-cdd5c0949433', foundational, no_secession_without_treaty_holder_consent).
narrative_ontology:cs_axiom_status(no_secession_without_treaty_holder_consent, holdable).
narrative_ontology:cs_axiom_grounding('251e573d-0ede-4abc-967b-cdd5c0949433', no_secession_without_treaty_holder_consent, deontological).
narrative_ontology:cs_reference_frame('251e573d-0ede-4abc-967b-cdd5c0949433', treaty_holder_consent_boundary).
narrative_ontology:cs_drift_state('251e573d-0ede-4abc-967b-cdd5c0949433', contemporary_crown_sovereignty_settlement, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('251e573d-0ede-4abc-967b-cdd5c0949433', '').
narrative_ontology:cs_kernel_id(secession_legitimacy_boundary__treaty_primacy_reading, secession_legitimacy_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(secession_legitimacy_boundary__treaty_primacy_reading, federal_crown).
narrative_ontology:constraint_beneficiary(secession_legitimacy_boundary__treaty_primacy_reading, provincial_crowns).
narrative_ontology:constraint_beneficiary(secession_legitimacy_boundary__treaty_primacy_reading, quebec_sovereignty_movement).
narrative_ontology:constraint_victim(secession_legitimacy_boundary__treaty_primacy_reading, indigenous_treaty_nations).
narrative_ontology:constraint_victim(secession_legitimacy_boundary__treaty_primacy_reading, metis_nations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(secession_legitimacy_boundary__treaty_primacy_reading, inuit_peoples).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the Clarity Act and the constitutional rules that determine when a referendum question is clear and what negotiations must follow. Holds Crown title underlying treaty lands and is the treaty partner of record for most historic treaties. From this seat the secession question is a question about Canadian unity, and treaty relationships are matters inside Canadian sovereignty to be managed through consultation. Can legislate, litigate, and renegotiate the framework at will, and bears none of the arrangement's material cost.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__treaty_primacy_reading, federal_crown, agenda_setter,
    institutional, generational, arbitrage, national).

% Run the referendum machinery inside their boundaries and hold provincial jurisdiction over the land base and resources where most treaty territories sit. In a secession scenario a provincial government would be the acquiring state. Shares the federal Crown's advantage of a bilateral negotiating table, meets treaty obligations through provincial consultation processes that are usually administrative rather than constitutional, and can move between forums more easily than the other seats.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__treaty_primacy_reading, provincial_crowns, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(secession_legitimacy_boundary__treaty_primacy_reading, provincial_crowns, beneficiary).

% Argues that a provincial referendum expresses the democratic will of Quebecers and that the constituency for the question is the provincial majority. Benefits from a frame in which the secession question is bilateral: it has never had to seek treaty-holder consent and nothing in the process requires it to. Its members bear political uncertainty and repeated constitutional defeat, but not the treaty cost; its claim depends on the same constitutional process it criticizes.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__treaty_primacy_reading, quebec_sovereignty_movement, beneficiary,
    organized, generational, constrained, regional).

% Hold treaty relationships with the Crown that predate Confederation and that, in this reading, are the constitutional foundation rather than domestic arrangements. Are not seated as consenting parties in the referendum or negotiation processes that could change the state within which their treaties sit; their consent is not required and their consultation is a legal duty of uncertain enforceability. Their options are litigation, political action, and international advocacy; the treaty relationship itself is not theirs to exit.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__treaty_primacy_reading, indigenous_treaty_nations, payer,
    organized, generational, constrained, national).

% Hold Aboriginal rights that in most regions are not grounded in historic treaties, and have pursued land claims, self-government agreements, and constitutional recognition. Their rights are still being established in court, which makes them more dependent on the Crown's process than treaty nations and more exposed to any change in the constitutional order. The consent criterion this reading names reaches them only by extension, and nothing in the secession process asks them either.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__treaty_primacy_reading, metis_nations, payer,
    organized, generational, constrained, regional).

% Live in territories such as Nunavik, Nunatsiavut, and Nunavut that would be directly affected by any boundary change, but are not treaty holders in the historic-treaty sense. Neither the treaty-consent criterion nor the federal-provincial process seats them. They would object that any consent standard must include them, and they would bear the consequences of a boundary change; no forum currently asks them.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__treaty_primacy_reading, inuit_peoples, excluded,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(secession_legitimacy_boundary__treaty_primacy_reading, inuit_peoples, payer).

% Adjudicates the constitutional rules: the Secession Reference, the Clarity Act reference, treaty interpretation, and Aboriginal title. Reads the texts, hears the parties and interveners, and has recognized Aboriginal rights as part of the constitutional fabric. Its remedies are declaratory and it cannot compel political negotiation, but its interpretive choices set the range of options available to every other seat.
narrative_ontology:constraint_stakeholder(secession_legitimacy_boundary__treaty_primacy_reading, canadian_supreme_court, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(secession_legitimacy_boundary__treaty_primacy_reading, diffuse).
narrative_ontology:fixing_cost_class(secession_legitimacy_boundary__treaty_primacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a lawful, peaceful process for resolving a claim that a political community may withdraw from a larger state: referendum procedures, judicial review of the question, and a negotiation framework that replaces unilateral declaration with structured bargaining. The same framework keeps constitutional change inside a court-mediated process rather than armed conflict.
% TRANSFER_FUNCTION: Moves political authority and jurisdiction over territory and resources between governments, and moves the burden of uncertainty onto the treaty holders whose territories span the proposed boundary. It transfers negotiating leverage from treaty nations to a federal-provincial dyad that can settle the question's terms without their consent.
% ABSENT_VOICES: Treaty nations, MÃ©tis, and Inuit would object that neither Crown can alienate relationships it did not create. They are absent from the consenting table and present at most as consulted parties or interveners; their objection is filed in litigation and political declarations rather than in the negotiation's decision rules.
% DISAPPEARANCE_RATIONALE: If the secession-legitimacy framework vanished overnight, the question would be settled by unilateral declaration, referendum outcome alone, or international recognition. Federal and provincial bargaining positions, litigation strategies, treaty-holder interventions, and Quebec's referendum machinery all depend on it, and the courts' declaratory role would have nothing to declare.
% FOUNDING_PROBLEM: How a constitutional order handles a credible democratic claim of withdrawal by a province without civil breakdown, unilateral partition, or the collapse of the federation's obligations.
% FOUNDING_PROBLEM_CORROBORATION: The federal and provincial Crowns attest the problem is live whenever a referendum is contemplated. Treaty nations and their counsel attest, from outside the benefiting parties, that the founding problem was mis-specified: the question was framed as a bilateral dispute over a territory whose underlying relationships predate both governments. The Supreme Court's Secession Reference reasoning partly corroborates them by placing Aboriginal peoples among the parties any negotiation must involve, while stopping short of a consent requirement. No party inside the federal-provincial dyad attests that treaty consent is required.
narrative_ontology:disappearance_verdict(secession_legitimacy_boundary__treaty_primacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(secession_legitimacy_boundary__treaty_primacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(secession_legitimacy_boundary__treaty_primacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(secession_legitimacy_boundary__treaty_primacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(secession_legitimacy_boundary__treaty_primacy_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(secession_legitimacy_boundary__treaty_primacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(secession_legitimacy_boundary__treaty_primacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(secession_legitimacy_boundary__treaty_primacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics describe the standing arrangement, not the reading's preferred one. Extractiveness (0.68 at the end of the interval) records that treaty consent is not a condition on changes to the state that holds the treaties, while suppression (0.74) records the active machinery that keeps that exclusion stable: Crown sovereignty doctrine over underlying title, proof requirements for Aboriginal rights, litigation cost, and the absence of any forum where consent could be registered. Theater (0.48) records consultation processes that consume real administrative effort while leaving the consent question untouched. The three series share one grid (0, 7, 14, 21, 28, 35): extractiveness dips through the Delgamuukw/Haida period as consultation doctrine matures, then climbs as the doctrine's ceiling (consultation without consent) becomes the settled baseline and secession politics return; suppression rises monotonically as legal containment becomes more sophisticated; theater rises as the procedural duty expands. Claim and metrics are independent authored facts: tangled_rope is a structural judgment (a real coordination function plus asymmetric extraction), and the metrics describe how extractive the operation actually is. The payer seat will compute differently from the Crown seats, and that divergence is the measurement. The receipt surface is authored as diffuse after checking each seat: the advantage of settling the secession question without treaty consent is held jointly by the federal and provincial Crowns and by whichever government would emerge from a successful secession, so no single seat captures it. Fixing cost is prohibitive: constitutional amendment, treaty renegotiation, and Crown consent would all be required.
 *
 * PERSPECTIVAL GAP:
 *   From the Crown seats the arrangement is a lawful, court-mediated process that has prevented unilateral partition and violence, and treaty relationships appear as a policy file handled through consultation. From the treaty-nation seat the same process converts relationships concluded with a prior sovereignty into internal administrative matters that can be transferred without agreement. From the sovereignty movement's seat it is a frustrating but legitimate democratic procedure; from the Inuit seat it is a process that does not even name them. The engine computes these per-seat divergences from the declarations; the claimed type does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Federal and provincial Crowns are declared beneficiaries: they set and administer the process and hold the underlying authority it allocates. The Quebec sovereignty movement is declared a beneficiary because the bilateral frame it contests is the frame that gives its referendum claim standing; the same exclusion of treaty consent serves its path as much as the federal path. Treaty nations and Metis nations are declared victims: they bear the arrangement's costs without a consenting seat. Inuit peoples are seated as excluded with payer exposure because the consent criterion does not name them even though a boundary change would reach them. No directionality overrides are authored: overrides are keyed by power atom, and both an organized beneficiary and an organized victim are present, so any override would contaminate the other seat; the beneficiary/victim declarations already separate them.
 *
 * MANDATROPHY ANALYSIS:
 *   The original mandate was a peaceful answer to the Quebec question. That function is still live, which is why the story is not a piton on inertia alone: referendums recur, references recur, and the framework is still litigated. But the mandate has drifted. The process now manages a question whose parties have changed, and the theater ratio rises as consultation substitutes for consent while extraction stays. Classifying as tangled_rope rather than snare records that a real coordination good is delivered: a non-violent, court-mediated path for state restructuring. Classifying as tangled_rope rather than rope records that the good is financed by a party that never agreed to pay. If treaty-holder consent became a legal condition, the framework would move toward a rope for every seat; if consultation were formally withdrawn, the payer seat's metrics would move it toward a snare.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the four readings of the secession_legitimacy_boundary kernel actually sit?',
    'Compare the structural element each reading treats as authoritative: constitutional process (constitutional_impossibility_reading), provincial majority will (popular_sovereignty_reading), structural injustice (grievance_threshold_reading), and treaty-holder consent (this reading).',
    'If the disagreement is located in a different element than the authority basis of consent, this story would need to be re-authored as a different constraint rather than as a reading of this kernel.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this is one reading of a contested kernel, not the kernel itself.').

omega_variable(
    consent_versus_consultation_standard,
    'Does the existing treaty relationship already require consent for changes that alter the political relationship, or only consultation and accommodation?',
    'Treaty-text interpretation, the legal status of the UNDRIP Act, and litigation such as Mikisew and Tsilhqot''in on the standards for infringing treaty and title rights.',
    'If consent is already required, the extraction measured here is unlawful rather than merely extractive and the arrangement is a snare in law as well as in structure; if only consultation is required, this reading is a normative interpretation of the treaties rather than a description of their current legal force.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_versus_consultation_standard, empirical, 'Whether the treaty relationship already entails a consent standard.').

omega_variable(
    consent_holder_scope,
    'Does the consent requirement reach only historic treaty holders, or all Indigenous peoples whose territories and rights would be affected by a boundary change?',
    'Determine whether the relevant constitutional principle (section 35 Aboriginal rights) is broader than the historic treaty relationship, and how modern agreements and non-treaty nations would be positioned in a secession negotiation.',
    'If broader, the victim set expands beyond treaty nations and this reading''s consent criterion understates who must agree; if narrower, non-treaty Indigenous peoples remain outside both the consent criterion and the bilateral process.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_holder_scope, conceptual, 'Scope of the consent-holder set.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(secession_legitimacy_boundary__treaty_primacy_reading, 0, 35).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sece_tr_t0, secession_legitimacy_boundary__treaty_primacy_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(sece_tr_t7, secession_legitimacy_boundary__treaty_primacy_reading, theater_ratio, 7, 0.34).
narrative_ontology:measurement(sece_tr_t14, secession_legitimacy_boundary__treaty_primacy_reading, theater_ratio, 14, 0.38).
narrative_ontology:measurement(sece_tr_t21, secession_legitimacy_boundary__treaty_primacy_reading, theater_ratio, 21, 0.41).
narrative_ontology:measurement(sece_tr_t28, secession_legitimacy_boundary__treaty_primacy_reading, theater_ratio, 28, 0.45).
narrative_ontology:measurement(sece_tr_t35, secession_legitimacy_boundary__treaty_primacy_reading, theater_ratio, 35, 0.48).

% Extraction over time
narrative_ontology:measurement(sece_be_t0, secession_legitimacy_boundary__treaty_primacy_reading, base_extractiveness, 0, 0.66).
narrative_ontology:measurement(sece_be_t7, secession_legitimacy_boundary__treaty_primacy_reading, base_extractiveness, 7, 0.62).
narrative_ontology:measurement(sece_be_t14, secession_legitimacy_boundary__treaty_primacy_reading, base_extractiveness, 14, 0.58).
narrative_ontology:measurement(sece_be_t21, secession_legitimacy_boundary__treaty_primacy_reading, base_extractiveness, 21, 0.61).
narrative_ontology:measurement(sece_be_t28, secession_legitimacy_boundary__treaty_primacy_reading, base_extractiveness, 28, 0.64).
narrative_ontology:measurement(sece_be_t35, secession_legitimacy_boundary__treaty_primacy_reading, base_extractiveness, 35, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(sece_su_t0, secession_legitimacy_boundary__treaty_primacy_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(sece_su_t7, secession_legitimacy_boundary__treaty_primacy_reading, suppression_requirement, 7, 0.64).
narrative_ontology:measurement(sece_su_t14, secession_legitimacy_boundary__treaty_primacy_reading, suppression_requirement, 14, 0.66).
narrative_ontology:measurement(sece_su_t21, secession_legitimacy_boundary__treaty_primacy_reading, suppression_requirement, 21, 0.69).
narrative_ontology:measurement(sece_su_t28, secession_legitimacy_boundary__treaty_primacy_reading, suppression_requirement, 28, 0.72).
narrative_ontology:measurement(sece_su_t35, secession_legitimacy_boundary__treaty_primacy_reading, suppression_requirement, 35, 0.74).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(secession_legitimacy_boundary__treaty_primacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(secession_legitimacy_boundary__treaty_primacy_reading, secession_legitimacy_boundary__constitutional_impossibility_reading).
narrative_ontology:affects_constraint(secession_legitimacy_boundary__treaty_primacy_reading, secession_legitimacy_boundary__popular_sovereignty_reading).
narrative_ontology:affects_constraint(secession_legitimacy_boundary__treaty_primacy_reading, secession_legitimacy_boundary__grievance_threshold_reading).

% DUAL FORMULATION NOTE:
% The secession_legitimacy_boundary kernel decomposes into four readings that share a referent (the existing secession-legitimacy arrangement) but not an epsilon. This reading assesses that arrangement by treaty consent and finds it substantially extractive for Indigenous nations; the constitutional_impossibility reading assesses the same arrangement by constitutional process and finds it legitimate; the popular_sovereignty reading finds it illegitimate for the opposite reason (it blocks majority will); the grievance_threshold reading finds it illegitimate only past a threshold of injustice. Same referent, different readings, different epsilon values, different victim sets.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
