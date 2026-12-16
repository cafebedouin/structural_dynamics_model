% ============================================================================
% CONSTRAINT STORY: article17_erasure_right__censorship_mechanism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article17_erasure_right__censorship_mechanism_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: article17_erasure_right__censorship_mechanism_reading
 *   human_readable: Article 17 Erasure Right as Speech-Suppression Mechanism
 *   domain: technology_governance/data_protection/competition_policy
 *
 * SUMMARY:
 *   The GDPR's Article 17 gives a data subject the right to erasure of
 *   personal data, subject to a freedom-of-expression balancing exemption.
 *   This is one reading of that kernel: the erasure right as a censorship
 *   mechanism. On this reading the request pipeline is cheap for the
 *   requester and expensive for the speaker. A request compels a controller
 *   to assess, remove, or litigate within a statutory deadline, and a refusal
 *   can be escalated to a supervisory authority at no cost to the requester.
 *   Search deindexing makes removal effective even when the article stays
 *   online, so erasure substitutes for prior restraint without attracting the
 *   scrutiny prior restraint would. Reputation intermediaries industrialize
 *   the filing. Journalists, publishers, and archivists lose links and copy
 *   and carry the contest cost. The epsilon referent is the standing
 *   arrangement, Article 17 as it operates, not the press-protecting
 *   alternative this reading would prefer.
 *
 * KEY AGENTS:
 *   - strategic_erasure_requesters: primary beneficiary (moderate/mobile) - files requests aimed at unfavorable coverage at near-zero cost
 *   - reputation_management_intermediaries: beneficiary (organized/arbitrage) - sells request filing and follow-up as a service
 *   - search_index_operators: agenda-setter and cost-bearer (institutional/constrained) - processes deindexing requests at scale under deadline and fine exposure
 *   - data_protection_authorities: agenda-setter (institutional/constrained) - adjudicates refusals and shapes the balancing standard
 *   - news_publishers: payer (organized/constrained) - loses links and content, bears contest costs, lacks standing
 *   - investigative_journalists: payer (powerless/constrained) - bylines and stories removed, no party status
 *   - digital_archivists: payer (moderate/constrained) - archival copies deindexed, preservation itself exposed
 *   - press_freedom_organizations: excluded (organized/analytical) - documents and litigates but is not in the room
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article17_erasure_right__censorship_mechanism_reading, 0.7).
domain_priors:suppression_score(article17_erasure_right__censorship_mechanism_reading, 0.74).
domain_priors:theater_ratio(article17_erasure_right__censorship_mechanism_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article17_erasure_right__censorship_mechanism_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(article17_erasure_right__censorship_mechanism_reading, suppression_requirement, 0.74).
narrative_ontology:constraint_metric(article17_erasure_right__censorship_mechanism_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article17_erasure_right__censorship_mechanism_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(article17_erasure_right__censorship_mechanism_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article17_erasure_right__censorship_mechanism_reading, tangled_rope).
narrative_ontology:human_readable(article17_erasure_right__censorship_mechanism_reading, "Article 17 Erasure Right as Speech-Suppression Mechanism").
narrative_ontology:topic_domain(article17_erasure_right__censorship_mechanism_reading, "technology_governance/data_protection/competition_policy").

domain_priors:requires_active_enforcement(article17_erasure_right__censorship_mechanism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article17_erasure_right__censorship_mechanism_reading, '03ed86e7-642e-4388-92db-08a77138ef48').
narrative_ontology:cs_kernel_codification('03ed86e7-642e-4388-92db-08a77138ef48', formalized).
narrative_ontology:cs_authority_grounding('03ed86e7-642e-4388-92db-08a77138ef48', extraction).
narrative_ontology:cs_interpretation_layer_present('03ed86e7-642e-4388-92db-08a77138ef48').
narrative_ontology:cs_reading_relation('03ed86e7-642e-4388-92db-08a77138ef48', article17_erasure_right__privacy_fundamental_reading, coexists_with).
narrative_ontology:cs_reading_relation('03ed86e7-642e-4388-92db-08a77138ef48', article17_erasure_right__competitive_moat_reading, influences).
narrative_ontology:cs_axiom('03ed86e7-642e-4388-92db-08a77138ef48', foundational, publication_interest_outweighs_erasure_claim).
narrative_ontology:cs_axiom_status(publication_interest_outweighs_erasure_claim, holdable).
narrative_ontology:cs_axiom_grounding('03ed86e7-642e-4388-92db-08a77138ef48', publication_interest_outweighs_erasure_claim, deontological).
narrative_ontology:cs_axiom('03ed86e7-642e-4388-92db-08a77138ef48', secondary, cost_asymmetry_constitutes_suppression).
narrative_ontology:cs_axiom_status(cost_asymmetry_constitutes_suppression, holdable).
narrative_ontology:cs_axiom_grounding('03ed86e7-642e-4388-92db-08a77138ef48', cost_asymmetry_constitutes_suppression, instrumental).
narrative_ontology:cs_reference_frame('03ed86e7-642e-4388-92db-08a77138ef48', erasure_with_expression_safeguards).
narrative_ontology:cs_drift_state('03ed86e7-642e-4388-92db-08a77138ef48', contemporary_platform_scale_request_pipeline, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('03ed86e7-642e-4388-92db-08a77138ef48', '').
narrative_ontology:cs_kernel_id(article17_erasure_right__censorship_mechanism_reading, article17_erasure_right).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article17_erasure_right__censorship_mechanism_reading, strategic_erasure_requesters).
narrative_ontology:constraint_beneficiary(article17_erasure_right__censorship_mechanism_reading, reputation_management_intermediaries).
narrative_ontology:constraint_victim(article17_erasure_right__censorship_mechanism_reading, investigative_journalists).
narrative_ontology:constraint_victim(article17_erasure_right__censorship_mechanism_reading, digital_archivists).
narrative_ontology:constraint_victim(article17_erasure_right__censorship_mechanism_reading, news_publishers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(article17_erasure_right__censorship_mechanism_reading, search_index_operators).
narrative_ontology:constraint_vindicates(article17_erasure_right__censorship_mechanism_reading, right_to_be_forgotten_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Individuals, public figures, and entities that file Article 17 requests aimed at coverage they dislike rather than at data they need hidden. Filing costs them a form and an identity claim; a refusal forces the controller to justify itself, and a refusal can be escalated to a supervisory authority at no charge. They can stop at any point, and the article does not have to succeed for the pressure to work.
narrative_ontology:constraint_stakeholder(article17_erasure_right__censorship_mechanism_reading, strategic_erasure_requesters, beneficiary,
    moderate, immediate, mobile, global).

% Law firms, PR agencies, and reputation services that file erasure requests for clients, sometimes in bulk and across jurisdictions. They are paid for removals and for the pressure of pending requests, and they can route work toward whichever authority is most receptive. They own neither the data nor the article; they own the process knowledge.
narrative_ontology:constraint_stakeholder(article17_erasure_right__censorship_mechanism_reading, reputation_management_intermediaries, beneficiary,
    organized, biographical, arbitrage, global).

% Run the index that makes published journalism findable. They receive requests one by one, must decide within statutory deadlines, and can be fined both for refusing wrongly and for complying too slowly. They publish transparency reports but decide at scale through review teams and increasingly automated triage. They did not write the article and do not own the data, but they are the point where removal becomes effective.
narrative_ontology:constraint_stakeholder(article17_erasure_right__censorship_mechanism_reading, search_index_operators, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(article17_erasure_right__censorship_mechanism_reading, search_index_operators, payer).

% Interpret Article 17, receive complaints when controllers refuse, and can fine controllers. Their guidance shapes what counts as an adequate balancing of freedom of expression. They work case by case, bound by the GDPR text and by cross-border consistency mechanisms, so their room to name a systemic suppression pattern is limited.
narrative_ontology:constraint_stakeholder(article17_erasure_right__censorship_mechanism_reading, data_protection_authorities, agenda_setter,
    institutional, generational, constrained, continental).

% Hold the published record. A request against an article arrives as a demand with a deadline; contesting it means legal review, correspondence, and possible complaint proceedings, and losing means a deindexed or deleted article with broken citations. They have editorial and legal capacity but no party standing in the requester's complaint against the index operator.
narrative_ontology:constraint_stakeholder(article17_erasure_right__censorship_mechanism_reading, news_publishers, payer,
    organized, biographical, constrained, global).

% Write the stories that get requested. Their bylines are the personal data at issue, yet the removal is settled between the requester, the controller, and the authority. They have the least procedural standing of anyone in the chain, the most to lose professionally, and no way to appeal a removal they are not a party to.
narrative_ontology:constraint_stakeholder(article17_erasure_right__censorship_mechanism_reading, investigative_journalists, payer,
    powerless, biographical, constrained, global).

% Preserve copies and links. They hold mirrors, snapshots, and datasets that keep removed articles retrievable, which puts them on the same request path as the original publisher, usually with less legal capacity and more exposure, since preservation is itself a processing activity. Whether they keep operating determines whether removal is real or partial.
narrative_ontology:constraint_stakeholder(article17_erasure_right__censorship_mechanism_reading, digital_archivists, payer,
    moderate, generational, constrained, global).

% Document removal patterns, litigate, and intervene in policy debates about Article 17's interaction with expression. They would object on behalf of the record and its audience, but they are not parties to individual erasure decisions and hear about removals mostly through publishers' reports.
narrative_ontology:constraint_stakeholder(article17_erasure_right__censorship_mechanism_reading, press_freedom_organizations, excluded,
    organized, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article17_erasure_right__censorship_mechanism_reading, strategic_erasure_requesters).
narrative_ontology:fixing_cost_class(article17_erasure_right__censorship_mechanism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Protects data subjects against the persistence and circulation of genuinely private or harmful personal data: exposed addresses, harassment material, obsolete records held by controllers. The same statutory channel provides real relief, and the freedom-of-expression exemption is where the two interests are supposed to be balanced.
% TRANSFER_FUNCTION: Moves control over the public record: removal capacity flows from publishers, journalists, and archives to whoever files the request, at the requester's near-zero cost and the speaker's high cost, mediated by index operators who comply to avoid regulatory liability.
% ABSENT_VOICES: The reading public and the subjects of erased stories: erasure is silent, third parties have no standing, and the audience usually never learns the record existed. Sources quoted in erased articles are absent too. Press-freedom organizations speak for them but are not parties to the decisions.
% DISAPPEARANCE_RATIONALE: If Article 17 vanished overnight, the removal pipelines and the compliance industry built around them would disappear with it, deindexed articles would become findable again, and data subjects with genuinely exposed data would fall back to injunctions and takedown regimes. Arrangements on both sides depend on it.
% FOUNDING_PROBLEM: Personal data published online persists indefinitely and causes ongoing harm, and an individual had no practical remedy once a controller held it.
% FOUNDING_PROBLEM_CORROBORATION: The GDPR legislative record and supervisory authorities attest that the exposure problem was real. Press-freedom organizations, archivists, and removal-pattern studies attest that the machinery now operates well beyond that problem. No source outside the beneficiary set attests that the problem is still unsolved at the scale current request volume would suggest.
narrative_ontology:disappearance_verdict(article17_erasure_right__censorship_mechanism_reading, world_rearranges).
narrative_ontology:founding_problem_status(article17_erasure_right__censorship_mechanism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article17_erasure_right__censorship_mechanism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article17_erasure_right__censorship_mechanism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article17_erasure_right__censorship_mechanism_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article17_erasure_right__censorship_mechanism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(article17_erasure_right__censorship_mechanism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(article17_erasure_right__censorship_mechanism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.70) is high because the cost is asymmetric and the transfer is real: a nearly free request produces a removal that costs the publisher legal time, traffic, and broken citations. Suppression (0.74) is higher because the controller has a statutory incentive to comply and the publisher has no party standing in the requester's complaint; the coercion here is procedural rather than physical. Theater (0.42) is moderate: removal processing is real work, but the freedom-of-expression balancing is often performed after the removal decision. Alternatives stay partly open (accessibility_collapse 0.62) because republication and archives survive, and resistance (0.52) is real but under-resourced. The measurement series runs on one shared grid so every tracked metric is authored at every point. The claim and the metrics are independent: I claim tangled_rope because the underlying data-protection coordination is genuine, and I measure what I believe is descriptively true of the arrangement's operation.
 *
 * PERSPECTIVAL GAP:
 *   From the requester's seat the arrangement is a remedy: a cheap, legitimate procedure answering a grievance. From the index operator's seat it is a compliance pipeline with a deadline and a fine at the end. From the journalist's or archivist's seat the same structure is an unappealable removal with no counterparty in the room. The engine computes these per-seat classifications from power and exit data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Strategic requesters and reputation intermediaries sit at the beneficiary end: they receive removal at almost no cost and can abandon the dispute at will. Journalists, publishers, and archivists sit at the target end: they bear the removal, the contest cost, and the loss of the record. Index operators are mixed, administering the mechanism while exposed to regulatory penalty, so their relationship is closer to symmetric than either pole. Authorities administer the rules and are not targets of them. The declared beneficiary and victim lists are the structural input; directionality follows from them and from exit options.
 *
 * MANDATROPHY ANALYSIS:
 *   The erasure right's founding mandate was to protect data subjects from persistent harmful exposure. This reading does not claim the mandate was false; it claims the machinery now runs substantially on a function the mandate does not name, the suppression of published record. Classifying the arrangement as tangled_rope rather than snare preserves the genuine coordination half, since a data subject with exposed data does get real relief, while recording the asymmetric extraction riding on it. Calling it rope would accept the privacy framing as complete and leave the suppression unmeasured; calling it snare would deny the coordination the relief actually provides. Claim and metrics are authored independently, so divergence between them is a measurement, not an error.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_evidence_base,
    'Which reading of the erasure kernel do request-level records support: data sovereignty, incumbent protection, or censorship mechanism?',
    'Coded samples of erasure requests (requester identity, target type, whether the target was journalism, whether the requester had a prior relationship to the story) plus removal outcomes, compared across the three sibling readings on the same referent.',
    'If most requests remove genuinely private data, this reading''s extractiveness converges toward the privacy reading''s; if requests concentrate on coverage unfavorable to the requester, extractiveness rises and the privacy framing operates as cover.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_evidence_base, empirical, 'Which reading of the Article 17 kernel the request-level evidence supports.').

omega_variable(
    reading_location_beneficiary_identity,
    'Where is the disagreement between the sibling readings located: in the requester''s motive, in the compliance-cost burden, or in the underlying data right?',
    'Structural comparison of the three readings'' beneficiary and victim declarations on the same kernel: this reading names strategic requesters and reputation intermediaries as beneficiaries and journalists and archivists as victims; the privacy reading names data subjects as beneficiaries and data brokers as victims; the moat reading names incumbent controllers as beneficiaries and small entrants as victims.',
    'Each reading assigns the same erasure machinery a different beneficiary set. A story that appeared to resolve all three simultaneously would indicate the kernel was not decomposed correctly, since one constraint cannot carry three different beneficiary structures without violating epsilon-invariance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_location_beneficiary_identity, conceptual, 'Where the sibling readings structurally diverge on the same kernel.').

omega_variable(
    intent_screening_feasibility,
    'Can bad-faith intent be distinguished from a bona fide privacy claim at the point of decision?',
    'Adjudicated cases finding abusive requests, and whether authorities or controllers can apply a motive test without deterring legitimate claims.',
    'If intent is undecidable at scale, the mechanism suppresses through cost asymmetry regardless of motive, strengthening this reading. If intent is screenable, the individualized privacy model of the sibling reading survives.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(intent_screening_feasibility, conceptual, 'Whether motive-based screening can separate strategic from genuine requests.').

omega_variable(
    archival_redundancy_effect,
    'Does deindexing actually suppress access, or does archival redundancy neutralize it?',
    'Link-rot and retrieval studies measuring whether a deindexed article remains reachable in practice.',
    'If archives absorb erasure, measured suppression is lower than this reading implies and the victim set narrows. If search is the practical access path, suppression is real and archivists are the last line of defense.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(archival_redundancy_effect, empirical, 'Whether erasure actually removes the record from practical access.').

omega_variable(
    balancing_exemption_enforcement,
    'Is Article 17(3)''s freedom-of-expression exemption a functioning limit or a procedural formality?',
    'Rate at which controllers refuse requests citing 17(3), and the rate at which those refusals survive an authority complaint.',
    'If the exemption is routinely bypassed, the authority structure reads as extraction grounded in drift denial. If it functions, the constraint sits closer to a coordination mechanism with a real speech safeguard.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(balancing_exemption_enforcement, empirical, 'Whether the speech exemption constrains the erasure mechanism in practice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article17_erasure_right__censorship_mechanism_reading, 0, 10).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(arti_tr_t0, article17_erasure_right__censorship_mechanism_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(arti_tr_t2, article17_erasure_right__censorship_mechanism_reading, theater_ratio, 2, 0.26).
narrative_ontology:measurement(arti_tr_t4, article17_erasure_right__censorship_mechanism_reading, theater_ratio, 4, 0.3).
narrative_ontology:measurement(arti_tr_t6, article17_erasure_right__censorship_mechanism_reading, theater_ratio, 6, 0.34).
narrative_ontology:measurement(arti_tr_t8, article17_erasure_right__censorship_mechanism_reading, theater_ratio, 8, 0.38).
narrative_ontology:measurement(arti_tr_t10, article17_erasure_right__censorship_mechanism_reading, theater_ratio, 10, 0.42).

% Extraction over time
narrative_ontology:measurement(arti_be_t0, article17_erasure_right__censorship_mechanism_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(arti_be_t2, article17_erasure_right__censorship_mechanism_reading, base_extractiveness, 2, 0.5).
narrative_ontology:measurement(arti_be_t4, article17_erasure_right__censorship_mechanism_reading, base_extractiveness, 4, 0.56).
narrative_ontology:measurement(arti_be_t6, article17_erasure_right__censorship_mechanism_reading, base_extractiveness, 6, 0.62).
narrative_ontology:measurement(arti_be_t8, article17_erasure_right__censorship_mechanism_reading, base_extractiveness, 8, 0.66).
narrative_ontology:measurement(arti_be_t10, article17_erasure_right__censorship_mechanism_reading, base_extractiveness, 10, 0.7).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(article17_erasure_right__censorship_mechanism_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article17_erasure_right__censorship_mechanism_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article17_erasure_right__censorship_mechanism_reading, article17_erasure_right__competitive_moat_reading).
narrative_ontology:affects_constraint(article17_erasure_right__censorship_mechanism_reading, article17_erasure_right__privacy_fundamental_reading).

% DUAL FORMULATION NOTE:
% Article 17 constraint family: one kernel, three readings sharing a referent but assigning different beneficiaries and victims. This reading feeds the moat reading, since suppression-driven request volume is what makes compliance infrastructure a barrier to entry, and it pressures the privacy reading, which supplies the legitimating frame this reading treats as cover.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
