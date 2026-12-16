% ============================================================================
% CONSTRAINT STORY: article17_erasure_right__competitive_moat_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article17_erasure_right__competitive_moat_reading, []).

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
    narrative_ontology:measurement_basis/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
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
 *   constraint_id: article17_erasure_right__competitive_moat_reading
 *   human_readable: GDPR Article 17 Erasure Right as Incumbent Compliance Moat
 *   domain: technology_governance/data_protection_law/competition_policy
 *
 * SUMMARY:
 *   Article 17 of the GDPR grants data subjects a right to erasure 'without
 *   undue delay' and obliges controllers to delete personal data on request,
 *   subject to exceptions for legal obligations, freedom of expression, and
 *   the establishment or defence of legal claims. On its face the duty is
 *   technology-neutral and size-blind. In operation it requires data
 *   inventory, deletion propagation across production stores, backups, logs,
 *   analytics, and third-party processors, identity verification, exception
 *   review, and documentary evidence of all of it. That capability is a fixed
 *   cost that does not scale down with revenue, so the same obligation is a
 *   marginal expense for an incumbent with existing pipelines and a
 *   from-scratch engineering program for a challenger. The thesis of this
 *   story is that the operative distributional function of the arrangement is
 *   incumbent protection: erasure compliance operates as a competitive
 *   filter, and the privacy function, which is real, is what makes the filter
 *   legitimate. The claim is tangled_rope (a genuine coordination function
 *   carrying asymmetric extraction), authored independently of the metrics.
 *
 * KEY AGENTS:
 *   - large_platform_incumbents: primary beneficiary (institutional/arbitrage) - existing pipelines make erasure a marginal cost and they shape the adequacy standard
 *   - compliance_service_vendors: secondary beneficiary (organized/mobile) - the obligation is their market
 *   - startup_challengers: primary target (moderate/constrained) - fixed compliance cost with no dedicated staff
 *   - small_and_mid_size_enterprises: target (moderate/constrained) - legacy systems and manual deletion propagation
 *   - data_subjects: right-holder and nominal beneficiary (powerless/constrained) - real protection, no control over delivery
 *   - data_protection_authorities: agenda setter and enforcer (institutional/constrained) - under-resourced docket dependent on controller documentation
 *   - eu_legislators: agenda setter (institutional/constrained) - size-blind text, contested revision
 *   - competition_authorities: analytical observer (institutional/analytical) - no seat in data protection proceedings
 *   - ml_training_data_subjects: excluded (powerless/trapped) - erasure from training corpora is technically unachieved
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article17_erasure_right__competitive_moat_reading, 0.62).
domain_priors:suppression_score(article17_erasure_right__competitive_moat_reading, 0.52).
domain_priors:theater_ratio(article17_erasure_right__competitive_moat_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article17_erasure_right__competitive_moat_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(article17_erasure_right__competitive_moat_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(article17_erasure_right__competitive_moat_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article17_erasure_right__competitive_moat_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(article17_erasure_right__competitive_moat_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article17_erasure_right__competitive_moat_reading, tangled_rope).
narrative_ontology:human_readable(article17_erasure_right__competitive_moat_reading, "GDPR Article 17 Erasure Right as Incumbent Compliance Moat").
narrative_ontology:topic_domain(article17_erasure_right__competitive_moat_reading, "technology_governance/data_protection_law/competition_policy").

domain_priors:requires_active_enforcement(article17_erasure_right__competitive_moat_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article17_erasure_right__competitive_moat_reading, '823a63ea-519f-4fb0-83ce-fcb7e130c98f').
narrative_ontology:cs_kernel_codification('823a63ea-519f-4fb0-83ce-fcb7e130c98f', fixed_text).
narrative_ontology:cs_authority_grounding('823a63ea-519f-4fb0-83ce-fcb7e130c98f', extraction).
narrative_ontology:cs_interpretation_layer_present('823a63ea-519f-4fb0-83ce-fcb7e130c98f').
narrative_ontology:cs_reading_relation('823a63ea-519f-4fb0-83ce-fcb7e130c98f', article17_erasure_right__privacy_fundamental_reading, coexists_with).
narrative_ontology:cs_reading_relation('823a63ea-519f-4fb0-83ce-fcb7e130c98f', article17_erasure_right__censorship_mechanism_reading, influences).
narrative_ontology:cs_axiom('823a63ea-519f-4fb0-83ce-fcb7e130c98f', foundational, compliance_capability_is_the_operative_barrier).
narrative_ontology:cs_axiom_status(compliance_capability_is_the_operative_barrier, holdable).
narrative_ontology:cs_axiom_grounding('823a63ea-519f-4fb0-83ce-fcb7e130c98f', compliance_capability_is_the_operative_barrier, empirically_contingent).
narrative_ontology:cs_axiom('823a63ea-519f-4fb0-83ce-fcb7e130c98f', secondary, size_blind_duties_inflate_fixed_compliance_cost).
narrative_ontology:cs_axiom_status(size_blind_duties_inflate_fixed_compliance_cost, holdable).
narrative_ontology:cs_axiom_grounding('823a63ea-519f-4fb0-83ce-fcb7e130c98f', size_blind_duties_inflate_fixed_compliance_cost, instrumental).
narrative_ontology:cs_reference_frame('823a63ea-519f-4fb0-83ce-fcb7e130c98f', size_neutral_subject_centered_erasure_duty).
narrative_ontology:cs_drift_state('823a63ea-519f-4fb0-83ce-fcb7e130c98f', post_enforcement_maturation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('823a63ea-519f-4fb0-83ce-fcb7e130c98f', '').
narrative_ontology:cs_kernel_id(article17_erasure_right__competitive_moat_reading, article17_erasure_right).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article17_erasure_right__competitive_moat_reading, large_platform_incumbents).
narrative_ontology:constraint_beneficiary(article17_erasure_right__competitive_moat_reading, compliance_service_vendors).
narrative_ontology:constraint_victim(article17_erasure_right__competitive_moat_reading, startup_challengers).
narrative_ontology:constraint_victim(article17_erasure_right__competitive_moat_reading, small_and_mid_size_enterprises).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(article17_erasure_right__competitive_moat_reading, data_subjects).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Wrote Article 17 as a technology-neutral, size-blind obligation and can revise it only through a legislative process in which large controllers are heavily represented. They set the text, but what counts as adequate erasure is settled downstream by authorities, courts, and the compliance industry that implements it.
narrative_ontology:constraint_stakeholder(article17_erasure_right__competitive_moat_reading, eu_legislators, agenda_setter,
    institutional, generational, constrained, continental).

% Handle erasure complaints through a one-stop-shop mechanism with limited staff. They depend on controller accountability documentation, which large controllers produce in standardized form and small ones cannot. They can order deletion and impose fines, and their interpretation of 'undue delay' and 'disproportionate effort' sets the effective standard for every controller.
narrative_ontology:constraint_stakeholder(article17_erasure_right__competitive_moat_reading, data_protection_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Already operate data inventory, deletion propagation, and legal review at scale, so a new erasure requirement is a marginal addition to existing pipelines. They shape the standards that define adequate deletion, can absorb the largest fines, and hold the legal teams that contest interpretations. What flows to them is a relative cost advantage, not a direct payment.
narrative_ontology:constraint_stakeholder(article17_erasure_right__competitive_moat_reading, large_platform_incumbents, beneficiary,
    institutional, generational, arbitrage, global).

% Sell data mapping, deletion orchestration, and outsourced data protection officers, priced for firms that can afford dedicated tooling. The erasure obligation is their market, and the best-practice guidance they co-author feeds back into what authorities treat as adequate compliance.
narrative_ontology:constraint_stakeholder(article17_erasure_right__competitive_moat_reading, compliance_service_vendors, beneficiary,
    organized, biographical, mobile, continental).

% Must honor erasure across microservices, backups, logs, analytics, ML training corpora, and third-party processors with no dedicated compliance staff. Each request is an engineering project, and the fixed cost does not shrink with revenue. They cannot afford to contest an authority's interpretation and cannot leave the EU user base without abandoning the market.
narrative_ontology:constraint_stakeholder(article17_erasure_right__competitive_moat_reading, startup_challengers, payer,
    moderate, biographical, constrained, continental).

% Operate legacy systems and long supplier chains where deletion propagation into backups and archives is manual. They rely on external counsel and on processors whose deletion guarantees are contractual promises. The obligation is identical in text to the one incumbents face and different in cost per unit of data.
narrative_ontology:constraint_stakeholder(article17_erasure_right__competitive_moat_reading, small_and_mid_size_enterprises, payer,
    moderate, biographical, constrained, national).

% Hold the right the regime is named for: they can request erasure, complain to an authority, and sometimes receive a deletion confirmation. Their requests are honored more consistently by controllers with mature pipelines. They cannot verify deletion, cannot choose which controller's apparatus handles them, and bear the cost of proving identity and waiting out extensions.
narrative_ontology:constraint_stakeholder(article17_erasure_right__competitive_moat_reading, data_subjects, beneficiary,
    powerless, biographical, constrained, national).

% Can see concentration in adjacent markets but have no seat in data protection proceedings. They read market-share data in which the erasure burden appears only as an unexplained entry cost. They could open an abuse-of-dominance inquiry if the barrier were documented, but the documentation sits in another regulator's docket.
narrative_ontology:constraint_stakeholder(article17_erasure_right__competitive_moat_reading, competition_authorities, observer,
    institutional, generational, analytical, national).

% Their data sits in model training corpora and derived artifacts from which deletion is not technically achieved. They file erasure requests answered with refusal, delay, or a claim of technical impossibility, and they never appear in compliance statistics as a served population. No authority audience exists for their case.
narrative_ontology:constraint_stakeholder(article17_erasure_right__competitive_moat_reading, ml_training_data_subjects, excluded,
    powerless, biographical, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article17_erasure_right__competitive_moat_reading, large_platform_incumbents).
narrative_ontology:fixing_cost_class(article17_erasure_right__competitive_moat_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a common, cross-controller expectation of deletion: without a shared legal standard, each individual would have to negotiate retention with every controller, and controllers would have no common definition of 'deleted'. Article 17 coordinates what counts as erasure, who must honor it, and which exceptions survive.
% TRANSFER_FUNCTION: Moves the work and cost of deletion from data subjects onto controllers, and within the controller population moves effective market position toward firms whose fixed compliance capacity is large relative to their revenue: a challenger spends a far larger fraction of revenue per erasure request than an incumbent does.
% ABSENT_VOICES: People whose data sits in ML training corpora and backups, whose erasure is technically unachieved and who therefore never appear in compliance statistics; engineering staff at challengers who implement deletion with no authority audience. Competition authorities are absent from data protection proceedings by design.
% DISAPPEARANCE_RATIONALE: If Article 17 vanished overnight, authority erasure dockets, the deletion-tooling market, data protection officer practice, and the data subject's cross-border expectation of deletion would all reorganize. Incumbents would lose a relative advantage and challengers would stop paying the fixed cost, though individual companies would keep deleting data for their own reasons.
% FOUNDING_PROBLEM: Before a harmonized erasure right, retention was ad hoc: individuals had no cross-border mechanism to demand deletion, controllers had no common definition of deletion, and each company invented its own retention policy with no external check.
% FOUNDING_PROBLEM_CORROBORATION: Data protection authorities and privacy advocates attest the founding problem is still live for data subjects, citing complaint volumes and uneven delivery. Challenger firms, SME associations, and competition economists attest from outside the beneficiary set that the problem is settled at the level of principle and that the arrangement now persists as a compliance filter. Incumbents attest neither version plainly; they describe the obligation as an ordinary cost of doing business.
narrative_ontology:disappearance_verdict(article17_erasure_right__competitive_moat_reading, world_rearranges).
narrative_ontology:founding_problem_status(article17_erasure_right__competitive_moat_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article17_erasure_right__competitive_moat_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article17_erasure_right__competitive_moat_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article17_erasure_right__competitive_moat_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article17_erasure_right__competitive_moat_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(article17_erasure_right__competitive_moat_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(article17_erasure_right__competitive_moat_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored descriptively and independently of the claimed type. Extractiveness is 0.62 at the end of the interval: the obligation is uniform in text and unequal in cost, because the capability it requires (data inventory, deletion propagation into backups and downstream processors, exception review, identity verification) is a fixed cost that does not scale down with revenue. Suppression is 0.52: the mechanism is legal duty plus authority enforcement rather than physical coercion, but a controller cannot opt out of the EU market and keep the data. Theater is 0.40: accountability records, confirmation emails, and 'deleted from our systems' responses are cheaper to produce than verified deletion, and documentation fills the gap. Accessibility collapse is 0.45 because controllers can comply in many technical ways and data subjects can complain or litigate; resistance is 0.50 because challengers lobby for proportionality while some authorities push for stricter delivery. The three temporal series share one grid (t=0 is 2018 application, t=6 is 2024, t=9 and t=12 are projections), so every metric is authored at every examined point. suppression_requirement is authored because enforcement capacity itself changed over the interval, from a near-dormant docket to cross-border coordination and headline fines. fixing_cost is prohibitive because the fix (size-differentiated or capability-scaled duties) would have to pass a legislature in which the beneficiaries are heavily represented while the benefit is diffuse. Claim and metrics are deliberately not reconciled: tangled_rope is the structural claim, and the engine computes each seat's type from the authored structural data.
 *
 * PERSPECTIVAL GAP:
 *   From the incumbent's seat the erasure right is an ordinary operational requirement and a genuine protection for users. From the challenger's seat the same text is an unbounded engineering tax whose cost is highest exactly when the company is small. From the data subject's seat it is a right delivered most reliably by the firms that already dominate. From the authority's seat it is an under-resourced docket that depends on controller-produced documentation. The engine computes these divergences from power, exit options, and beneficiary or victim position; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   large_platform_incumbents and compliance_service_vendors are declared beneficiaries: the first collects barrier rent (a relative cost advantage plus standard-setting influence), the second collects direct spend. Their directionality sits near the beneficiary end, with incumbents holding arbitrage-grade options because they can shape standards, absorb fines, and route erasure through existing pipelines. startup_challengers and small_and_mid_size_enterprises are the targets: they pay, cannot set the standard, and face constrained exit because leaving the EU market is not a live option. data_subjects sit near symmetric: they receive a real protection but control neither its delivery nor its cost. data_protection_authorities and competition_authorities are administrative seats, neither beneficiaries nor victims.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested rather than dead: erasure is still not delivered evenly, so the mandate has not clearly outlived its function. If evidence showed the protective function was fully solved while the compliance filter persisted, founding_problem_status would be dead against disappearance_verdict world_rearranges, which is the mismatch the R5 consumer reads as a capture or zombie flag. Here the pair is contested x world_rearranges: no mismatch flag, and the moat claim is carried by the omega compliance_cost_causality rather than by a mandatrophy verdict. That is the honest structure: this reading claims a distributional function, not that the right is useless.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (competitive_moat_reading) of kernel article17_erasure_right; which structural element do the readings disagree about?',
    'Compare the sibling readings'' beneficiary and victim declarations and their extractiveness on the shared referent: the privacy_fundamental_reading locates the disagreement in who holds the right and what it limits; the censorship_mechanism_reading locates it in who can weaponize erasure against speech; this reading locates it in who bears the compliance cost.',
    'If the disagreement is located at the cost-bearer, the readings are distinct constraints over a shared text rather than competing descriptions of one constraint, and each should carry its own classification.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this story instantiates the competitive-moat reading of Article 17.').

omega_variable(
    sibling_reading_structural_delta,
    'What would the privacy_fundamental_reading or the censorship_mechanism_reading change structurally in this story?',
    'Re-author the same kernel under each sibling reading''s premises and compare: the fundamental reading re-declares data subjects as the primary beneficiary and controllers as payers, with suppression near zero; the censorship reading re-declares platforms and state or private requesters as the extractive pair and data subjects as instrumental.',
    'This reading''s moat claim survives only if incumbents'' compliance advantage is disproportionate to their size; if it is not, the sibling readings'' beneficiary structures describe the constraint better.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'What the sibling readings would change: beneficiary and victim structure and the location of extraction.').

omega_variable(
    compliance_cost_causality,
    'Does the erasure obligation actually raise challengers'' relative costs enough to affect entry, or is the asymmetry an ordinary scale effect present in any regulated domain?',
    'Measure per-request erasure cost as a fraction of revenue for challengers versus incumbents; compare entry and exit rates in erasure-heavy segments against segments with lighter data protection burden; use jurisdictions with differentiated SME duties as a comparison.',
    'If the asymmetry is a generic scale economy, the constraint is closer to a rope with incidental distributional effects; if disproportionate, the moat reading is supported and the tangled_rope/snare line moves.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compliance_cost_causality, empirical, 'Whether compliance cost asymmetry is causal for entry or incidental to scale.').

omega_variable(
    incumbent_net_cost,
    'Do incumbents net-benefit, given that they also carry the largest absolute compliance spend and the largest erasure-related fines?',
    'Compare incumbents'' erasure compliance spend plus fines against the barrier rents they capture (entry rates and margins in adjacent markets); interview compliance leads at both sizes.',
    'If incumbents net-pay, the beneficiary declaration is wrong and the constraint is better read as a rope or piton; if they net-collect barrier rents, the tangled_rope reading holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(incumbent_net_cost, empirical, 'Whether incumbents collect net barrier rents or net-pay for the regime.').

omega_variable(
    right_delivery_separability,
    'Is the data subject''s erasure protection separable from the compliance-cost filter?',
    'Natural experiment: jurisdictions or sectors with proportional obligations for small controllers, and the delivery quality of erasure to data subjects; compare confirmation and verifiability rates.',
    'If separable, the moat is extraction riding on a genuine coordination function; if inseparable, part of the measured cost is the price of real protection and the extraction figure should be read lower.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(right_delivery_separability, conceptual, 'Whether the protective and filtering functions of Article 17 can come apart.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article17_erasure_right__competitive_moat_reading, 0, 12).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(arti_tr_t0, article17_erasure_right__competitive_moat_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement_basis(arti_tr_t0, observed).
narrative_ontology:measurement(arti_tr_t3, article17_erasure_right__competitive_moat_reading, theater_ratio, 3, 0.27).
narrative_ontology:measurement_basis(arti_tr_t3, observed).
narrative_ontology:measurement(arti_tr_t6, article17_erasure_right__competitive_moat_reading, theater_ratio, 6, 0.33).
narrative_ontology:measurement_basis(arti_tr_t6, observed).
narrative_ontology:measurement(arti_tr_t9, article17_erasure_right__competitive_moat_reading, theater_ratio, 9, 0.37).
narrative_ontology:measurement_basis(arti_tr_t9, projected).
narrative_ontology:measurement(arti_tr_t12, article17_erasure_right__competitive_moat_reading, theater_ratio, 12, 0.4).
narrative_ontology:measurement_basis(arti_tr_t12, projected).

% Extraction over time
narrative_ontology:measurement(arti_be_t0, article17_erasure_right__competitive_moat_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement_basis(arti_be_t0, observed).
narrative_ontology:measurement(arti_be_t3, article17_erasure_right__competitive_moat_reading, base_extractiveness, 3, 0.49).
narrative_ontology:measurement_basis(arti_be_t3, observed).
narrative_ontology:measurement(arti_be_t6, article17_erasure_right__competitive_moat_reading, base_extractiveness, 6, 0.56).
narrative_ontology:measurement_basis(arti_be_t6, observed).
narrative_ontology:measurement(arti_be_t9, article17_erasure_right__competitive_moat_reading, base_extractiveness, 9, 0.6).
narrative_ontology:measurement_basis(arti_be_t9, projected).
narrative_ontology:measurement(arti_be_t12, article17_erasure_right__competitive_moat_reading, base_extractiveness, 12, 0.62).
narrative_ontology:measurement_basis(arti_be_t12, projected).

% Suppression requirement over time
narrative_ontology:measurement(arti_su_t0, article17_erasure_right__competitive_moat_reading, suppression_requirement, 0, 0.15).
narrative_ontology:measurement_basis(arti_su_t0, observed).
narrative_ontology:measurement(arti_su_t3, article17_erasure_right__competitive_moat_reading, suppression_requirement, 3, 0.22).
narrative_ontology:measurement_basis(arti_su_t3, observed).
narrative_ontology:measurement(arti_su_t6, article17_erasure_right__competitive_moat_reading, suppression_requirement, 6, 0.35).
narrative_ontology:measurement_basis(arti_su_t6, observed).
narrative_ontology:measurement(arti_su_t9, article17_erasure_right__competitive_moat_reading, suppression_requirement, 9, 0.45).
narrative_ontology:measurement_basis(arti_su_t9, projected).
narrative_ontology:measurement(arti_su_t12, article17_erasure_right__competitive_moat_reading, suppression_requirement, 12, 0.52).
narrative_ontology:measurement_basis(arti_su_t12, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article17_erasure_right__competitive_moat_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article17_erasure_right__competitive_moat_reading, article17_erasure_right__privacy_fundamental_reading).
narrative_ontology:affects_constraint(article17_erasure_right__competitive_moat_reading, article17_erasure_right__censorship_mechanism_reading).

% DUAL FORMULATION NOTE:
% The three stories share the Article 17 text as a kernel but instantiate different constraints: they declare different beneficiaries and victims and produce different extractiveness on the same referent. They are linked as a family, not merged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
