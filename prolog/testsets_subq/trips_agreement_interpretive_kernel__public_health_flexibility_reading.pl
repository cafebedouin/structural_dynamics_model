% ============================================================================
% CONSTRAINT STORY: trips_agreement_interpretive_kernel__public_health_flexibility_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_trips_agreement_interpretive_kernel__public_health_flexibility_reading, []).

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
 *   constraint_id: trips_agreement_interpretive_kernel__public_health_flexibility_reading
 *   human_readable: TRIPS Public-Health Flexibility Architecture (Compulsory Licensing and Parallel Imports)
 *   domain: international_trade_law/public_health/intellectual_property
 *
 * SUMMARY:
 *   The TRIPS Agreement sets a pharmaceutical patent minimum and, in Articles
 *   6, 8 and 31, writes flexibilities: members may adopt exhaustion regimes
 *   permitting parallel imports, may take measures to protect public health,
 *   and may authorize use without the patent holder's consent subject to
 *   conditions and remuneration. This story is the
 *   public_health_flexibility_reading of the
 *   trips_agreement_interpretive_kernel: it holds that those provisions are
 *   broad, substantive member rights that define the operative meaning of the
 *   text, reaffirmed by the 2001 Doha Declaration and operationalized by the
 *   Article 31bis mechanism. The standing arrangement under contest is the
 *   global pharmaceutical patent regime administered through TRIPS, assessed
 *   here from the seat of the parties who depend on the flexibilities. The
 *   family sibling is the strong_exclusivity_reading, which reads the same
 *   text as mandating high uniform protection with narrow exceptions; both
 *   readings are live in different parties' commitments and neither logically
 *   eliminates the other.
 *
 * KEY AGENTS:
 *   - pharmaceutical_patent_holders: primary payer (powerful/constrained) - bears the transfer of exclusivity rights
 *   - generic_manufacturers: primary beneficiary (organized/constrained) - receives manufacturing and export access under license
 *   - health_ministries: beneficiary and license administrator (institutional/constrained) - gains procurement leverage
 *   - patients_in_low_income_countries: excluded intended beneficiary (powerless/trapped) - no seat in negotiations or disputes
 *   - wto_dispute_panels: interpreter and enforcer (institutional/analytical) - adjudicates the kernel
 *   - innovator_country_governments: agenda setter (powerful/arbitrage) - advances the exclusivity reading across fora
 *   - civil_society_access_coalitions: excluded advocate (moderate/constrained) - documents the flexibility-practice gap
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(trips_agreement_interpretive_kernel__public_health_flexibility_reading, 0.58).
domain_priors:suppression_score(trips_agreement_interpretive_kernel__public_health_flexibility_reading, 0.5).
domain_priors:theater_ratio(trips_agreement_interpretive_kernel__public_health_flexibility_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__public_health_flexibility_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__public_health_flexibility_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__public_health_flexibility_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__public_health_flexibility_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(trips_agreement_interpretive_kernel__public_health_flexibility_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(trips_agreement_interpretive_kernel__public_health_flexibility_reading, tangled_rope).
narrative_ontology:human_readable(trips_agreement_interpretive_kernel__public_health_flexibility_reading, "TRIPS Public-Health Flexibility Architecture (Compulsory Licensing and Parallel Imports)").
narrative_ontology:topic_domain(trips_agreement_interpretive_kernel__public_health_flexibility_reading, "international_trade_law/public_health/intellectual_property").

domain_priors:requires_active_enforcement(trips_agreement_interpretive_kernel__public_health_flexibility_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(trips_agreement_interpretive_kernel__public_health_flexibility_reading, '5d2b9327-a6fc-4f0c-a3a2-12cd0d46df03').
narrative_ontology:cs_kernel_codification('5d2b9327-a6fc-4f0c-a3a2-12cd0d46df03', fixed_text).
narrative_ontology:cs_authority_grounding('5d2b9327-a6fc-4f0c-a3a2-12cd0d46df03', practice).
narrative_ontology:cs_interpretation_layer_present('5d2b9327-a6fc-4f0c-a3a2-12cd0d46df03').
narrative_ontology:cs_reading_relation('5d2b9327-a6fc-4f0c-a3a2-12cd0d46df03', trips_agreement_interpretive_kernel__strong_exclusivity_reading, coexists_with).
narrative_ontology:cs_axiom('5d2b9327-a6fc-4f0c-a3a2-12cd0d46df03', foundational, public_health_primacy_over_patent_maximalism).
narrative_ontology:cs_axiom_status(public_health_primacy_over_patent_maximalism, holdable).
narrative_ontology:cs_axiom_grounding('5d2b9327-a6fc-4f0c-a3a2-12cd0d46df03', public_health_primacy_over_patent_maximalism, deontological).
narrative_ontology:cs_axiom('5d2b9327-a6fc-4f0c-a3a2-12cd0d46df03', secondary, flexibilities_are_member_rights_not_grace_and_favor).
narrative_ontology:cs_axiom_status(flexibilities_are_member_rights_not_grace_and_favor, holdable).
narrative_ontology:cs_axiom_grounding('5d2b9327-a6fc-4f0c-a3a2-12cd0d46df03', flexibilities_are_member_rights_not_grace_and_favor, conventional).
narrative_ontology:cs_reference_frame('5d2b9327-a6fc-4f0c-a3a2-12cd0d46df03', public_health_primacy_baseline).
narrative_ontology:cs_drift_state('5d2b9327-a6fc-4f0c-a3a2-12cd0d46df03', post_covid_19_waiver_debate, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('5d2b9327-a6fc-4f0c-a3a2-12cd0d46df03', '').
narrative_ontology:cs_kernel_id(trips_agreement_interpretive_kernel__public_health_flexibility_reading, trips_agreement_interpretive_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(trips_agreement_interpretive_kernel__public_health_flexibility_reading, generic_manufacturers).
narrative_ontology:constraint_beneficiary(trips_agreement_interpretive_kernel__public_health_flexibility_reading, health_ministries).
narrative_ontology:constraint_victim(trips_agreement_interpretive_kernel__public_health_flexibility_reading, pharmaceutical_patent_holders).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(trips_agreement_interpretive_kernel__public_health_flexibility_reading, patients_in_low_income_countries).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold originator patents and marketing exclusivity over medicines across most member states. Under the flexibility architecture they face compulsory licenses, parallel imports and international price referencing, each of which erodes the exclusivity window their pricing depends on. They litigate, lobby trade ministries and negotiate bilateral agreements to narrow the flexibilities. They cannot leave the TRIPS system, but they can shift where products are launched and which markets they supply.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__public_health_flexibility_reading, pharmaceutical_patent_holders, payer,
    powerful, generational, constrained, global).

% Produce off-patent and licensed versions of essential medicines, concentrated in India, Brazil, China, Thailand and South Africa. They gain market access when a compulsory license or parallel import route opens without the originator's consent. They depend on regulatory approval, quality certification and export channels, and the same patents and border measures that open can close again.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__public_health_flexibility_reading, generic_manufacturers, beneficiary,
    organized, biographical, constrained, global).

% Run national medicine procurement and can issue compulsory licenses when the price of an essential medicine exceeds the health budget. They gain negotiating leverage from the credible threat of a license even when none is issued. Their latitude is bounded by trade ministries, WTO obligations, bilateral pressure and technical assistance, and issuing a license is politically and legally costly.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__public_health_flexibility_reading, health_ministries, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(trips_agreement_interpretive_kernel__public_health_flexibility_reading, health_ministries, agenda_setter).

% Need medicines priced above what their health systems can pay. They hold no vote in the TRIPS Council, no party status in disputes and no seat in license negotiations; their interest is carried by ministries and advocacy groups. If a license is issued they may gain access; if it is not, they pay the price or go without treatment.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__public_health_flexibility_reading, patients_in_low_income_countries, excluded,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(trips_agreement_interpretive_kernel__public_health_flexibility_reading, patients_in_low_income_countries, beneficiary).

% Hear member-state complaints about TRIPS compliance and interpret the text in reports adopted by the Dispute Settlement Body. They can find a compulsory license or a parallel import measure conforming or non-conforming. Their authority is itself contested: this reading holds panels must read the text in light of its object and purpose and the Doha Declaration, while other parties treat panel interpretation as an instrument to be constrained through appointment politics.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__public_health_flexibility_reading, wto_dispute_panels, agenda_setter,
    institutional, generational, analytical, global).

% Represent states where most pharmaceutical research is headquartered. They advance the exclusivity reading through dispute complaints, unilateral review processes and bilateral or regional agreements carrying data exclusivity, patent term extension and border measures. When one forum narrows their preferred reading they shift to another, which is why their exit is arbitrage rather than constrained.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__public_health_flexibility_reading, innovator_country_governments, agenda_setter,
    powerful, generational, arbitrage, global).

% Advocate for affordable medicines and document the gap between declared flexibilities and actual procurement practice. They attend some WTO sessions as observers and participate in national consultations, but hold no vote and are not parties to disputes. They would press for the broadest reading and for abandonment of TRIPS-plus enforcement.
narrative_ontology:constraint_stakeholder(trips_agreement_interpretive_kernel__public_health_flexibility_reading, civil_society_access_coalitions, excluded,
    moderate, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(trips_agreement_interpretive_kernel__public_health_flexibility_reading, generic_manufacturers).
narrative_ontology:fixing_cost_class(trips_agreement_interpretive_kernel__public_health_flexibility_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a lawful, bounded mechanism for a government to obtain or import a medicine when a patent holder blocks supply or prices it beyond the health budget, while preserving a royalty to the patent holder and a minimum global IP floor that avoids country-by-country renegotiation.
% TRANSFER_FUNCTION: Moves production and pricing rights from patent-holding firms to generic manufacturers and national procurement agencies: compulsory licenses transfer the right to make and sell in exchange for a royalty, and parallel imports move product across borders where the holder's own price differentials exist. The realized price reduction at the purchasing government is the main transfer.
% ABSENT_VOICES: Patients in low-income countries and access coalitions have no vote in the TRIPS Council, no party status in disputes and no seat at license negotiations; they would argue that the declared flexibilities are far broader than procurement practice delivers, and that TRIPS-plus obligations are negotiated in fora where they cannot contest them.
% DISAPPEARANCE_RATIONALE: If the flexibility architecture vanished overnight, compulsory licenses would be legally exposed, parallel imports would stop at the border, generic supply to low-income markets would contract, procurement budgets would be squeezed and patent-holder revenues would rise. Health ministries, generic exporters and procurement agencies would reorganize around voluntary licenses, tiered pricing and pooled purchasing.
% FOUNDING_PROBLEM: The extension of pharmaceutical product patents to countries with manufacturing capacity under TRIPS, combined with HIV/AIDS-era pricing that put essential medicines out of reach, created a direct conflict between the patent minimum and member states' public-health obligations. The flexibility provisions (Articles 6, 8 and 31) and the Doha Declaration were negotiated to reconcile that conflict.
% FOUNDING_PROBLEM_CORROBORATION: Health ministries, WHO-commissioned analyses (including the 2016 UN High-Level Panel on Access to Medicines), generic manufacturers and access coalitions attest the problem is live; the Doha ministerial record attests it officially from inside the WTO. Patent holders and innovator governments attest a different problem (insufficient returns to innovation) and dispute that flexibilities are the binding constraint. No corroboration for a 'solved' verdict comes from outside the benefiting parties.
narrative_ontology:disappearance_verdict(trips_agreement_interpretive_kernel__public_health_flexibility_reading, world_rearranges).
narrative_ontology:founding_problem_status(trips_agreement_interpretive_kernel__public_health_flexibility_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(trips_agreement_interpretive_kernel__public_health_flexibility_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(trips_agreement_interpretive_kernel__public_health_flexibility_reading, 'none', 1).
narrative_ontology:epsilon_provenance(trips_agreement_interpretive_kernel__public_health_flexibility_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(trips_agreement_interpretive_kernel__public_health_flexibility_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(trips_agreement_interpretive_kernel__public_health_flexibility_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(trips_agreement_interpretive_kernel__public_health_flexibility_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.58: the architecture demonstrably transfers production and pricing rights from patent holders to licensees and purchasers, but licenses remain relatively rare, royalties are paid, and enforcement around them is heavy, so the transfer is real without being maximal. Suppression is 0.50: pressure against issuing licenses (dispute threats, unilateral review, TRIPS-plus agreements, technical assistance) is substantial but not absolute, since several members have issued or credibly threatened licenses. Theater is 0.45: the gap between declared flexibility and exercised flexibility is the performative component. Accessibility collapse is 0.45: voluntary licenses, tiered pricing and pooled procurement remain available, so the constraint does not foreclose exit. Resistance is 0.65: the patent-holding industry and innovator governments actively contest the broad reading. The temporal series run on one shared grid of six points spanning roughly 1994-2024, with every tracked metric authored at every point. Claim and metrics are authored independently: the claim is tangled_rope while the metrics describe moderate extraction under heavy contestation. Receipt surface: gain_flow names generic manufacturers because the license-based manufacturing margin is the seat that demonstrably captures the transferred rights, while fiscal savings reach ministries and patients downstream, which is why an omega questions the capture. fixing_cost is prohibitive: removing the flexibilities would require reopening a text that low- and middle-income members, the Doha Declaration and the Article 31bis amendment have entrenched as a public-health safeguard, under a consensus rule.
 *
 * PERSPECTIVAL GAP:
 *   From the patent holder's seat the architecture is an uncompensated taking of exclusivity: it is administered by ministries who are also the buyers, the royalty is set below market, and licenses can be issued on grounds that are hard to litigate. From the health ministry's seat the same machinery is the only credible counterweight to a globally set monopoly price, and much of its value lies in the leverage it creates rather than the license itself. From the generic manufacturer's seat it is market access; from the patient's seat it is a promise administered by others. The engine computes these seats from role, power and exit: the patent holder is powerful with constrained exit and lands near the target end; the ministry is institutional with constrained exit; the patient is powerless, trapped and excluded.
 *
 * DIRECTIONALITY LOGIC:
 *   Pharmaceutical patent holders are declared victims and carry role payer: they bear the constraint's transfer, and their exit is constrained because they remain inside the TRIPS system while adjusting launch and supply decisions. Generic manufacturers and health ministries are declared beneficiaries: they gain the right to make or procure without consent. In the stakeholder array, patent holders hold powerful power with constrained exit, deriving near the target end; generic manufacturers hold organized power and ministries institutional power, both deriving nearer the beneficiary end. No directionality_overrides are authored: the beneficiary/victim declarations plus exit options already produce the right ordering, and an override keyed to a power atom would apply to every institutional seat at once (ministries, panels, innovator governments), falsely homogenizing them.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (access to essential medicines under a global patent minimum) is live, not dead, so the arrangement is not mandatrophic in the R5 sense: the status=live with verdict=world_rearranges pair is consistent and no capture flag should fire. The classification question is coordination versus extraction. Calling the flexibilities a snare would be wrong: they solve a real collective-action problem, since a country cannot credibly threaten a license without a legal basis, and the royalty preserves an innovation channel while voluntary licensing alternatives remain open. Calling them a pure rope would also be wrong: the architecture distributes costs asymmetrically, the royalty standard is vague, and it persists because members actively defend it against enforcement pressure, not because every participant gains. Tangled rope is the honest middle: coordination and asymmetric transfer through the same structure. The same reasoning prevents mislabeling the patent minimum itself as a pure mountain: it is a human-made legal constraint defended by identifiable parties.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This story is one reading of trips_agreement_interpretive_kernel (public_health_flexibility_reading): which structural elements would the sibling strong_exclusivity_reading change?',
    'Compare the sibling reading''s authored structure: whether it places pharmaceutical patent holders in the beneficiary set and generic manufacturers in the target set, and whether it treats the patent minimum itself or only flexibility breadth as contested.',
    'If the sibling differs only on flexibility breadth, the kernel is one constraint with a contested parameter; if it also differs on the patent minimum, the kernel decomposes into separate constraints and this story''s beneficiary/victim sets are reading-specific rather than kernel-wide.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Committer-frame omega: where this reading structurally diverges from its siblings.').

omega_variable(
    flexibility_breadth_empirical,
    'As a matter of treaty interpretation and member practice, are the compulsory licensing and parallel import flexibilities broad or narrow?',
    'Dispute settlement outcomes, the extent of Article 31bis use, the record of issued compulsory licenses and parallel import measures, and the interpretive weight of the Doha Declaration.',
    'If narrow in practice, this reading''s claim is aspirational and the operative arrangement sits closer to the strong exclusivity reading, raising effective extraction from patients.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(flexibility_breadth_empirical, empirical, 'Whether the text''s flexibilities are broad or narrow in operation.').

omega_variable(
    royalty_adequacy,
    'Is the remuneration paid under compulsory licenses compensation for innovation cost, or is it set below the value of the exclusivity transferred?',
    'Compare royalty rates set in issued licenses against R&D cost-recovery estimates and against the price reductions actually achieved.',
    'If below value, the extraction from patent holders is real and the tangled_rope reading is supported; if adequate, the constraint is closer to pure coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(royalty_adequacy, empirical, 'Whether compulsory-license royalties approximate the transferred exclusivity value.').

omega_variable(
    access_benefit_capture,
    'Do the price reductions from compulsory licensing and parallel imports reach patients, or are they captured by licensees and procurement intermediaries?',
    'Trace the price chain from licensee to procurement agency to patient across a sample of issued licenses.',
    'If captured upstream, the beneficiary set is misidentified: generic manufacturers capture the margin while patients remain payers, and the constraint computes as more extractive than claimed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(access_benefit_capture, empirical, 'Who actually receives the surplus released by the flexibilities.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the under-use of flexibilities driven by external pressure (retaliation threats, TRIPS-plus agreements, dispute risk) or by internalized caution in health and trade ministries?',
    'Post-pressure trajectory: if ministries decline to issue licenses even where no credible retaliation exists, the suppression is partly internalized through technical assistance, training and reputational framing.',
    'If internalized, effective suppression is higher than the structural measure and persists after external pressure is removed, shifting the constraint toward the snare end for the excluded seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'External versus internalized suppression of flexibility use.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(trips_agreement_interpretive_kernel__public_health_flexibility_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(trip_tr_t0, trips_agreement_interpretive_kernel__public_health_flexibility_reading, theater_ratio, 0, 0.28).
narrative_ontology:measurement(trip_tr_t6, trips_agreement_interpretive_kernel__public_health_flexibility_reading, theater_ratio, 6, 0.32).
narrative_ontology:measurement(trip_tr_t12, trips_agreement_interpretive_kernel__public_health_flexibility_reading, theater_ratio, 12, 0.36).
narrative_ontology:measurement(trip_tr_t18, trips_agreement_interpretive_kernel__public_health_flexibility_reading, theater_ratio, 18, 0.4).
narrative_ontology:measurement(trip_tr_t24, trips_agreement_interpretive_kernel__public_health_flexibility_reading, theater_ratio, 24, 0.43).
narrative_ontology:measurement(trip_tr_t30, trips_agreement_interpretive_kernel__public_health_flexibility_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(trip_be_t0, trips_agreement_interpretive_kernel__public_health_flexibility_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(trip_be_t6, trips_agreement_interpretive_kernel__public_health_flexibility_reading, base_extractiveness, 6, 0.45).
narrative_ontology:measurement(trip_be_t12, trips_agreement_interpretive_kernel__public_health_flexibility_reading, base_extractiveness, 12, 0.48).
narrative_ontology:measurement(trip_be_t18, trips_agreement_interpretive_kernel__public_health_flexibility_reading, base_extractiveness, 18, 0.52).
narrative_ontology:measurement(trip_be_t24, trips_agreement_interpretive_kernel__public_health_flexibility_reading, base_extractiveness, 24, 0.55).
narrative_ontology:measurement(trip_be_t30, trips_agreement_interpretive_kernel__public_health_flexibility_reading, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(trip_su_t0, trips_agreement_interpretive_kernel__public_health_flexibility_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement(trip_su_t6, trips_agreement_interpretive_kernel__public_health_flexibility_reading, suppression_requirement, 6, 0.37).
narrative_ontology:measurement(trip_su_t12, trips_agreement_interpretive_kernel__public_health_flexibility_reading, suppression_requirement, 12, 0.41).
narrative_ontology:measurement(trip_su_t18, trips_agreement_interpretive_kernel__public_health_flexibility_reading, suppression_requirement, 18, 0.44).
narrative_ontology:measurement(trip_su_t24, trips_agreement_interpretive_kernel__public_health_flexibility_reading, suppression_requirement, 24, 0.47).
narrative_ontology:measurement(trip_su_t30, trips_agreement_interpretive_kernel__public_health_flexibility_reading, suppression_requirement, 30, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(trips_agreement_interpretive_kernel__public_health_flexibility_reading, resource_allocation).
narrative_ontology:affects_constraint(trips_agreement_interpretive_kernel__public_health_flexibility_reading, trips_agreement_interpretive_kernel__strong_exclusivity_reading).

% DUAL FORMULATION NOTE:
% Constraint family from one kernel: trips_agreement_interpretive_kernel is read here as public_health_flexibility_reading and elsewhere as strong_exclusivity_reading. The two stories share the kernel text but differ in beneficiary/victim structure (generic manufacturers and health ministries versus patent holders), claimed type and metrics, so they are separate constraints linked by this edge rather than one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
