% ============================================================================
% CONSTRAINT STORY: reformation_event_boundary__composite_overdetermination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_reformation_event_boundary__composite_overdetermination_reading, []).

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
 *   constraint_id: reformation_event_boundary__composite_overdetermination_reading
 *   human_readable: The Reformation Event Boundary as an Institutionalized Periodization (Composite Overdetermination Reading)
 *   domain: historical/epistemological/religious
 *
 * SUMMARY:
 *   The Reformation event boundary is the institutionalized periodization
 *   that makes 'the Reformation' a single named epoch with a start (1517), a
 *   legal settlement (Augsburg 1555, Westphalia 1648), and an authorized cast
 *   of agents. This story is ONE READING of that kernel: the
 *   composite-overdetermination reading, which holds that the event was
 *   composed of several commitment-system patterns operating in parallel
 *   rather than in sequence - a doctrinal innovation, an institutional
 *   collapse, a political realignment, and a denominational proliferation -
 *   and that no single driver or periodization scheme captures it. The
 *   reading does not deny that the theological strand was real or that
 *   princes profited; it denies that either strand is the event. Per the
 *   epsilon-invariance principle the sibling readings
 *   (theological_climb_reading, political_swap_reading) are separate
 *   constraints with their own epsilon; this file authors only this reading's
 *   referent - the standing arrangement under contest, namely the event
 *   boundary as institutionalized - and its own beneficiary and victim set.
 *   The sets shift depending on which sub-event is foregrounded, and that
 *   variability is recorded in the omegas rather than averaged into one set.
 *
 * KEY AGENTS:
 *   - princely_territorial_states: Primary agenda-setter and beneficiary (institutional/arbitrage) - administer the settlement and collect the transferred property
 *   - magisterial_church_establishments: Beneficiary (organized/constrained) - hold tithes and legal monopoly under princely enforcement
 *   - tridentine_reform_orders: Beneficiary (organized/mobile) - gain capacity from the same crisis that dispossessed older Catholic bodies
 *   - peasant_commoners: Primary target (powerless/trapped) - bear dues, requisitions, and the costs of the war that settled the boundary
 *   - radical_reformers: Target (powerless/trapped) - excluded from the settlement's terms and persecuted by all confessions
 *   - dissolved_monastic_communities: Target (moderate/constrained) - dispossessed or absorbed by the transfer
 *   - papal_curia: Dual-positioned (institutional/constrained) - pays in jurisdiction and revenue, collects in post-Tridentine centralization
 *   - jewish_communities: Excluded (powerless/trapped) - outside both settlements' terms
 *   - historians_of_the_reformation: Analytical observer (analytical/analytical) - track different completion points by sub-discipline
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(reformation_event_boundary__composite_overdetermination_reading, 0.61).
domain_priors:suppression_score(reformation_event_boundary__composite_overdetermination_reading, 0.52).
domain_priors:theater_ratio(reformation_event_boundary__composite_overdetermination_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(reformation_event_boundary__composite_overdetermination_reading, extractiveness, 0.61).
narrative_ontology:constraint_metric(reformation_event_boundary__composite_overdetermination_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(reformation_event_boundary__composite_overdetermination_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(reformation_event_boundary__composite_overdetermination_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(reformation_event_boundary__composite_overdetermination_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(reformation_event_boundary__composite_overdetermination_reading, tangled_rope).
narrative_ontology:human_readable(reformation_event_boundary__composite_overdetermination_reading, "The Reformation Event Boundary as an Institutionalized Periodization (Composite Overdetermination Reading)").
narrative_ontology:topic_domain(reformation_event_boundary__composite_overdetermination_reading, "historical/epistemological/religious").

domain_priors:requires_active_enforcement(reformation_event_boundary__composite_overdetermination_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(reformation_event_boundary__composite_overdetermination_reading, 'c800b565-95d3-42cc-97ce-233103be4512').
narrative_ontology:cs_kernel_codification('c800b565-95d3-42cc-97ce-233103be4512', distributed).
narrative_ontology:cs_authority_grounding('c800b565-95d3-42cc-97ce-233103be4512', distributed).
narrative_ontology:cs_reading_relation('c800b565-95d3-42cc-97ce-233103be4512', reformation_event_boundary__theological_climb_reading, coexists_with).
narrative_ontology:cs_reading_relation('c800b565-95d3-42cc-97ce-233103be4512', reformation_event_boundary__political_swap_reading, coexists_with).
narrative_ontology:cs_axiom('c800b565-95d3-42cc-97ce-233103be4512', foundational, no_single_causal_driver_suffices).
narrative_ontology:cs_axiom_status(no_single_causal_driver_suffices, holdable).
narrative_ontology:cs_axiom_grounding('c800b565-95d3-42cc-97ce-233103be4512', no_single_causal_driver_suffices, empirically_contingent).
narrative_ontology:cs_axiom('c800b565-95d3-42cc-97ce-233103be4512', secondary, event_boundary_tracks_foregrounded_sub_event).
narrative_ontology:cs_axiom_status(event_boundary_tracks_foregrounded_sub_event, holdable).
narrative_ontology:cs_axiom_grounding('c800b565-95d3-42cc-97ce-233103be4512', event_boundary_tracks_foregrounded_sub_event, conventional).
narrative_ontology:cs_reference_frame('c800b565-95d3-42cc-97ce-233103be4512', reformation_as_composite_event).
narrative_ontology:cs_drift_state('c800b565-95d3-42cc-97ce-233103be4512', contemporary_historiography, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('c800b565-95d3-42cc-97ce-233103be4512', '').
narrative_ontology:cs_kernel_id(reformation_event_boundary__composite_overdetermination_reading, reformation_event_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(reformation_event_boundary__composite_overdetermination_reading, princely_territorial_states).
narrative_ontology:constraint_beneficiary(reformation_event_boundary__composite_overdetermination_reading, magisterial_church_establishments).
narrative_ontology:constraint_beneficiary(reformation_event_boundary__composite_overdetermination_reading, tridentine_reform_orders).
narrative_ontology:constraint_victim(reformation_event_boundary__composite_overdetermination_reading, peasant_commoners).
narrative_ontology:constraint_victim(reformation_event_boundary__composite_overdetermination_reading, radical_reformers).
narrative_ontology:constraint_victim(reformation_event_boundary__composite_overdetermination_reading, dissolved_monastic_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(reformation_event_boundary__composite_overdetermination_reading, papal_curia).
narrative_ontology:constraint_victim(reformation_event_boundary__composite_overdetermination_reading, papal_curia).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Take over episcopal administration, secularize monastic lands, and set the confession of their subjects within their territories. They collect the transferred property and the loyalty that a state church provides. Their exit is genuinely open at the margin: they can and do change confession when the political balance shifts, so their commitment to any one settlement is conditional.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__composite_overdetermination_reading, princely_territorial_states, agenda_setter,
    institutional, generational, arbitrage, regional).
narrative_ontology:stakeholder_secondary_role(reformation_event_boundary__composite_overdetermination_reading, princely_territorial_states, beneficiary).

% Receive tithes, pastoral appointments, and a legal monopoly in each territory. Their authority rests on the prince's enforcement rather than on voluntary adherence alone, so leaving the settlement is not a free option for them even when they disagree with the prince.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__composite_overdetermination_reading, magisterial_church_establishments, beneficiary,
    organized, generational, constrained, regional).

% New and reformed orders, and a reorganized papacy, gain capacity from the same crisis that dissolved the monasteries and broke papal monopoly. They collect revenues and jurisdiction that older institutions lose, which is why the same event that harms one Catholic body strengthens another.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__composite_overdetermination_reading, tridentine_reform_orders, beneficiary,
    organized, generational, mobile, global).

% The 1524-25 uprising is suppressed by princely armies with Luther's endorsement. Afterward they pay tithes and confessional dues to whichever church their ruler installs, and they bear the requisitions and war costs that settled the boundary. Leaving is not possible: their land, labor, and obligations are bound to the territory.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__composite_overdetermination_reading, peasant_commoners, payer,
    powerless, biographical, trapped, local).

% Reject infant baptism and magisterial control; they are executed or expelled by Protestant and Catholic authorities alike, and the settlement's peace excludes them from its terms. Their exit is closed by the same enforcement that makes the settlement work.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__composite_overdetermination_reading, radical_reformers, payer,
    powerless, biographical, trapped, regional).

% Their houses, lands, and revenues pass to princes and cities; members are pensioned, expelled, or absorbed into the new churches. The event that freed some from vows also dispossessed them, and they have little power to determine which of the two they receive.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__composite_overdetermination_reading, dissolved_monastic_communities, payer,
    moderate, biographical, constrained, local).

% Loses revenues and jurisdiction wherever territory breaks away, then gains a more centralized and disciplined church apparatus from the response. Which face it shows depends on the sub-event: in the fiscal and jurisdictional record it pays, in the institutional record after Trent it collects.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__composite_overdetermination_reading, papal_curia, payer,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(reformation_event_boundary__composite_overdetermination_reading, papal_curia, beneficiary).

% Expelled, ghettoized, and subjected to polemic from both reform and counter-reform. Neither settlement admits them to its terms, and they are not party to the boundary that reorganizes the societies they live in.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__composite_overdetermination_reading, jewish_communities, excluded,
    powerless, biographical, trapped, regional).

% Periodize the event and argue over its completion point; different sub-disciplines track different endings (theology around 1555, politics around 1648, confessionalization around 1700). They neither collect from nor pay the settlement, though their work is organized by where they place the boundary.
narrative_ontology:constraint_stakeholder(reformation_event_boundary__composite_overdetermination_reading, historians_of_the_reformation, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(reformation_event_boundary__composite_overdetermination_reading, princely_territorial_states).
narrative_ontology:fixing_cost_class(reformation_event_boundary__composite_overdetermination_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Marks an epoch boundary that lets distinct communities - confessional churches, territorial states, universities, archives - share a timeline and a vocabulary for legal and historical ordering. The post-1555 settlement also coordinated coexistence among armed confessions inside the Empire, and the boundary coordinates who must be negotiated with and on what terms.
% TRANSFER_FUNCTION: Moves ecclesiastical property, tithes, jurisdiction, and legal status from monastic and papal institutions to princes, cities, and new church bodies, and moves the costs of that transfer onto peasants, radicals, and dissolved communities. It also moves interpretive authority over the event from the church to the state and the academy.
% ABSENT_VOICES: Anabaptists, peasants, monastic communities, and Jews would contest the settlement's terms; they were executed, defeated, dispossessed, or expelled before the boundary was written, and the surviving record is largely produced by the parties who won the settlement.
% DISAPPEARANCE_RATIONALE: Periodization, confessional identity, church-state law, and a large academic field would reorganize if the boundary vanished. The underlying disputes would persist, but the legal and historiographical arrangements built on the event's unity - archives, curricula, establishment law, ecumenical negotiation - would not.
% FOUNDING_PROBLEM: Latin Christendom's legitimacy crisis: papal fiscal claims and indulgence sales, fragmented jurisdiction between pope, emperor, and princes, and no legal framework for religious plurality within the Empire.
% FOUNDING_PROBLEM_CORROBORATION: Territorial states and magisterial churches attest that the problem was solved by the settlement. Radical reformers, peasants, and Jews attest that it was solved only for the parties holding power. Professional historiography attests that there were several founding problems with different fates, and that the composite reading is itself a product of that unresolved question. No single attestation is unanimous.
narrative_ontology:disappearance_verdict(reformation_event_boundary__composite_overdetermination_reading, world_rearranges).
narrative_ontology:founding_problem_status(reformation_event_boundary__composite_overdetermination_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(reformation_event_boundary__composite_overdetermination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(reformation_event_boundary__composite_overdetermination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(reformation_event_boundary__composite_overdetermination_reading, 0.61, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(reformation_event_boundary__composite_overdetermination_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(reformation_event_boundary__composite_overdetermination_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(reformation_event_boundary__composite_overdetermination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.61) tracks the boundary's material operation rather than its theological content: the same boundary that named a spiritual renewal also legitimated the transfer of monastic and episcopal property to territorial states and the imposition of confessional obligation on subjects. Suppression (0.52) is the current legal-institutional residue of a much sharper historical coercion; the series peaks near 0.64 in the confessional age and declines after the settlement and secularization. It is authored as a raw structural property and is not scaled by scope. Theater ratio (0.38) is moderate: the boundary does real classificatory work (archives, curricula, legal dates, church order), but a substantial share of its maintenance is commemorative performance of an event whose operative cause is no longer any single thing. Accessibility collapse (0.45) is middling because competing periodizations remain available to specialists and only weakly available in public or confessional memory. Resistance (0.58) is real: radical, peasant, Jewish, and later secular voices contest both the boundary and the settlement it marks. The three temporal series share one grid (0, 20, 40, 60, 80, 100), so no metric is sampled at a time point where another was not authored.
 *
 * PERSPECTIVAL GAP:
 *   From the princely seat the boundary is a settlement that ended a war and organized coexistence; from the monastic or peasant seat it is a transfer of property and obligation enforced by those same princes; from the curial seat it is loss in one ledger and consolidation in another; from the historian's seat it is an object whose unity is itself disputed. The engine computes these seats separately from the structural data. The composite reading predicts that the divergence will be irreducible rather than resolvable by identifying the true sub-event, because each seat experiences a different sub-event as the whole event.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats the boundary's transfer actually reached: territorial princes (jurisdiction and lands), magisterial church establishments (tithes and monopoly), and reformed Catholic orders (institutional capacity from the same crisis). Victims are the seats that bore the settlement's costs: peasants, radical reformers, and dissolved monastic communities. The papal curia is authored as payer with a beneficiary secondary role because its position genuinely varies by sub-event - it lost revenues and jurisdiction in territories that broke away and gained a more centralized apparatus afterward. No directionality override is declared: an override is keyed to a power atom, and the curia shares 'institutional' with the princely states whose d is near the beneficiary end. An override would flatten exactly the variability this reading exists to record, so the structural declarations are left to speak and the ambiguity is carried in the curia's situation and in the sub-event omega. The historians' seat is analytical: neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - a legitimacy crisis of Latin Christendom with several components - is contested in status. If the settlement's mandate is dead, if confessional uniformity no longer solves any live coordination problem, then the boundary persists as a commemorative and archival arrangement, which reads toward a degraded inertial classification. If the mandate is live, if the legal framework for plurality among comprehensive doctrines is still exactly what the settlement invented, then the arrangement remains genuine coordination with asymmetric cost attached. The story leaves the status contested because the two readings differ on which sub-event defines the completion point, and that difference is not resolvable from within either reading.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading of the kernel ''reformation_event_boundary''; what would the sibling readings change structurally, and where is the disagreement located?',
    'Compare the three readings'' authored event boundaries and beneficiary/victim sets. If theological_climb_reading places completion at 1555 and political_swap_reading at 1648, the disagreement is located in the completion point and in which seat is counted as primary beneficiary.',
    'If the disagreement is only about emphasis, the readings converge and this composite reading is a meta-description. If the completion points differ structurally, the readings are genuinely distinct constraints with different victim sets and different epsilon values.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Kernel reading commitment: composite vs theological climb vs political swap.').

omega_variable(
    sub_event_foregrounding,
    'Which sub-event - doctrinal innovation, institutional collapse, political realignment, or denominational proliferation - is foregrounded, and does that choice determine who counts as beneficiary and victim?',
    'Require an explicit methodological statement in each study and re-derive the beneficiary/victim set under each foregrounding, then compare the four sets.',
    'Foregrounding the political sub-event makes princes beneficiaries and the curia payers; foregrounding the doctrinal sub-event makes magisterial churches beneficiaries and radicals payers. The composite reading asserts that all four sets are simultaneously true of the same event, which is why no single set is authored as the whole.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sub_event_foregrounding, conceptual, 'Whether the foregrounded sub-event determines the beneficiary/victim set.').

omega_variable(
    periodization_completion_point,
    'Where does the event end - 1517, 1555, 1648, 1700, or later?',
    'Track which institutions are still changing at each candidate endpoint. If a distinct mechanism is still operating after each candidate, no single endpoint is the boundary.',
    'A late completion point raises measured extractiveness (settlement enforcement continues) and lengthens the suppression series. An early one lowers both and reclassifies the post-1555 confessional state as a different constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(periodization_completion_point, empirical, 'The contested terminal point of the event.').

omega_variable(
    overdetermination_vs_evidential_asymmetry,
    'Is the overdetermination a structural feature of the event, or an artifact of an archive produced mostly by the victors?',
    'Compare against records produced outside the settlement - Anabaptist, peasant, monastic, Jewish, and Catholic sources - and test whether the multiplicity of drivers survives when the archive is reweighted.',
    'If the multiplicity is an archival artifact, this reading collapses into a version of whichever sibling reading the surviving record favors. If it survives reweighting, the composite reading is the correct structural description.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(overdetermination_vs_evidential_asymmetry, empirical, 'Whether overdetermination is structural or an archive effect.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(reformation_event_boundary__composite_overdetermination_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(refo_tr_t0, reformation_event_boundary__composite_overdetermination_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(refo_tr_t20, reformation_event_boundary__composite_overdetermination_reading, theater_ratio, 20, 0.2).
narrative_ontology:measurement(refo_tr_t40, reformation_event_boundary__composite_overdetermination_reading, theater_ratio, 40, 0.31).
narrative_ontology:measurement(refo_tr_t60, reformation_event_boundary__composite_overdetermination_reading, theater_ratio, 60, 0.39).
narrative_ontology:measurement(refo_tr_t80, reformation_event_boundary__composite_overdetermination_reading, theater_ratio, 80, 0.38).
narrative_ontology:measurement(refo_tr_t100, reformation_event_boundary__composite_overdetermination_reading, theater_ratio, 100, 0.38).

% Extraction over time
narrative_ontology:measurement(refo_be_t0, reformation_event_boundary__composite_overdetermination_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(refo_be_t20, reformation_event_boundary__composite_overdetermination_reading, base_extractiveness, 20, 0.47).
narrative_ontology:measurement(refo_be_t40, reformation_event_boundary__composite_overdetermination_reading, base_extractiveness, 40, 0.6).
narrative_ontology:measurement(refo_be_t60, reformation_event_boundary__composite_overdetermination_reading, base_extractiveness, 60, 0.67).
narrative_ontology:measurement(refo_be_t80, reformation_event_boundary__composite_overdetermination_reading, base_extractiveness, 80, 0.64).
narrative_ontology:measurement(refo_be_t100, reformation_event_boundary__composite_overdetermination_reading, base_extractiveness, 100, 0.61).

% Suppression requirement over time
narrative_ontology:measurement(refo_su_t0, reformation_event_boundary__composite_overdetermination_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(refo_su_t20, reformation_event_boundary__composite_overdetermination_reading, suppression_requirement, 20, 0.38).
narrative_ontology:measurement(refo_su_t40, reformation_event_boundary__composite_overdetermination_reading, suppression_requirement, 40, 0.58).
narrative_ontology:measurement(refo_su_t60, reformation_event_boundary__composite_overdetermination_reading, suppression_requirement, 60, 0.64).
narrative_ontology:measurement(refo_su_t80, reformation_event_boundary__composite_overdetermination_reading, suppression_requirement, 80, 0.55).
narrative_ontology:measurement(refo_su_t100, reformation_event_boundary__composite_overdetermination_reading, suppression_requirement, 100, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(reformation_event_boundary__composite_overdetermination_reading, identity_coordination).
narrative_ontology:affects_constraint(reformation_event_boundary__composite_overdetermination_reading, reformation_event_boundary__theological_climb_reading).
narrative_ontology:affects_constraint(reformation_event_boundary__composite_overdetermination_reading, reformation_event_boundary__political_swap_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposed by the epsilon-invariance principle: the single colloquial label 'the Reformation' covers structurally distinct claims about the event's driver, boundary, and completion point. Each reading carries its own epsilon and its own beneficiary/victim set; none is an angle on another. This reading is the multi-pattern one and is linked to both single-driver siblings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
