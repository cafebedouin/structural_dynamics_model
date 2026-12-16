% ============================================================================
% CONSTRAINT STORY: provincial_sovereignty_boundary__constitutional_subordination
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_provincial_sovereignty_boundary__constitutional_subordination, []).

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
 *   constraint_id: provincial_sovereignty_boundary__constitutional_subordination
 *   human_readable: Provincial Subordination to the Federal Constitution: Delegated Competence and Consented Exit
 *   domain: political_economy/federalism/resource_governance
 *
 * SUMMARY:
 *   The constitutional_subordination reading of the provincial sovereignty
 *   kernel holds that provinces are legal creatures of the Constitution Act,
 *   1867 (as amended), with no sovereignty antecedent to it, and that any
 *   exit requires federal consent and the constitutional amendment process.
 *   The standing arrangement under contest includes the federal spending
 *   power, equalization, carbon pricing, impact assessment, the Clarity Act
 *   and the residue of the disallowance power; on this reading these are
 *   legitimate exercises of federal authority, while the sibling readings
 *   (compact_federalism, resource_sovereignty_primacy) read the same
 *   instruments as extraction. This story is one reading only: it
 *   instantiates the constitutional_subordination constraint with its own
 *   epsilon, beneficiary/victim structure and type, and does not average over
 *   the other readings (Rule 1 of the committer frame). The metrics describe
 *   the arrangement's actual operation, not the reading's normative
 *   endorsement; the claimed type is what the structure is from the authoring
 *   seat, and it is authored independently of the metrics.
 *
 * KEY AGENTS:
 *   - federal_government: agenda setter and net authority holder (institutional/arbitrage)
 *   - provincial_governments: class-wide payer (powerful/constrained)
 *   - resource_producing_provinces: fiscal payer and loudest resister (powerful/constrained)
 *   - quebec_sovereignty_movement: exit-seeking payer (organized/constrained)
 *   - equalization_recipient_provinces: transfer beneficiary with secondary payer exposure (moderate/constrained)
 *   - first_nations: excluded consent-holder (organized/constrained)
 *   - supreme_court_of_canada: boundary adjudicator (institutional/arbitrage)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(provincial_sovereignty_boundary__constitutional_subordination, 0.65).
domain_priors:suppression_score(provincial_sovereignty_boundary__constitutional_subordination, 0.68).
domain_priors:theater_ratio(provincial_sovereignty_boundary__constitutional_subordination, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__constitutional_subordination, extractiveness, 0.65).
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__constitutional_subordination, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__constitutional_subordination, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__constitutional_subordination, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(provincial_sovereignty_boundary__constitutional_subordination, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(provincial_sovereignty_boundary__constitutional_subordination, tangled_rope).
narrative_ontology:human_readable(provincial_sovereignty_boundary__constitutional_subordination, "Provincial Subordination to the Federal Constitution: Delegated Competence and Consented Exit").
narrative_ontology:topic_domain(provincial_sovereignty_boundary__constitutional_subordination, "political_economy/federalism/resource_governance").

domain_priors:requires_active_enforcement(provincial_sovereignty_boundary__constitutional_subordination).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(provincial_sovereignty_boundary__constitutional_subordination, '8cd2ee69-3000-4ce5-8720-a4ba068ba1d2').
narrative_ontology:cs_kernel_codification('8cd2ee69-3000-4ce5-8720-a4ba068ba1d2', formalized).
narrative_ontology:cs_authority_grounding('8cd2ee69-3000-4ce5-8720-a4ba068ba1d2', lineage).
narrative_ontology:cs_interpretation_layer_present('8cd2ee69-3000-4ce5-8720-a4ba068ba1d2').
narrative_ontology:cs_reading_relation('8cd2ee69-3000-4ce5-8720-a4ba068ba1d2', provincial_sovereignty_boundary__compact_federalism, forecloses).
narrative_ontology:cs_reading_relation('8cd2ee69-3000-4ce5-8720-a4ba068ba1d2', provincial_sovereignty_boundary__resource_sovereignty_primacy, influences).
narrative_ontology:cs_axiom('8cd2ee69-3000-4ce5-8720-a4ba068ba1d2', foundational, provincial_personality_derives_from_constitution_act).
narrative_ontology:cs_axiom_status(provincial_personality_derives_from_constitution_act, holdable).
narrative_ontology:cs_axiom_grounding('8cd2ee69-3000-4ce5-8720-a4ba068ba1d2', provincial_personality_derives_from_constitution_act, conventional).
narrative_ontology:cs_axiom('8cd2ee69-3000-4ce5-8720-a4ba068ba1d2', foundational, federal_consent_required_for_exit).
narrative_ontology:cs_axiom_status(federal_consent_required_for_exit, holdable).
narrative_ontology:cs_axiom_grounding('8cd2ee69-3000-4ce5-8720-a4ba068ba1d2', federal_consent_required_for_exit, conventional).
narrative_ontology:cs_reference_frame('8cd2ee69-3000-4ce5-8720-a4ba068ba1d2', delegated_provincial_competence_framework).
narrative_ontology:cs_drift_state('8cd2ee69-3000-4ce5-8720-a4ba068ba1d2', post_clarity_act_and_carbon_pricing_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('8cd2ee69-3000-4ce5-8720-a4ba068ba1d2', '').
narrative_ontology:cs_kernel_id(provincial_sovereignty_boundary__constitutional_subordination, provincial_sovereignty_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(provincial_sovereignty_boundary__constitutional_subordination, federal_government).
narrative_ontology:constraint_beneficiary(provincial_sovereignty_boundary__constitutional_subordination, equalization_recipient_provinces).
narrative_ontology:constraint_victim(provincial_sovereignty_boundary__constitutional_subordination, provincial_governments).
narrative_ontology:constraint_victim(provincial_sovereignty_boundary__constitutional_subordination, resource_producing_provinces).
narrative_ontology:constraint_victim(provincial_sovereignty_boundary__constitutional_subordination, quebec_sovereignty_movement).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(provincial_sovereignty_boundary__constitutional_subordination, equalization_recipient_provinces).
narrative_ontology:constraint_vindicates(provincial_sovereignty_boundary__constitutional_subordination, constitutional_supremacy).
narrative_ontology:constraint_vindicates(provincial_sovereignty_boundary__constitutional_subordination, no_unilateral_secession).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the constitutional order from the centre: it sets equalization and transfer formulas, attaches conditions to health and social spending, prices carbon and conducts impact assessments, appoints the Governor General and the justices of the Supreme Court, and can legislate what counts as a clear secession question. It collects the authority the arrangement produces and the legitimacy of speaking for the whole. Its own costs are real but dispersed: transfers out, blame for regional alienation, and the burden of defending the order in court.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__constitutional_subordination, federal_government, agenda_setter,
    institutional, generational, arbitrage, national).

% Hold assigned legislative competence over hospitals, schools, resources, property and civil law, and administer substantial public services. Their jurisdiction is real but bounded: federal paramountcy, the spending power, the amendment formula and the exit veto can override or constrain it. Exit is constrained: a province can negotiate, hold a referendum, or pass autonomy statutes, but none of these produces exit without federal and judicial consent.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__constitutional_subordination, provincial_governments, payer,
    powerful, biographical, constrained, regional).

% Own natural resources under section 92A but see resource revenue exposed to federal carbon pricing, impact assessment, pipeline decisions and equalization's fiscal effects. They pay a share of the arrangement's extraction and mount the loudest constitutional resistance (Alberta's Sovereignty Act, 2022; Quebec's autonomy declarations; Saskatchewan litigation). Their exit is constrained: resource ownership does not translate into control over the federal instruments that price or delay development.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__constitutional_subordination, resource_producing_provinces, payer,
    powerful, biographical, constrained, regional).

% Seeks a mandate for Quebec independence through elections and referendums. The constitutional order treats secession as requiring federal consent and a constitutional amendment, so the movement can win power provincially but cannot exit. It bears the cost of a foreclosed exit and experiences the arrangement as alien rule, while the federal seat experiences it as a legitimate constitutional order. Its members are organized rather than powerless, but the exit is structurally blocked.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__constitutional_subordination, quebec_sovereignty_movement, payer,
    organized, generational, constrained, regional).

% Receive equalization and other federal transfers that sustain public services in provinces with weaker fiscal capacity. They benefit from the redistribution the constitutional order performs, but depend on federal decisions and are subject to conditions attached to the money. Their exit is constrained too: a recipient cannot easily refuse the transfers, and its fiscal balance changes with every federal formula revision.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__constitutional_subordination, equalization_recipient_provinces, beneficiary,
    moderate, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(provincial_sovereignty_boundary__constitutional_subordination, equalization_recipient_provinces, payer).

% Are outside the two-level sovereignty conversation. Section 35 rights bind both levels of government, but the federal-provincial division presumes Crown sovereignty that First Nations have never consented to. They bear the costs of resource development approved under both jurisdictions and hold no seat in the exit or amendment debates beyond litigation and political pressure. Their consent has not been sought for the constitutional architecture that assigns them to provincial or federal jurisdiction.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__constitutional_subordination, first_nations, excluded,
    organized, generational, constrained, national).

% Adjudicates the boundary. In Reference re Secession of Quebec (1998) it held there is no unilateral right to secede but a duty to negotiate after a clear question and a clear majority; in the Clarity Act era the federal parliament decides whether a question is clear. It applies both the federal and provincial principles embedded in the constitution, and its judgments define what counts as legitimate constitutional action for the other seats.
narrative_ontology:constraint_stakeholder(provincial_sovereignty_boundary__constitutional_subordination, supreme_court_of_canada, agenda_setter,
    institutional, generational, arbitrage, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(provincial_sovereignty_boundary__constitutional_subordination, federal_government).
narrative_ontology:fixing_cost_class(provincial_sovereignty_boundary__constitutional_subordination, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Operates the Canadian union: one currency and banking regulator, one external border and defence apparatus, interprovincial market access, equalization to stabilize fiscal disparities across regions, and a constitutional arbitration mechanism for jurisdictional conflict. The collective-action problem is real: ten provinces and a federal centre sharing one market and one Crown would otherwise duplicate tariffs, currencies and defence.
% TRANSFER_FUNCTION: Moves authority and fiscal capacity upward toward the federal centre and, via equalization, laterally toward have-not provinces: carbon pricing, environmental assessment and spending conditions are set federally, resource revenues are partly pooled and redistributed, and the terms of exit are placed in federal and judicial hands. Rhetorically it moves legitimacy downward (provincial autonomy, Canadian federalism); practically it moves authority upward.
% ABSENT_VOICES: First Nations would object that both the subordination and compact readings presume Crown sovereignty and that no Indigenous consent has been obtained; they are outside the two-level conversation although section 35 binds it. Territorial governments, which lack provincial status under sections 91 and 92, are also absent from the definition of what a province is.
% DISAPPEARANCE_RATIONALE: If constitutional subordination vanished overnight, provinces would claim independent legal personality: Quebec would face a unilateral secession path, Alberta and Saskatchewan would contest equalization and carbon pricing from a sovereign position, and the single market, currency and defence arrangements would need renegotiation. The federal centre's fiscal and regulatory machinery depends on provinces being creatures of the constitution rather than on their goodwill.
% FOUNDING_PROBLEM: How to unite the British North American colonies in one market and defence apparatus while preserving provincial legislatures (and French-Canadian civil law in Quebec) and avoiding the concentration of authority that had produced the 1837-38 rebellions. Sections 91 and 92 divided powers, and the federal disallowance power was meant to keep the provinces within bounds.
% FOUNDING_PROBLEM_CORROBORATION: Provincial governments, Quebec sovereigntists and resource-sector analysts outside the federal beneficiary set attest that the balance has shifted and that the original problem now concerns federal overreach; the federal government alone attests that the original problem is still live and requires central authority for climate policy and equalization. Constitutional historians and the Supreme Court corroborate that the founding structure contained both a federal and a provincial principle, which supports neither reading's preferred balance.
narrative_ontology:disappearance_verdict(provincial_sovereignty_boundary__constitutional_subordination, world_rearranges).
narrative_ontology:founding_problem_status(provincial_sovereignty_boundary__constitutional_subordination, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(provincial_sovereignty_boundary__constitutional_subordination, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(provincial_sovereignty_boundary__constitutional_subordination, 'none', 1).
narrative_ontology:epsilon_provenance(provincial_sovereignty_boundary__constitutional_subordination, 0.65, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(provincial_sovereignty_boundary__constitutional_subordination_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(provincial_sovereignty_boundary__constitutional_subordination, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(provincial_sovereignty_boundary__constitutional_subordination_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.65 at 2026) because the federal centre sets the terms of exit, resource pricing, assessment and transfers; suppression is higher (0.68) because persistence depends on courts, the Clarity Act and the amendment formula rather than on provincial consent. Theater is moderate-to-high (0.45) because federal-provincial conferences, consultation processes and collaborative-federalism language have grown while unilateral instruments continue to be used. The three tracked series share one time grid (1867, 1910, 1943, 1982, 1998, 2018, 2026) so that every metric is authored at every examined point; no metric is silently backfilled with its end-state value. The 2026 values are projections of the current trajectory, not observations. The claim (tangled_rope) and the metrics were authored independently: the structure contains both genuine coordination and asymmetric authority, and the engine may compute something else at particular seats.
 *
 * PERSPECTIVAL GAP:
 *   From the federal seat, the order is a coordination achievement: a single market, a common currency, redistribution and a workable arbitration of jurisdictions. From the resource-producing and sovereigntist seats, the same structure appears as enforced subordination: the province can legislate but not control its resource revenue, can hold a referendum but not exit, and can resist but not determine the constitutional terms. The Supreme Court sits between: it applies both principles and is structurally unable to give either a final victory. The engine computes each seat's type from power and exit data; the divergence is expected, not an inconsistency.
 *
 * DIRECTIONALITY LOGIC:
 *   The federal government is the structural beneficiary (collects authority, sets the rules; d near the beneficiary end). Provincial governments, resource-producing provinces and the Quebec sovereignty movement are the targets (bear costs, have constrained exit; d near the target end). Equalization recipients are beneficiaries of the transfers, which would derive d near 0, but they are also subordinate provinces subject to federal conditions: the declared override for the moderate power atom (d = 0.30) corrects for that dual position, which the beneficiary array alone cannot express. First Nations are excluded rather than coordinated, so their relationship is not captured by beneficiary/victim derivation; their exclusion is itself part of what the constraint does.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested. If the union's defence-and-market problem is now solved and the arrangement persists mainly because the federal centre captures authority, then the mandate has outlived its function; if climate coordination and equalization are live collective problems, the mandate is intact. The classification matters here: tangled_rope records that coordination and extraction run through the same structure, so the question cannot be settled by pointing at either function alone. The receipt surface (gain_flow = federal_government; fixing_cost = prohibitive) records that the gains concentrate at the centre while amendment is effectively unreachable, which is the structural signature of persistence beyond the point where the coordination function alone would require it. The R5 status is therefore contested rather than dead or live.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among readings of the provincial sovereignty kernel actually sit: in the origin of provincial authority (compact versus delegation), in the scope of provincial property rights, or in the terms of exit?',
    'Compare the sibling readings'' structural outputs (provincial_sovereignty_boundary__compact_federalism and provincial_sovereignty_boundary__resource_sovereignty_primacy): if their victims and beneficiaries differ mainly on exit terms, the disagreement is located at exit; if they differ on declared authority origin, it is located at the founding premise.',
    'If the disagreement is located at exit terms, this reading''s high suppression score is the contested quantity; if at origin, the extractiveness measure is contested and suppression is common ground.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading (constitutional_subordination) of kernel provincial_sovereignty_boundary; siblings: compact_federalism, resource_sovereignty_primacy. This omega records where the readings structurally diverge.').

omega_variable(
    inherent_vs_delegated_sovereignty_origin,
    'Do provinces hold any residual sovereignty from a pre-Confederation compact, or is all provincial authority delegated by the Constitution Act?',
    'Constitutional-historical analysis of the BNA Act drafting record and of the Secession Reference''s statement that the Constitution is neither pure compact nor pure delegation; archival review of provincial residual-power claims.',
    'A finding of residual sovereignty would move this reading toward the compact sibling and lower the measured suppression; complete delegation would confirm the reading and raise the extractiveness estimate.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(inherent_vs_delegated_sovereignty_origin, empirical, 'Origin of provincial authority: compact or delegation.').

omega_variable(
    consent_veto_or_negotiation_duty,
    'Does exit requiring federal consent operate as an absolute federal veto, or as a duty to negotiate once a clear question and clear majority exist?',
    'Track the Reference re Secession of Quebec (1998) and Clarity Act (2000) jurisprudence: whether a negotiated exit has ever been operationalized, or remains declaratory.',
    'If a duty to negotiate is enforceable, suppression is lower than authored and the constraint is a coordination mechanism with a negotiation channel; if consent is unreviewable, suppression stands and exit is effectively foreclosed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_veto_or_negotiation_duty, conceptual, 'Whether federal consent is a veto or a negotiation obligation.').

omega_variable(
    equalization_net_incidence,
    'Who net pays and who net receives through equalization plus federal spending, and how much of the constitutional order''s extraction is fiscal redistribution rather than authority capture?',
    'Decompose federal transfers (equalization, health and social transfers, per-capita programs, procurement) by province and compare with provincial net contributions.',
    'If resource-producing provinces are net payers, their victim position is fiscal and the extractiveness estimate is supported; if the flows are approximately neutral, the extraction is primarily authority-based and a different victim set applies.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(equalization_net_incidence, empirical, 'Fiscal incidence of equalization and federal transfers.').

omega_variable(
    indigenous_sovereignty_exclusion,
    'Is the federal-provincial binary itself the extraction mechanism, in that both readings presume Crown sovereignty and exclude Indigenous consent?',
    'Compare section 35 jurisprudence and UNDRIP implementation against both federal and provincial assertions of sovereignty.',
    'If the binary is the mechanism, this reading''s beneficiary/victim structure is incomplete and the First Nations seat should be reclassified from excluded to payer.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(indigenous_sovereignty_exclusion, conceptual, 'Whether Indigenous sovereignty is excluded by the binary framing.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(provincial_sovereignty_boundary__constitutional_subordination, 1867, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(prov_tr_t1867, provincial_sovereignty_boundary__constitutional_subordination, theater_ratio, 1867, 0.08).
narrative_ontology:measurement(prov_tr_t1910, provincial_sovereignty_boundary__constitutional_subordination, theater_ratio, 1910, 0.12).
narrative_ontology:measurement(prov_tr_t1943, provincial_sovereignty_boundary__constitutional_subordination, theater_ratio, 1943, 0.16).
narrative_ontology:measurement(prov_tr_t1982, provincial_sovereignty_boundary__constitutional_subordination, theater_ratio, 1982, 0.24).
narrative_ontology:measurement(prov_tr_t1998, provincial_sovereignty_boundary__constitutional_subordination, theater_ratio, 1998, 0.3).
narrative_ontology:measurement(prov_tr_t2018, provincial_sovereignty_boundary__constitutional_subordination, theater_ratio, 2018, 0.4).
narrative_ontology:measurement(prov_tr_t2026, provincial_sovereignty_boundary__constitutional_subordination, theater_ratio, 2026, 0.45).

% Extraction over time
narrative_ontology:measurement(prov_be_t1867, provincial_sovereignty_boundary__constitutional_subordination, base_extractiveness, 1867, 0.42).
narrative_ontology:measurement(prov_be_t1910, provincial_sovereignty_boundary__constitutional_subordination, base_extractiveness, 1910, 0.46).
narrative_ontology:measurement(prov_be_t1943, provincial_sovereignty_boundary__constitutional_subordination, base_extractiveness, 1943, 0.52).
narrative_ontology:measurement(prov_be_t1982, provincial_sovereignty_boundary__constitutional_subordination, base_extractiveness, 1982, 0.56).
narrative_ontology:measurement(prov_be_t1998, provincial_sovereignty_boundary__constitutional_subordination, base_extractiveness, 1998, 0.58).
narrative_ontology:measurement(prov_be_t2018, provincial_sovereignty_boundary__constitutional_subordination, base_extractiveness, 2018, 0.63).
narrative_ontology:measurement(prov_be_t2026, provincial_sovereignty_boundary__constitutional_subordination, base_extractiveness, 2026, 0.65).

% Suppression requirement over time
narrative_ontology:measurement(prov_su_t1867, provincial_sovereignty_boundary__constitutional_subordination, suppression_requirement, 1867, 0.35).
narrative_ontology:measurement(prov_su_t1910, provincial_sovereignty_boundary__constitutional_subordination, suppression_requirement, 1910, 0.4).
narrative_ontology:measurement(prov_su_t1943, provincial_sovereignty_boundary__constitutional_subordination, suppression_requirement, 1943, 0.45).
narrative_ontology:measurement(prov_su_t1982, provincial_sovereignty_boundary__constitutional_subordination, suppression_requirement, 1982, 0.52).
narrative_ontology:measurement(prov_su_t1998, provincial_sovereignty_boundary__constitutional_subordination, suppression_requirement, 1998, 0.6).
narrative_ontology:measurement(prov_su_t2018, provincial_sovereignty_boundary__constitutional_subordination, suppression_requirement, 2018, 0.65).
narrative_ontology:measurement(prov_su_t2026, provincial_sovereignty_boundary__constitutional_subordination, suppression_requirement, 2026, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(provincial_sovereignty_boundary__constitutional_subordination, enforcement_mechanism).
narrative_ontology:affects_constraint(provincial_sovereignty_boundary__constitutional_subordination, provincial_sovereignty_boundary__compact_federalism).
narrative_ontology:affects_constraint(provincial_sovereignty_boundary__constitutional_subordination, provincial_sovereignty_boundary__resource_sovereignty_primacy).

% DUAL FORMULATION NOTE:
% Constraint family for kernel provincial_sovereignty_boundary: the same constitutional text is read as a compact (compact_federalism), as delegated creaturehood (this reading), and as resource-territorial sovereignty (resource_sovereignty_primacy). Each reading has its own epsilon, victim/beneficiary structure and type; they are linked, not merged, per the epsilon-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(provincial_sovereignty_boundary__constitutional_subordination, moderate, 0.3).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
