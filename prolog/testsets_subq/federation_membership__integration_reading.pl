% ============================================================================
% CONSTRAINT STORY: federation_membership__integration_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_federation_membership__integration_reading, []).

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
 *   constraint_id: federation_membership__integration_reading
 *   human_readable: Federation Membership as Irreversible Integration with Constitutional Free Movement
 *   domain: political_economy/federalism/migration
 *
 * SUMMARY:
 *   Federation membership is the standing arrangement by which a group of
 *   states pools authority in supranational institutions and constitutes a
 *   single area in which citizens may reside and work across internal
 *   borders. This story reads that arrangement as irreversible integration:
 *   the supranational authority is legitimate in its own right rather than a
 *   revocable delegation, and free movement is a constitutional right of
 *   citizens rather than a concession that receiving states may withdraw. On
 *   that reading the internal border is not a policy variable, and the costs
 *   that mobility imposes on host labor markets, housing systems, and
 *   emigration regions are to be met with redistribution and adjustment
 *   rather than exclusion. The metrics describe what the arrangement does: it
 *   coordinates a continental market and legal order, and it concentrates
 *   real, non-refusable costs on immobile workers, host municipalities,
 *   sending regions, and third-country nationals who bear the external border
 *   without holding the internal right.
 *
 * KEY AGENTS:
 *   - supranational_federation_authority: agenda setter and institutional collector (institutional/constrained) â administers and adjudicates the integration order
 *   - member_state_governments: agenda setters and net collectors (organized/constrained) â pooled border authority, retained council power
 *   - mobile_citizens: primary holder of the mobility right (moderate/mobile) â capture wage and opportunity gains
 *   - employer_firms: collector (powerful/arbitrage) â capture labor-supply and market-scale gains
 *   - immobile_local_workers: primary bearer (moderate/constrained) â absorb wage and housing competition with no border option
 *   - host_city_governments: bearer (organized/constrained) â absorb housing, schooling, and infrastructure load without admission competence
 *   - sending_region_residents: bearer (powerless/trapped) â lose human capital and demographic viability
 *   - third_country_nationals: bearer and excluded (powerless/trapped) â face the external border without the internal right
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(federation_membership__integration_reading, 0.7).
domain_priors:suppression_score(federation_membership__integration_reading, 0.72).
domain_priors:theater_ratio(federation_membership__integration_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(federation_membership__integration_reading, extractiveness, 0.7).
narrative_ontology:constraint_metric(federation_membership__integration_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(federation_membership__integration_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(federation_membership__integration_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(federation_membership__integration_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(federation_membership__integration_reading, tangled_rope).
narrative_ontology:human_readable(federation_membership__integration_reading, "Federation Membership as Irreversible Integration with Constitutional Free Movement").
narrative_ontology:topic_domain(federation_membership__integration_reading, "political_economy/federalism/migration").

domain_priors:requires_active_enforcement(federation_membership__integration_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(federation_membership__integration_reading, '1538fa6b-9895-40c6-ae8b-d8811e52c381').
narrative_ontology:cs_kernel_codification('1538fa6b-9895-40c6-ae8b-d8811e52c381', fixed_text).
narrative_ontology:cs_authority_grounding('1538fa6b-9895-40c6-ae8b-d8811e52c381', lineage).
narrative_ontology:cs_interpretation_layer_present('1538fa6b-9895-40c6-ae8b-d8811e52c381').
narrative_ontology:cs_reading_relation('1538fa6b-9895-40c6-ae8b-d8811e52c381', federation_membership__sovereignty_reading, coexists_with).
narrative_ontology:cs_axiom('1538fa6b-9895-40c6-ae8b-d8811e52c381', foundational, supranational_authority_is_original).
narrative_ontology:cs_axiom_status(supranational_authority_is_original, holdable).
narrative_ontology:cs_axiom_grounding('1538fa6b-9895-40c6-ae8b-d8811e52c381', supranational_authority_is_original, conventional).
narrative_ontology:cs_axiom('1538fa6b-9895-40c6-ae8b-d8811e52c381', foundational, mobility_is_a_justiciable_individual_right).
narrative_ontology:cs_axiom_status(mobility_is_a_justiciable_individual_right, holdable).
narrative_ontology:cs_axiom_grounding('1538fa6b-9895-40c6-ae8b-d8811e52c381', mobility_is_a_justiciable_individual_right, deontological).
narrative_ontology:cs_axiom('1538fa6b-9895-40c6-ae8b-d8811e52c381', secondary, membership_obligations_are_irreversible).
narrative_ontology:cs_axiom_status(membership_obligations_are_irreversible, holdable).
narrative_ontology:cs_axiom_grounding('1538fa6b-9895-40c6-ae8b-d8811e52c381', membership_obligations_are_irreversible, conventional).
narrative_ontology:cs_reference_frame('1538fa6b-9895-40c6-ae8b-d8811e52c381', irreversible_integration_order).
narrative_ontology:cs_drift_state('1538fa6b-9895-40c6-ae8b-d8811e52c381', contemporary_backlash, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('1538fa6b-9895-40c6-ae8b-d8811e52c381', '').
narrative_ontology:cs_kernel_id(federation_membership__integration_reading, federation_membership).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(federation_membership__integration_reading, mobile_citizens).
narrative_ontology:constraint_beneficiary(federation_membership__integration_reading, employer_firms).
narrative_ontology:constraint_beneficiary(federation_membership__integration_reading, supranational_federation_authority).
narrative_ontology:constraint_beneficiary(federation_membership__integration_reading, member_state_governments).
narrative_ontology:constraint_victim(federation_membership__integration_reading, immobile_local_workers).
narrative_ontology:constraint_victim(federation_membership__integration_reading, host_city_governments).
narrative_ontology:constraint_victim(federation_membership__integration_reading, sending_region_residents).
narrative_ontology:constraint_victim(federation_membership__integration_reading, third_country_nationals).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the integration order: proposes and enforces common rules, adjudicates disputes between member states and citizens, and treats the founding treaties as a mandate for continuing integration. Its competences and budget grow with the depth of the arrangement, and it has no exit from the order it administers; its room for maneuver is bounded by the treaties and by member-state consent.
narrative_ontology:constraint_stakeholder(federation_membership__integration_reading, supranational_federation_authority, agenda_setter,
    institutional, generational, constrained, continental).

% Hold seats in the council that sets the rules and retain national administrations, courts, and budgets. They have pooled control over the external border and over admission policy as a matter of constitutional settlement, and they collect the market access, fiscal transfers, and policy scale the arrangement delivers. Exit is legally possible but has never been used and is treated in practice as unthinkable.
narrative_ontology:constraint_stakeholder(federation_membership__integration_reading, member_state_governments, agenda_setter,
    organized, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(federation_membership__integration_reading, member_state_governments, beneficiary).

% Hold the right to reside, work, and study in any member state. They move from lower-wage to higher-wage regions, capture wage and opportunity gains, and can leave a jurisdiction whose policies they dislike. The right is theirs as citizens; it does not depend on the consent of the receiving state or municipality.
narrative_ontology:constraint_stakeholder(federation_membership__integration_reading, mobile_citizens, beneficiary,
    moderate, biographical, mobile, continental).

% Recruit from a continental labor pool, relocate or threaten to relocate, and capture the gains of a larger market under a single regulatory floor. They bear compliance costs but set the terms of employment that incoming and incumbent workers both compete for.
narrative_ontology:constraint_stakeholder(federation_membership__integration_reading, employer_firms, beneficiary,
    powerful, immediate, arbitrage, global).

% Compete for housing, services, and jobs in receiving areas and cannot restrict entry: border policy is outside the constitutional conversation. Their wages and rents are set by aggregate supply and demand they do not control, and the adjustment remedies offered to them, such as transfers and retraining, arrive slowly if at all. Moving is possible but costly, and would mean leaving family, networks, and often the only housing they own.
narrative_ontology:constraint_stakeholder(federation_membership__integration_reading, immobile_local_workers, payer,
    moderate, biographical, constrained, local).

% Absorb the housing, schooling, health, and infrastructure load of arrivals while holding no competence over admission. They must place people in shelters and classrooms and answer to residents at the local ballot box, but the rules that determine inflows are set above them.
narrative_ontology:constraint_stakeholder(federation_membership__integration_reading, host_city_governments, payer,
    organized, biographical, constrained, local).

% Live in regions from which younger and more skilled people leave. They keep remittances and cultural ties but lose the tax base, services, and demographic viability that depends on the departed. They hold the same mobility right as everyone else, but they are the ones for whom using it is least available and least reversible.
narrative_ontology:constraint_stakeholder(federation_membership__integration_reading, sending_region_residents, payer,
    powerless, generational, trapped, regional).

% Stand outside the citizen mobility right. They face the common external border, visa regimes, and readmission agreements, and they are the people against whom the arrangement's external enforcement is directed. They may live inside the federation for years without acquiring the right to move within it, and the internal freedom of others is purchased partly by the hardening of the border they encounter.
narrative_ontology:constraint_stakeholder(federation_membership__integration_reading, third_country_nationals, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(federation_membership__integration_reading, third_country_nationals, excluded).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(federation_membership__integration_reading, employer_firms).
narrative_ontology:fixing_cost_class(federation_membership__integration_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Operates a single continental market and legal order across member states: mutual recognition of goods, services, and professional qualifications; a common external tariff; a court that resolves disputes without recourse to war; and a single area in which citizens may reside and work across internal borders.
% TRANSFER_FUNCTION: Moves labor from lower-wage to higher-wage member states, housing and service demand onto host municipalities, wage competition onto immobile local workers, and regulatory authority from national legislatures to supranational institutions; partially offsets this with fiscal transfers from richer to poorer regions and with remittances to sending regions.
% ABSENT_VOICES: Third-country nationals bear the external border regime but hold none of the internal mobility right and have no voice in its adjudication. Residents of emigration regions and low-wage host workers have formal political representation but no seat in the constitutional settlement that makes border restriction illegitimate. Their objections would target the distribution of the arrangement's costs rather than its existence.
% DISAPPEARANCE_RATIONALE: If federation membership and the free-movement right vanished overnight, millions of citizens living outside their state of origin would lose residence and work rights at once, mutual recognition and the common tariff would revert to national regimes, supply chains and professional qualifications would fragment, and the supranational court's jurisdiction would end. Host municipalities would lose labor supply in sectors that depend on it while housing pressure would ease only slowly; sending regions would lose remittances while regaining workers.
% FOUNDING_PROBLEM: Continental war and economic fragmentation among sovereign nation-states, compounded by minority conflicts and the fragility of small national markets; federation was built to make war materially impractical among members and to create a scale economy with a common legal order.
% FOUNDING_PROBLEM_CORROBORATION: The founding texts and the supranational authority attest that peace and market scale remain the live rationale. Independent historians and political economists of integration attest that war among members has been effectively solved and that continued expansion is driven by institutional interest rather than by the original problem. Host-city governments and labor representatives attest that the arrangement now delivers mobility rights whose costs are not the founding problem at all. Corroboration of the current status comes mainly from outside the benefiting parties; the institutions' own attestation is not independent.
narrative_ontology:disappearance_verdict(federation_membership__integration_reading, world_rearranges).
narrative_ontology:founding_problem_status(federation_membership__integration_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(federation_membership__integration_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(federation_membership__integration_reading, 'none', 1).
narrative_ontology:epsilon_provenance(federation_membership__integration_reading, 0.7, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(federation_membership__integration_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(federation_membership__integration_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(federation_membership__integration_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.70) because the costs of mobility are real and concentrated on parties who cannot refuse them: wage and housing competition for immobile workers, infrastructure load for host cities, human-capital loss for sending regions, and border enforcement for third-country nationals. Suppression is also high (0.72) for a structural reason: the arrangement forecloses its own alternatives. Exit is legally possible but politically unthinkable and economically punishing, and border restriction is constitutionally unavailable to the affected populations, so the ordinary democratic remedy for distributional grievance is removed from the menu. Theater is moderate (0.32): the legitimation layer and consultation machinery are partly performative, but the order does substantial functional work. Accessibility collapse (0.65) reflects how completely the alternatives, intergovernmental treaty and national border control, close off once the constitutional character of the order is understood. Resistance (0.55) is genuine: political movements, labor organizations, constitutional courts, and exit episodes all contest the order. The temporal series run on one shared grid (0, 14, 28, 42, 56, 70) so every metric is authored at every examined point; extractiveness rises with the deepening and enlargement of the order, and the enforcement requirement rises with it as internal controls are removed and external controls are built up.
 *
 * PERSPECTIVAL GAP:
 *   From the mobile-citizen and supranational seats the arrangement is a rights regime that expands liberty and resolves a genuine collective-action problem; from the immobile-worker and host-city seats the same structure is a binding obligation to absorb costs with no border option; from the sending region's seat it is a demographic drain operated through the mobility of others; from the third-country national's seat it is a border regime that purchases internal freedom by external exclusion. These are the same constraint experienced from different positions, and the engine computes the divergence from the declared positions and exits rather than from the prose.
 *
 * DIRECTIONALITY LOGIC:
 *   Mobile citizens, employer firms, member-state governments, and the supranational authority collect from the arrangement: they hold the right, recruit from the larger pool, set the rules, and administer the order. Immobile workers, host cities, sending regions, and third-country nationals bear its costs: they absorb competition, infrastructure load, demographic loss, and border enforcement. Exit options differentiate them further: firms have arbitrage-grade options and mobile citizens can leave a jurisdiction, while sending-region residents and third-country nationals are trapped, and host cities and workers are constrained by competences they do not hold. The declared beneficiaries and victims are the same agents listed in stakeholders, and the exit atoms let the engine place each seat on the directionality scale.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was peace and market scale among states. The arrangement now operates as a standing regulatory, redistributive, and mobility order whose functions are much broader than the founding problem, and whether the mandate is still live is genuinely contested: war has returned to the continent, which supports the live reading, while daily operation is driven by institutional and economic interests that no longer track the founding problem. Because the story records the founding problem as contested rather than dead, it does not assert that the arrangement is a zombie; the classification as coordination-plus-extraction is carried by the beneficiary and victim structure, not by an obsolescence claim.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_integration,
    'This constraint is one reading of the federation_membership kernel; what would the sibling reading change structurally?',
    'Compare against the sibling reading''s authored structure (federation_membership__sovereignty_reading): its beneficiary set, victim set, and Îµ over the same standing arrangement.',
    'The sibling reading locates border authority in member states and treats mobility as negotiable policy; it would move mobile citizens out of the beneficiary set, drop local labor markets from the victim set, and treat labor-market adjustment as a policy choice rather than a structural cost of a rights regime.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_integration, conceptual, 'Committer frame: the integration reading of the federation_membership kernel.').

omega_variable(
    irreversibility_legal_vs_practical,
    'Is exit from the federation genuinely foreclosed, or only normatively discouraged while remaining practically available?',
    'Observe exit episodes and their costs (withdrawal negotiations, past accession reversals) and the legal status of unilateral withdrawal.',
    'If exit is practically available at bearable cost, suppression is lower and the arrangement is closer to a conditional treaty; if exit is prohibitive, the irreversibility claim is structural and effective extraction on trapped seats rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(irreversibility_legal_vs_practical, empirical, 'Whether integration is irreversible in fact or only in doctrine.').

omega_variable(
    labor_displacement_attribution,
    'How much of the wage and housing pressure in host labor markets is attributable to free movement rather than to technology, monetary union, or housing supply constraints?',
    'Econometric decomposition of local wage and rent changes against migration inflows, controlling for sectoral composition and housing supply elasticity.',
    'A large attributable share raises Îµ and strengthens the case that local labor markets bear the costs of the rights regime; a small share lowers Îµ toward the coordination baseline and weakens the claim that mobility rights are the operative cause.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(labor_displacement_attribution, empirical, 'Attribution of local labor-market costs to free movement.').

omega_variable(
    adjustment_via_transfers_or_borders,
    'Should the costs of mobility be adjusted through fiscal transfers and housing supply, as this reading holds, or through border restriction, the alternative it forecloses?',
    'Comparative evidence from federations with strong fiscal equalization versus those with regional border controls, assessed against stated normative priorities.',
    'If transfers can compensate losers without suppressing mobility, the costs are remediable within the reading and the arrangement stays coordination-weighted; if not, the suppressed border alternative is doing real work and the extraction on immobile seats is not addressable by the reading''s own remedies.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(adjustment_via_transfers_or_borders, preference, 'Remedy location for mobility costs: transfers versus borders.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(federation_membership__integration_reading, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fede_tr_t0, federation_membership__integration_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(fede_tr_t14, federation_membership__integration_reading, theater_ratio, 14, 0.16).
narrative_ontology:measurement(fede_tr_t28, federation_membership__integration_reading, theater_ratio, 28, 0.2).
narrative_ontology:measurement(fede_tr_t42, federation_membership__integration_reading, theater_ratio, 42, 0.24).
narrative_ontology:measurement(fede_tr_t56, federation_membership__integration_reading, theater_ratio, 56, 0.28).
narrative_ontology:measurement(fede_tr_t70, federation_membership__integration_reading, theater_ratio, 70, 0.32).

% Extraction over time
narrative_ontology:measurement(fede_be_t0, federation_membership__integration_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(fede_be_t14, federation_membership__integration_reading, base_extractiveness, 14, 0.48).
narrative_ontology:measurement(fede_be_t28, federation_membership__integration_reading, base_extractiveness, 28, 0.55).
narrative_ontology:measurement(fede_be_t42, federation_membership__integration_reading, base_extractiveness, 42, 0.62).
narrative_ontology:measurement(fede_be_t56, federation_membership__integration_reading, base_extractiveness, 56, 0.67).
narrative_ontology:measurement(fede_be_t70, federation_membership__integration_reading, base_extractiveness, 70, 0.7).

% Suppression requirement over time
narrative_ontology:measurement(fede_su_t0, federation_membership__integration_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(fede_su_t14, federation_membership__integration_reading, suppression_requirement, 14, 0.44).
narrative_ontology:measurement(fede_su_t28, federation_membership__integration_reading, suppression_requirement, 28, 0.52).
narrative_ontology:measurement(fede_su_t42, federation_membership__integration_reading, suppression_requirement, 42, 0.6).
narrative_ontology:measurement(fede_su_t56, federation_membership__integration_reading, suppression_requirement, 56, 0.67).
narrative_ontology:measurement(fede_su_t70, federation_membership__integration_reading, suppression_requirement, 70, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(federation_membership__integration_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(federation_membership__integration_reading, federation_membership__sovereignty_reading).

% DUAL FORMULATION NOTE:
% Both stories are readings of the federation_membership kernel over the same standing arrangement. This story instantiates the integration reading; the linked story instantiates the sovereignty reading. They differ in where border authority and mobility rights are located, which changes the beneficiary and victim sets and therefore the extractiveness computed for each seat.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
