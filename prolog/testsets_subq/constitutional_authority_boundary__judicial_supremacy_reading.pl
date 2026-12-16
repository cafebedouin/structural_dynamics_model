% ============================================================================
% CONSTRAINT STORY: constitutional_authority_boundary__judicial_supremacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_authority_boundary__judicial_supremacy_reading, []).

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
    narrative_ontology:cs_interpretation_layer_present/1,
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: constitutional_authority_boundary__judicial_supremacy_reading
 *   human_readable: Judicial Supremacy over Constitutional Meaning
 *   domain: constitutional/political
 *
 * SUMMARY:
 *   A constitutional order in which courts are the final, unchallengeable
 *   arbiters of constitutional meaning: legislative and executive acts can be
 *   invalidated with no political remedy short of amendment or institutional
 *   confrontation. This story instantiates ONE reading of the
 *   constitutional_authority_boundary kernel, the judicial_supremacy_reading.
 *   The same text sustains sibling readings in which interpretive authority
 *   is distributed across branches (coordinate_construction_reading) or
 *   resides in the legislature (parliamentary_primacy_reading). The readings
 *   differ structurally, not merely in opinion: this one places the judiciary
 *   in the beneficiary set (interpretive monopoly rents), the legislature in
 *   the victim set (constrained policy space), forecloses legislative
 *   override, and carries high extractiveness (0.65) because the
 *   counter-majoritarian veto governs acts passed by majorities. It is
 *   claimed as a tangled rope rather than a pure snare: finality is a real
 *   coordination achievement and the extraction rides on it.
 *
 * KEY AGENTS:
 *   - constitutional_court: agenda-setter and beneficiary (institutional power, arbitrage exit) â holds the interpretive monopoly
 *   - legislature: payer (powerful, constrained exit) â policy space bounded by invalidation with no legislative remedy
 *   - political_executive: payer (powerful, constrained exit) â acts enjoined or invalidated while it relies on the same courts
 *   - rights_claimants: beneficiary (powerless, constrained exit) â contingent, costly access to rights enforcement
 *   - democratic_electorate: excluded (organized, constrained exit) â no seat in constitutional interpretation
 *   - constitutional_theorists: analytical observer (analytical power) â reads the full structure and supplies its legitimacy vocabulary
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_authority_boundary__judicial_supremacy_reading, 0.65).
domain_priors:suppression_score(constitutional_authority_boundary__judicial_supremacy_reading, 0.6).
domain_priors:theater_ratio(constitutional_authority_boundary__judicial_supremacy_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_authority_boundary__judicial_supremacy_reading, extractiveness, 0.65).
narrative_ontology:constraint_metric(constitutional_authority_boundary__judicial_supremacy_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(constitutional_authority_boundary__judicial_supremacy_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_authority_boundary__judicial_supremacy_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(constitutional_authority_boundary__judicial_supremacy_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_authority_boundary__judicial_supremacy_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_authority_boundary__judicial_supremacy_reading, "Judicial Supremacy over Constitutional Meaning").
narrative_ontology:topic_domain(constitutional_authority_boundary__judicial_supremacy_reading, "constitutional/political").

domain_priors:requires_active_enforcement(constitutional_authority_boundary__judicial_supremacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_authority_boundary__judicial_supremacy_reading, '00f2373f-046d-484d-98e7-0ca73da88eca').
narrative_ontology:cs_kernel_codification('00f2373f-046d-484d-98e7-0ca73da88eca', fixed_text).
narrative_ontology:cs_authority_grounding('00f2373f-046d-484d-98e7-0ca73da88eca', lineage).
narrative_ontology:cs_interpretation_layer_present('00f2373f-046d-484d-98e7-0ca73da88eca').
narrative_ontology:cs_reading_relation('00f2373f-046d-484d-98e7-0ca73da88eca', constitutional_authority_boundary__coordinate_construction_reading, influences).
narrative_ontology:cs_reading_relation('00f2373f-046d-484d-98e7-0ca73da88eca', constitutional_authority_boundary__parliamentary_primacy_reading, forecloses).
narrative_ontology:cs_axiom('00f2373f-046d-484d-98e7-0ca73da88eca', foundational, judicial_finality_over_constitutional_meaning).
narrative_ontology:cs_axiom_status(judicial_finality_over_constitutional_meaning, holdable).
narrative_ontology:cs_axiom_grounding('00f2373f-046d-484d-98e7-0ca73da88eca', judicial_finality_over_constitutional_meaning, conventional).
narrative_ontology:cs_axiom('00f2373f-046d-484d-98e7-0ca73da88eca', secondary, countermajoritarian_rights_guardianship).
narrative_ontology:cs_axiom_status(countermajoritarian_rights_guardianship, holdable).
narrative_ontology:cs_axiom_grounding('00f2373f-046d-484d-98e7-0ca73da88eca', countermajoritarian_rights_guardianship, deontological).
narrative_ontology:cs_created_at('00f2373f-046d-484d-98e7-0ca73da88eca', '').
narrative_ontology:cs_kernel_id(constitutional_authority_boundary__judicial_supremacy_reading, constitutional_authority_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_authority_boundary__judicial_supremacy_reading, constitutional_court).
narrative_ontology:constraint_beneficiary(constitutional_authority_boundary__judicial_supremacy_reading, rights_claimants).
narrative_ontology:constraint_victim(constitutional_authority_boundary__judicial_supremacy_reading, legislature).
narrative_ontology:constraint_victim(constitutional_authority_boundary__judicial_supremacy_reading, political_executive).
narrative_ontology:constraint_vindicates(constitutional_authority_boundary__judicial_supremacy_reading, judicial_finality_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds final authority over constitutional meaning: it decides which legislative and executive acts stand, controls its own docket and justiciability doctrines, and can widen or narrow the reach of its own finality. It justifies the authority as the province and duty of the judicial department under a supreme written constitution. Institutional status, interpretive prestige, and policy influence all flow from the monopoly on final interpretation; its practical latitude in choosing cases and shaping doctrine is the exit it actually has.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__judicial_supremacy_reading, constitutional_court, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(constitutional_authority_boundary__judicial_supremacy_reading, constitutional_court, beneficiary).

% Passes statutes that can be invalidated with no legislative remedy once the court has spoken. Its remaining routes are constitutional amendment (slow and super-majoritarian), jurisdiction-stripping or court restructuring, or court-packing; each is costly and rarely succeeds, so the ordinary case is adjusting policy to what the court will accept.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__judicial_supremacy_reading, legislature, payer,
    powerful, generational, constrained, national).

% Administers and enforces policy that can be enjoined or invalidated, while relying on the same courts to vindicate its own constitutional claims. It can defy rulings, appoint sympathetic judges, or press departmentalist interpretations, but defiance threatens the legal legitimacy it needs elsewhere, so it mostly complies while contesting doctrine.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__judicial_supremacy_reading, political_executive, payer,
    powerful, biographical, constrained, national).

% Individuals and minority groups who petition the court against legislative or executive acts. Access is expensive, slow, and contingent on standing and on the court's willingness to hear the claim; when a claim succeeds they receive rights enforcement no other branch reliably provides, but many claims fail and the benefit is contingent rather than stable.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__judicial_supremacy_reading, rights_claimants, beneficiary,
    powerless, biographical, constrained, national).

% Has no seat in constitutional interpretation: its majority preferences can be overridden by unelected judges with no electoral remedy short of amendment or institutional confrontation. It would argue that policy disagreements are settled in a forum it cannot vote in, though it also benefits when the court protects minorities from majority pressure.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__judicial_supremacy_reading, democratic_electorate, excluded,
    organized, generational, constrained, national).

% Analyzes the arrangement from outside: compares judicial supremacy with coordinate construction and parliamentary primacy, argues the counter-majoritarian difficulty, and supplies the normative vocabulary both the court and its critics use. They collect no rents and bear no direct costs, but their arguments shape the legitimacy the arrangement depends on.
narrative_ontology:constraint_stakeholder(constitutional_authority_boundary__judicial_supremacy_reading, constitutional_theorists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(constitutional_authority_boundary__judicial_supremacy_reading, constitutional_court).
narrative_ontology:fixing_cost_class(constitutional_authority_boundary__judicial_supremacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles constitutional meaning at a single point so that legislative and executive acts have one authoritative validity test; without a final arbiter each branch could act on its own reading and the constitution's meaning would fragment by department.
% TRANSFER_FUNCTION: Moves final authority over constitutional meaning, and the policy space that depends on it, from elected branches to the judiciary; transfers status, interpretive prestige, and agenda power to the court and the legal profession.
% ABSENT_VOICES: The democratic electorate and departmentalist officeholders have no formal seat: they would argue that the finality rule forecloses legislative override and popular constitutionalism, and that contested policy questions are settled in an unelected forum.
% DISAPPEARANCE_RATIONALE: If judicial finality vanished overnight, every branch would act on its own constitutional reading, settled doctrines would be renegotiated by legislatures and executives, rights enforcement would depend on whoever currently governs, and the court would lose its central institutional function.
% FOUNDING_PROBLEM: Who has final authority to determine what the constitution means, and how are legislative and executive acts checked against it?
% FOUNDING_PROBLEM_CORROBORATION: The court attests the problem is live, citing ongoing constitutional conflict and the need for finality. Critics from outside the beneficiary set (departmentalists, parliamentary-primacy scholars, democratic theorists) attest that finality is one solution among several and that the guardianship claim can function as cover for interpretive monopoly; comparative evidence from systems with parliamentary primacy shows the problem can be settled elsewhere.
narrative_ontology:disappearance_verdict(constitutional_authority_boundary__judicial_supremacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(constitutional_authority_boundary__judicial_supremacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_authority_boundary__judicial_supremacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_authority_boundary__judicial_supremacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_authority_boundary__judicial_supremacy_reading, 0.65, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_authority_boundary__judicial_supremacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(constitutional_authority_boundary__judicial_supremacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(constitutional_authority_boundary__judicial_supremacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently: the reading's own defense is pure coordination (a final arbiter settles meaning and protects rights), while the authored metrics describe a hybrid. Extractiveness 0.65 because the finality rule constrains the policy space of elected branches and concentrates interpretive authority; suppression 0.60 because persistence depends on compliance machinery and on foreclosing override routes rather than on the consent of the governed; accessibility_collapse 0.60 because legislative override and departmental interpretation are doctrinally foreclosed yet practically reachable through amendment, jurisdiction-stripping, or defiance; resistance 0.55 because political branches and democratic movements actively contest the finality rule; theater_ratio 0.35 because the reasoned-opinion apparatus is largely functional but the 'unchallengeable' claim is partly ceremonial, resting on acquiescence it cannot enforce by itself. The measurement series share one time grid (0, 44, 88, 132, 176, 220) so no metric is sampled at a point another lacks: base_extractiveness rises as review consolidated from a rarely exercised power into a routine veto and then plateaus; theater_ratio falls as the court built real enforcement capacity and ticks back up as the legitimacy gap widens; suppression_requirement is authored because the story tracks enforcement-capacity construction (injunctions, enforcement decrees, marshals) rather than a static picture.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural. From the constitutional_court's seat (institutional, beneficiary, arbitrage exit) the arrangement computes as coordination it administers: it settles disputes and protects rights. From the legislature's and political_executive's seats (powerful, payer, constrained exit) the same arrangement computes as extraction: their acts are voided without remedy and the only exits are super-majoritarian amendment or institutional confrontation. From rights_claimants' seat (powerless, beneficiary, constrained exit) it computes as costly but real protection. The democratic_electorate has no seat at all: its majority preferences are overridden without an electoral remedy. The engine computes these per-seat types from the structural data; the claimed type does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   constitutional_court: declared beneficiary of the interpretive monopoly with arbitrage-grade maneuverability (docket and doctrine control) â lowest d, most subsidy-like. rights_claimants: beneficiaries but powerless and constrained â low d, damped by their lack of exit. legislature and political_executive: declared victims, powerful but constrained â highest d, full-target. democratic_electorate: excluded and declared in neither set; it bears the counter-majoritarian cost but also benefits from rights protection, so its directionality is handled by an omega rather than an override. constitutional_theorists: analytical, neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy risk here is mislabeling in both directions: defenders describe pure coordination (finality, rights), critics describe pure extraction (interpretive monopoly). The tangled-rope claim preserves both: the coordination function is real and the extraction is asymmetric, with the court collecting interpretive authority while the political branches pay in policy space. Whether the mandate is exhausted is contested rather than resolved: the finality problem is arguably solved while the guardianship claim remains disputed. No piton verdict is claimed, because a concentrated beneficiary still captures the gains; the piton test (an administrator that could change the arrangement but bears less cost than fixing would cost) does not describe a court whose authority is its function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_judicial_supremacy,
    'This constraint is the judicial_supremacy_reading of the constitutional_authority_boundary kernel; would the coordinate_construction or parliamentary_primacy readings of the same text yield structurally different constraints?',
    'Author each reading as its own constraint story from the same kernel text and compare structural elements: the finality rule (single judicial arbiter vs distributed interpretation vs legislative primacy), the beneficiary set (judiciary vs no concentrated seat vs legislature), the victim set, and the exit options of the political branches.',
    'If the text under-determines the finality rule, the three readings are three constraints with different extractiveness values, different beneficiary/victim structures, and different per-seat classifications; this story''s extractiveness of 0.65 and judiciary-beneficiary declaration hold only under the judicial-supremacy reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_judicial_supremacy, conceptual, 'Kernel under-determination: this story is one reading among three of the constitutional authority boundary.').

omega_variable(
    countermajoritarian_cost_bearer,
    'Does the counter-majoritarian veto extract from the democratic electorate, or protect it against majority tyranny?',
    'Compare enacted policy with majority preferences in cases where courts invalidated legislation, and measure rights-protection outcomes for minorities; attribute the net effect to extraction or protection.',
    'If the electorate is the ultimate bearer, it belongs in the victim set and effective extraction rises; if review protects it, the electorate is a beneficiary and extraction is confined to the political branches.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(countermajoritarian_cost_bearer, empirical, 'Whether the counter-majoritarian veto is extraction from or protection of the electorate.').

omega_variable(
    compliance_vs_coercion,
    'Does judicial finality persist by voluntary compliance and legitimacy rather than by enforceable coercion, and would sustained executive defiance collapse it?',
    'Observe episodes of non-compliance or slow-walking of court orders and whether they are ultimately enforced by the state apparatus or by political acquiescence; compare with systems where courts lack enforcement power.',
    'If compliance is voluntary, suppression overstates coercive force and the constraint sits closer to rope at the court''s seat; if enforced by the executive apparatus, the extraction reading strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compliance_vs_coercion, empirical, 'Whether judicial finality rests on coercion or on voluntary compliance.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_authority_boundary__judicial_supremacy_reading, 0, 220).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t0, constitutional_authority_boundary__judicial_supremacy_reading, theater_ratio, 0, 0.5).
narrative_ontology:measurement(cons_tr_t44, constitutional_authority_boundary__judicial_supremacy_reading, theater_ratio, 44, 0.44).
narrative_ontology:measurement(cons_tr_t88, constitutional_authority_boundary__judicial_supremacy_reading, theater_ratio, 88, 0.36).
narrative_ontology:measurement(cons_tr_t132, constitutional_authority_boundary__judicial_supremacy_reading, theater_ratio, 132, 0.3).
narrative_ontology:measurement(cons_tr_t176, constitutional_authority_boundary__judicial_supremacy_reading, theater_ratio, 176, 0.33).
narrative_ontology:measurement(cons_tr_t220, constitutional_authority_boundary__judicial_supremacy_reading, theater_ratio, 220, 0.35).

% Extraction over time
narrative_ontology:measurement(cons_be_t0, constitutional_authority_boundary__judicial_supremacy_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(cons_be_t44, constitutional_authority_boundary__judicial_supremacy_reading, base_extractiveness, 44, 0.5).
narrative_ontology:measurement(cons_be_t88, constitutional_authority_boundary__judicial_supremacy_reading, base_extractiveness, 88, 0.6).
narrative_ontology:measurement(cons_be_t132, constitutional_authority_boundary__judicial_supremacy_reading, base_extractiveness, 132, 0.68).
narrative_ontology:measurement(cons_be_t176, constitutional_authority_boundary__judicial_supremacy_reading, base_extractiveness, 176, 0.66).
narrative_ontology:measurement(cons_be_t220, constitutional_authority_boundary__judicial_supremacy_reading, base_extractiveness, 220, 0.65).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t0, constitutional_authority_boundary__judicial_supremacy_reading, suppression_requirement, 0, 0.32).
narrative_ontology:measurement(cons_su_t44, constitutional_authority_boundary__judicial_supremacy_reading, suppression_requirement, 44, 0.42).
narrative_ontology:measurement(cons_su_t88, constitutional_authority_boundary__judicial_supremacy_reading, suppression_requirement, 88, 0.52).
narrative_ontology:measurement(cons_su_t132, constitutional_authority_boundary__judicial_supremacy_reading, suppression_requirement, 132, 0.6).
narrative_ontology:measurement(cons_su_t176, constitutional_authority_boundary__judicial_supremacy_reading, suppression_requirement, 176, 0.6).
narrative_ontology:measurement(cons_su_t220, constitutional_authority_boundary__judicial_supremacy_reading, suppression_requirement, 220, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_authority_boundary__judicial_supremacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(constitutional_authority_boundary__judicial_supremacy_reading, coordinate_construction_reading).
narrative_ontology:affects_constraint(constitutional_authority_boundary__judicial_supremacy_reading, parliamentary_primacy_reading).

% DUAL FORMULATION NOTE:
% The constitutional_authority_boundary kernel decomposes into three readings of the same text: judicial supremacy (this story), coordinate construction, and parliamentary primacy. They share a referent but differ in the finality rule, the beneficiary set, and the exit options of political branches; extractiveness differs across readings because what the arrangement extracts from the political branches differs by reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
