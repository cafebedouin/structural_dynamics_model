% ============================================================================
% CONSTRAINT STORY: us_constitution_meaning__living_constitutionalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_us_constitution_meaning__living_constitutionalist_reading, []).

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
 *   constraint_id: us_constitution_meaning__living_constitutionalist_reading
 *   human_readable: Living Constitutionalist Reading of US Constitutional Meaning
 *   domain: legal/constitutional
 *
 * SUMMARY:
 *   The living constitutionalist reading holds that the Constitution's
 *   principles endure while their application must track changed
 *   circumstances and contemporary moral understanding. This is one reading
 *   of the kernel us_constitution_meaning: the text is shared with the
 *   originalist and positivist readings, but the time-index of meaning and
 *   the source of interpretive authority differ. Structurally the arrangement
 *   is a judicial-authority structure - the Court adapts doctrine, claimants
 *   in novel circumstances petition for recognition, the legal academy and
 *   advocacy bar produce the theory, legislatures and relying parties absorb
 *   displacement, and the public is spoken for without being sampled. It is
 *   claimed as tangled_rope: it performs a real coordination service
 *   (intergenerational adaptation without Article V supermajorities) while
 *   transferring interpretive power to an unelected professional class whose
 *   gains are not shared by the parties whose settled meanings are displaced.
 *
 * KEY AGENTS:
 *   - supreme_court_justices: agenda_setter (institutional/identity_locked) - hold final interpretive authority, administer the adaptive method, and collect its power
 *   - rights_claimants_in_evolving_contexts: beneficiary with secondary payer (powerless/constrained) - petition for recognition in unforeseen circumstances and win or lose on the consensus attributed to them
 *   - constitutional_law_academy: beneficiary (moderate/mobile) - produce and transmit the theory; prestige accrues regardless of doctrinal direction
 *   - rights_advocacy_litigators: beneficiary (organized/constrained) - select and litigate test claims; organizational fortunes track doctrine
 *   - democratic_majority_and_legislatures: payer (organized/constrained) - enact policy that judicial application displaces, with only slow or destructive remedies
 *   - parties_relying_on_settled_meaning: payer (powerless/constrained) - organized lives around the meaning in force and have their expectations displaced without representation
 *   - unmobilized_public: excluded (powerless/constrained) - no channel between elections; consensus attributed to them without measurement
 *   - future_generations: excluded (powerless/trapped) - will live under today's meanings with no participation in producing them
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(us_constitution_meaning__living_constitutionalist_reading, 0.52).
domain_priors:suppression_score(us_constitution_meaning__living_constitutionalist_reading, 0.4).
domain_priors:theater_ratio(us_constitution_meaning__living_constitutionalist_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(us_constitution_meaning__living_constitutionalist_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(us_constitution_meaning__living_constitutionalist_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(us_constitution_meaning__living_constitutionalist_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(us_constitution_meaning__living_constitutionalist_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(us_constitution_meaning__living_constitutionalist_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(us_constitution_meaning__living_constitutionalist_reading, tangled_rope).
narrative_ontology:human_readable(us_constitution_meaning__living_constitutionalist_reading, "Living Constitutionalist Reading of US Constitutional Meaning").
narrative_ontology:topic_domain(us_constitution_meaning__living_constitutionalist_reading, "legal/constitutional").

domain_priors:requires_active_enforcement(us_constitution_meaning__living_constitutionalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(us_constitution_meaning__living_constitutionalist_reading, '39c5914d-6105-4de3-ae5a-d4d6f9535188').
narrative_ontology:cs_kernel_codification('39c5914d-6105-4de3-ae5a-d4d6f9535188', fixed_text).
narrative_ontology:cs_authority_grounding('39c5914d-6105-4de3-ae5a-d4d6f9535188', practice).
narrative_ontology:cs_interpretation_layer_present('39c5914d-6105-4de3-ae5a-d4d6f9535188').
narrative_ontology:cs_reading_relation('39c5914d-6105-4de3-ae5a-d4d6f9535188', us_constitution_meaning__originalist_reading, influences).
narrative_ontology:cs_reading_relation('39c5914d-6105-4de3-ae5a-d4d6f9535188', us_constitution_meaning__positivist_reading, coexists_with).
narrative_ontology:cs_axiom('39c5914d-6105-4de3-ae5a-d4d6f9535188', foundational, constitutional_application_tracks_changed_circumstances).
narrative_ontology:cs_axiom_status(constitutional_application_tracks_changed_circumstances, holdable).
narrative_ontology:cs_axiom_grounding('39c5914d-6105-4de3-ae5a-d4d6f9535188', constitutional_application_tracks_changed_circumstances, conventional).
narrative_ontology:cs_axiom('39c5914d-6105-4de3-ae5a-d4d6f9535188', foundational, contemporary_moral_consensus_informs_constitutional_meaning).
narrative_ontology:cs_axiom_status(contemporary_moral_consensus_informs_constitutional_meaning, holdable).
narrative_ontology:cs_axiom_grounding('39c5914d-6105-4de3-ae5a-d4d6f9535188', contemporary_moral_consensus_informs_constitutional_meaning, deontological).
narrative_ontology:cs_axiom('39c5914d-6105-4de3-ae5a-d4d6f9535188', secondary, judicial_moral_expertise_sufficient_grounding).
narrative_ontology:cs_axiom_status(judicial_moral_expertise_sufficient_grounding, overridden).
narrative_ontology:cs_axiom_grounding('39c5914d-6105-4de3-ae5a-d4d6f9535188', judicial_moral_expertise_sufficient_grounding, deontological).
narrative_ontology:cs_reference_frame('39c5914d-6105-4de3-ae5a-d4d6f9535188', ongoing_interpretive_practice_as_authority).
narrative_ontology:cs_drift_state('39c5914d-6105-4de3-ae5a-d4d6f9535188', post_originalist_revival_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('39c5914d-6105-4de3-ae5a-d4d6f9535188', '').
narrative_ontology:cs_kernel_id(us_constitution_meaning__living_constitutionalist_reading, us_constitution_meaning).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(us_constitution_meaning__living_constitutionalist_reading, rights_claimants_in_evolving_contexts).
narrative_ontology:constraint_beneficiary(us_constitution_meaning__living_constitutionalist_reading, supreme_court_justices).
narrative_ontology:constraint_beneficiary(us_constitution_meaning__living_constitutionalist_reading, constitutional_law_academy).
narrative_ontology:constraint_beneficiary(us_constitution_meaning__living_constitutionalist_reading, rights_advocacy_litigators).
narrative_ontology:constraint_victim(us_constitution_meaning__living_constitutionalist_reading, democratic_majority_and_legislatures).
narrative_ontology:constraint_victim(us_constitution_meaning__living_constitutionalist_reading, parties_relying_on_settled_meaning).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(us_constitution_meaning__living_constitutionalist_reading, rights_claimants_in_evolving_contexts).
narrative_ontology:constraint_vindicates(us_constitution_meaning__living_constitutionalist_reading, judicial_supremacy_doctrine).
narrative_ontology:constraint_vindicates(us_constitution_meaning__living_constitutionalist_reading, moral_progress_thesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold final authority over what the Constitution means and exercise it by carrying enduring principles into circumstances the text did not name. Their authority is not self-enforcing: it rests on the other branches and the public continuing to treat their readings as binding, and it can be repudiated (Dred Scott, Plessy, Dobbs). Their professional identity is fused with the interpretive role, so abandoning the method is not an available move even when it costs legitimacy; they can only reinterpret what fidelity requires.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__living_constitutionalist_reading, supreme_court_justices, agenda_setter,
    institutional, generational, identity_locked, national).

% Bring claims arising in circumstances unknown at ratification: new technologies, medical capacities, family forms, carceral conditions. They gain when the Court reads an enduring principle into the new circumstance and lose when it does not; they cannot choose the judges, the timing, or the consensus that will be attributed to them. Their rights are contingent on a moral understanding they do not control, which is why they are beneficiaries in structure and payers in experience.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__living_constitutionalist_reading, rights_claimants_in_evolving_contexts, beneficiary,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(us_constitution_meaning__living_constitutionalist_reading, rights_claimants_in_evolving_contexts, payer).

% Produces and transmits the theory, trains the judges and advocates who apply it, and earns standing from elaboration whether doctrine expands or contracts. Its members move among universities, courts, and advocacy organizations, so their position is mobile and their prestige is not tied to any single doctrinal outcome.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__living_constitutionalist_reading, constitutional_law_academy, beneficiary,
    moderate, generational, mobile, national).

% Select test claims, litigate them for decades, and build the record that lets the Court see a situation as ripe. Their organizational fortunes track the doctrinal trajectory, and they obtain access and influence that individual claimants cannot; they are constrained by the docket and by which consensus the Court is willing to recognize.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__living_constitutionalist_reading, rights_advocacy_litigators, beneficiary,
    organized, biographical, constrained, national).

% Enact policy through ordinary politics and then see it displaced by judicial application of evolving meaning. They sometimes gain when the Court protects rights they could not have enacted, but the standing cost is that their enactments are reversible without their consent. Their remedies - amendment, jurisdiction limits, court restructuring, elections - are slow, uncertain, or legitimacy-destroying, so mostly they absorb the rulings.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__living_constitutionalist_reading, democratic_majority_and_legislatures, payer,
    organized, biographical, constrained, national).

% Arranged their lives around the meaning in force when they acted: contracts, property, family arrangements, criminal exposure, professional licenses. When the Court's understanding shifts, their expectations are the least protected interest in the system and they are rarely represented in the case that changes it; there is no opt-out from constitutional application.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__living_constitutionalist_reading, parties_relying_on_settled_meaning, payer,
    powerless, biographical, constrained, national).

% Would have views about whether the Court's reading matches the moral consensus attributed to them, but has no practical channel between elections; their consensus is assembled from advocacy networks, briefs, and elite opinion rather than sampled. They bear the outcome without participating in the interpretation.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__living_constitutionalist_reading, unmobilized_public, excluded,
    powerless, biographical, constrained, national).

% Will live under the meanings fixed today - both the expanded rights and the precedents that retrench them - and cannot participate in producing them. The reading claims to serve their adaptability, but it also binds them to the Court's current synthesis, which they inherit without consent.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__living_constitutionalist_reading, future_generations, excluded,
    powerless, generational, trapped, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(us_constitution_meaning__living_constitutionalist_reading, supreme_court_justices).
narrative_ontology:fixing_cost_class(us_constitution_meaning__living_constitutionalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the intergenerational adaptation problem: a text ratified in the eighteenth century must govern a society its authors could not foresee, and Article V supermajorities make formal revision nearly unavailable for contested questions. The arrangement also supplies a single authoritative reading on which legislatures, executives, litigants, and lower courts can coordinate at any given time.
% TRANSFER_FUNCTION: Moves interpretive authority over policy from legislatures and electorates to courts and the legal-professional class, and moves the benefits and burdens of rights recognition to claimants whose situations did not exist at ratification. Materially: professional prestige and institutional power flow toward the legal sector, policy control flows away from the political branches, and settled expectations flow from relying parties to whoever the Court currently favors.
% ABSENT_VOICES: Future generations, who will live under meanings produced today and have no seat in the conversation; and the unmobilized public, whose supposed moral consensus is constructed from advocacy networks, briefs, and elite opinion rather than sampled. Both are excluded seats in the stakeholder set. Dissenting jurists are not absent - they file briefs, dissent, and currently hold the Court - which is why their objection registers as a competing reading rather than an excluded voice.
% DISAPPEARANCE_RATIONALE: Overnight disappearance would unmake a large body of doctrine that rests on evolving application: substantive due process, Eighth Amendment proportionality, Fourth Amendment reasonableness, equal protection applied to new classifications, and incorporation. Legislatures would regain authority the Court has exercised, litigants would lose causes of action, the academy's central research program would dissolve, and the amendment machinery would face demands it was not built to process. The world rearranges, though not necessarily for the better in any party's estimation.
% FOUNDING_PROBLEM: A fixed text ratified in 1787-1791 must govern a society its authors could not foresee, and Article V's supermajority requirements make formal revision nearly unavailable for contested questions; without adaptation the constitutional order would either lose legitimacy or be changed extra-constitutionally.
% FOUNDING_PROBLEM_CORROBORATION: The public amendment record corroborates the problem from outside the benefiting parties: 27 amendments in over two centuries, clustered in 1791-1804 and 1865-1870, with long gaps across the most contested questions. Originalist jurists corroborate the persistence of hard cases and underdeterminacy while disputing that judicial adaptation is the remedy. No outside source corroborates the further claim that judges reliably track moral progress: critics cite Dred Scott, Plessy, Buck v. Bell, Korematsu, and Dobbs as evidence that the method produces whichever consensus the Court's majority holds.
narrative_ontology:disappearance_verdict(us_constitution_meaning__living_constitutionalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(us_constitution_meaning__living_constitutionalist_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(us_constitution_meaning__living_constitutionalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(us_constitution_meaning__living_constitutionalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(us_constitution_meaning__living_constitutionalist_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(us_constitution_meaning__living_constitutionalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(us_constitution_meaning__living_constitutionalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(us_constitution_meaning__living_constitutionalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.52): the arrangement moves real policy authority from the political branches to the Court and distributes rights outcomes unevenly across claimants, but it also produces genuine goods (intergenerational adaptation, recognition of claims the political process would not reach). Suppression is comparatively low (0.40) because the constraint does not close off rival readings or political pushback - originalists hold the Court today and amendment campaigns run continuously - although judicial supremacy does foreclose final legislative interpretation. Theater is moderate (0.42): the 'enduring principles' half does real constraining work in many cases, but outcome-driven reasoning is frequently dressed as principle, and the ratio rises monotonically as doctrine thickens. Accessibility collapse (0.45) reflects that alternatives - sibling readings, amendment, jurisdiction limits, court restructuring - remain available but none is cheap. Resistance (0.72) is high: the reading is actively repudiated by an organized originalist coalition, by states, and by political actors. The measurement series runs on one shared grid (1789, 1868, 1937, 1954, 1973, 1992, 2010, 2026): base_extractiveness is highest after Reconstruction (0.64 at 1868), when the same adaptive method entrenched subordination, falls through the rights-expansion era (0.45 at 1973), and rises again in the retrenchment era (0.52 at 2026). The claimed type and the metrics are authored independently; if the engine computes a different type from these metrics, that divergence is the measurement, not an error to reconcile.
 *
 * PERSPECTIVAL GAP:
 *   From the justices' seat the constraint is a burden: they are bound by text, precedent, and legitimacy, and their readings are repudiated. From the rights claimant's seat it is a lottery: recognition depends on a consensus they cannot influence. From the legislature's seat it is a transfer: enacted policy is displaced without a veto. From the relying party's seat it is expropriation of settled expectations. From the excluded public's seat it is representation without election. The engine computes these divergences per seat from the declared power and exit options; the narrative does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (low d): the legal academy and advocacy litigators, who gain standing and influence from the arrangement regardless of doctrinal direction; and rights claimants, whose situations track the Court's evolving consensus but who bear contingency costs, which is why they carry secondary_role payer. The justices are declared beneficiaries of the interpretive authority they exercise, but an explicit override (institutional, d=0.30) raises their directionality from the pure-beneficiary end: their authority is contingent on compliance, bounded by text and precedent, and periodically repudiated, so the structural derivation would overstate their subsidy. Targets (high d): legislatures and parties relying on settled meaning, whose enactments and expectations are displaced by judicial application and who have no cheap exit - amendment is prohibitive and there is no opt-out from constitutional application.
 *
 * MANDATROPHY ANALYSIS:
 *   The adaptation function is live, so this is not a case of an expired mandate; the risk runs the other way. If the 'enduring principles' component were shown to do no constraining work - if any outcome were defensible under the method - the constraint would degrade toward a pure power transfer, and the theater ratio would be the leading indicator. If, conversely, the Court were shown to be tightly bound by text, history, and precedent, the constraint would collapse toward rope or mountain. The classification keeps both halves visible, and the omega adaptation_versus_judicial_power records the unresolved question. The prohibitive fixing cost is not an accident of doctrine: replacing the method entirely would require either Article V amendment or a sustained multi-generational judicial realignment against the legal-professional ecosystem the arrangement supports.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    time_index_of_constitutional_meaning,
    'At what time is the authoritative semantic content of the constitutional text fixed: the ratification moment, or the moment of application?',
    'Historical-linguistic evidence about what ratifiers and their contemporaries understood the clauses to authorize, versus evidence about what later generations have taken them to authorize; the practical test is whether the text''s content is treated as changeable by non-amendment acts of interpretation.',
    'This is where the kernel us_constitution_meaning is contested. If meaning is time-indexed to application, this living_constitutionalist_reading and the originalist_reading are two distinct constraints over one text with different epsilon; if meaning is fixed, the living reading reduces to a claim about application only and converges on the originalist constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(time_index_of_constitutional_meaning, conceptual, 'Committer-axis location for the living reading of us_constitution_meaning: the time-index of semantic content.').

omega_variable(
    authority_grounding_lineage_vs_practice,
    'Does this reading''s authority derive from fidelity to founding principles (lineage) or from the ongoing practice of the political community (practice)?',
    'Inspect the reading''s own legitimacy arguments: if they cite the founders'' principles and continuity, the grounding is lineage; if they cite contemporary consent and living practice, it is practice. Where both are cited interchangeably, the framing is under-determined by the reading''s own materials.',
    'Under lineage, the living reading is continuous with the originalist sibling and differs only in application; under practice, it is a distinct authority structure that displaces the founding text as the ultimate standard, changing the cs_pattern classification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(authority_grounding_lineage_vs_practice, conceptual, 'Framing under-determination for cs_structure.authority_grounding (practice chosen over lineage).').

omega_variable(
    adaptation_versus_judicial_power,
    'Is judicial adaptation primarily a coordination service (intergenerational updating) or an extraction of authority from democratic institutions?',
    'Measure whether the Court''s outcomes track the median voter or the legal-professional consensus, and whether the profession''s influence grows regardless of outcome; add comparative evidence from jurisdictions with weaker judicial review.',
    'If coordination dominates, the constraint is rope-like; if extraction dominates, snare-like. The claimed tangled_rope depends on both being genuinely present.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(adaptation_versus_judicial_power, empirical, 'Whether the adaptive function and the power transfer are separable.').

omega_variable(
    consensus_construction,
    'How is ''contemporary moral consensus'' identified in practice, and does it match measured public opinion?',
    'Compare the sources the Court cites as consensus (legislative trends, amicus briefs, elite opinion, comparative law) against contemporaneous survey data.',
    'If consensus is constructed by advocacy networks rather than measured, the counter-majoritarian cost is compounded by a representation error - the Court speaks for a constituency it did not sample - raising the effective extraction from the excluded public.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consensus_construction, empirical, 'Whether the consensus the reading tracks is measured or constructed.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(us_constitution_meaning__living_constitutionalist_reading, 1789, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(us_c_tr_t1789, us_constitution_meaning__living_constitutionalist_reading, theater_ratio, 1789, 0.2).
narrative_ontology:measurement(us_c_tr_t1868, us_constitution_meaning__living_constitutionalist_reading, theater_ratio, 1868, 0.24).
narrative_ontology:measurement(us_c_tr_t1937, us_constitution_meaning__living_constitutionalist_reading, theater_ratio, 1937, 0.3).
narrative_ontology:measurement(us_c_tr_t1954, us_constitution_meaning__living_constitutionalist_reading, theater_ratio, 1954, 0.33).
narrative_ontology:measurement(us_c_tr_t1973, us_constitution_meaning__living_constitutionalist_reading, theater_ratio, 1973, 0.36).
narrative_ontology:measurement(us_c_tr_t1992, us_constitution_meaning__living_constitutionalist_reading, theater_ratio, 1992, 0.38).
narrative_ontology:measurement(us_c_tr_t2010, us_constitution_meaning__living_constitutionalist_reading, theater_ratio, 2010, 0.4).
narrative_ontology:measurement(us_c_tr_t2026, us_constitution_meaning__living_constitutionalist_reading, theater_ratio, 2026, 0.42).

% Extraction over time
narrative_ontology:measurement(us_c_be_t1789, us_constitution_meaning__living_constitutionalist_reading, base_extractiveness, 1789, 0.58).
narrative_ontology:measurement(us_c_be_t1868, us_constitution_meaning__living_constitutionalist_reading, base_extractiveness, 1868, 0.64).
narrative_ontology:measurement(us_c_be_t1937, us_constitution_meaning__living_constitutionalist_reading, base_extractiveness, 1937, 0.55).
narrative_ontology:measurement(us_c_be_t1954, us_constitution_meaning__living_constitutionalist_reading, base_extractiveness, 1954, 0.47).
narrative_ontology:measurement(us_c_be_t1973, us_constitution_meaning__living_constitutionalist_reading, base_extractiveness, 1973, 0.45).
narrative_ontology:measurement(us_c_be_t1992, us_constitution_meaning__living_constitutionalist_reading, base_extractiveness, 1992, 0.49).
narrative_ontology:measurement(us_c_be_t2010, us_constitution_meaning__living_constitutionalist_reading, base_extractiveness, 2010, 0.51).
narrative_ontology:measurement(us_c_be_t2026, us_constitution_meaning__living_constitutionalist_reading, base_extractiveness, 2026, 0.52).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(us_constitution_meaning__living_constitutionalist_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(us_constitution_meaning__living_constitutionalist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(us_constitution_meaning__living_constitutionalist_reading, us_constitution_meaning__originalist_reading).
narrative_ontology:affects_constraint(us_constitution_meaning__living_constitutionalist_reading, us_constitution_meaning__positivist_reading).

% DUAL FORMULATION NOTE:
% The us_constitution_meaning kernel decomposes into three readings that share a text but not a constraint: living (meaning indexed to contemporary practice), originalist (meaning fixed at ratification), and positivist (validity from formal enactment and institutional authority). They have different epsilon over the same kernel because the time-index of meaning changes who bears the interpretive cost. This reading is linked to both siblings as a constraint family; cs_structure.reading_relations uses the short reading ids while this edge list uses the full constraint ids.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(us_constitution_meaning__living_constitutionalist_reading, institutional, 0.3).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
