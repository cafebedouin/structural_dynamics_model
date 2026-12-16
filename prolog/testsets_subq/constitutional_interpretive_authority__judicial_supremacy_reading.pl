% ============================================================================
% CONSTRAINT STORY: constitutional_interpretive_authority__judicial_supremacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_interpretive_authority__judicial_supremacy_reading, []).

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
 *   constraint_id: constitutional_interpretive_authority__judicial_supremacy_reading
 *   human_readable: Judicial Supremacy in Constitutional Interpretation
 *   domain: legal/political/constitutional
 *
 * SUMMARY:
 *   This is the judicial-supremacy reading of the
 *   constitutional-interpretive-authority kernel: the arrangement in which a
 *   constitutional court holds final authority to say what the constitution
 *   means and to void legislative acts inconsistent with fundamental rights.
 *   The rule is presented as rights guardianship and legal necessity; critics
 *   read it as rule by an unelected professional class whose judgments
 *   override democratic outcomes. I claim it as tangled rope â a genuine
 *   coordination function and asymmetric transfer through the same structure.
 *   The metrics describe a moderately extractive, actively enforced
 *   arrangement whose performative share has grown as the guardianship
 *   narrative has outrun part of its empirical support. The claim/metric gap
 *   is deliberate: claimed_type is what I believe structurally true, the
 *   metrics are what I believe descriptively true, and the engine measures
 *   the divergence.
 *
 * KEY AGENTS:
 *   - constitutional_court: Primary agenda-setter and beneficiary (institutional/arbitrage) â holds final interpretive authority
 *   - elected_legislature: Primary target, secondarily a beneficiary of deflection (institutional/constrained) â its acts are subject to nullification
 *   - rights_claimant_groups: Conditional beneficiary (organized/constrained) â can win protection without elections
 *   - unsuccessful_claimants: Primary target (powerless/trapped) â finality closes both legal and political paths
 *   - electoral_demos: Primary target (organized/constrained) â loses outcomes with no accessible exit
 *   - constitutional_bar: Beneficiary (moderate/mobile) â professional apparatus of litigated meaning
 *   - non_justiciable_populations: Excluded (powerless/trapped) â absence produced by the court's own doctrines
 *   - comparative_constitutional_scholars: Analytical observer (analytical/analytical) â cross-jurisdiction evidence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_interpretive_authority__judicial_supremacy_reading, 0.55).
domain_priors:suppression_score(constitutional_interpretive_authority__judicial_supremacy_reading, 0.45).
domain_priors:theater_ratio(constitutional_interpretive_authority__judicial_supremacy_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_interpretive_authority__judicial_supremacy_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(constitutional_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(constitutional_interpretive_authority__judicial_supremacy_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_interpretive_authority__judicial_supremacy_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(constitutional_interpretive_authority__judicial_supremacy_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_interpretive_authority__judicial_supremacy_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_interpretive_authority__judicial_supremacy_reading, "Judicial Supremacy in Constitutional Interpretation").
narrative_ontology:topic_domain(constitutional_interpretive_authority__judicial_supremacy_reading, "legal/political/constitutional").

domain_priors:requires_active_enforcement(constitutional_interpretive_authority__judicial_supremacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_interpretive_authority__judicial_supremacy_reading, 'be0c3e6a-3d2a-4ab8-86f3-814d8164101c').
narrative_ontology:cs_kernel_codification('be0c3e6a-3d2a-4ab8-86f3-814d8164101c', fixed_text).
narrative_ontology:cs_authority_grounding('be0c3e6a-3d2a-4ab8-86f3-814d8164101c', lineage).
narrative_ontology:cs_interpretation_layer_present('be0c3e6a-3d2a-4ab8-86f3-814d8164101c').
narrative_ontology:cs_reading_relation('be0c3e6a-3d2a-4ab8-86f3-814d8164101c', constitutional_interpretive_authority__parliamentary_supremacy_reading, forecloses).
narrative_ontology:cs_reading_relation('be0c3e6a-3d2a-4ab8-86f3-814d8164101c', constitutional_interpretive_authority__coordinate_construction_reading, influences).
narrative_ontology:cs_axiom('be0c3e6a-3d2a-4ab8-86f3-814d8164101c', foundational, court_is_final_interpreter_of_constitutional_meaning).
narrative_ontology:cs_axiom_status(court_is_final_interpreter_of_constitutional_meaning, holdable).
narrative_ontology:cs_axiom_grounding('be0c3e6a-3d2a-4ab8-86f3-814d8164101c', court_is_final_interpreter_of_constitutional_meaning, conventional).
narrative_ontology:cs_axiom('be0c3e6a-3d2a-4ab8-86f3-814d8164101c', foundational, rights_guardianship_legitimates_judicial_coercion).
narrative_ontology:cs_axiom_status(rights_guardianship_legitimates_judicial_coercion, holdable).
narrative_ontology:cs_axiom_grounding('be0c3e6a-3d2a-4ab8-86f3-814d8164101c', rights_guardianship_legitimates_judicial_coercion, deontological).
narrative_ontology:cs_axiom('be0c3e6a-3d2a-4ab8-86f3-814d8164101c', secondary, judicial_review_empirically_improves_rights_protection).
narrative_ontology:cs_axiom_status(judicial_review_empirically_improves_rights_protection, holdable).
narrative_ontology:cs_axiom_grounding('be0c3e6a-3d2a-4ab8-86f3-814d8164101c', judicial_review_empirically_improves_rights_protection, empirically_contingent).
narrative_ontology:cs_reference_frame('be0c3e6a-3d2a-4ab8-86f3-814d8164101c', judicial_guardianship_framework).
narrative_ontology:cs_drift_state('be0c3e6a-3d2a-4ab8-86f3-814d8164101c', contemporary_legitimacy_contestation, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('be0c3e6a-3d2a-4ab8-86f3-814d8164101c', '').
narrative_ontology:cs_kernel_id(constitutional_interpretive_authority__judicial_supremacy_reading, constitutional_interpretive_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_interpretive_authority__judicial_supremacy_reading, constitutional_court).
narrative_ontology:constraint_beneficiary(constitutional_interpretive_authority__judicial_supremacy_reading, rights_claimant_groups).
narrative_ontology:constraint_beneficiary(constitutional_interpretive_authority__judicial_supremacy_reading, constitutional_bar).
narrative_ontology:constraint_victim(constitutional_interpretive_authority__judicial_supremacy_reading, elected_legislature).
narrative_ontology:constraint_victim(constitutional_interpretive_authority__judicial_supremacy_reading, unsuccessful_claimants).
narrative_ontology:constraint_victim(constitutional_interpretive_authority__judicial_supremacy_reading, electoral_demos).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(constitutional_interpretive_authority__judicial_supremacy_reading, elected_legislature).
narrative_ontology:constraint_vindicates(constitutional_interpretive_authority__judicial_supremacy_reading, constitutional_rights_priority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds final authority to say what the constitution means and to void statutes it finds inconsistent with fundamental rights. Chooses which constitutional questions to hear, sets the doctrinal framework the other branches must operate inside, and converts its readings into binding orders that the rest of the state enforces. Its authority is not self-executing: it runs on the other branches' continued compliance and on public acceptance of its legitimacy.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__judicial_supremacy_reading, constitutional_court, agenda_setter,
    institutional, generational, arbitrage, national).

% Enacts the statutes that the court may nullify. Must anticipate judicial preferences while legislating, because an adverse ruling wastes years of political work and hands a policy defeat to the opposing coalition. Also gains from the arrangement: contentious rights questions can be pushed onto the court, and members can campaign on positions they never have to resolve. Its power to determine constitutional meaning is subordinated to the court's, though it keeps appointment, jurisdiction, and amendment levers over time.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__judicial_supremacy_reading, elected_legislature, payer,
    institutional, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(constitutional_interpretive_authority__judicial_supremacy_reading, elected_legislature, beneficiary).

% Bring claims that courts can vindicate against legislative majorities. For groups whose claims track the court's doctrinal preferences, litigation is the one path to protection that does not require winning elections. The benefit is conditional: it depends on what the court chooses to hear and how it reads the text, and a group that has won a ruling can still see it narrowed or overruled.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__judicial_supremacy_reading, rights_claimant_groups, beneficiary,
    organized, biographical, constrained, national).

% Bring constitutional claims that are rejected. Once the court has ruled, the constitutional question is closed for them: the legislature is told the matter is settled and the lower courts are bound. They carry litigation costs and delay, and an adverse judgment forecloses the political path along with the legal one.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__judicial_supremacy_reading, unsuccessful_claimants, payer,
    powerless, biographical, trapped, national).

% Loses policy outcomes to judicial nullification and can respond only through slow channels: elections that change the court's composition over years, amendment procedures designed to be almost impossible, or court-curbing measures that cost legitimacy. It gains a forum that can check the other branches, but its own will is explicitly not the measure by which constitutional outcomes are judged.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__judicial_supremacy_reading, electoral_demos, payer,
    organized, generational, constrained, national).

% Lawyers, law professors, and clerks who argue, staff, and interpret the constitutional system. Their expertise is valuable precisely because constitutional meaning is litigated rather than legislated: they earn fees, professional standing, and influence from the court's centrality. They move between government, academia, and practice, which leaves them far less exposed to any single ruling than the parties to a case.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__judicial_supremacy_reading, constitutional_bar, beneficiary,
    moderate, biographical, mobile, national).

% Have grievances the constitutional system does not hear: harms courts treat as political questions, claims by people who cannot afford counsel, interests no litigant has standing to represent. Their position is defined by the court's own doctrines about what counts as a constitutional question, so their absence is produced by the same authority that speaks for the constitution.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__judicial_supremacy_reading, non_justiciable_populations, excluded,
    powerless, biographical, trapped, national).

% Study jurisdictions with different final-interpreter arrangements (judicial supremacy, parliamentary supremacy, dialogic models) and compare rights outcomes, legislative behavior, and legitimacy trajectories. They neither collect from nor pay into this arrangement directly, but their findings supply the evidence that the parties cite in the dispute over whether judicial finality is necessary.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__judicial_supremacy_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(constitutional_interpretive_authority__judicial_supremacy_reading, constitutional_court).
narrative_ontology:fixing_cost_class(constitutional_interpretive_authority__judicial_supremacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles what the constitution requires when the branches disagree, giving legislators, executives, and citizens a single authoritative answer to coordinate on instead of re-fighting every dispute politically; it also supplies a check on majorities that would otherwise judge their own powers.
% TRANSFER_FUNCTION: Moves final say over constitutional meaning from the elected branches to the judiciary: policy outcomes pass from legislative coalitions to the court's doctrinal framework, professional and institutional authority passes to the court and the bar, and the political cost of contentious rights questions passes from legislators to litigants and to the demos as a whole.
% ABSENT_VOICES: Non-justiciable populations are absent by the court's own doctrines (political questions, standing, access to counsel); the parliamentary-supremacy position is absent from the conversation inside the legal system; and the future losers of constitutional contests have no seat when doctrine is set. In comparative perspective, the excluded are often exactly those the rights-guardianship narrative claims to protect.
% DISAPPEARANCE_RATIONALE: If judicial nullification vanished overnight, constitutional meaning would default to the legislature or to open inter-branch contestation; statutes previously struck would revive; would-be claimants would have to pursue political rather than legal remedies; the bar's central practice would shrink; and the demos would gain direct control over questions it currently loses to the court. Because legislators, agencies, and litigants all act in anticipation of review, their behavior would change as well.
narrative_ontology:disappearance_verdict(constitutional_interpretive_authority__judicial_supremacy_reading, world_rearranges).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_interpretive_authority__judicial_supremacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_interpretive_authority__judicial_supremacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_interpretive_authority__judicial_supremacy_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_interpretive_authority__judicial_supremacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(constitutional_interpretive_authority__judicial_supremacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(constitutional_interpretive_authority__judicial_supremacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.55: final interpretive authority transfers policy outcomes from legislative coalitions to the court, and the professional apparatus around it captures status and revenue decoupled from any service rendered to losing parties. It is not higher because the court cannot enforce its own orders and must husband legitimacy with the other branches and the public, and because the coordination service (one answer instead of many) is real. Suppression is 0.45: no police force, but non-compliance is costly and rare, and doctrines of standing, justiciability, and finality keep most challenges out before they can be heard. Resistance is 0.60: jurisdiction stripping, court-curbing proposals, executive defiance, and appointment wars are all real. Accessibility collapse is 0.50: alternatives remain thinkable and live in other jurisdictions, but inside the system the court's finality is very hard to route around. Theater ratio is 0.40: rights guardianship is genuine in a substantial subset of cases, while an increasing share of activity is doctrinal maintenance whose outcomes track the appointment coalitions that produced the court. The measurement series share one time grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the court's seat the arrangement is the rule of law itself: principled adjudication of text and precedent, where losers lose in a neutral procedure. From the legislature's seat it is a veto held by appointees over the outcomes of electoral coalitions, exercised unpredictably and justified after the fact. From the unsuccessful claimant's seat it is a closed door: the political path is said to be estopped because the constitutional question has been decided. From the demos's seat it is a constraint on self-government with no accessible exit. From the bar's seat it is a thriving practice. The engine computes these differences from power, exit, and beneficiary/victim position, not from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   The constitutional court is the structural beneficiary of final interpretive authority: it selects questions, sets the framework, and its prestige grows with the scope of its authority, so d sits near the beneficiary end. The constitutional bar benefits from litigated rather than legislated meaning and sits beneficiary-side too. Rights claimant groups are beneficiaries, conditionally. The elected legislature is a target: its outputs are voided and it must anticipate judicial preferences, putting d toward the target end, though it also gains deflection, which is why it carries a secondary beneficiary role. Unsuccessful claimants and the electoral demos are the fullest targets: they carry finality with no offsetting collection. The excluded populations sit outside the derivation because their relation is absence from the conversation rather than extraction by it. No directionality override is used: overrides are keyed to power atoms, both institutional actors share one atom, and the beneficiary/victim declarations already separate their structural positions.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was to bind a sovereign legislature to constitutional limits without violence and without the legislature judging its own cause. Several of its functions may now be carried by other mechanisms (entrenched constitutional culture, electoral accountability, federalism and institutional competition, statutory rights regimes), while the court's authority persists because its beneficiaries are concentrated and fixing it is prohibitive. Whether the mandate is dead is recorded as contested rather than resolved: the court attests the problem is live, outside observers attest it is substantially solved, and the evidence is genuinely mixed. Claiming tangled rope prevents two errors: reading it as pure rope would take the guardianship narrative at face value and ignore the transfer to the judiciary; reading it as pure snare would erase a real coordination service and treat every constitutional right as pretext. The metrics decide nothing by themselves; the theater ratio and the temporal rise in extractiveness are the evidence the engine tracks for mandatrophy.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Is judicial supremacy, parliamentary supremacy, or coordinate construction the correct reading of the constitutional-interpretive-authority kernel?',
    'Comparative institutional analysis across jurisdictions with different final-interpreter arrangements (US judicial supremacy, UK parliamentary supremacy, dialogic and coordinate models), plus normative argument about the grounds of constitutional authority.',
    'If a sibling reading better captures the kernel, this constraint''s beneficiary set, directionality, and extractiveness shift: under parliamentary supremacy the judiciary would be a target rather than a beneficiary, and under coordinate construction no single seat would capture final authority.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Which reading of the kernel is correct.').

omega_variable(
    rights_protection_countermajoritarian_effect,
    'Does judicial review actually improve rights outcomes compared with legislative supremacy, or does it merely relocate rights decisions to an unaccountable body with its own preferences?',
    'Empirical comparison of rights outcomes across judicial-review and non-judicial-review jurisdictions; analysis of case outcomes against legislative preferences; natural experiments from jurisdiction-stripping episodes.',
    'If judicial review provides little rights advantage, the coordination function is thin and the measured extraction is closer to pure rent; if it provides a substantial advantage, part of the extraction is the price of the coordination itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(rights_protection_countermajoritarian_effect, empirical, 'Whether judicial supremacy protects rights better than the alternatives it displaces.').

omega_variable(
    beneficiary_capture_court_versus_bar,
    'Do the gains from interpretive authority accrue primarily to the court as an institution, to the legal profession, or to the rights-claimant groups whose claims succeed?',
    'Analysis of where professional and institutional resources concentrate: docket control, clerkship and bar economics, and litigation outcomes by party type.',
    'If the gains are captured mainly by the bar rather than by rights claimants, the directionality of the beneficiary set shifts and the arrangement looks more like professional extraction than rights coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_capture_court_versus_bar, empirical, 'Where the gains from judicial supremacy actually land.').

omega_variable(
    legislative_anticipation_effect,
    'How much does the shadow of judicial nullification shape legislation that is never challenged?',
    'Empirical study of legislative drafting and legislative histories referencing constitutional risk; comparison with jurisdictions lacking review.',
    'If anticipation is large, the suppression metric understates the constraint''s force because the most effective suppression never produces a case; if small, the court''s authority is mostly retrospective.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(legislative_anticipation_effect, empirical, 'Unobservable anticipation effects on legislation.').

omega_variable(
    kernel_referent_text_or_tradition,
    'Is the kernel the constitutional text itself or the interpretive tradition that has grown above it?',
    'Compare classifications under a text-as-kernel framing versus a tradition-as-kernel framing; examine whether the court''s authority tracks the text''s determinacy or the tradition''s stability.',
    'Under the text framing, kernel_codification is fixed_text and authority grounding is lineage; under the tradition framing, codification is closer to implicit and authority is closer to practice, which changes the drift analysis and the weight of the interpretation layer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_referent_text_or_tradition, conceptual, 'Whether the kernel is the text or the interpretive tradition layered above it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_interpretive_authority__judicial_supremacy_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t0, constitutional_interpretive_authority__judicial_supremacy_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(cons_tr_t10, constitutional_interpretive_authority__judicial_supremacy_reading, theater_ratio, 10, 0.26).
narrative_ontology:measurement(cons_tr_t20, constitutional_interpretive_authority__judicial_supremacy_reading, theater_ratio, 20, 0.31).
narrative_ontology:measurement(cons_tr_t30, constitutional_interpretive_authority__judicial_supremacy_reading, theater_ratio, 30, 0.35).
narrative_ontology:measurement(cons_tr_t40, constitutional_interpretive_authority__judicial_supremacy_reading, theater_ratio, 40, 0.38).
narrative_ontology:measurement(cons_tr_t50, constitutional_interpretive_authority__judicial_supremacy_reading, theater_ratio, 50, 0.4).
narrative_ontology:measurement(cons_tr_t60, constitutional_interpretive_authority__judicial_supremacy_reading, theater_ratio, 60, 0.4).

% Extraction over time
narrative_ontology:measurement(cons_be_t0, constitutional_interpretive_authority__judicial_supremacy_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(cons_be_t10, constitutional_interpretive_authority__judicial_supremacy_reading, base_extractiveness, 10, 0.38).
narrative_ontology:measurement(cons_be_t20, constitutional_interpretive_authority__judicial_supremacy_reading, base_extractiveness, 20, 0.44).
narrative_ontology:measurement(cons_be_t30, constitutional_interpretive_authority__judicial_supremacy_reading, base_extractiveness, 30, 0.48).
narrative_ontology:measurement(cons_be_t40, constitutional_interpretive_authority__judicial_supremacy_reading, base_extractiveness, 40, 0.52).
narrative_ontology:measurement(cons_be_t50, constitutional_interpretive_authority__judicial_supremacy_reading, base_extractiveness, 50, 0.54).
narrative_ontology:measurement(cons_be_t60, constitutional_interpretive_authority__judicial_supremacy_reading, base_extractiveness, 60, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t0, constitutional_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(cons_su_t10, constitutional_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 10, 0.33).
narrative_ontology:measurement(cons_su_t20, constitutional_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 20, 0.39).
narrative_ontology:measurement(cons_su_t30, constitutional_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 30, 0.43).
narrative_ontology:measurement(cons_su_t40, constitutional_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 40, 0.46).
narrative_ontology:measurement(cons_su_t50, constitutional_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 50, 0.47).
narrative_ontology:measurement(cons_su_t60, constitutional_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 60, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_interpretive_authority__judicial_supremacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(constitutional_interpretive_authority__judicial_supremacy_reading, constitutional_interpretive_authority__parliamentary_supremacy_reading).
narrative_ontology:affects_constraint(constitutional_interpretive_authority__judicial_supremacy_reading, constitutional_interpretive_authority__coordinate_construction_reading).

% DUAL FORMULATION NOTE:
% The constitutional-interpretive-authority kernel decomposes into three readings with different Îµ. They share the kernel commitment that constitutional meaning must be authoritatively settled and differ on which seat settles it. Îµ differs across them because the beneficiary/victim structure differs: under judicial supremacy the judiciary is beneficiary and the legislature the target; under parliamentary supremacy the direction reverses; under coordinate construction no single seat captures finality and the extraction is distributed through ongoing contestation. The network links let contamination analysis propagate legitimacy degradation across the family, since the shared kernel's credibility shifts for all three at once.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
