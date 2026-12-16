% ============================================================================
% CONSTRAINT STORY: constitutional_text__judicial_supremacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_text__judicial_supremacy_reading, []).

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
 *   constraint_id: constitutional_text__judicial_supremacy_reading
 *   human_readable: Judicial Supremacy over Constitutional Meaning
 *   domain: constitutional_theory/political_philosophy/comparative_law
 *
 * SUMMARY:
 *   Judicial supremacy is the reading of the constitutional text in which
 *   courts hold final authority over constitutional meaning, so that a
 *   judicial holding of invalidity is conclusive for the other branches. The
 *   reading does real coordination work: it supplies one answer where
 *   legislature, executive, and public would otherwise press competing ones,
 *   and it enforces constitutional precommitments against transient
 *   majorities. It also performs a real transfer: final authority over the
 *   validity of legislation moves from elected bodies to the bench, and the
 *   alternatives (legislative override, popular constitutionalism) are
 *   structurally foreclosed rather than merely disfavored. The constraint is
 *   claimed as tangled rope because coordination and extraction run through
 *   the same structure; the metrics are authored independently of that claim,
 *   from what the arrangement's operation actually looks like. This story is
 *   one member of the constitutional_text family: the sibling readings locate
 *   finality in the legislature or in the demos, and the family is linked
 *   through the network section.
 *
 * KEY AGENTS:
 *   - constitutional_courts: agenda setter and institutional beneficiary (institutional power / constrained exit) - holds final interpretive authority
 *   - rights_claimants: beneficiary (powerless / constrained) - receive rights protection where the court hears them
 *   - legislative_bodies: payer (organized / constrained) - lose policy control to invalidation
 *   - democratic_majorities: payer (powerless / constrained) - bear policy losses without a direct vote on the interpreters
 *   - popular_constitutionalist_movements: excluded (moderate / constrained) - contest the court's finality but hold no authoritative seat
 *   - comparative_constitutional_scholars: analytical observer (analytical / analytical) - compare systems of finality
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_text__judicial_supremacy_reading, 0.58).
domain_priors:suppression_score(constitutional_text__judicial_supremacy_reading, 0.62).
domain_priors:theater_ratio(constitutional_text__judicial_supremacy_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_text__judicial_supremacy_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(constitutional_text__judicial_supremacy_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(constitutional_text__judicial_supremacy_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_text__judicial_supremacy_reading, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(constitutional_text__judicial_supremacy_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_text__judicial_supremacy_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_text__judicial_supremacy_reading, "Judicial Supremacy over Constitutional Meaning").
narrative_ontology:topic_domain(constitutional_text__judicial_supremacy_reading, "constitutional_theory/political_philosophy/comparative_law").

domain_priors:requires_active_enforcement(constitutional_text__judicial_supremacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_text__judicial_supremacy_reading, '932cdf33-6966-4264-82dc-1e05907927d3').
narrative_ontology:cs_kernel_codification('932cdf33-6966-4264-82dc-1e05907927d3', fixed_text).
narrative_ontology:cs_authority_grounding('932cdf33-6966-4264-82dc-1e05907927d3', lineage).
narrative_ontology:cs_interpretation_layer_present('932cdf33-6966-4264-82dc-1e05907927d3').
narrative_ontology:cs_reading_relation('932cdf33-6966-4264-82dc-1e05907927d3', constitutional_text__legislative_sovereignty_reading, forecloses).
narrative_ontology:cs_reading_relation('932cdf33-6966-4264-82dc-1e05907927d3', constitutional_text__popular_sovereignty_reading, coexists_with).
narrative_ontology:cs_axiom('932cdf33-6966-4264-82dc-1e05907927d3', foundational, judicial_finality_over_constitutional_meaning).
narrative_ontology:cs_axiom_status(judicial_finality_over_constitutional_meaning, holdable).
narrative_ontology:cs_axiom_grounding('932cdf33-6966-4264-82dc-1e05907927d3', judicial_finality_over_constitutional_meaning, conventional).
narrative_ontology:cs_axiom('932cdf33-6966-4264-82dc-1e05907927d3', foundational, countermajoritarian_rights_priority).
narrative_ontology:cs_axiom_status(countermajoritarian_rights_priority, holdable).
narrative_ontology:cs_axiom_grounding('932cdf33-6966-4264-82dc-1e05907927d3', countermajoritarian_rights_priority, deontological).
narrative_ontology:cs_axiom('932cdf33-6966-4264-82dc-1e05907927d3', secondary, natural_justice_above_enacted_law).
narrative_ontology:cs_axiom_status(natural_justice_above_enacted_law, overridden).
narrative_ontology:cs_axiom_grounding('932cdf33-6966-4264-82dc-1e05907927d3', natural_justice_above_enacted_law, deontological).
narrative_ontology:cs_reference_frame('932cdf33-6966-4264-82dc-1e05907927d3', judicial_finality_as_settlement_norm).
narrative_ontology:cs_drift_state('932cdf33-6966-4264-82dc-1e05907927d3', contemporary_popular_constitutionalist_challenge, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('932cdf33-6966-4264-82dc-1e05907927d3', '').
narrative_ontology:cs_kernel_id(constitutional_text__judicial_supremacy_reading, constitutional_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_text__judicial_supremacy_reading, constitutional_courts).
narrative_ontology:constraint_beneficiary(constitutional_text__judicial_supremacy_reading, rights_claimants).
narrative_ontology:constraint_victim(constitutional_text__judicial_supremacy_reading, legislative_bodies).
narrative_ontology:constraint_victim(constitutional_text__judicial_supremacy_reading, democratic_majorities).
narrative_ontology:constraint_vindicates(constitutional_text__judicial_supremacy_reading, constitution_as_enforceable_higher_law).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the final word on what the constitutional text means. When legislation is challenged, the court decides whether it stands, and its holding binds the other branches. The court commands no army and controls no budget: its judgments are carried out because officials and the public treat them as law. Its authority is exercised through written opinions that must persuade, and its institutional standing is inseparable from the interpretive office it holds.
narrative_ontology:constraint_stakeholder(constitutional_text__judicial_supremacy_reading, constitutional_courts, agenda_setter,
    institutional, generational, constrained, national).

% Individuals and minority groups who believe a law violates their constitutional rights. They petition the court for relief, but access depends on standing doctrine, the court's discretion over its docket, and the court's reading of the right. A win gives them protection the political majority could not easily take back; a loss leaves them with the majority's policy and the amendment or electoral route as their remaining recourse.
narrative_ontology:constraint_stakeholder(constitutional_text__judicial_supremacy_reading, rights_claimants, beneficiary,
    powerless, biographical, constrained, national).

% Pass legislation and then see it tested in court. A judicial invalidation removes the policy without their consent and without an election. They can respond by redrafting the statute, pursuing a constitutional amendment that usually requires supermajorities, proposing changes to the courts' structure or jurisdiction, or accepting the loss. They must anticipate the court's reading while drafting, which shapes what they attempt before any ruling exists.
narrative_ontology:constraint_stakeholder(constitutional_text__judicial_supremacy_reading, legislative_bodies, payer,
    organized, generational, constrained, national).

% Vote for policies and representatives, then find some outcomes placed beyond their reach by courts they cannot vote out in the ordinary course. Their correctives are elections that shape who appoints judges, amendment campaigns that demand more than a majority, or pressure to restructure the bench. They carry the policy losses without a direct exit and without a vote on the interpreters.
narrative_ontology:constraint_stakeholder(constitutional_text__judicial_supremacy_reading, democratic_majorities, payer,
    powerless, biographical, constrained, national).

% Argue that constitutional meaning belongs to a mobilized public rather than to a bench. They press their readings through protest, scholarship, electoral campaigns, and efforts to curb or reshape the courts. They hold no seat where final meaning is declared, so their success depends on persuading the court itself, the appointing branches, or a supermajority to change the text.
narrative_ontology:constraint_stakeholder(constitutional_text__judicial_supremacy_reading, popular_constitutionalist_movements, excluded,
    moderate, generational, constrained, national).

% Study how different constitutional systems allocate final interpretive authority, from strong judicial review to parliamentary sovereignty to hybrid override mechanisms. They are bound by no single system's rulings, but their evidence comes from the seats inside each system, and their classifications of judicial supremacy are used by courts, legislatures, and reformers elsewhere.
narrative_ontology:constraint_stakeholder(constitutional_text__judicial_supremacy_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(constitutional_text__judicial_supremacy_reading, constitutional_courts).
narrative_ontology:fixing_cost_class(constitutional_text__judicial_supremacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single, final answer to what the constitutional text means, so that the branches, subnational governments, and citizens can act on one reading instead of contesting indefinitely. It also enforces precommitments: rules adopted in calmer times against the decisions of transient majorities.
% TRANSFER_FUNCTION: Moves final interpretive authority over constitutional meaning from legislatures and electorates to courts, and with it control over the validity of legislation. In the other direction it moves legitimacy and compliance from the political branches to the bench, and delivers rights remedies to those who can get a hearing.
% ABSENT_VOICES: The mobilized public and coordinate-branch officials who claim coequal authority to interpret the constitution are not seated at the point of final judgment; they speak only through amendment campaigns, elections, or pressure on the courts. Legislatures in systems with override mechanisms would also be heard differently. Their objection is that final meaning is settled by unelected judges.
% DISAPPEARANCE_RATIONALE: If judicial finality vanished overnight, constitutional disputes would return to the political branches: legislatures would become the judges of their own powers, executive officials would press rival readings, and the rights claimants who rely on courts would lose their forum. The docket, the appointment fights, the legal profession, and the amendment politics that surround the bench would all reorganize around a different locus of authority.
% FOUNDING_PROBLEM: A written constitution limits a legislature that would otherwise be judge of its own powers. Who decides when the legislature has crossed the line, and how is that answer made binding?
% FOUNDING_PROBLEM_CORROBORATION: Courts and the constitutional bar attest that the founding problem is still live and that judicial settlement is the answer. Legislative bodies, political scientists, and comparative evidence from Westminster systems attest that legislatures can protect rights and that the problem may have been solved by other means. No party outside the benefiting set attests that judicial finality is the only workable solution.
narrative_ontology:disappearance_verdict(constitutional_text__judicial_supremacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(constitutional_text__judicial_supremacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_text__judicial_supremacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_text__judicial_supremacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_text__judicial_supremacy_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_text__judicial_supremacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(constitutional_text__judicial_supremacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(constitutional_text__judicial_supremacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58) reflects a substantial but bounded transfer: the court controls the validity of legislation, but it is itself bound by a text, by precedent, and by the need to persuade a professional audience, so the transfer is not pure rent. Suppression (0.62) is higher than the raw rate of invalidation would suggest because legislative override is unavailable and amendment is supermajoritarian; the alternatives are costly rather than absent, since jurisdiction-stripping, court restructuring, and open defiance remain live. Theater (0.30) is modest: most adjudication does real work, but declaratory remedies without enforcement, avoidance doctrines, and invalidation that never reaches powerful interests are performative components. Accessibility collapse (0.70): once finality is settled, the alternative forums for constitutional meaning are largely foreclosed in practice. Resistance (0.45): departmentalist claims, popular constitutionalism, and court-curbing proposals are persistent. The measurement series traces the accretion of finality from a modest claim of review to a settled norm of supremacy, with suppression rising as the override norm eroded.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge by design. From the bench, the arrangement is the rule of law: a written constitution that binds the legislature needs an interpreter, and courts are the least dangerous branch because they control neither purse nor sword. From the legislative seat, the same structure is a veto on policy that no electorate can reverse in the ordinary course. From the democratic-majority seat, it is an unelected constraint on self-government. From the rights-claimant's seat, it is the one forum where a minority can defeat a majority, though its doors open selectively and only for some claims. popular_constitutionalist_movements experience the arrangement as exclusion rather than extraction: they are governed by a finality they contest but hold no authoritative seat. The engine computes these divergences from power, exit, and directionality; the claimed type does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   constitutional_courts is in the beneficiary set because the constraint subsidizes its authority: it collects interpretive finality and institutional standing. It is also bound by the text and dependent on coordinate-branch compliance, so it is not a pure beneficiary, but its exit is constrained rather than trapped and its benefit is direct. rights_claimants benefit only when the court hears them; they are powerless and constrained, which should keep them near the beneficiary end without reaching the extreme. legislative_bodies and democratic_majorities are the targets: they lose control over policy outcomes, and their exits (amendment, court reform) are supermajoritarian or norm-breaking, so their d should sit near the target end. popular_constitutionalist_movements are excluded rather than targeted: they are not bound by a ruling they had no part in making, but they have no authoritative seat either, so their position is closer to symmetric than to either extreme. comparative_constitutional_scholars are analytical: no cost, no benefit, no exit question.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether judicial supremacy is coordination with overhead (rope) or extraction with a coordination story (snare). Both errors are available: the bench's self-description makes the settlement function vivid and the transfer invisible; the critical literature makes the transfer vivid and the settlement function invisible. Tangled rope holds that both are real and run through the same structure, and the metrics (extractiveness 0.58, suppression 0.62, theater 0.30) are authored to describe the arrangement rather than to land in that type. The R5 genealogy is where obsolescence would show: if the founding problem (a legislature judging its own powers) is dead while the world would still rearrange around the courts, the arrangement is a zombie maintained for its beneficiaries. I author the status as contested because the comparative evidence cuts both ways: legislatures in systems without strong review do protect rights, and legislatures also do self-deal. The mismatch consumer reads the status x disappearance pair rather than the flattering origin story, so the honest input matters more than the narrative.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the constitutional_text kernel, locating final interpretive authority in courts. What would the sibling readings change structurally?',
    'Compare against the legislative_sovereignty_reading and popular_sovereignty_reading stories: legislative sovereignty moves the finality seat to the legislature, with courts advising and override or notwithstanding clauses carrying the last word; popular sovereignty moves it to the demos through amendment, convention, or revolution.',
    'If either sibling reading is adopted, the beneficiary set flips (legislatures or the demos become the final interpreters) and the directionality of the rights-claimant and democratic-majority seats changes accordingly.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel structure: the readings differ on where final interpretive authority is seated.').

omega_variable(
    rights_protection_vs_settlement,
    'Does judicial supremacy deliver better rights protection than legislative interpretation would, or is the rights story cover for the settlement function courts actually perform?',
    'Comparative natural experiments: rights outcomes in Westminster systems, in systems with legislative override (for example the Canadian notwithstanding clause), and in systems with strong review; plus case-level analysis of which claims succeed.',
    'If courts do not outperform legislatures, the coordination half of the story is thinner than claimed and the measured extraction is closer to pure transfer; if they do, part of the extraction is the price of the coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rights_protection_vs_settlement, empirical, 'Whether the rights-protection function is real or is cover for the transfer.').

omega_variable(
    countermajoritarian_policy_shift,
    'How much policy is actually removed from majoritarian control by judicial invalidation, versus how much invalidation is anticipated and absorbed by legislatures?',
    'Coding of invalidated statutes by policy salience, plus measurement of legislative anticipation through drafting designed to survive review.',
    'Low realized shift with high anticipation would mean the extraction operates through internalized constraint rather than overt invalidation, raising effective suppression above the observable invalidation rate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(countermajoritarian_policy_shift, empirical, 'Realized versus anticipated removal of policy from majoritarian control.').

omega_variable(
    suppression_structural_or_internalized,
    'Is the suppression of legislative alternatives structural (doctrine and entrenchment) or internalized (legislators self-censoring in anticipation of review)?',
    'Compare jurisdictions with and without strong review for legislative drafting behavior; survey legislators'' perceived constraints; observe post-invalidation behavior.',
    'If internalized, the effective suppression persists even where formal review is weakened, and the constraint''s extraction is higher than the invalidation rate suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_or_internalized, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    enforcement_dependence,
    'How much does judicial finality depend on coordinate-branch compliance versus on the legitimacy of the bench?',
    'Historical case analysis of defiance and noncompliance episodes; measurement of compliance rates with unpopular rulings.',
    'If compliance is fragile, the arrangement is less a settled constraint than an ongoing bargain, and the courts'' beneficiary position is more conditional than the derivation assumes.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(enforcement_dependence, empirical, 'Whether finality rests on compliance or on legitimacy.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_text__judicial_supremacy_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t0, constitutional_text__judicial_supremacy_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(cons_tr_t6, constitutional_text__judicial_supremacy_reading, theater_ratio, 6, 0.14).
narrative_ontology:measurement(cons_tr_t12, constitutional_text__judicial_supremacy_reading, theater_ratio, 12, 0.19).
narrative_ontology:measurement(cons_tr_t18, constitutional_text__judicial_supremacy_reading, theater_ratio, 18, 0.23).
narrative_ontology:measurement(cons_tr_t24, constitutional_text__judicial_supremacy_reading, theater_ratio, 24, 0.27).
narrative_ontology:measurement(cons_tr_t30, constitutional_text__judicial_supremacy_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(cons_be_t0, constitutional_text__judicial_supremacy_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(cons_be_t6, constitutional_text__judicial_supremacy_reading, base_extractiveness, 6, 0.38).
narrative_ontology:measurement(cons_be_t12, constitutional_text__judicial_supremacy_reading, base_extractiveness, 12, 0.45).
narrative_ontology:measurement(cons_be_t18, constitutional_text__judicial_supremacy_reading, base_extractiveness, 18, 0.51).
narrative_ontology:measurement(cons_be_t24, constitutional_text__judicial_supremacy_reading, base_extractiveness, 24, 0.55).
narrative_ontology:measurement(cons_be_t30, constitutional_text__judicial_supremacy_reading, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t0, constitutional_text__judicial_supremacy_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(cons_su_t6, constitutional_text__judicial_supremacy_reading, suppression_requirement, 6, 0.36).
narrative_ontology:measurement(cons_su_t12, constitutional_text__judicial_supremacy_reading, suppression_requirement, 12, 0.45).
narrative_ontology:measurement(cons_su_t18, constitutional_text__judicial_supremacy_reading, suppression_requirement, 18, 0.52).
narrative_ontology:measurement(cons_su_t24, constitutional_text__judicial_supremacy_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(cons_su_t30, constitutional_text__judicial_supremacy_reading, suppression_requirement, 30, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_text__judicial_supremacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(constitutional_text__judicial_supremacy_reading, constitutional_text__legislative_sovereignty_reading).
narrative_ontology:affects_constraint(constitutional_text__judicial_supremacy_reading, constitutional_text__popular_sovereignty_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the constitutional_text kernel into three readings. No member is empirically upstream: the readings are normative-institutional positions over the same commitment, so the edges are siblings rather than a dependency chain. Each reading authors its own extractiveness over the same referent (the standing arrangement of constitutional interpretation), assessed by its own lights; the values are not averaged across readings and must not be reconciled. Contamination runs both ways: erosion of the legitimacy of one reading weakens the operating conditions of the others, since all three draw on the same reservoir of constitutional legitimacy.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
