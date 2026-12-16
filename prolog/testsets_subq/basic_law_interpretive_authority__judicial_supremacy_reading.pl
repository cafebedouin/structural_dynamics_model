% ============================================================================
% CONSTRAINT STORY: basic_law_interpretive_authority__judicial_supremacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_basic_law_interpretive_authority__judicial_supremacy_reading, []).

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
 *   constraint_id: basic_law_interpretive_authority__judicial_supremacy_reading
 *   human_readable: Judicial Supremacy over Constitutional Meaning
 *   domain: legal/political/constitutional
 *
 * SUMMARY:
 *   This constraint is judicial finality over constitutional meaning: courts,
 *   not the elected branches, say what the constitution requires, and their
 *   answer binds every institution. The structure is hybrid. There is a
 *   genuine coordination function - constitutional meaning must be settled
 *   once so the legislature, executive, subnational units, and citizens can
 *   act on one answer, and a body insulated from the immediate stakes of a
 *   dispute is a plausible settler that also addresses the
 *   credible-commitment problem of a legislature policing its own limits.
 *   There is also asymmetric extraction running through the same structure:
 *   the settler is an unelected institution whose authority compounds each
 *   time it is deferred to, while the legislature and electoral majorities
 *   lose authority and policy with no comparable exit. The claimed type is
 *   tangled_rope. The interval is measured in years since Marbury v. Madison
 *   (t=0 is 1803, t=220 is 2023); the series traces the practice from an
 *   unenforced assertion through a compliance regime to a contested present.
 *
 * KEY AGENTS:
 *   - constitutional_court: primary beneficiary and administrator (institutional/identity_locked) - holds final interpretive authority
 *   - national_legislature: target (institutional/constrained) - its enactments are subject to invalidation
 *   - electoral_majorities: target (organized/constrained) - policy preferences defeated by countermajoritarian review
 *   - constitutional_legal_profession: beneficiary (organized/mobile) - supplies doctrine and personnel and gains authority from finality
 *   - rights_claimant_groups: dual beneficiary/payer (moderate/constrained) - protected and bounded by the same forum
 *   - under_resourced_litigants: excluded (powerless/trapped) - the forum is formally open and practically closed
 *   - popular_constitutionalist_movements: excluded (organized/constrained) - contest finality but can enter it only through the court
 *   - comparative_constitutional_scholars: analytical observer (analytical/analytical) - supplies evidence for the open questions
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(basic_law_interpretive_authority__judicial_supremacy_reading, 0.52).
domain_priors:suppression_score(basic_law_interpretive_authority__judicial_supremacy_reading, 0.6).
domain_priors:theater_ratio(basic_law_interpretive_authority__judicial_supremacy_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(basic_law_interpretive_authority__judicial_supremacy_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(basic_law_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(basic_law_interpretive_authority__judicial_supremacy_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(basic_law_interpretive_authority__judicial_supremacy_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(basic_law_interpretive_authority__judicial_supremacy_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(basic_law_interpretive_authority__judicial_supremacy_reading, tangled_rope).
narrative_ontology:human_readable(basic_law_interpretive_authority__judicial_supremacy_reading, "Judicial Supremacy over Constitutional Meaning").
narrative_ontology:topic_domain(basic_law_interpretive_authority__judicial_supremacy_reading, "legal/political/constitutional").

domain_priors:requires_active_enforcement(basic_law_interpretive_authority__judicial_supremacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(basic_law_interpretive_authority__judicial_supremacy_reading, '8d5c6767-f30e-4742-b403-eecaeb0ed070').
narrative_ontology:cs_kernel_codification('8d5c6767-f30e-4742-b403-eecaeb0ed070', fixed_text).
narrative_ontology:cs_authority_grounding('8d5c6767-f30e-4742-b403-eecaeb0ed070', expertise).
narrative_ontology:cs_interpretation_layer_present('8d5c6767-f30e-4742-b403-eecaeb0ed070').
narrative_ontology:cs_reading_relation('8d5c6767-f30e-4742-b403-eecaeb0ed070', basic_law_interpretive_authority__parliamentary_sovereignty_reading, forecloses).
narrative_ontology:cs_reading_relation('8d5c6767-f30e-4742-b403-eecaeb0ed070', basic_law_interpretive_authority__popular_constitutionalism_reading, influences).
narrative_ontology:cs_axiom('8d5c6767-f30e-4742-b403-eecaeb0ed070', foundational, judicial_finality_on_constitutional_meaning).
narrative_ontology:cs_axiom_status(judicial_finality_on_constitutional_meaning, holdable).
narrative_ontology:cs_axiom_grounding('8d5c6767-f30e-4742-b403-eecaeb0ed070', judicial_finality_on_constitutional_meaning, conventional).
narrative_ontology:cs_axiom('8d5c6767-f30e-4742-b403-eecaeb0ed070', foundational, insulation_from_politics_grounds_interpretive_validity).
narrative_ontology:cs_axiom_status(insulation_from_politics_grounds_interpretive_validity, holdable).
narrative_ontology:cs_axiom_grounding('8d5c6767-f30e-4742-b403-eecaeb0ed070', insulation_from_politics_grounds_interpretive_validity, instrumental).
narrative_ontology:cs_reference_frame('8d5c6767-f30e-4742-b403-eecaeb0ed070', settled_judicial_finality).
narrative_ontology:cs_drift_state('8d5c6767-f30e-4742-b403-eecaeb0ed070', contemporary_legitimacy_controversy, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('8d5c6767-f30e-4742-b403-eecaeb0ed070', '').
narrative_ontology:cs_kernel_id(basic_law_interpretive_authority__judicial_supremacy_reading, basic_law_interpretive_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(basic_law_interpretive_authority__judicial_supremacy_reading, constitutional_court).
narrative_ontology:constraint_beneficiary(basic_law_interpretive_authority__judicial_supremacy_reading, constitutional_legal_profession).
narrative_ontology:constraint_victim(basic_law_interpretive_authority__judicial_supremacy_reading, national_legislature).
narrative_ontology:constraint_victim(basic_law_interpretive_authority__judicial_supremacy_reading, electoral_majorities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(basic_law_interpretive_authority__judicial_supremacy_reading, rights_claimant_groups).
narrative_ontology:constraint_victim(basic_law_interpretive_authority__judicial_supremacy_reading, rights_claimant_groups).
narrative_ontology:constraint_vindicates(basic_law_interpretive_authority__judicial_supremacy_reading, judicial_finality_in_constitutional_interpretation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Exercises the final word on what the constitution means: selects which cases to hear, issues reasoned opinions binding the other branches and lower courts, and can invalidate statutes and executive actions. Its authority is produced by the arrangement itself, and tenure and salary protections insulate it from electoral removal. There is no internal exit from the role - leaving it would mean ceasing to be the final court - and only external action (amendment, jurisdiction limits, court-packing, defiance) could change what it is.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__judicial_supremacy_reading, constitutional_court, agenda_setter,
    institutional, generational, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(basic_law_interpretive_authority__judicial_supremacy_reading, constitutional_court, beneficiary).

% Enacts statutes that can be invalidated or narrowed after passage, so it drafts against anticipated judicial readings and spends coalition capital on litigation-proofing. It can respond by new legislation, constitutional amendment, jurisdiction limits, or court-curbing proposals, each costly and uncertain. Members are electorally accountable to voters who may not distinguish their output from what the court permits.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__judicial_supremacy_reading, national_legislature, payer,
    institutional, biographical, constrained, national).

% Win elections, form coalitions, and produce policy outcomes that the court can void, so their goals must pass through a forum they do not staff and cannot vote out. Their express avenues are amendment campaigns with supermajority requirements, further legislation, or waiting for a different coalition over time. Most never litigate; they experience finality as a limit on what their votes can deliver.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__judicial_supremacy_reading, electoral_majorities, payer,
    organized, immediate, constrained, national).

% Supplies the judges, clerks, advocates, professors, and doctrinal treatises the finality system runs on. Its professional authority and market demand scale with the transfer of ultimate interpretive authority to legal expertise. Individual members move among practice, academia, and government, and can shift between the competing readings of the kernel without leaving the profession.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__judicial_supremacy_reading, constitutional_legal_profession, beneficiary,
    organized, biographical, mobile, national).

% Bring claims legislatures would not enact, and sometimes win protections unavailable in the political process. They must translate their situation into judicially manageable claims, raise litigation money, and accept finality when they lose. The arrangement is double-sided for them: the only forum that will hear some claims, and the forum whose judgment ends them.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__judicial_supremacy_reading, rights_claimant_groups, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(basic_law_interpretive_authority__judicial_supremacy_reading, rights_claimant_groups, payer).

% Have constitutional grievances but no counsel, filing resources, or often standing, so final interpretive authority is formally available to them and practically not. Their claims never reach the conversation where meaning is settled, though the outcomes bind them. Exit is blocked by cost rather than by law.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__judicial_supremacy_reading, under_resourced_litigants, excluded,
    powerless, immediate, trapped, local).

% Press constitutional meaning through mobilization, elections, and public argument, contesting the premise that the court must be final. Their readings enter doctrine only when courts adopt them; they are answered by the court's finality and can prevail only by changing who staffs it, amending, or provoking a compliance crisis. Organized, but not seated in the interpretive forum.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__judicial_supremacy_reading, popular_constitutionalist_movements, excluded,
    organized, generational, constrained, national).

% Study whether finality must rest in courts by comparing systems with legislative supremacy, weak-form review, and judicial supremacy. They take no direct benefit or cost from this arrangement and can change analytical stance freely. Their work supplies the evidence for the story's open questions.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_authority__judicial_supremacy_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(basic_law_interpretive_authority__judicial_supremacy_reading, constitutional_court).
narrative_ontology:fixing_cost_class(basic_law_interpretive_authority__judicial_supremacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single authoritative answer to what the constitution requires so that the legislature, executive, federal and subnational units, and citizens can coordinate on one meaning without recurring to force or endless inter-branch dispute; it also addresses the credible-commitment problem of a legislature policing its own constitutional limits.
% TRANSFER_FUNCTION: Moves final interpretive authority, and the deference that follows it, from the legislature and electoral majorities to the judiciary and the legal profession; when review blocks legislation, policy goals are transferred from electoral channels into litigation, amendment, and anticipatory drafting.
% ABSENT_VOICES: Under-resourced litigants and popular-constitutionalist movements would object that finality belongs to an unelected professional class and that the forum is only formally open. They speak in public constitutional discourse but have no seat where meaning is actually settled; they are represented here as excluded stakeholders.
% DISAPPEARANCE_RATIONALE: If judicial finality vanished overnight, previously invalidated or narrowed statutes would take effect, pending cases would be re-routed to legislative committees, constitutional meaning would be contested between the branches or in electoral arenas, and the legal profession's doctrinal authority would shift toward legislative staff and executive counsel. The legislature and majorities would gain; rights claimants who rely on courts would lose their forum.
% FOUNDING_PROBLEM: How to make constitutional limits credible against the very majorities they bind: a legislature cannot be relied on to police its own constitutional limits, and inter-branch and federal disputes need a settled arbiter rather than a contest of raw power.
% FOUNDING_PROBLEM_CORROBORATION: The judiciary attests the problem from its own seat (Marbury v. Madison's reasoning; Cooper v. Aaron's assertion of bindingness). Outside the benefiting set, comparative constitutional scholars and political scientists corroborate that some arbiter is needed but dispute that it must be judicial, citing legislative-supremacy and weak-review systems; legislative actors and popular movements attest that the problem is now substantially managed by elections, federalism, and entrenched rights, so the arrangement may persist past its function.
narrative_ontology:disappearance_verdict(basic_law_interpretive_authority__judicial_supremacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(basic_law_interpretive_authority__judicial_supremacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(basic_law_interpretive_authority__judicial_supremacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(basic_law_interpretive_authority__judicial_supremacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(basic_law_interpretive_authority__judicial_supremacy_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(basic_law_interpretive_authority__judicial_supremacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(basic_law_interpretive_authority__judicial_supremacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(basic_law_interpretive_authority__judicial_supremacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.52: direct invalidations are episodic, but anticipation is continuous (legislatures draft against expected judicial readings) and the transfer of finality is a standing extraction of interpretive authority. Suppression 0.60: no police are needed to exclude alternatives; compliance norms, professional socialization, and the cost of court-curbing do the work, while legislative supremacy, departmentalism, and amendment remain legally available but practically excluded from the final-answer role. Accessibility collapse 0.55: for a litigant who understands the system, alternatives collapse almost completely once the court has spoken; for the political branches they persist at high cost. Resistance 0.55: sustained from legislative actors, popular movements, and losing rights claimants. Theater 0.34: opinion-writing is a real reason-giving practice, but part of its elaborate doctrinal form defends results chosen on other grounds, and the theatrical share grows as the genre matures. suppression_requirement is tracked because enforcement capacity genuinely changed across the interval - from an unenforced assertion, to a compliance regime, to the present legitimacy controversy - rather than because suppression is static.
 *
 * PERSPECTIVAL GAP:
 *   From the court's seat the arrangement is coordination it built and maintains: without a final interpreter the constitution would be indeterminate, and its own insulation is what lets it protect rights against transient majorities. From the legislature's seat the same structure is an unaccountable veto on enacted policy, exercised by members who cannot be voted out. From electoral majorities' seat it is the recurring experience of winning an election and losing the policy to a forum they do not staff. Rights claimants experience it as both the only forum that will hear them and the forum whose finality ends them when they lose. The engine computes these seat-wise classifications from the structural data; the claimed type does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   constitutional_court is the structural beneficiary: it holds the final word, its institutional authority is what the arrangement produces, and its exit is identity-locked because the role is the institution - there is no internal way to stop being the final court. constitutional_legal_profession is a beneficiary with mobile exit: finality transfers ultimate authority to legal expertise, which creates its authority and its demand, and its members can move among practice, academy, and government. national_legislature and electoral_majorities are targets: they bear the displaced authority with constrained exit, since pursuing their goals still requires speaking the court's language. rights_claimant_groups sit near symmetric: real protections collected, real costs paid (judicially manageable framing, litigation expense, final adverse judgment). under_resourced_litigants are excluded rather than targeted: the forum formally includes them and practically does not. The court and the legislature share the institutional power atom, so the atom-level derivation cannot represent their opposed positions; per seat the true split is court near the beneficiary end and legislature near the target end, and this note records it rather than an override that would corrupt one seat to fix the other.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was credible constitutional commitment: majorities cannot be trusted to police their own limits. The mandate is contested rather than dead. It is kept alive by real rights protection that majorities reject and by the absence of an obviously better alternative (comparative evidence from legislative-supremacy and weak-review systems). It is pulled toward obsolescence by the empirical literature showing that interpretation tracks appointing-coalition preferences, and by the amendment route being practically closed, so losers have no real exit. The R5 mismatch test is not triggered (status contested, verdict world_rearranges): the story does not assert a zombie institution, but it does record that the genealogy is attested mainly by the institution's own beneficiaries.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_selection,
    'This story is one reading of the contested kernel basic_law_interpretive_authority: the judicial_supremacy_reading. Where is the disagreement located, and what would the sibling readings change?',
    'Compare against the sibling constraints: basic_law_interpretive_authority__parliamentary_sovereignty_reading (final authority in the elected legislature through democratic mandate) and basic_law_interpretive_authority__popular_constitutionalism_reading (meaning emerges from ongoing contestation rather than terminal adjudication).',
    'The readings differ on the finality of interpretive authority and on the institution supplying its legitimacy. Under the parliamentary reading the legislature and electoral majorities would move from the victim to the beneficiary set and the judiciary toward payer or excluded; under the popular reading both institutions would be partial and the terminal-adjudication premise itself would dissolve.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_selection, conceptual, 'Locates the kernel disagreement: who holds final interpretive authority and on what grounds.').

omega_variable(
    countermajoritarian_net_rights_effect,
    'Does judicial supremacy, on net, protect rights that majorities would override, or entrench the preferences of a narrow professional class?',
    'Comparative outcomes in strong-review, weak-review, and legislative-supremacy systems; longitudinal data on invalidations, legislative anticipation, and rights outcomes for groups that win and lose in court.',
    'If net protective, the extraction is the price of a genuine coordination benefit and the arrangement leans toward the coordination side; if net entrenching, the coordination story is largely cover and the arrangement is closer to capture.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(countermajoritarian_net_rights_effect, empirical, 'Net rights effect of countermajoritarian review.').

omega_variable(
    preference_versus_law_in_interpretation,
    'Do judicial interpretations track law and expertise, or the policy preferences of the coalitions that appointed the judges?',
    'Comparison of ideology-proxy models against doctrinal models in predicting outcomes; analysis of whether legislative drafting anticipates judicial preferences.',
    'If preference-driven, the expertise justification is largely performative, the authored theater ratio is understated, and the extraction from the legislature and majorities is higher than the base metric captures.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(preference_versus_law_in_interpretation, empirical, 'Whether interpretation is expertise-governed or preference-governed.').

omega_variable(
    amendment_as_real_exit,
    'Is the constitutional amendment route a genuine exit for the losers of judicial interpretation, or a nominal one?',
    'Rate of successful amendments responding to judicial invalidation, compared with jurisdictions having easier amendment procedures or legislative override clauses.',
    'If nominal, the exit options for the legislature and electoral majorities should be read as trapped rather than constrained, moving their directionality toward the full-target end and raising effective extraction.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(amendment_as_real_exit, empirical, 'Whether amendment functions as a real exit from judicial finality.').

omega_variable(
    necessity_of_terminal_adjudication,
    'Is a single final arbiter necessary for constitutional coordination, or can meaning be settled by ongoing inter-branch contestation?',
    'Analysis of systems with weak-form review and of episodes of departmentalism where contested meanings stabilized without a final court answer.',
    'If unnecessary, the coordination component is smaller than claimed and the arrangement leans toward pure extraction; if necessary, the coordination side is vindicated and the mixed classification stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(necessity_of_terminal_adjudication, conceptual, 'Whether finality is a coordination necessity or a contingent institutional choice.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(basic_law_interpretive_authority__judicial_supremacy_reading, 0, 220).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(basi_tr_t0, basic_law_interpretive_authority__judicial_supremacy_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(basi_tr_t50, basic_law_interpretive_authority__judicial_supremacy_reading, theater_ratio, 50, 0.16).
narrative_ontology:measurement(basi_tr_t100, basic_law_interpretive_authority__judicial_supremacy_reading, theater_ratio, 100, 0.22).
narrative_ontology:measurement(basi_tr_t150, basic_law_interpretive_authority__judicial_supremacy_reading, theater_ratio, 150, 0.28).
narrative_ontology:measurement(basi_tr_t200, basic_law_interpretive_authority__judicial_supremacy_reading, theater_ratio, 200, 0.32).
narrative_ontology:measurement(basi_tr_t220, basic_law_interpretive_authority__judicial_supremacy_reading, theater_ratio, 220, 0.34).

% Extraction over time
narrative_ontology:measurement(basi_be_t0, basic_law_interpretive_authority__judicial_supremacy_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(basi_be_t50, basic_law_interpretive_authority__judicial_supremacy_reading, base_extractiveness, 50, 0.34).
narrative_ontology:measurement(basi_be_t100, basic_law_interpretive_authority__judicial_supremacy_reading, base_extractiveness, 100, 0.46).
narrative_ontology:measurement(basi_be_t150, basic_law_interpretive_authority__judicial_supremacy_reading, base_extractiveness, 150, 0.42).
narrative_ontology:measurement(basi_be_t200, basic_law_interpretive_authority__judicial_supremacy_reading, base_extractiveness, 200, 0.5).
narrative_ontology:measurement(basi_be_t220, basic_law_interpretive_authority__judicial_supremacy_reading, base_extractiveness, 220, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(basi_su_t0, basic_law_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(basi_su_t50, basic_law_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 50, 0.42).
narrative_ontology:measurement(basi_su_t100, basic_law_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 100, 0.5).
narrative_ontology:measurement(basi_su_t150, basic_law_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 150, 0.52).
narrative_ontology:measurement(basi_su_t200, basic_law_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 200, 0.56).
narrative_ontology:measurement(basi_su_t220, basic_law_interpretive_authority__judicial_supremacy_reading, suppression_requirement, 220, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(basic_law_interpretive_authority__judicial_supremacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(basic_law_interpretive_authority__judicial_supremacy_reading, basic_law_interpretive_authority__parliamentary_sovereignty_reading).
narrative_ontology:affects_constraint(basic_law_interpretive_authority__judicial_supremacy_reading, basic_law_interpretive_authority__popular_constitutionalism_reading).

% DUAL FORMULATION NOTE:
% The three readings form one constraint family over the kernel basic_law_interpretive_authority. They share a referent - who settles constitutional meaning - but differ in epsilon, beneficiary structure, and claimed type, so they are authored as separate constraints linked by affects_constraints rather than as one story with a measurement parameter. This reading's extraction is judicial authority; the parliamentary reading relocates that authority to the legislature; the popular reading denies that any terminal location is the right description. Each is evidence about the others' viability.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
