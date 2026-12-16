% ============================================================================
% CONSTRAINT STORY: fifth_republic_constitution__hyper_presidential_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_fifth_republic_constitution__hyper_presidential_reading, []).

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
 *   constraint_id: fifth_republic_constitution__hyper_presidential_reading
 *   human_readable: Hyper-Presidential Reading of the Fifth Republic Constitution (President as Direct Sovereign)
 *   domain: legal/political/constitutional
 *
 * SUMMARY:
 *   This story models one reading of the Fifth Republic Constitution: the
 *   hyper-presidential reading, in which Article 5 ('the President shall
 *   ensure respect for the Constitution... shall be the guarantor of national
 *   independence'), together with the 1962 direct election, the Article 8
 *   appointment power, Article 12 dissolution, Article 16 emergency powers,
 *   and Article 49.3 confidence without a vote, establishes the president as
 *   the direct sovereign embodiment of national will with the legislature in
 *   a subordinate role. Under this reading, when the president invokes 49.3
 *   or 16 the National Assembly enters the victim set: it is bypassed or
 *   reduced to consultation. Extraction is high and democratic constraint
 *   weak, while a real coordination function remains: the regime does deliver
 *   stable government and clear electoral accountability. Per the
 *   epsilon-invariance principle this is one constraint in a family; the
 *   sibling readings are separate stories with their own extraction values,
 *   linked through network.affects_constraints.
 *
 * KEY AGENTS:
 *   - presidency_institution: Primary beneficiary (institutional/constrained) - accrues durable authority from the arrangement
 *   - incumbent_president: Primary beneficiary and administrator (powerful/arbitrage) - chooses among 49.3, 12, 16, 11 routes
 *   - national_assembly: Primary target (institutional/constrained) - loses agenda and deliberation control when bypassed
 *   - opposition_parties: Target (organized/constrained) - overridden agenda, alternation as only exit
 *   - dissenting_citizens: Target (powerless/constrained) - policy without consent, episodic electoral recourse only
 *   - prime_minister: Instrument and secondary payer (powerful/trapped) - holds formal power, absorbs blame, short tenure
 *   - constitutional_council: Analytical observer and boundary institution (institutional/analytical) - reviews limits, cannot block Article 16
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(fifth_republic_constitution__hyper_presidential_reading, 0.68).
domain_priors:suppression_score(fifth_republic_constitution__hyper_presidential_reading, 0.58).
domain_priors:theater_ratio(fifth_republic_constitution__hyper_presidential_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(fifth_republic_constitution__hyper_presidential_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(fifth_republic_constitution__hyper_presidential_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(fifth_republic_constitution__hyper_presidential_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(fifth_republic_constitution__hyper_presidential_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(fifth_republic_constitution__hyper_presidential_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(fifth_republic_constitution__hyper_presidential_reading, tangled_rope).
narrative_ontology:human_readable(fifth_republic_constitution__hyper_presidential_reading, "Hyper-Presidential Reading of the Fifth Republic Constitution (President as Direct Sovereign)").
narrative_ontology:topic_domain(fifth_republic_constitution__hyper_presidential_reading, "legal/political/constitutional").

domain_priors:requires_active_enforcement(fifth_republic_constitution__hyper_presidential_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(fifth_republic_constitution__hyper_presidential_reading, 'd14dd229-c49b-49c8-a8b1-c4fc75789d86').
narrative_ontology:cs_kernel_codification('d14dd229-c49b-49c8-a8b1-c4fc75789d86', fixed_text).
narrative_ontology:cs_authority_grounding('d14dd229-c49b-49c8-a8b1-c4fc75789d86', lineage).
narrative_ontology:cs_interpretation_layer_present('d14dd229-c49b-49c8-a8b1-c4fc75789d86').
narrative_ontology:cs_reading_relation('d14dd229-c49b-49c8-a8b1-c4fc75789d86', fifth_republic_constitution__parliamentary_constraint_reading, forecloses).
narrative_ontology:cs_reading_relation('d14dd229-c49b-49c8-a8b1-c4fc75789d86', fifth_republic_constitution__cohabitation_equilibrium_reading, influences).
narrative_ontology:cs_axiom('d14dd229-c49b-49c8-a8b1-c4fc75789d86', foundational, president_directly_embodies_national_will).
narrative_ontology:cs_axiom_status(president_directly_embodies_national_will, holdable).
narrative_ontology:cs_axiom_grounding('d14dd229-c49b-49c8-a8b1-c4fc75789d86', president_directly_embodies_national_will, deontological).
narrative_ontology:cs_axiom('d14dd229-c49b-49c8-a8b1-c4fc75789d86', foundational, article_5_arbiter_role_supersedes_legislative_authorization).
narrative_ontology:cs_axiom_status(article_5_arbiter_role_supersedes_legislative_authorization, holdable).
narrative_ontology:cs_axiom_grounding('d14dd229-c49b-49c8-a8b1-c4fc75789d86', article_5_arbiter_role_supersedes_legislative_authorization, conventional).
narrative_ontology:cs_axiom('d14dd229-c49b-49c8-a8b1-c4fc75789d86', secondary, article_49_3_is_confidence_mechanism_not_deliberative_bypass).
narrative_ontology:cs_axiom_status(article_49_3_is_confidence_mechanism_not_deliberative_bypass, holdable).
narrative_ontology:cs_axiom_grounding('d14dd229-c49b-49c8-a8b1-c4fc75789d86', article_49_3_is_confidence_mechanism_not_deliberative_bypass, conventional).
narrative_ontology:cs_created_at('d14dd229-c49b-49c8-a8b1-c4fc75789d86', '').
narrative_ontology:cs_kernel_id(fifth_republic_constitution__hyper_presidential_reading, fifth_republic_constitution).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(fifth_republic_constitution__hyper_presidential_reading, presidency_institution).
narrative_ontology:constraint_beneficiary(fifth_republic_constitution__hyper_presidential_reading, incumbent_president).
narrative_ontology:constraint_victim(fifth_republic_constitution__hyper_presidential_reading, national_assembly).
narrative_ontology:constraint_victim(fifth_republic_constitution__hyper_presidential_reading, opposition_parties).
narrative_ontology:constraint_victim(fifth_republic_constitution__hyper_presidential_reading, dissenting_citizens).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(fifth_republic_constitution__hyper_presidential_reading, prime_minister).
narrative_ontology:constraint_vindicates(fifth_republic_constitution__hyper_presidential_reading, article_5_arbiter_doctrine).
narrative_ontology:constraint_vindicates(fifth_republic_constitution__hyper_presidential_reading, direct_presidential_legitimacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The office itself. It accrues authority whenever the president acts as final arbiter, and it persists across occupants. Its powers are set in the 1958 text and can only be changed by constitutional revision, so the office cannot leave the arrangement it administers; what flows to it is durable agenda control and interpretive authority over what the constitution means.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__hyper_presidential_reading, presidency_institution, beneficiary,
    institutional, generational, constrained, national).

% Chooses among the institutional routes: ordinary legislation, the 49.3 confidence route, referendum under Article 11, dissolution under Article 12, emergency powers under Article 16, and appointments including the prime minister under Article 8. The occupant has more route options than any other actor and converts an electoral mandate into policy and into a claim to speak for the nation. Leaves office at the end of a term or by resignation, not through any mid-term mechanism the other seats control.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__hyper_presidential_reading, incumbent_president, agenda_setter,
    powerful, biographical, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(fifth_republic_constitution__hyper_presidential_reading, incumbent_president, beneficiary).

% Forms and directs the government, runs the day-to-day administration, and is the person the Assembly can censure. Appointed and dismissable by the president under Article 8, the prime minister holds real administrative power while absorbing blame for presidential strategy; tenure is short and the exit is at the president's or the Assembly's discretion rather than his own.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__hyper_presidential_reading, prime_minister, agenda_setter,
    powerful, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(fifth_republic_constitution__hyper_presidential_reading, prime_minister, payer).

% The elected chamber that legislates, votes budgets, and can censure the government. Its role shrinks when the president uses 49.3 to pass a text without a vote, 44.3 to control amendments, Article 47 budget procedures, or a dissolution that answers a censure with new elections. It can be dissolved under Article 12, which makes its strongest weapon risky to use; its exit is elections, but the electoral calendar is shaped from the presidency.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__hyper_presidential_reading, national_assembly, payer,
    institutional, generational, constrained, national).

% Organized parties outside the governing coalition. They can censure, litigate before the Constitutional Council, and win elections, but their agenda is regularly overridden without a vote, they bear the cost of the arrangement, and alternation is their only route out.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__hyper_presidential_reading, opposition_parties, payer,
    organized, biographical, constrained, national).

% Voters who did not support the president, and in 2024 also lost the parliamentary election. Policy is made without their consent, their parliamentary voice is bypassed, and their mid-term recourse is protest or episodic elections. Exit means political disengagement or emigration, both costly.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__hyper_presidential_reading, dissenting_citizens, payer,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(fifth_republic_constitution__hyper_presidential_reading, dissenting_citizens, excluded).

% Reviews the constitutional limits of the president's routes: 49.3 usage, measures taken under Article 16, and the boundary between statute and regulation against the executive's interpretation. It is consulted under Article 16 but cannot block the invocation; its rulings sometimes constrain practice and sometimes ratify it. It neither collects the extraction nor bears it.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__hyper_presidential_reading, constitutional_council, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(fifth_republic_constitution__hyper_presidential_reading, incumbent_president).
narrative_ontology:fixing_cost_class(fifth_republic_constitution__hyper_presidential_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single chain of command for national policy: a directly elected executive that can form a government, set the agenda, and get budgets and legislation through a fragmented assembly without the ministerial instability the previous regime suffered.
% TRANSFER_FUNCTION: Moves decision authority and agenda control from the National Assembly and its committees to the president and the government he appoints; moves electoral legitimacy from the parliamentary majority to the presidential election; moves the costs of governing (blame, electoral punishment) back onto the Assembly majority and the prime minister.
% ABSENT_VOICES: The parliamentary minority defeated by the presidential election, and any Assembly majority that opposes the president (as after 2024), would argue that their own election falsifies the claim to embody the national will; they sit in the Assembly but are excluded from the operative decision. The Constitutional Council's voice is advisory and non-binding under Article 16. Voters who did not support the president have no mid-term recall or binding check.
% DISAPPEARANCE_RATIONALE: If presidential predominance vanished overnight, France would move toward assembly-driven government: the prime minister would become responsible to the Assembly in practice, coalitions would have to be negotiated, the 49.3 route would close, and budgets, pensions, and security policy would be set by parliamentary arithmetic. The 2024 Parliament already previews this, with a government dependent on a non-presidential majority. The formal text would not change, but the operating system would.
% FOUNDING_PROBLEM: The Fourth Republic's chronic ministerial instability (governments lasting months), compounded by the 1958 Algerian crisis and the need for an executive capable of decisive action during decolonization and domestic reconstruction.
% FOUNDING_PROBLEM_CORROBORATION: The presidency and Gaullist constitutional doctrine attest the problem is live, citing the 2024-2025 budget standoffs and the risk of instability without a strong president. Outside the beneficiary set, the National Assembly, opposition parties, and most constitutional-law scholarship (the 'hyper-presidential' critique literature) attest that executive stability has been secure for decades and that the arrangement now serves policy control rather than stability. No independent source attests that Article 16 emergency power is needed for ordinary governance.
narrative_ontology:disappearance_verdict(fifth_republic_constitution__hyper_presidential_reading, world_rearranges).
narrative_ontology:founding_problem_status(fifth_republic_constitution__hyper_presidential_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(fifth_republic_constitution__hyper_presidential_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(fifth_republic_constitution__hyper_presidential_reading, 'none', 1).
narrative_ontology:epsilon_provenance(fifth_republic_constitution__hyper_presidential_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(fifth_republic_constitution__hyper_presidential_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(fifth_republic_constitution__hyper_presidential_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(fifth_republic_constitution__hyper_presidential_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.68 because the architecture moves final say over legislation and budgets from the Assembly into the president's chain of command: 49.3 (used on budgets and on the pension reform), 44.3 amendment blocking, Article 47 budget procedures, Article 16 rule by presidential decision, and dissolution answered to censure in 1962 and again in 2024. Suppression is 0.58, not higher, because genuine alternatives remain open: the Assembly censured the government in 1962 and in 2024, the Constitutional Council has constrained some 49.3 practice, and elections have produced cohabitation three times and a hung parliament in 2024. Theater is 0.42 because the visible forms of parliamentary sovereignty (debates, committees, censure motions, the ritual of dialogue with Parliament) continue while decisive outcomes are frequently pre-set by the executive. Accessibility collapse is 0.45: once the constraint is understood, alternatives do not vanish; constitutional revision, elections, Council review, and cohabitation remain live. Resistance is 0.60: censure motions, mass protests, Council rulings, and the 2024 arithmetic all show active counter-pressure, which is why the arrangement needs active enforcement. The temporal series runs on one shared grid of seven points (1958, 1962, 1965, 1986, 2000, 2008, 2024) so every tracked metric is authored at every examined time point; it shows the 1958 founding level, Gaullist consolidation in 1962-1965, the 1986 cohabitation trough, the post-2000 alignment of electoral calendars raising presidential dominance, the partial 2008 constraint, and the 2024 peak with a hostile assembly and heavy 49.3 use.
 *
 * PERSPECTIVAL GAP:
 *   From the presidency's seat this is legitimate coordination delivering governability; from the Assembly's seat the same structure is enforced exclusion; from the Council's seat it is a text with countervailing provisions (Articles 20 and 49.2 as much as Article 5 and 49.3) that bind in some cases and yield in others. The prime minister's seat is the hinge: he holds the formal power the president wishes to exercise and the responsibility the president wishes to avoid.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations place presidency_institution and incumbent_president at the low-d end: the constraint subsidizes them by transferring agenda control and final decision authority toward the office and its occupant. Victim declarations place national_assembly, opposition_parties, and dissenting_citizens at the high-d end: they bear the costs of being bypassed, of overridden agendas, and of diminished check capacity. Exit modulation sharpens this: the Assembly's strongest weapon (censure) invites dissolution, so its exit is constrained between compliance and electoral risk, while dissenting citizens have only episodic electoral recourse. The prime minister is declared neither beneficiary nor victim, so derivation puts him near symmetric, which matches the structural reality that he wields the power but carries the blame and has the shortest tenure. The Constitutional Council is declared neither and sits analytical.
 *
 * MANDATROPHY ANALYSIS:
 *   The genealogy question is where the classification earns its keep. If the founding problem (executive instability) is dead while the arrangement still reorganizes the world on disappearance, the mismatch consumer flags capture dynamics: the office persisting for its own authority rather than for the problem it was built for. The tangled-rope claim prevents two opposite mislabels. It is not pure extraction, because the coordination function (a governable executive, clear accountability, functioning elections) is genuine and participants are not uniformly net losers. It is not pure coordination either, because suppression and extraction are non-zero, actively enforced, and concentrated on identifiable payers. Whether the mandate has outlived its function is contested: the 2024 hung parliament and budget standoffs attest the problem may be live again, while decades of stable government attest it was solved and what remains is policy control.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the Fifth Republic Constitution correctly describes its operative structure: presidential sovereignty, legislative authorization, or negotiated dual-executive equilibrium?',
    'Period-by-period comparison of executive-legislative relations (who initiates, who amends, who decides on budgets and war powers), Constitutional Council case law, and practice under unified and divided government.',
    'If the parliamentary reading is correct, this constraint''s extractiveness is overstated and the victims misassigned; if the cohabitation reading is correct, presidential predominance is conditional rather than structural. Classification of all three sibling readings changes together.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'This constraint is one reading of kernel fifth_republic_constitution; the readings differ on where the operative center of the same text sits.').

omega_variable(
    article_16_self_assessment,
    'Are the conditions for invoking Article 16 (a serious and immediate threat to the institutions, independence, territory, or execution of international commitments) justiciable, or does the president alone assess them?',
    'Review of Constitutional Council jurisdiction over Article 16 measures and continued invocation, and comparison of the 1961 use with the 2020 health-emergency regime.',
    'If non-justiciable, the reading''s strongest power is uncheckable and suppression should move toward the high end; if reviewable, the reading overstates how minimally constrained the president is.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article_16_self_assessment, empirical, 'Whether Article 16 is a self-judging power or a reviewable one.').

omega_variable(
    relative_majority_sovereignty,
    'Does the claim that the president embodies the national will survive an Assembly majority that opposes him, as after 2024?',
    'Observation of whether 49.3, dissolution, and appointment powers can govern a hung parliament across a full legislature, or whether the office must negotiate with the Assembly.',
    'If the president cannot govern a hostile majority, this reading describes only the unified-government case and the sibling cohabitation reading absorbs the divided case; if he can, the reading is robust across the period.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(relative_majority_sovereignty, empirical, 'Whether presidential sovereignty is robust to divided government.').

omega_variable(
    censure_dissolution_asymmetry,
    'Is the Article 12 dissolution threat a real cost on censure or a bluff, and does that make 49.3 a deadlock-breaking coordination device or a bypass of deliberation?',
    'Historical comparison of censure events (1962, 2024) and post-dissolution behavior, plus counterfactual analysis of what deliberation would have produced.',
    'If censure is effectively deterred, 49.3 is extraction riding on a coordination form; if censure remains credible, 49.3 is closer to a genuine confidence mechanism with bounded extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(censure_dissolution_asymmetry, conceptual, 'Whether the censure-dissolution pair disciplines the executive or the legislature.').

omega_variable(
    institution_versus_occupant_capture,
    'Do the gains from presidential predominance accrue to the presidency as a durable institution or to the incumbent as a temporary occupant?',
    'Comparison across presidents and parties of whether the office''s power grew independently of the occupant''s preferences, and whether institutional authority survived transfers of power.',
    'Determines whether gain_flow should name the institution or the occupant, and whether the constraint would degrade into an inertial arrangement if the occupant''s gains vanished.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(institution_versus_occupant_capture, conceptual, 'Whether capture is institutional or personal.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(fifth_republic_constitution__hyper_presidential_reading, 1958, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fift_tr_t1958, fifth_republic_constitution__hyper_presidential_reading, theater_ratio, 1958, 0.18).
narrative_ontology:measurement(fift_tr_t1962, fifth_republic_constitution__hyper_presidential_reading, theater_ratio, 1962, 0.26).
narrative_ontology:measurement(fift_tr_t1965, fifth_republic_constitution__hyper_presidential_reading, theater_ratio, 1965, 0.24).
narrative_ontology:measurement(fift_tr_t1986, fifth_republic_constitution__hyper_presidential_reading, theater_ratio, 1986, 0.22).
narrative_ontology:measurement(fift_tr_t2000, fifth_republic_constitution__hyper_presidential_reading, theater_ratio, 2000, 0.32).
narrative_ontology:measurement(fift_tr_t2008, fifth_republic_constitution__hyper_presidential_reading, theater_ratio, 2008, 0.36).
narrative_ontology:measurement(fift_tr_t2024, fifth_republic_constitution__hyper_presidential_reading, theater_ratio, 2024, 0.42).

% Extraction over time
narrative_ontology:measurement(fift_be_t1958, fifth_republic_constitution__hyper_presidential_reading, base_extractiveness, 1958, 0.52).
narrative_ontology:measurement(fift_be_t1962, fifth_republic_constitution__hyper_presidential_reading, base_extractiveness, 1962, 0.66).
narrative_ontology:measurement(fift_be_t1965, fifth_republic_constitution__hyper_presidential_reading, base_extractiveness, 1965, 0.6).
narrative_ontology:measurement(fift_be_t1986, fifth_republic_constitution__hyper_presidential_reading, base_extractiveness, 1986, 0.4).
narrative_ontology:measurement(fift_be_t2000, fifth_republic_constitution__hyper_presidential_reading, base_extractiveness, 2000, 0.58).
narrative_ontology:measurement(fift_be_t2008, fifth_republic_constitution__hyper_presidential_reading, base_extractiveness, 2008, 0.54).
narrative_ontology:measurement(fift_be_t2024, fifth_republic_constitution__hyper_presidential_reading, base_extractiveness, 2024, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(fift_su_t1958, fifth_republic_constitution__hyper_presidential_reading, suppression_requirement, 1958, 0.48).
narrative_ontology:measurement(fift_su_t1962, fifth_republic_constitution__hyper_presidential_reading, suppression_requirement, 1962, 0.6).
narrative_ontology:measurement(fift_su_t1965, fifth_republic_constitution__hyper_presidential_reading, suppression_requirement, 1965, 0.55).
narrative_ontology:measurement(fift_su_t1986, fifth_republic_constitution__hyper_presidential_reading, suppression_requirement, 1986, 0.34).
narrative_ontology:measurement(fift_su_t2000, fifth_republic_constitution__hyper_presidential_reading, suppression_requirement, 2000, 0.44).
narrative_ontology:measurement(fift_su_t2008, fifth_republic_constitution__hyper_presidential_reading, suppression_requirement, 2008, 0.4).
narrative_ontology:measurement(fift_su_t2024, fifth_republic_constitution__hyper_presidential_reading, suppression_requirement, 2024, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(fifth_republic_constitution__hyper_presidential_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(fifth_republic_constitution__hyper_presidential_reading, fifth_republic_constitution__parliamentary_constraint_reading).
narrative_ontology:affects_constraint(fifth_republic_constitution__hyper_presidential_reading, fifth_republic_constitution__cohabitation_equilibrium_reading).

% DUAL FORMULATION NOTE:
% The Fifth Republic Constitution is decomposed into three readings of one kernel. The hyper-presidential reading assigns the operative center to the president's arbitral role and direct election; the parliamentary reading to Articles 20 and 49; the cohabitation reading to the negotiated dual executive under divided government. Because each reading yields a different extraction value over the same standing arrangement (DP-001), they are separate constraints, linked here.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
