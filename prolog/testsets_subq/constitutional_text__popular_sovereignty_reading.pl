% ============================================================================
% CONSTRAINT STORY: constitutional_text__popular_sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_text__popular_sovereignty_reading, []).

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
 *   constraint_id: constitutional_text__popular_sovereignty_reading
 *   human_readable: Popular Sovereignty as Ultimate Interpretive Authority
 *   domain: constitutional theory / political philosophy / comparative law
 *
 * SUMMARY:
 *   This story models the popular-sovereignty reading of constitutional
 *   authority: constitutional text is authoritative because it expresses the
 *   constituent power of the demos, and no branch holds final interpretive
 *   authority, because the people retain it and can exercise it through
 *   amendment, convention, or, in the limit, revolution. Assessed over the
 *   standing constitutional order, the arrangement has a genuine coordination
 *   function (it terminates the regress of who interprets the interpreters
 *   and gives a peaceful channel for fundamental change) and a genuine
 *   extractive side (the people can only act through organization, so the
 *   authority surplus is captured by those who can credibly claim to speak
 *   for it, while minorities, experts, and institutions bear the costs). The
 *   metrics are authored as descriptive facts about that operation and are
 *   not reconciled to the claimed type.
 *
 * KEY AGENTS:
 *   - popular_electorate: Primary beneficiary (organized/constrained) - holds nominal ultimate authority; bears the costs of instability and of representation
 *   - mobilized_majorities: Beneficiary (organized/mobile) - captures the practical authority surplus by claiming to speak for the people
 *   - constitutional_courts: Payer (institutional/constrained) - administers constitutional meaning but loses its finality claim
 *   - national_legislature: Payer (institutional/constrained) - also subordinated; its determinations are revisable by popular action
 *   - dissenting_minorities: Payer (powerless/constrained) - outvoted whenever the people speak; least able to appear as the people
 *   - legal_expertise_community: Payer (moderate/mobile) - interpretive expertise is discounted as authority though still needed to run the machinery
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_text__popular_sovereignty_reading, 0.52).
domain_priors:suppression_score(constitutional_text__popular_sovereignty_reading, 0.45).
domain_priors:theater_ratio(constitutional_text__popular_sovereignty_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_text__popular_sovereignty_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(constitutional_text__popular_sovereignty_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(constitutional_text__popular_sovereignty_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_text__popular_sovereignty_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(constitutional_text__popular_sovereignty_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_text__popular_sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_text__popular_sovereignty_reading, "Popular Sovereignty as Ultimate Interpretive Authority").
narrative_ontology:topic_domain(constitutional_text__popular_sovereignty_reading, "constitutional theory / political philosophy / comparative law").

domain_priors:requires_active_enforcement(constitutional_text__popular_sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_text__popular_sovereignty_reading, '0b0924f5-4cdb-4f9c-be05-5aa9bdd5d1e3').
narrative_ontology:cs_kernel_codification('0b0924f5-4cdb-4f9c-be05-5aa9bdd5d1e3', fixed_text).
narrative_ontology:cs_authority_grounding('0b0924f5-4cdb-4f9c-be05-5aa9bdd5d1e3', distributed).
narrative_ontology:cs_reading_relation('0b0924f5-4cdb-4f9c-be05-5aa9bdd5d1e3', constitutional_text__judicial_supremacy_reading, forecloses).
narrative_ontology:cs_reading_relation('0b0924f5-4cdb-4f9c-be05-5aa9bdd5d1e3', constitutional_text__legislative_sovereignty_reading, influences).
narrative_ontology:cs_axiom('0b0924f5-4cdb-4f9c-be05-5aa9bdd5d1e3', foundational, constituent_power_precedes_constituted_institutions).
narrative_ontology:cs_axiom_status(constituent_power_precedes_constituted_institutions, holdable).
narrative_ontology:cs_axiom_grounding('0b0924f5-4cdb-4f9c-be05-5aa9bdd5d1e3', constituent_power_precedes_constituted_institutions, deontological).
narrative_ontology:cs_axiom('0b0924f5-4cdb-4f9c-be05-5aa9bdd5d1e3', secondary, popular_override_remains_legitimate).
narrative_ontology:cs_axiom_status(popular_override_remains_legitimate, holdable).
narrative_ontology:cs_axiom_grounding('0b0924f5-4cdb-4f9c-be05-5aa9bdd5d1e3', popular_override_remains_legitimate, conventional).
narrative_ontology:cs_reference_frame('0b0924f5-4cdb-4f9c-be05-5aa9bdd5d1e3', continuous_constituent_authority).
narrative_ontology:cs_drift_state('0b0924f5-4cdb-4f9c-be05-5aa9bdd5d1e3', contemporary_administrative_state, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('0b0924f5-4cdb-4f9c-be05-5aa9bdd5d1e3', '').
narrative_ontology:cs_kernel_id(constitutional_text__popular_sovereignty_reading, constitutional_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_text__popular_sovereignty_reading, popular_electorate).
narrative_ontology:constraint_beneficiary(constitutional_text__popular_sovereignty_reading, mobilized_majorities).
narrative_ontology:constraint_victim(constitutional_text__popular_sovereignty_reading, constitutional_courts).
narrative_ontology:constraint_victim(constitutional_text__popular_sovereignty_reading, national_legislature).
narrative_ontology:constraint_victim(constitutional_text__popular_sovereignty_reading, dissenting_minorities).
narrative_ontology:constraint_victim(constitutional_text__popular_sovereignty_reading, legal_expertise_community).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(constitutional_text__popular_sovereignty_reading, popular_electorate).
narrative_ontology:constraint_vindicates(constitutional_text__popular_sovereignty_reading, constituent_power_doctrine).
narrative_ontology:constraint_vindicates(constitutional_text__popular_sovereignty_reading, popular_amendment_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds formal ultimate interpretive authority over the constitutional text: it can ratify amendments, elect convention delegates, and in the limit withdraw consent from the order. In ordinary times it delegates interpretation to institutions and is invoked by others as the source of legitimacy. It bears the costs of instability and of decisions made in its name, and it has no practical exit from the polity short of emigration.
narrative_ontology:constraint_stakeholder(constitutional_text__popular_sovereignty_reading, popular_electorate, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(constitutional_text__popular_sovereignty_reading, popular_electorate, payer).

% Coalitions, movements, parties, and leaders who can credibly claim to speak for 'the people'. They convert the principle into practical authority by organizing the otherwise inarticulate electorate, and they are the ones who actually invoke popular authority to challenge institutional determinations. Their exit is mobile: they can shift between electoral, referendum, convention, and street venues.
narrative_ontology:constraint_stakeholder(constitutional_text__popular_sovereignty_reading, mobilized_majorities, beneficiary,
    organized, biographical, mobile, national).

% Decide constitutional meaning case by case and have built a working practice of finality. Under this reading their determinations are revisable by the people, so they keep the daily work of interpretation while losing the authority claim that goes with it. Exit is constrained: they cannot leave the order whose text they administer, though their doctrines can accommodate popular reversal.
narrative_ontology:constraint_stakeholder(constitutional_text__popular_sovereignty_reading, constitutional_courts, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(constitutional_text__popular_sovereignty_reading, constitutional_courts, agenda_setter).

% Enacts the statutes that courts interpret and claims to represent the people who retain ultimate authority. It is subordinated twice: courts review it and the people can override it through amendment or referendum. It bears the cost of holding neither finality it claims, and it is the natural rival of courts for the interpretive seat the people supposedly hold.
narrative_ontology:constraint_stakeholder(constitutional_text__popular_sovereignty_reading, national_legislature, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(constitutional_text__popular_sovereignty_reading, national_legislature, agenda_setter).

% Groups who are outvoted whenever 'the people' are said to speak. They bear the costs of the arrangement's majoritarianism and are the least able to appear as the people themselves, since appearing requires organization and numbers. Exit is constrained: they remain subject to the constitutional order and can at most seek protection from the institutions the reading subordinates.
narrative_ontology:constraint_stakeholder(constitutional_text__popular_sovereignty_reading, dissenting_minorities, payer,
    powerless, biographical, constrained, national).

% Judges, scholars, and practitioners who hold interpretive knowledge and whose authority is discounted by the reading's premise that the people are the ultimate interpreter. They remain necessary to operate the machinery (drafting, ratifying, litigating) but their expertise has no standing as final authority. Exit is mobile: they can move to other jurisdictions or non-constitutional practice.
narrative_ontology:constraint_stakeholder(constitutional_text__popular_sovereignty_reading, legal_expertise_community, payer,
    moderate, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(constitutional_text__popular_sovereignty_reading, mobilized_majorities).
narrative_ontology:fixing_cost_class(constitutional_text__popular_sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Resolves the regress problem of constitutional authority by locating final interpretive authority in the demos, and supplies a peaceful mechanism (amendment, convention, election, and in the limit revolution) for changing settled constitutional meaning without requiring any institution to be final.
% TRANSFER_FUNCTION: Moves interpretive authority upward from courts and legislatures to the demos in principle, and in practice to whichever organized coalition can credibly claim to speak for it; the costs of the transfer (instability, uncertainty, discounted expertise, minority subordination) flow to institutions, experts, and outvoted groups while the legitimacy surplus flows to mobilizers.
% ABSENT_VOICES: The unorganized, who cannot appear as 'the people' at all; future generations, who inherit settlements they never ratified; losing minorities, whose objection is answered by 'the people have spoken'; and legal experts, whose interpretive knowledge has no standing as authority within the reading's own frame.
% DISAPPEARANCE_RATIONALE: If popular sovereignty vanished as the ground of constitutional authority, some institution (court or legislature) would become final, amendment and referendum politics would lose their justification, and the legitimacy of the constitutional order would have to be re-grounded in expertise, lineage, or institutional practice. Every constitutional order's rhetoric, and the machinery of ratification and convention, would reorganize around a new finality.
% FOUNDING_PROBLEM: How to constitute a final authority in a constitutional order without infinite regress (who interprets the interpreters?), and how to permit fundamental constitutional change without rupture.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the beneficiary set: constitutional texts themselves carry amendment provisions and popular-authority preambles; courts and legislatures testify in their own doctrine to the possibility of override; comparative constitutional historians document conventions, referenda, and revolutionary settlements. Critics who deny that the demos can solve the problem (judicial-supremacy theorists) concede the regress is real while disputing that popularity resolves it.
narrative_ontology:disappearance_verdict(constitutional_text__popular_sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(constitutional_text__popular_sovereignty_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_text__popular_sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_text__popular_sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_text__popular_sovereignty_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_text__popular_sovereignty_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(constitutional_text__popular_sovereignty_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(constitutional_text__popular_sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.52 at the end of the interval): the arrangement binds everyone to constitutional rules that are hard to change through the very channel it authorizes, and the authority surplus it produces is unevenly captured. Suppression (0.45) is not raw coercion but entrenchment: supermajority thresholds, ratification by institutional bodies, and doctrines limiting amendment. Theater (0.48) is high because invocation of 'the people' is constant while exercise is rare. Accessibility collapse (0.45) is only partial because rival principles remain live in practice. Resistance (0.60) comes from courts defending finality, legislatures resisting referenda, and mobilizers resisting institutional supremacy. The measurement series run on one shared grid; the midpoint dip marks an episode of popular-channel activation (mass amendment politics and referendum extension) after which entrenchment resumed, and the suppression series tracks the hardening of amendment machinery across the interval.
 *
 * PERSPECTIVAL GAP:
 *   From the courts' seat the arrangement appears as a legitimate but dangerous possibility: their finality is revocable, yet they alone administer the text daily. From the mobilized-majorities seat it appears as an open channel: legitimacy flows to whoever can claim the people. From dissenting minorities it appears as a machine that converts majority mobilization into binding authority over them. From the electorate it appears as sovereignty without capacity. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The electorate and mobilized majorities are declared beneficiaries: the arrangement subsidizes their claim to authority. Courts, legislature, minorities, and experts are declared victims: their authority or interests are subordinated. Exit options modulate the result: mobilized majorities are mobile (they can shift venues), minorities are constrained (no exit from the polity), experts are mobile (they can leave the jurisdiction), and institutions are constrained (they cannot exit the order they administer).
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether popular sovereignty is genuine coordination, a captured legitimation ritual, or an atrophied principle maintained theatrically. The authored structural data support a hybrid: there is a real coordination function (finality and peaceful change) and real asymmetric extraction (whoever mobilizes captures authority; minorities and experts pay). The theater ratio and the omegas keep the other readings open rather than settled: if popular override proves practically unavailable (popular_authority_exercise_capacity) and gains demonstrably accrue to mobilizers (gain_flow), the arrangement reads as capture-flavored; if the principle becomes purely ceremonial, an inertial reading becomes apt.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment_constitutional_text,
    'This constraint is one reading (popular_sovereignty_reading) of the constitutional_text kernel: where exactly do the sibling readings (judicial_supremacy_reading, legislative_sovereignty_reading) diverge structurally?',
    'Compare the sibling constraints'' beneficiary/victim structure and directionality: judicial supremacy moves finality to courts (the demos becomes an interpretive target), legislative sovereignty moves finality to the legislature (courts become advisers).',
    'If the kernel is better read as judicial supremacy, the demos shifts from beneficiary to target and constitutional courts become the agenda setter with final authority; if legislative sovereignty, the same shift lands on the legislature.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment_constitutional_text, conceptual, 'Kernel-reading commitment: where final interpretive authority sits.').

omega_variable(
    popular_authority_exercise_capacity,
    'Is the demos''s ultimate interpretive authority actually exercisable, or does it function as a legitimation ritual for institutional decisions?',
    'Count successful popular overrides (amendments, referenda reversing constitutional decisions, conventions) against institutional decisions over the interval; compare rates and deliberation costs.',
    'If rarely exercisable, effective extraction rises and the theater ratio is confirmed as high; the demos reads as a nominal beneficiary and a real payer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(popular_authority_exercise_capacity, empirical, 'Whether popular sovereignty is operational or ritual.').

omega_variable(
    demos_self_constitution,
    'Who determines who counts as ''the people'' for interpretive purposes, and is that determination made by the very institutions this reading subordinates?',
    'Trace certification authority for ratifications, convention calls, franchise rules, and vote counting; test whether the demos can constitute itself without institutional mediation.',
    'If institutions determine the demos, popular sovereignty collapses toward its sibling readings and the reading''s beneficiary claim is partly circular.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(demos_self_constitution, conceptual, 'The demos''s self-constitution problem.').

omega_variable(
    mobilization_asymmetry,
    'Does popular interpretive authority distribute evenly across the demos, or is it captured by groups with mobilization capacity?',
    'Compare participation and success rates in referendum, convention, and amendment contests across income, education, and organization level.',
    'If capture is strong, the beneficiary set should shift from the electorate to organized mobilizers, and extractiveness for ordinary citizens rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mobilization_asymmetry, empirical, 'Whether organized mobilizers capture popular authority.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_text__popular_sovereignty_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t0, constitutional_text__popular_sovereignty_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(cons_tr_t6, constitutional_text__popular_sovereignty_reading, theater_ratio, 6, 0.34).
narrative_ontology:measurement(cons_tr_t12, constitutional_text__popular_sovereignty_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(cons_tr_t18, constitutional_text__popular_sovereignty_reading, theater_ratio, 18, 0.38).
narrative_ontology:measurement(cons_tr_t24, constitutional_text__popular_sovereignty_reading, theater_ratio, 24, 0.44).
narrative_ontology:measurement(cons_tr_t30, constitutional_text__popular_sovereignty_reading, theater_ratio, 30, 0.48).

% Extraction over time
narrative_ontology:measurement(cons_be_t0, constitutional_text__popular_sovereignty_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(cons_be_t6, constitutional_text__popular_sovereignty_reading, base_extractiveness, 6, 0.46).
narrative_ontology:measurement(cons_be_t12, constitutional_text__popular_sovereignty_reading, base_extractiveness, 12, 0.42).
narrative_ontology:measurement(cons_be_t18, constitutional_text__popular_sovereignty_reading, base_extractiveness, 18, 0.47).
narrative_ontology:measurement(cons_be_t24, constitutional_text__popular_sovereignty_reading, base_extractiveness, 24, 0.5).
narrative_ontology:measurement(cons_be_t30, constitutional_text__popular_sovereignty_reading, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t0, constitutional_text__popular_sovereignty_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(cons_su_t6, constitutional_text__popular_sovereignty_reading, suppression_requirement, 6, 0.31).
narrative_ontology:measurement(cons_su_t12, constitutional_text__popular_sovereignty_reading, suppression_requirement, 12, 0.3).
narrative_ontology:measurement(cons_su_t18, constitutional_text__popular_sovereignty_reading, suppression_requirement, 18, 0.36).
narrative_ontology:measurement(cons_su_t24, constitutional_text__popular_sovereignty_reading, suppression_requirement, 24, 0.41).
narrative_ontology:measurement(cons_su_t30, constitutional_text__popular_sovereignty_reading, suppression_requirement, 30, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_text__popular_sovereignty_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(constitutional_text__popular_sovereignty_reading, constitutional_text__judicial_supremacy_reading).
narrative_ontology:affects_constraint(constitutional_text__popular_sovereignty_reading, constitutional_text__legislative_sovereignty_reading).

% DUAL FORMULATION NOTE:
% The constitutional_text kernel decomposes into three readings with different extraction profiles: judicial supremacy (authority concentrated in courts; low extraction for courts, high for the demos), legislative sovereignty (authority in the legislature), and popular sovereignty (authority in the demos; extraction for institutions and expertise). Each reading is a separate constraint with its own beneficiary/victim structure; they are linked as a family rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
