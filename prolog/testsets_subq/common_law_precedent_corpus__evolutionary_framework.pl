% ============================================================================
% CONSTRAINT STORY: common_law_precedent_corpus__evolutionary_framework
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_common_law_precedent_corpus__evolutionary_framework, []).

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
 *   constraint_id: common_law_precedent_corpus__evolutionary_framework
 *   human_readable: Common Law Precedent Corpus as Evolutionary Framework
 *   domain: legal/jurisprudential/constitutional
 *
 * SUMMARY:
 *   The common law precedent corpus is the accumulated body of decided cases
 *   that later courts treat as authoritative material. This story is the
 *   evolutionary_framework reading of that kernel: precedent is an adaptive
 *   structure whose binding force is defeasible when contemporary normative
 *   understanding has moved, so overruling is a normal corrective operation
 *   rather than an exception requiring extraordinary justification. The
 *   reading is authored as a single epsilon-invariant constraint;
 *   strict_stare_decisis and pluralist_balancing are separate constraints
 *   linked only by network edges and reading_relations. The structural
 *   consequence of this reading is that the beneficiary seat is the appellate
 *   judiciary as normative updater, and the target seats are those who cannot
 *   participate in the update but must live under it -- reliance holders and
 *   finality holders.
 *
 * KEY AGENTS:
 *   - appellate_judiciary: agenda setter and primary beneficiary (institutional power / constrained exit) -- administers the corpus and captures the normative authority it transfers
 *   - elite_appellate_bar_academy: beneficiary (organized power / mobile exit) -- supplies the doctrinal vocabulary that makes reinterpretation articulable
 *   - norm_challenging_litigants: beneficiary and payer (moderate power / constrained exit) -- gain pathways to challenge, bear the cost of the attempt
 *   - repeat_institutional_players: payer (powerful / mobile exit) -- plan around settled doctrine and can partly hedge the instability
 *   - reliance_interest_holders: payer (moderate power / constrained exit) -- made irreversible choices under rules later revised
 *   - judgment_finality_holders: payer (powerless / trapped exit) -- final judgments revalued retroactively, no seat at the table
 *   - legislative_bodies: agenda setter, countervailing (institutional power / mobile exit) -- can displace the corpus by statute but acts slowly
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(common_law_precedent_corpus__evolutionary_framework, 0.52).
domain_priors:suppression_score(common_law_precedent_corpus__evolutionary_framework, 0.34).
domain_priors:theater_ratio(common_law_precedent_corpus__evolutionary_framework, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(common_law_precedent_corpus__evolutionary_framework, extractiveness, 0.52).
narrative_ontology:constraint_metric(common_law_precedent_corpus__evolutionary_framework, suppression_requirement, 0.34).
narrative_ontology:constraint_metric(common_law_precedent_corpus__evolutionary_framework, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(common_law_precedent_corpus__evolutionary_framework, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(common_law_precedent_corpus__evolutionary_framework, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(common_law_precedent_corpus__evolutionary_framework, tangled_rope).
narrative_ontology:human_readable(common_law_precedent_corpus__evolutionary_framework, "Common Law Precedent Corpus as Evolutionary Framework").
narrative_ontology:topic_domain(common_law_precedent_corpus__evolutionary_framework, "legal/jurisprudential/constitutional").

domain_priors:requires_active_enforcement(common_law_precedent_corpus__evolutionary_framework).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(common_law_precedent_corpus__evolutionary_framework, 'a34deb28-38ab-4739-9042-2a8e522603cf').
narrative_ontology:cs_kernel_codification('a34deb28-38ab-4739-9042-2a8e522603cf', distributed).
narrative_ontology:cs_authority_grounding('a34deb28-38ab-4739-9042-2a8e522603cf', practice).
narrative_ontology:cs_interpretation_layer_present('a34deb28-38ab-4739-9042-2a8e522603cf').
narrative_ontology:cs_reading_relation('a34deb28-38ab-4739-9042-2a8e522603cf', common_law_precedent_corpus__strict_stare_decisis, coexists_with).
narrative_ontology:cs_reading_relation('a34deb28-38ab-4739-9042-2a8e522603cf', common_law_precedent_corpus__pluralist_balancing, influences).
narrative_ontology:cs_axiom('a34deb28-38ab-4739-9042-2a8e522603cf', foundational, normative_error_defeases_precedential_binding).
narrative_ontology:cs_axiom_status(normative_error_defeases_precedential_binding, holdable).
narrative_ontology:cs_axiom_grounding('a34deb28-38ab-4739-9042-2a8e522603cf', normative_error_defeases_precedential_binding, instrumental).
narrative_ontology:cs_axiom('a34deb28-38ab-4739-9042-2a8e522603cf', secondary, appellate_courts_are_legitimate_normative_updaters).
narrative_ontology:cs_axiom_status(appellate_courts_are_legitimate_normative_updaters, holdable).
narrative_ontology:cs_axiom_grounding('a34deb28-38ab-4739-9042-2a8e522603cf', appellate_courts_are_legitimate_normative_updaters, conventional).
narrative_ontology:cs_reference_frame('a34deb28-38ab-4739-9042-2a8e522603cf', living_common_law_tradition).
narrative_ontology:cs_drift_state('a34deb28-38ab-4739-9042-2a8e522603cf', contemporary_originalist_resurgence, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('a34deb28-38ab-4739-9042-2a8e522603cf', '').
narrative_ontology:cs_kernel_id(common_law_precedent_corpus__evolutionary_framework, common_law_precedent_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(common_law_precedent_corpus__evolutionary_framework, appellate_judiciary).
narrative_ontology:constraint_beneficiary(common_law_precedent_corpus__evolutionary_framework, elite_appellate_bar_academy).
narrative_ontology:constraint_beneficiary(common_law_precedent_corpus__evolutionary_framework, norm_challenging_litigants).
narrative_ontology:constraint_victim(common_law_precedent_corpus__evolutionary_framework, reliance_interest_holders).
narrative_ontology:constraint_victim(common_law_precedent_corpus__evolutionary_framework, repeat_institutional_players).
narrative_ontology:constraint_victim(common_law_precedent_corpus__evolutionary_framework, judgment_finality_holders).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(common_law_precedent_corpus__evolutionary_framework, norm_challenging_litigants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sits as the authoritative reader and rewriter of the precedent corpus: it selects which cases to hear, decides whether a prior rule is distinguished, narrowed, or overruled, and thereby sets the normative content that lower courts and litigants must apply. Its own decisions become the material for the next generation's reinterpretation, so it is bound by the same corpus it administers. Its institutional standing, doctrinal legacy, and appointment politics all depend on how it exercises that interpretive latitude.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__evolutionary_framework, appellate_judiciary, agenda_setter,
    institutional, generational, constrained, national).

% Can codify or displace judicially announced rules by statute, and frequently does once an overruling becomes salient. It reads the court's evolutionary moves either as information about where the law is heading or as usurpation of its own prerogative. Its exit is comparatively open -- it is not bound by precedent it can override -- though legislative inertia, coalition cost, and the difficulty of drafting around settled doctrine make that exit slower in practice than it looks on paper.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__evolutionary_framework, legislative_bodies, agenda_setter,
    institutional, generational, mobile, national).

% Supplies the doctrinal vocabulary, the amicus briefs, the treatises, and the clerks that make evolutionary reinterpretation articulable. Its members are repeat participants in the appellate conversation; each successful reinterpretation generates new litigation, new commentary, and new professional positions. They move between courts, firms, and faculties more freely than any other seat, and their authority does not depend on any particular doctrinal outcome.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__evolutionary_framework, elite_appellate_bar_academy, beneficiary,
    organized, biographical, mobile, national).

% Bring the cases that ask appellate courts to reinterpret. Under an evolutionary framework they have more doctrinal pathways to be heard than under a strict one, but they bear the cost of the attempt: years of litigation, contingent fees, and the risk that an adverse ruling hardens the very precedent they challenged. They benefit from the framework in the aggregate and pay for it case by case.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__evolutionary_framework, norm_challenging_litigants, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(common_law_precedent_corpus__evolutionary_framework, norm_challenging_litigants, payer).

% Corporations, insurers, and regulated entities that ordered long-lived transactions around settled doctrine. Normalized overruling converts their planning assumptions into contingent bets they cannot litigate fast enough to keep up with. Their exit is real but expensive: they can redraft contracts, relocate operations, or buy legislative correction, which makes the cost they bear genuine but partly hedgeable.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__evolutionary_framework, repeat_institutional_players, payer,
    powerful, generational, mobile, national).

% People and small firms who made irreversible choices -- bought property, settled a claim, structured a family arrangement -- under a rule that is later reinterpreted. They are not parties to the case that changes the rule, usually learn of it after the fact, and are offered only partial shelter through reliance-based carve-outs that courts apply unevenly. Their exit is constrained in the plain sense: the transaction is already done.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__evolutionary_framework, reliance_interest_holders, payer,
    moderate, biographical, constrained, national).

% Holders of final judgments -- convicted defendants, prevailing civil parties -- whose legal position is reopened or revalued by later reinterpretation and retroactivity doctrine long after the record closed. They have negligible litigation capacity, no standing to participate in the case that reconsiders the rule, and nothing to exit to: the judgment already defines their situation.
narrative_ontology:constraint_stakeholder(common_law_precedent_corpus__evolutionary_framework, judgment_finality_holders, payer,
    powerless, biographical, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(common_law_precedent_corpus__evolutionary_framework, appellate_judiciary).
narrative_ontology:fixing_cost_class(common_law_precedent_corpus__evolutionary_framework, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles what the law is without requiring every dispute to be argued from first principles: a decided case fixes a rule that parties can plan around, lower courts can apply uniformly, and later courts can refine rather than re-derive. The corpus also coordinates correction -- it gives a public, reasoned record that lets a mistaken rule be identified and revised incrementally instead of by wholesale replacement.
% TRANSFER_FUNCTION: Moves normative authority -- and the litigation activity that follows it -- from reliance-bound private parties and finality holders to the appellate judiciary and the appellate bar. Each reinterpretation converts settled expectations into fresh uncertainty for those who planned under the old rule, and into new decisional capital for the seats that produce the new rule.
% ABSENT_VOICES: Unrepresented and low-income litigants who cannot reach appellate review; future persons who will live under the reinterpreted rule but cannot appear; and defendants whose convictions rest on rules later abandoned. They are screened out by standing doctrine, certiorari discretion, mootness, and the cost of counsel. Originalist dissenters inside the judiciary would add that the framework converts judges into a normative legislature with no electoral check.
% DISAPPEARANCE_RATIONALE: Without the corpus every dispute would be argued from scratch: contracts could not be priced, settlements would collapse, and appellate courts would lose the shared referent that makes reasoned correction possible. The professional class that lives on appellate practice would reorganize immediately. What would not change is the underlying normative disagreement -- parties would still contest what the law should be; they would simply have no structured record through which to contest it.
% FOUNDING_PROBLEM: A body of decided cases had to serve two purposes at once: constrain judges so that like cases are treated alike and private parties can predict outcomes, and let the law improve without waiting for a legislature to rewrite everything. The corpus was built to reconcile fidelity with correction.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians and comparative-law scholarship, outside the judiciary, attest that the reconciliation problem is the corpus's actual origin. Whether it is still live is disputed: reliance counsel and dissenting judges attest that correction has become the dominant half and constraint the residual one; the appellate bench and the academy attest the balance is currently struck correctly. No source outside the benefiting seats attests that the present balance is right.
narrative_ontology:disappearance_verdict(common_law_precedent_corpus__evolutionary_framework, world_rearranges).
narrative_ontology:founding_problem_status(common_law_precedent_corpus__evolutionary_framework, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(common_law_precedent_corpus__evolutionary_framework, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(common_law_precedent_corpus__evolutionary_framework, 'none', 1).
narrative_ontology:epsilon_provenance(common_law_precedent_corpus__evolutionary_framework, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(common_law_precedent_corpus__evolutionary_framework_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(common_law_precedent_corpus__evolutionary_framework, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(common_law_precedent_corpus__evolutionary_framework_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.52 rather than higher because the corpus demonstrably delivers coordination -- predictability, dispute resolution, and a reasoned record for correction -- and this reading does not assert that the coordination story is false. It sits above the midpoint because the transfer is asymmetric: the seats that produce each reinterpretation also capture the authority it creates, while the seats bound by it are not parties to it. Suppression is low (0.34) because exits remain genuinely open under this reading: legislatures can displace the corpus, litigants can distinguish and re-litigate, and competing readings stay live inside the judiciary itself. Theater is substantial (0.44) because the surface language -- fidelity, stare decisis, 'we do not lightly overrule' -- is recited even when the operative result is revision; the recitation is not empty (it disciplines pace and reasoning) but it is performative relative to the outcome it accompanies. Accessibility collapse is moderate (0.40): alternatives remain reachable but slow and expensive. Resistance is substantial (0.55): originalist judges, reliance counsel, and finality doctrine all push back against normalized overruling. The interval indexes successive doctrinal generations and the measurement grid runs on a single shared set of checkpoints so every metric is authored at every examined point. On the receipt surface, the gains of normalized reinterpretation accrue to the appellate seat that produces the new rule, and the cost of undoing the arrangement is prohibitive: reversing an entrenched interpretive regime requires constitutional amendment or a sustained multi-decade appointments project, against a professional ecosystem that depends on the corpus.
 *
 * PERSPECTIVAL GAP:
 *   From the appellate seat the corpus looks like a working instrument of correction: each overruling is reasoned, incremental, and itself revisable. From the reliance seat the same overruling is an unannounced revision of a completed transaction, decided by judges the party did not choose in a case the party did not join. From the finality seat it is retrospective, arriving after the record has closed. Power differs little on paper -- all are legal persons before the same court -- but exit options differ enormously, and that difference is what separates the seats.
 *
 * DIRECTIONALITY LOGIC:
 *   The judiciary and the appellate academy sit near the beneficiary end: the constraint subsidizes their authority and professional activity, and the judiciary's exit is constrained only in the sense that it is bound by its own output. Norm-challenging litigants are beneficiaries in the aggregate but pay per case, so they sit near symmetric. Repeat players are powerful and mobile -- their extraction is real but hedgeable. Reliance holders and finality holders are the target seats: constrained or trapped exit, no participation in the decision, and no way to un-rely.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the corpus still coordinates or has atrophied into judicial self-authorization. If the adaptive story is genuine, this is a tangled rope: real coordination (predictability, dispute resolution) plus asymmetric extraction (reliance costs land on parties who never appear). If the adaptive story is only a legitimating vocabulary, the same structure is a snare whose coordination half is cover. The authored metrics do not adjudicate that -- extraction is moderate, suppression is low because alternatives remain available, and theater is substantial because courts routinely recite fidelity while departing. That combination keeps the constraint out of piton territory (the function has not atrophied; it is contested and active) and out of pure rope territory (the payers are not net beneficiaries).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    adaptive_vs_legitimating_character,
    'Is normalized overruling a genuine adaptive mechanism that tracks normative improvement, or a legitimating vocabulary for the appellate judiciary''s own preferences?',
    'Compare overruled precedents against subsequent legislative codification and long-run public-opinion trajectories; test whether overruled rules were disproportionately ones that non-judicial institutions later repudiated as well.',
    'If adaptive, the measured extraction is the price of a real coordination improvement and the constraint stays tangled_rope. If legitimating, the coordination half is cover and the payer seats sit in a snare whose beneficiary is the appellate seat.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(adaptive_vs_legitimating_character, empirical, 'Whether evolutionary reinterpretation tracks normative improvement or judicial preference.').

omega_variable(
    reliance_cost_incidence,
    'How much of the extraction from overruling actually lands on powerless reliance and finality holders rather than on repeat players who can hedge or litigate?',
    'Empirical study of who appears in affected cases -- party sophistication, representation, availability of reliance-based carve-outs -- rather than who is nominally bound.',
    'If the burden concentrates on unsophisticated parties, effective extraction is higher than the base metric suggests and the powerful payer seats'' directionality should be revised downward. If repeat players absorb most of it, the constraint is closer to a bargaining equilibrium among organized interests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reliance_cost_incidence, empirical, 'Who actually bears the cost of normalized overruling.').

omega_variable(
    kernel_reading_locus,
    'This constraint is one reading of the common_law_precedent_corpus kernel (reading: evolutionary_framework). Where is the disagreement with the sibling readings located, and what would a sibling reading change structurally?',
    'Compare the three readings'' structural data: strict_stare_decisis would locate the cost in norm-challenging litigants (victims: challengers), raise suppression, and lower accessibility_collapse of alternatives; pluralist_balancing would locate it per domain and split the victim set by area of law; this reading locates it in reliance and finality holders. Resolve by asking which observable -- binding force in general, binding force by domain, or binding force defeasible by normative error -- the evaluator is actually measuring.',
    'If the disagreement is really about domain variation rather than the general theory, this story should be recast as pluralist_balancing; if it is really about the binding-force floor, it should be strict_stare_decisis.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'Committer structure: which reading of the precedent kernel this constraint instantiates and where the sibling disagreement is located.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(common_law_precedent_corpus__evolutionary_framework, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comm_tr_t0, common_law_precedent_corpus__evolutionary_framework, theater_ratio, 0, 0.3).
narrative_ontology:measurement(comm_tr_t8, common_law_precedent_corpus__evolutionary_framework, theater_ratio, 8, 0.33).
narrative_ontology:measurement(comm_tr_t16, common_law_precedent_corpus__evolutionary_framework, theater_ratio, 16, 0.36).
narrative_ontology:measurement(comm_tr_t24, common_law_precedent_corpus__evolutionary_framework, theater_ratio, 24, 0.39).
narrative_ontology:measurement(comm_tr_t32, common_law_precedent_corpus__evolutionary_framework, theater_ratio, 32, 0.42).
narrative_ontology:measurement(comm_tr_t40, common_law_precedent_corpus__evolutionary_framework, theater_ratio, 40, 0.44).

% Extraction over time
narrative_ontology:measurement(comm_be_t0, common_law_precedent_corpus__evolutionary_framework, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(comm_be_t8, common_law_precedent_corpus__evolutionary_framework, base_extractiveness, 8, 0.42).
narrative_ontology:measurement(comm_be_t16, common_law_precedent_corpus__evolutionary_framework, base_extractiveness, 16, 0.45).
narrative_ontology:measurement(comm_be_t24, common_law_precedent_corpus__evolutionary_framework, base_extractiveness, 24, 0.48).
narrative_ontology:measurement(comm_be_t32, common_law_precedent_corpus__evolutionary_framework, base_extractiveness, 32, 0.5).
narrative_ontology:measurement(comm_be_t40, common_law_precedent_corpus__evolutionary_framework, base_extractiveness, 40, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(comm_su_t0, common_law_precedent_corpus__evolutionary_framework, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(comm_su_t8, common_law_precedent_corpus__evolutionary_framework, suppression_requirement, 8, 0.39).
narrative_ontology:measurement(comm_su_t16, common_law_precedent_corpus__evolutionary_framework, suppression_requirement, 16, 0.38).
narrative_ontology:measurement(comm_su_t24, common_law_precedent_corpus__evolutionary_framework, suppression_requirement, 24, 0.36).
narrative_ontology:measurement(comm_su_t32, common_law_precedent_corpus__evolutionary_framework, suppression_requirement, 32, 0.35).
narrative_ontology:measurement(comm_su_t40, common_law_precedent_corpus__evolutionary_framework, suppression_requirement, 40, 0.34).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(common_law_precedent_corpus__evolutionary_framework, enforcement_mechanism).
narrative_ontology:affects_constraint(common_law_precedent_corpus__evolutionary_framework, common_law_precedent_corpus__strict_stare_decisis).
narrative_ontology:affects_constraint(common_law_precedent_corpus__evolutionary_framework, common_law_precedent_corpus__pluralist_balancing).

% DUAL FORMULATION NOTE:
% The common_law_precedent_corpus kernel decomposes into three readings sharing a referent but not an epsilon: strict_stare_decisis (high rigidity, minimal judicial updating authority, reliance parties protected), pluralist_balancing (domain-varying weight), and evolutionary_framework (low rigidity, normalized overruling, judiciary as normative updater). They are separate constraints because the observable used to evaluate 'does precedent bind?' selects different extraction: a strict reading measures cost to norm-challenging litigants, this reading measures cost to reliance holders. By the epsilon-invariance principle that is a change of constraint, not a change of viewpoint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
