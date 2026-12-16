% ============================================================================
% CONSTRAINT STORY: constitutional_text__legislative_sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_text__legislative_sovereignty_reading, []).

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
 *   constraint_id: constitutional_text__legislative_sovereignty_reading
 *   human_readable: Legislative Supremacy Over Constitutional Meaning
 *   domain: political/constitutional
 *
 * SUMMARY:
 *   This story models the legislative-sovereignty reading of constitutional
 *   authority: the constitutional text is taken to establish the legislature
 *   as the final interpreter of constitutional meaning, with courts
 *   exercising advisory review that the legislature can displace by ordinary
 *   statute or by an explicit override clause. The arrangement coordinates a
 *   real problem, since constitutional disputes must terminate somewhere and
 *   the terminating institution must answer to someone, and it transfers
 *   interpretive control from courts and rights claimants to the current
 *   legislative majority. Extraction is asymmetric: the costs of override
 *   fall on minorities and on the courts whose determinations are defeasible,
 *   while the benefits accrue to the legislature as an institution and to
 *   whichever coalition currently commands it. The claim and the metrics are
 *   authored independently: the metrics describe substantially extractive,
 *   actively enforced operation even where the reading's own justification is
 *   coordination.
 *
 * KEY AGENTS:
 *   - parliament: agenda setter and institutional beneficiary (institutional power / arbitrage exit) - holds the final interpretive word
 *   - governing_majority_coalition: current beneficiary (organized power / mobile exit) - uses the final word for policy
 *   - constitutional_court: target (institutional power / constrained exit) - issues defeasible constitutional determinations
 *   - minority_communities: primary target (powerless / constrained exit) - bear the costs of override
 *   - rights_advocacy_organizations: target (moderate power / constrained exit) - litigate and campaign against override
 *   - international_monitoring_bodies: excluded (organized power / constrained exit) - have voice but no binding standing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_text__legislative_sovereignty_reading, 0.55).
domain_priors:suppression_score(constitutional_text__legislative_sovereignty_reading, 0.55).
domain_priors:theater_ratio(constitutional_text__legislative_sovereignty_reading, 0.41).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_text__legislative_sovereignty_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(constitutional_text__legislative_sovereignty_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(constitutional_text__legislative_sovereignty_reading, theater_ratio, 0.41).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_text__legislative_sovereignty_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(constitutional_text__legislative_sovereignty_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_text__legislative_sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_text__legislative_sovereignty_reading, "Legislative Supremacy Over Constitutional Meaning").
narrative_ontology:topic_domain(constitutional_text__legislative_sovereignty_reading, "political/constitutional").

domain_priors:requires_active_enforcement(constitutional_text__legislative_sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_text__legislative_sovereignty_reading, 'cba03cc6-8b4c-43b3-9070-c66120ea3e3b').
narrative_ontology:cs_kernel_codification('cba03cc6-8b4c-43b3-9070-c66120ea3e3b', fixed_text).
narrative_ontology:cs_authority_grounding('cba03cc6-8b4c-43b3-9070-c66120ea3e3b', practice).
narrative_ontology:cs_interpretation_layer_present('cba03cc6-8b4c-43b3-9070-c66120ea3e3b').
narrative_ontology:cs_reading_relation('cba03cc6-8b4c-43b3-9070-c66120ea3e3b', constitutional_text__judicial_supremacy_reading, forecloses).
narrative_ontology:cs_reading_relation('cba03cc6-8b4c-43b3-9070-c66120ea3e3b', constitutional_text__popular_sovereignty_reading, influences).
narrative_ontology:cs_axiom('cba03cc6-8b4c-43b3-9070-c66120ea3e3b', foundational, democratic_finality_requires_elected_authority).
narrative_ontology:cs_axiom_status(democratic_finality_requires_elected_authority, holdable).
narrative_ontology:cs_axiom_grounding('cba03cc6-8b4c-43b3-9070-c66120ea3e3b', democratic_finality_requires_elected_authority, deontological).
narrative_ontology:cs_axiom('cba03cc6-8b4c-43b3-9070-c66120ea3e3b', secondary, legislative_override_is_authoritative_not_persuasive).
narrative_ontology:cs_axiom_status(legislative_override_is_authoritative_not_persuasive, holdable).
narrative_ontology:cs_axiom_grounding('cba03cc6-8b4c-43b3-9070-c66120ea3e3b', legislative_override_is_authoritative_not_persuasive, conventional).
narrative_ontology:cs_reference_frame('cba03cc6-8b4c-43b3-9070-c66120ea3e3b', parliamentary_supremacy_settlement).
narrative_ontology:cs_drift_state('cba03cc6-8b4c-43b3-9070-c66120ea3e3b', contemporary_rights_entrenchment, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('cba03cc6-8b4c-43b3-9070-c66120ea3e3b', '').
narrative_ontology:cs_kernel_id(constitutional_text__legislative_sovereignty_reading, constitutional_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_text__legislative_sovereignty_reading, parliament).
narrative_ontology:constraint_beneficiary(constitutional_text__legislative_sovereignty_reading, governing_majority_coalition).
narrative_ontology:constraint_victim(constitutional_text__legislative_sovereignty_reading, constitutional_court).
narrative_ontology:constraint_victim(constitutional_text__legislative_sovereignty_reading, minority_communities).
narrative_ontology:constraint_victim(constitutional_text__legislative_sovereignty_reading, rights_advocacy_organizations).
narrative_ontology:constraint_vindicates(constitutional_text__legislative_sovereignty_reading, majoritarian_self_government).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the final interpretive word on constitutional meaning. It receives the court's reasoned opinions, can respond by ordinary statute, and can declare an Act to operate notwithstanding specified rights provisions. It sets the court's jurisdiction and is not removable by it. Its members are elected, the institution persists across changes of governing coalition, and it can alter the rules it operates under.
narrative_ontology:constraint_stakeholder(constitutional_text__legislative_sovereignty_reading, parliament, agenda_setter,
    institutional, generational, arbitrage, national).

% Commands the votes that sustain the government and can carry an override when it chooses. It collects the policy outcomes that the final-say arrangement protects. Its advantage is temporary: it rotates with elections and can lose the very power it now uses, which makes its stake in the arrangement intense but not permanent.
narrative_ontology:constraint_stakeholder(constitutional_text__legislative_sovereignty_reading, governing_majority_coalition, beneficiary,
    organized, biographical, mobile, national).

% Hears constitutional cases, writes reasoned opinions, and declares statutes inconsistent with the constitution. Its declarations do not dispose of the matter: the legislature may re-enact the statute, invoke an override, or narrow its jurisdiction. Its authority in ordinary cases is stable, but its constitutional determinations are defeasible, and it cannot exit the order it interprets.
narrative_ontology:constraint_stakeholder(constitutional_text__legislative_sovereignty_reading, constitutional_court, payer,
    institutional, generational, constrained, national).

% Bear the practical consequences when the majority overrides a constitutional protection that shielded them. They can litigate, organize, and vote, but each avenue is slow and can be preempted: an override declared before litigation removes the hearing entirely. Emigration is possible but costly, and the constitutional order applies wherever they remain.
narrative_ontology:constraint_stakeholder(constitutional_text__legislative_sovereignty_reading, minority_communities, payer,
    powerless, generational, constrained, national).

% Bring test cases, publish analysis, and campaign against overrides. They invest years in litigation whose gains can be reversed by a single legislative declaration. They can shift tactics and forums, but within the order they contest, no route converts a court win into a binding constitutional settlement.
narrative_ontology:constraint_stakeholder(constitutional_text__legislative_sovereignty_reading, rights_advocacy_organizations, payer,
    moderate, biographical, constrained, national).

% Review the state's rights record, issue views and recommendations, and name overrides in periodic reports. They have no binding authority and no standing in domestic courts, so their objections enter the record without altering the result. They sit outside the jurisdiction and can keep speaking after the domestic conversation closes.
narrative_ontology:constraint_stakeholder(constitutional_text__legislative_sovereignty_reading, international_monitoring_bodies, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(constitutional_text__legislative_sovereignty_reading, parliament).
narrative_ontology:fixing_cost_class(constitutional_text__legislative_sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single, accountable terminus for constitutional disputes: when courts and legislature disagree about constitutional meaning, the arrangement fixes who decides, which lets legislation proceed, lets courts be heard first, and lets the political process bear electoral responsibility for the outcome.
% TRANSFER_FUNCTION: Moves final interpretive authority over constitutional meaning from courts and rights claimants to the legislative majority, and with it the power to settle the legal status of minorities, prisoners, linguistic groups, and anyone whose claim is overridden; the court's interpretive labor is transferred upward as defeasible advice.
% ABSENT_VOICES: Those who would object but are not in the room: communities affected by a preemptive override declared before any hearing, non-citizens and detained persons with limited political voice, and international human rights bodies with no binding standing. Their objection is recorded outside the constitutional process that decides.
% DISAPPEARANCE_RATIONALE: If legislative finality vanished overnight, courts would become the final interpreters of constitutional meaning: overrides would become dead letters, rights jurisprudence would expand into questions now settled by legislation, and the political system would reorganize around judicial supremacy or constituent amendment. The seats' strategies, investments, and expectations all assume the arrangement exists.
% FOUNDING_PROBLEM: Constitutional disputes between a legislature and a judiciary need a rule for who decides last; without one, constitutional meaning is unsettled whenever the branches disagree, and the deciding institution escapes electoral accountability.
% FOUNDING_PROBLEM_CORROBORATION: Courts, constitutional scholars, and international monitoring bodies outside the legislature attest that the finality question is real and recurrent; they dispute that legislative finality is the legitimate solution, not that the problem exists. The legislature's own members attest it too, but from the benefiting seat. Independent scholarship documents that the arrangement settles the problem episodically rather than resolving it.
narrative_ontology:disappearance_verdict(constitutional_text__legislative_sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(constitutional_text__legislative_sovereignty_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_text__legislative_sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_text__legislative_sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_text__legislative_sovereignty_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_text__legislative_sovereignty_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(constitutional_text__legislative_sovereignty_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(constitutional_text__legislative_sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptively true of the arrangement, independently of the claimed type. Extractiveness is 0.55: the arrangement genuinely terminates constitutional disputes, a coordination gain, while making rights-dependent claims defeasible by majority vote, which is extraction. Suppression is 0.55: it is legal-constitutional rather than violent, but a preemptive override forecloses the hearing entirely. Theater is 0.41: the formal claim of finality is exercised episodically and increasingly ceremonially while courts do most of the interpretive work, and the court's elaborate reasoning is routinely non-final. Accessibility collapse is 0.45: amendment, political mobilization, emigration, and constitutional replacement remain available but costly. Resistance is 0.55: courts, rights organizations, and international bodies actively contest. The temporal series run on one shared grid (0, 12, 24, 36, 48, 60) so no metric is sampled at a point where another is absent. Extraction was highest at the start of the interval, when no entrenched rights check existed; it fell with rights entrenchment; it rose when the override was formalized and used; and it settled at 0.55 as overrides became politically costly while the capacity persisted. Theater rises monotonically because both the legislature's formal finality and the court's non-final opinions proliferate. The suppression requirement rises because courts assert more, so maintaining the arrangement takes more active reassertion.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural rather than evaluative. From parliament's seat (institutional power, arbitrage exit, beneficiary) the arrangement reads as democratic coordination: it decides who decides and makes the decision accountable. From the court's seat (institutional power, constrained exit, payer) the same arrangement reads as enforced subordination, since its reasoned determinations are advice. From minority communities' seat (powerless, constrained exit, payer) it reads as licensed majoritarian domination, since the override is aimed at the claims that protect them. The engine computes per-seat classifications from the power, exit, and beneficiary data; the authored claim does not adjudicate among these readings.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are parliament and the governing majority coalition, which receive final interpretive authority and the policy outcomes it protects; the coalition's mobile exit (it can lose office) and parliament's arbitrage exit (it can alter the rules it operates under) place both near the beneficiary end. Targets are the constitutional court (constrained exit, defeasible authority), minority communities (powerless, constrained, bearing the override's consequences), and rights advocacy organizations (moderate power, constrained, their litigation gains reversible). International monitoring bodies are excluded rather than targeted: they have voice but no standing, so they sit outside the transfer instead of paying into it. The directionality is asymmetric by design: the arrangement moves finality from those who interpret to those who vote.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's mandate is to terminate constitutional disputes legitimately. Two failure modes would change the classification: if the coordination function were dead and only the override machinery remained, the constraint would read as extraction under a democratic cover story; if the finality were purely ceremonial, it would read as inertial performance. The evidence against both is that overrides are still invoked and still change outcomes, and that non-overridden court determinations still dispose of most cases. The R5 status is live with a world_rearranges verdict, which is consistent: the problem the arrangement was built for persists, and its disappearance would reorganize the constitutional order. The classification prevents mislabeling in both directions: a pure coordination reading would ignore that the costs fall asymmetrically on minorities, and a pure extraction reading would ignore that the arrangement solves a finality problem every constitutional order must solve somehow.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus_of_finality,
    'This constraint is one reading of the constitutional_text kernel: where does the reading locate final interpretive authority, and what would a sibling reading change structurally?',
    'Compare against the judicial_supremacy_reading (finality in courts) and popular_sovereignty_reading (finality in the constituent people); each reading relocates the finality seat and therefore inverts the beneficiary and victim structure.',
    'Under this reading the legislature is beneficiary and courts plus rights claimants are targets; under judicial supremacy the court is beneficiary and the legislature is the target; under popular sovereignty both are targets of the demos. Classifications across readings are not comparable without noting the relocation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus_of_finality, conceptual, 'One reading of the constitutional_text kernel; sibling readings relocate finality.').

omega_variable(
    override_extraction_or_coordination,
    'Is legislative finality over constitutional meaning genuine democratic coordination (finality, accountability) or majoritarian extraction dressed in democratic theory?',
    'Track whether overrides are used to protect majority interests against minorities or to resolve genuine constitutional deadlock, and examine the distribution of override use across affected groups.',
    'If the record is mostly extraction, the constraint moves toward pure extraction; if mostly deadlock resolution, toward pure coordination. The current metrics sit between, hence the hybrid claim.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(override_extraction_or_coordination, empirical, 'Whether legislative finality coordinates or extracts.').

omega_variable(
    claimant_exit_after_override,
    'What remains available to rights claimants after an override: amendment, political mobilization, international bodies, emigration, or nothing?',
    'Assess the practical success rate of amendment and electoral responses to overrides, and track whether affected minorities can exit the jurisdiction or the political coalition.',
    'If exit is effectively closed, the target end of directionality sharpens and the constraint reads closer to pure extraction for claimant seats; if amendment and electoral remedy are live, claimants sit nearer the symmetric middle.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(claimant_exit_after_override, empirical, 'Effective exit options for overridden rights claimants.').

omega_variable(
    authority_grounding_practice_or_lineage,
    'Is the legislature''s authority best framed as practice (its enacted action IS the constitutional standard) or lineage (continuity with the founding constitutional text and its tradition)?',
    'Examine how the reading justifies finality: whether it cites what the legislature does or what the text and inherited settlement grant.',
    'The choice changes the commitment-system classification: practice grounds authority in ongoing legislative action, lineage grounds it in fidelity to the founding settlement. This story authors practice and would reclassify under lineage.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(authority_grounding_practice_or_lineage, conceptual, 'Commitment-system framing under-determination: practice versus lineage authority.').

omega_variable(
    court_target_or_delegated_agent,
    'Is the constitutional court a genuine cost-bearer of the arrangement or a delegated agent whose authority is revocable but substantial?',
    'Examine tenure protections, budget control, and jurisdiction-stripping history: if the legislature can and does strip jurisdiction, courts are targets; if courts retain stable institutional power, they are subordinate co-authors.',
    'Affects whether the court belongs in the victim set, which raises its directionality toward the target end, or is modeled as a beneficiary of the constitutional order.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(court_target_or_delegated_agent, empirical, 'Whether courts are extracted from or delegated agents.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_text__legislative_sovereignty_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t0, constitutional_text__legislative_sovereignty_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(cons_tr_t12, constitutional_text__legislative_sovereignty_reading, theater_ratio, 12, 0.18).
narrative_ontology:measurement(cons_tr_t24, constitutional_text__legislative_sovereignty_reading, theater_ratio, 24, 0.25).
narrative_ontology:measurement(cons_tr_t36, constitutional_text__legislative_sovereignty_reading, theater_ratio, 36, 0.31).
narrative_ontology:measurement(cons_tr_t48, constitutional_text__legislative_sovereignty_reading, theater_ratio, 48, 0.37).
narrative_ontology:measurement(cons_tr_t60, constitutional_text__legislative_sovereignty_reading, theater_ratio, 60, 0.41).

% Extraction over time
narrative_ontology:measurement(cons_be_t0, constitutional_text__legislative_sovereignty_reading, base_extractiveness, 0, 0.65).
narrative_ontology:measurement(cons_be_t12, constitutional_text__legislative_sovereignty_reading, base_extractiveness, 12, 0.6).
narrative_ontology:measurement(cons_be_t24, constitutional_text__legislative_sovereignty_reading, base_extractiveness, 24, 0.5).
narrative_ontology:measurement(cons_be_t36, constitutional_text__legislative_sovereignty_reading, base_extractiveness, 36, 0.55).
narrative_ontology:measurement(cons_be_t48, constitutional_text__legislative_sovereignty_reading, base_extractiveness, 48, 0.53).
narrative_ontology:measurement(cons_be_t60, constitutional_text__legislative_sovereignty_reading, base_extractiveness, 60, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t0, constitutional_text__legislative_sovereignty_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(cons_su_t12, constitutional_text__legislative_sovereignty_reading, suppression_requirement, 12, 0.36).
narrative_ontology:measurement(cons_su_t24, constitutional_text__legislative_sovereignty_reading, suppression_requirement, 24, 0.42).
narrative_ontology:measurement(cons_su_t36, constitutional_text__legislative_sovereignty_reading, suppression_requirement, 36, 0.48).
narrative_ontology:measurement(cons_su_t48, constitutional_text__legislative_sovereignty_reading, suppression_requirement, 48, 0.52).
narrative_ontology:measurement(cons_su_t60, constitutional_text__legislative_sovereignty_reading, suppression_requirement, 60, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_text__legislative_sovereignty_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(constitutional_text__legislative_sovereignty_reading, judicial_supremacy_reading).
narrative_ontology:affects_constraint(constitutional_text__legislative_sovereignty_reading, popular_sovereignty_reading).

% DUAL FORMULATION NOTE:
% The constitutional_text kernel decomposes into three readings that share one referent, the constitutional order, but locate final interpretive authority differently: legislature (this story), courts, and the constituent people. Each is a separate constraint with its own epsilon, beneficiary and victim structure, and type; they are linked as a family rather than modeled as one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
