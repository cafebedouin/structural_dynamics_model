% ============================================================================
% CONSTRAINT STORY: genesis_creation_cosmology__theistic_evolution
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_genesis_creation_cosmology__theistic_evolution, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: genesis_creation_cosmology__theistic_evolution
 *   human_readable: Theistic Evolution Reading of Genesis
 *   domain: religious/theological/philosophy-of-science
 *
 * SUMMARY:
 *   A reading of Genesis as theological communication in non-literal literary
 *   forms, held to be compatible with evolutionary cosmology. The constraint
 *   is the institutional settlement that keeps the text authoritative while
 *   assigning it a referent modern natural science does not contest: Genesis
 *   says something true about God's relation to the world in a genre that
 *   does not report the world's age, formation order, or mechanism. This is
 *   one reading of the genesis_creation_cosmology kernel; the young-earth
 *   literal reading and the Ancient Near Eastern literary-framework reading
 *   are separate constraints with their own epsilons. The coordination
 *   function is genuine - it lets communities bound to an ancient text accept
 *   geology and biology without giving up the text. The extractive side is
 *   equally structural: the settlement is administered by a credentialed
 *   guild and by teaching offices that decide which readings are admissible,
 *   and the literal reading - numerically strong, institutionally substantial
 *   in American evangelicalism and the Global South - is ruled inadmissible
 *   rather than refuted inside the institutions that set the terms. The
 *   metrics describe that operation; the claimed type is tangled rope because
 *   both functions are present and inseparable in the same structure. Claim
 *   and metrics are authored independently.
 *
 * KEY AGENTS:
 *   - professional_theologians: Primary administrator and beneficiary (organized/mobile) - the credentialed guild that certifies which readings are admissible and collects the interpretive authority the settlement transfers
 *   - denominational_magisterium: Administrator and beneficiary (institutional/arbitrage) - teaching offices that set the reading's confessional bounds and hold discretion to narrow or widen it
 *   - mainline_clergy: Beneficiary (moderate/constrained) - retail clergy whose livelihood depends on the credentialed reading
 *   - secular_science_establishment: External beneficiary (institutional/mobile) - collects the containment of creationist disputes without administering anything
 *   - young_earth_literalists: Primary target (organized/constrained) - the rival reading, excluded by credential inside the mainstream institutions and dominant outside them
 *   - lay_congregants: Weakest seat, beneficiary and payer at once (powerless/constrained) - receive a survivable faith at the price of interpretive dependency
 *   - majority_world_church_leaders: Excluded voice (organized/constrained) - numerically dominant in the churches, absent from the rooms where the reading's terms are fixed
 *   - comparative_religion_scholars: Analytical observer (analytical/analytical) - sees the full structure without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(genesis_creation_cosmology__theistic_evolution, 0.42).
domain_priors:suppression_score(genesis_creation_cosmology__theistic_evolution, 0.38).
domain_priors:theater_ratio(genesis_creation_cosmology__theistic_evolution, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(genesis_creation_cosmology__theistic_evolution, extractiveness, 0.42).
narrative_ontology:constraint_metric(genesis_creation_cosmology__theistic_evolution, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(genesis_creation_cosmology__theistic_evolution, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(genesis_creation_cosmology__theistic_evolution, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(genesis_creation_cosmology__theistic_evolution, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(genesis_creation_cosmology__theistic_evolution, tangled_rope).
narrative_ontology:human_readable(genesis_creation_cosmology__theistic_evolution, "Theistic Evolution Reading of Genesis").
narrative_ontology:topic_domain(genesis_creation_cosmology__theistic_evolution, "religious/theological/philosophy-of-science").

domain_priors:requires_active_enforcement(genesis_creation_cosmology__theistic_evolution).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(genesis_creation_cosmology__theistic_evolution, '04d04cb2-3fa2-4451-96ff-caf097574953').
narrative_ontology:cs_kernel_codification('04d04cb2-3fa2-4451-96ff-caf097574953', fixed_text).
narrative_ontology:cs_authority_grounding('04d04cb2-3fa2-4451-96ff-caf097574953', expertise).
narrative_ontology:cs_interpretation_layer_present('04d04cb2-3fa2-4451-96ff-caf097574953').
narrative_ontology:cs_reading_relation('04d04cb2-3fa2-4451-96ff-caf097574953', genesis_creation_cosmology__young_earth_literal, forecloses).
narrative_ontology:cs_reading_relation('04d04cb2-3fa2-4451-96ff-caf097574953', genesis_creation_cosmology__literary_framework, influences).
narrative_ontology:cs_axiom('04d04cb2-3fa2-4451-96ff-caf097574953', foundational, scriptural_truth_is_soteriological_not_cosmological).
narrative_ontology:cs_axiom_status(scriptural_truth_is_soteriological_not_cosmological, holdable).
narrative_ontology:cs_axiom_grounding('04d04cb2-3fa2-4451-96ff-caf097574953', scriptural_truth_is_soteriological_not_cosmological, theological).
narrative_ontology:cs_axiom('04d04cb2-3fa2-4451-96ff-caf097574953', foundational, divine_creation_is_mediated_through_secondary_causes).
narrative_ontology:cs_axiom_status(divine_creation_is_mediated_through_secondary_causes, holdable).
narrative_ontology:cs_axiom_grounding('04d04cb2-3fa2-4451-96ff-caf097574953', divine_creation_is_mediated_through_secondary_causes, theological).
narrative_ontology:cs_reference_frame('04d04cb2-3fa2-4451-96ff-caf097574953', classical_patristic_nonliteralism).
narrative_ontology:cs_drift_state('04d04cb2-3fa2-4451-96ff-caf097574953', contemporary_post_genomic_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('04d04cb2-3fa2-4451-96ff-caf097574953', '').
narrative_ontology:cs_kernel_id(genesis_creation_cosmology__theistic_evolution, genesis_creation_cosmology).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(genesis_creation_cosmology__theistic_evolution, professional_theologians).
narrative_ontology:constraint_beneficiary(genesis_creation_cosmology__theistic_evolution, mainline_clergy).
narrative_ontology:constraint_beneficiary(genesis_creation_cosmology__theistic_evolution, secular_science_establishment).
narrative_ontology:constraint_beneficiary(genesis_creation_cosmology__theistic_evolution, denominational_magisterium).
narrative_ontology:constraint_victim(genesis_creation_cosmology__theistic_evolution, young_earth_literalists).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(genesis_creation_cosmology__theistic_evolution, lay_congregants).
narrative_ontology:constraint_victim(genesis_creation_cosmology__theistic_evolution, lay_congregants).
narrative_ontology:constraint_vindicates(genesis_creation_cosmology__theistic_evolution, limited_inerrancy_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Staff the seminaries, divinity faculties, journals, and doctoral programs that train and certify the people who interpret Genesis in public. They decide which readings are publishable, which are teachable, and which candidates are fit for academic posts. The settlement that keeps the text theological and non-cosmological is the working premise of their field, and their standing rests on administering it competently; a colleague who reads Genesis as literal cosmogony is not so much refuted as ruled out of the hiring pool. They can move between institutions, but not out of the settlement that defines their competence.
narrative_ontology:constraint_stakeholder(genesis_creation_cosmology__theistic_evolution, professional_theologians, agenda_setter,
    organized, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(genesis_creation_cosmology__theistic_evolution, professional_theologians, beneficiary).

% Teaching offices, bishops' conferences, synods, and doctrinal commissions issue the statements that define what members may hold about creation and evolution, and license the seminaries whose faculty teach the reading. They keep it inside confessional bounds: evolutionary accounts are permitted while the claims that God creates, that the human soul is directly created, and that Adam and Eve are not mere literary figures are reserved. They hold the discretion to narrow or widen the reading, and they would absorb the cost of any schism that followed a change.
narrative_ontology:constraint_stakeholder(genesis_creation_cosmology__theistic_evolution, denominational_magisterium, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(genesis_creation_cosmology__theistic_evolution, denominational_magisterium, beneficiary).

% Preach from Genesis weekly to congregations that include schoolteachers, physicians, and engineers. The non-literal reading lets them affirm the authority of the text in the same breath as the authority of the science their parishioners live by. They depend on the seminaries for credentials and on the denominations for placement, which makes adherence to the reading a condition of their livelihood as well as of their conviction; leaving would mean leaving both.
narrative_ontology:constraint_stakeholder(genesis_creation_cosmology__theistic_evolution, mainline_clergy, beneficiary,
    moderate, biographical, constrained, national).

% Universities, funding agencies, and science-education policy bodies. They do not administer the reading, but they collect its principal external benefit: a large body of religious adherents who do not contest evolutionary biology in public curricula or in the appointments of their own members. Where the reading holds, disputes over creationism in classrooms are contained; where it does not, they are not. They can and mostly do ignore the whole question, which is what their mobility consists in.
narrative_ontology:constraint_stakeholder(genesis_creation_cosmology__theistic_evolution, secular_science_establishment, beneficiary,
    institutional, generational, mobile, global).

% Hold that Genesis reports six consecutive twenty-four-hour days and a creation some six to ten thousand years ago, and have built their own seminaries, museums, publishing houses, and school systems around that reading. Inside the institutions governed by the settlement they are rarely hired, rarely published in the standard journals, and rarely certified; their reading is treated as an amateur's mistake rather than a rival scholarly position. They can exit into their own institutional world, at the price of losing standing in the mainstream academy and denominations - while remaining institutionally dominant in large parts of the evangelical and Global South church.
narrative_ontology:constraint_stakeholder(genesis_creation_cosmology__theistic_evolution, young_earth_literalists, payer,
    organized, biographical, constrained, global).

% Read Genesis for themselves, in devotional settings and small groups, and are told in effect that their plain reading is incompetent and that the competent reading requires professional training. They receive a faith that does not have to be surrendered when their children study biology; they pay in interpretive dependency and in the unresolved residue of the question - the text remains authoritative, but what it says about the world is settled elsewhere, by people they will never meet.
narrative_ontology:constraint_stakeholder(genesis_creation_cosmology__theistic_evolution, lay_congregants, beneficiary,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(genesis_creation_cosmology__theistic_evolution, lay_congregants, payer).

% Bishops, pastors, and seminary heads in Africa, Asia, and Latin America, where Christian populations are growing fastest and where literal and inerrantist readings are far more common than in the Euro-American academy. They would contest the settlement as a provincial accommodation dressed as ecumenical theology, but the journals, conferences, and teaching offices that fix the reading's terms are staffed largely without them. They are not refuted; they are simply not in the room.
narrative_ontology:constraint_stakeholder(genesis_creation_cosmology__theistic_evolution, majority_world_church_leaders, excluded,
    organized, generational, constrained, global).

% Study the reading as one position among several in a contested interpretive field, neither administering it nor bearing its costs. They can see the whole structure: the institutional interests on each side, the Ancient Near Eastern comparative evidence that bears on all three readings, and the way the boundary between text and nature has been redrawn repeatedly since the eighteenth century.
narrative_ontology:constraint_stakeholder(genesis_creation_cosmology__theistic_evolution, comparative_religion_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(genesis_creation_cosmology__theistic_evolution, professional_theologians).
narrative_ontology:fixing_cost_class(genesis_creation_cosmology__theistic_evolution, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Lets a community bound to an authoritative ancient text accept the findings of historical geology and evolutionary biology without abandoning the text, by assigning the text a theological referent rather than a cosmological one - a genuine cognitive and institutional problem solved once rather than per believer.
% TRANSFER_FUNCTION: Moves interpretive authority from lay and literal readers to credentialed theologians and teaching offices, and moves legitimacy between the churches and the scientific institutions in both directions: the churches gain scientific respectability, the sciences gain a religious constituency that does not contest them.
% ABSENT_VOICES: Majority-world church leaders, who would object that the settlement is a Euro-American academic accommodation, are outside the conversation that sets its terms; the Ancient Near Eastern authors of the text are a referent rather than a participant; and young-earth literalists are present in the churches but excluded from the credentialed institutions. Their absence is what makes the settlement look like consensus inside the guild.
% DISAPPEARANCE_RATIONALE: Denominational teaching offices, seminaries, science-religion dialogue institutions, and the standing credibility settlement between the churches and the natural sciences all rest on it. If it vanished overnight, the churches would be forced immediately into a choice between literalism and the abandonment of scriptural authority, and the science-education disputes that are currently contained would reopen - a rapid institutional rearrangement, not a quiet one.
% FOUNDING_PROBLEM: How a community bound to an authoritative creation text can accept the findings of historical geology and evolutionary biology without relinquishing the text's authority over its life.
% FOUNDING_PROBLEM_CORROBORATION: The beneficiaries attest the problem is live and ongoing. It is also attested from outside the beneficiary set on both sides: young-earth literalists attest it remains live (they say it is answered by rejecting evolutionary cosmology) and secular critics attest it remains live (they say it is answered by rejecting scriptural authority). Both outsiders agree the tension is real while denying that the settlement resolves it; only the beneficiaries attest that it does.
narrative_ontology:disappearance_verdict(genesis_creation_cosmology__theistic_evolution, world_rearranges).
narrative_ontology:founding_problem_status(genesis_creation_cosmology__theistic_evolution, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(genesis_creation_cosmology__theistic_evolution, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(genesis_creation_cosmology__theistic_evolution, 'none', 1).
narrative_ontology:epsilon_provenance(genesis_creation_cosmology__theistic_evolution, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(genesis_creation_cosmology__theistic_evolution_tests).
:- end_tests(genesis_creation_cosmology__theistic_evolution_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42) rather than high because what moves is interpretive authority, not material surplus: lay reading is displaced by trained mediation and literalist candidates lose posts, accreditation and publication. Suppression is 0.38 - real but credential-based rather than coercive; nobody is jailed, but careers are gated. Accessibility collapse is low (0.35) precisely because the literal reading stays fully available - you can always read the text as it plainly reads - which is why the settlement needs continuous institutional maintenance rather than a one-time closure. Resistance is high (0.55) because literalism is marginal only in the academy, not in the churches. Theater is 0.30 and rising: much science-religion activity restates the settlement rather than testing it. The series share one time grid so every tracked metric is authored at every examined point; the suppression curve rises with the professionalization of the seminaries and then flattens as the institutions' cultural authority plateaus.
 *
 * PERSPECTIVAL GAP:
 *   From the administrator's seat the settlement is coordination: a hard-won peace that lets religious communities and scientific institutions coexist by clarifying what the text was always about. From the literalist seat the same structure is exclusion: a reading that dominated the churches for a century is now inadmissible in the institutions that certify their interpreters, and its holders are described as uneducated rather than answered. From the lay seat it is both: a faith made survivable at the price of being told that understanding it requires experts. The engine computes these divergences from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   professional_theologians and denominational_magisterium administer the reading and collect its authority, so they sit near the beneficiary end. mainline_clergy collect a survivable ministry with constrained exit. secular_science_establishment benefits without administering and has mobile exit - it can leave the whole question alone. young_earth_literalists are the declared target: they bear the credentialing and standing costs, and their exit is constrained (an exit into their own institutions exists, at the price of losing mainstream standing). lay_congregants are the weakest seat, receiving benefits and costs in nearly equal measure. majority_world_church_leaders are excluded rather than targeted: not refuted, absent.
 *
 * MANDATROPHY ANALYSIS:
 *   The risk in this domain is mislabeling in both directions: a settlement that still coordinates real needs could be read as pure extraction (the standard secular critique), or an authority transfer could be read as pure coordination (the standard self-description). The structural data support neither extreme. The reading solves a real problem for millions who hold the text and the science together, and it also transfers interpretive authority away from readers and excludes a rival reading by credential rather than argument. Tangled rope names exactly that combination. The R5 interview records the founding problem's status as contested: the beneficiaries attest it is live, while both literalists and secular critics attest it is manufactured - and each attestation comes from a seat that stands to gain from its verdict.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its siblings located - in the referent assigned to the text, or in who is authorized to adjudicate it?',
    'Compare the three readings'' handling of the same verses: if they diverge on what the text refers to, the disagreement is referential; if they agree on the referent but differ on who may decide, it is institutional.',
    'If institutional rather than referential, the constraint''s extraction is concentrated in the authority transfer rather than in the hermeneutics, and the measured extractiveness understates it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel disagreement for this reading (theistic_evolution of genesis_creation_cosmology).').

omega_variable(
    hermeneutical_discipline,
    'Is the non-literal reading disciplined by the text''s own genre markers and Ancient Near Eastern comparative evidence, or is it an accommodation to extra-textual scientific pressure?',
    'Independent genre analysis conducted without reference to the modern scientific question: if the literary indicators alone yield a non-cosmological reading, the hermeneutic is disciplined; if the reading tracks the current state of science, it is accommodation.',
    'If accommodation, the reading''s theological authority is borrowed from science and would shift again if cosmology shifts; if disciplined, it is stable against scientific change.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(hermeneutical_discipline, conceptual, 'Whether the reading is exegetically disciplined or science-accommodating.').

omega_variable(
    domain_boundary_stability,
    'Does the theological domain reserved to the text stay fixed, or does it contract as natural explanation expands?',
    'Track the historical sequence of claims moved from theological to natural explanation - heliocentrism, deep time, evolution, human origins, consciousness - and test whether the sequence is monotone.',
    'If the domain is a shrinking residual rather than a partition, the reading''s coordination function is transitional and the constraint is closer to a scaffold with an unstated sunset than to a stable settlement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(domain_boundary_stability, empirical, 'Whether the theological/scientific partition is stable or a shrinking residual.').

omega_variable(
    literalist_cost_character,
    'Is the cost borne by young-earth literalists extraction by the reading''s administrators, or the ordinary cost of losing a contested argument in a competitive field?',
    'Compare access outcomes - hiring, accreditation, publication - for literalist and non-literalist candidates matched on credentials: systematic differential access indicates extraction; equal access with unequal citation indicates ordinary scholarly disagreement.',
    'If extraction, the structure is snare-like at the literalist seat even where it coordinates for others; if ordinary disagreement, the asymmetric finding weakens and the constraint trends toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(literalist_cost_character, empirical, 'Whether literalist exclusion is extraction or argument-loss.').

omega_variable(
    gain_recipient_ambiguity,
    'Do the settlement''s gains accrue to the academic guild that produces the exegesis or to the teaching offices that authorize it?',
    'Trace who can unilaterally change the reading: if the magisterium can narrow it against the guild''s protest, the receipt sits with the offices; if it cannot, with the guild.',
    'Changes the named gain_flow seat; if the offices capture it, the structure is more concentrated and more institutional than the professional_theologians attribution implies.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_recipient_ambiguity, empirical, 'Which seat captures the settlement''s interpretive gains.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(genesis_creation_cosmology__theistic_evolution, 0, 150).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gene_tr_t0, genesis_creation_cosmology__theistic_evolution, theater_ratio, 0, 0.12).
narrative_ontology:measurement_basis(gene_tr_t0, projected).
narrative_ontology:measurement(gene_tr_t25, genesis_creation_cosmology__theistic_evolution, theater_ratio, 25, 0.15).
narrative_ontology:measurement_basis(gene_tr_t25, projected).
narrative_ontology:measurement(gene_tr_t50, genesis_creation_cosmology__theistic_evolution, theater_ratio, 50, 0.18).
narrative_ontology:measurement_basis(gene_tr_t50, projected).
narrative_ontology:measurement(gene_tr_t75, genesis_creation_cosmology__theistic_evolution, theater_ratio, 75, 0.22).
narrative_ontology:measurement_basis(gene_tr_t75, projected).
narrative_ontology:measurement(gene_tr_t100, genesis_creation_cosmology__theistic_evolution, theater_ratio, 100, 0.26).
narrative_ontology:measurement_basis(gene_tr_t100, projected).
narrative_ontology:measurement(gene_tr_t125, genesis_creation_cosmology__theistic_evolution, theater_ratio, 125, 0.28).
narrative_ontology:measurement_basis(gene_tr_t125, observed).
narrative_ontology:measurement(gene_tr_t150, genesis_creation_cosmology__theistic_evolution, theater_ratio, 150, 0.3).
narrative_ontology:measurement_basis(gene_tr_t150, observed).

% Extraction over time
narrative_ontology:measurement(gene_be_t0, genesis_creation_cosmology__theistic_evolution, base_extractiveness, 0, 0.3).
narrative_ontology:measurement_basis(gene_be_t0, projected).
narrative_ontology:measurement(gene_be_t25, genesis_creation_cosmology__theistic_evolution, base_extractiveness, 25, 0.32).
narrative_ontology:measurement_basis(gene_be_t25, projected).
narrative_ontology:measurement(gene_be_t50, genesis_creation_cosmology__theistic_evolution, base_extractiveness, 50, 0.35).
narrative_ontology:measurement_basis(gene_be_t50, projected).
narrative_ontology:measurement(gene_be_t75, genesis_creation_cosmology__theistic_evolution, base_extractiveness, 75, 0.37).
narrative_ontology:measurement_basis(gene_be_t75, projected).
narrative_ontology:measurement(gene_be_t100, genesis_creation_cosmology__theistic_evolution, base_extractiveness, 100, 0.39).
narrative_ontology:measurement_basis(gene_be_t100, projected).
narrative_ontology:measurement(gene_be_t125, genesis_creation_cosmology__theistic_evolution, base_extractiveness, 125, 0.41).
narrative_ontology:measurement_basis(gene_be_t125, observed).
narrative_ontology:measurement(gene_be_t150, genesis_creation_cosmology__theistic_evolution, base_extractiveness, 150, 0.42).
narrative_ontology:measurement_basis(gene_be_t150, observed).

% Suppression requirement over time
narrative_ontology:measurement(gene_su_t0, genesis_creation_cosmology__theistic_evolution, suppression_requirement, 0, 0.2).
narrative_ontology:measurement_basis(gene_su_t0, projected).
narrative_ontology:measurement(gene_su_t25, genesis_creation_cosmology__theistic_evolution, suppression_requirement, 25, 0.28).
narrative_ontology:measurement_basis(gene_su_t25, projected).
narrative_ontology:measurement(gene_su_t50, genesis_creation_cosmology__theistic_evolution, suppression_requirement, 50, 0.36).
narrative_ontology:measurement_basis(gene_su_t50, projected).
narrative_ontology:measurement(gene_su_t75, genesis_creation_cosmology__theistic_evolution, suppression_requirement, 75, 0.4).
narrative_ontology:measurement_basis(gene_su_t75, projected).
narrative_ontology:measurement(gene_su_t100, genesis_creation_cosmology__theistic_evolution, suppression_requirement, 100, 0.4).
narrative_ontology:measurement_basis(gene_su_t100, projected).
narrative_ontology:measurement(gene_su_t125, genesis_creation_cosmology__theistic_evolution, suppression_requirement, 125, 0.39).
narrative_ontology:measurement_basis(gene_su_t125, observed).
narrative_ontology:measurement(gene_su_t150, genesis_creation_cosmology__theistic_evolution, suppression_requirement, 150, 0.38).
narrative_ontology:measurement_basis(gene_su_t150, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(genesis_creation_cosmology__theistic_evolution, identity_coordination).
narrative_ontology:affects_constraint(genesis_creation_cosmology__theistic_evolution, genesis_creation_cosmology__young_earth_literal).
narrative_ontology:affects_constraint(genesis_creation_cosmology__theistic_evolution, genesis_creation_cosmology__literary_framework).

% DUAL FORMULATION NOTE:
% The three readings of genesis_creation_cosmology are separate constraints with separate epsilons: young_earth_literal assigns the creation language a recent cosmological referent; literary_framework assigns it a rhetorical function within an Ancient Near Eastern schema and makes no cosmological claim; this reading assigns it a theological referent - creaturely dependence and order - compatible with any cosmogonic mechanism, evolutionary ones included. They are linked because each reading's credibility is routinely cited against the others in the same institutional disputes.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
