% ============================================================================
% CONSTRAINT STORY: sovereign_legitimacy__monarchical_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-27
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sovereign_legitimacy__monarchical_reading, []).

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
 *   constraint_id: sovereign_legitimacy__monarchical_reading
 *   human_readable: Hereditary Sacral Sovereignty (Monarchical Reading of Sovereign Legitimacy)
 *   domain: political/constitutional/legitimacy
 *
 * SUMMARY:
 *   This story is the monarchical reading of the sovereign_legitimacy kernel:
 *   legitimate authority descends from the sovereign through inherited right,
 *   warranted by divine sanction, tradition, and bloodline continuity. The
 *   standing arrangement under contest is sacral hereditary rule as it
 *   operated in the early modern dynastic state, and the Îµ referent is that
 *   arrangement, not the reading's endorsed alternative (a well-ordered
 *   Christian monarchy would, by this reading's own lights, be near-zero
 *   extraction; the reading is being authored against the arrangement as it
 *   actually ran). The metrics describe what the arrangement actually did
 *   across the interval 1620-1788: escalating fiscal demands, seigneurial
 *   dues, conscription, and a suppression apparatus that peaked with the
 *   revocation of toleration in 1685, eased after the war exhaustion of the
 *   1700s-1710s, and tightened again against Jansenists, freethinkers, and
 *   the Enlightenment press before the rupture. Claim and metrics are
 *   independent: the reading is CLAIMED tangled_rope (a genuine
 *   succession-and-adjudication coordination carrying asymmetric transfer)
 *   and the authored metrics describe heavily enforced, increasingly
 *   performative operation. If the engine computes something more snare-like
 *   from the late-interval profile, that divergence is the data, not an error
 *   to be smoothed away. The reading is deliberately Îµ-invariant: it does
 *   not average over its siblings.
 *
 * KEY AGENTS:
 *   - crowned_sovereign: agenda-setter at the apex (institutional/identity_locked) - administers the legitimacy claim and the army, courts, and fisc that enforce it
 *   - hereditary_ruling_class: dynastic beneficiary (institutional/arbitrage) - the bloodline pool from which sovereigns, regents, and commanders come
 *   - landed_aristocracy: regional beneficiary (organized/mobile) - collects seigneurial dues and tax exemptions in exchange for service and loyalty
 *   - ecclesiastical_legitimators: sacral agenda-setter with a beneficiary's receipts (institutional/constrained) - anoints the sovereign, yet is itself appointed and taxed by him
 *   - taxpaying_commoners: principal payer (powerless/constrained) - carries the taille, tithe, dues, and conscription without consent
 *   - excluded_dissenters: payer by exclusion (powerless/trapped) - prosecuted for holding beliefs the unity claim cannot tolerate
 *   - rival_legitimacy_claimants: excluded contender (powerful/constrained) - pretenders, noble factions, and assemblies asserting another route to authority
 *   - political_theorists_observers: analytical seat (analytical/analytical) - reads the arrangement from outside without rents or dues
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sovereign_legitimacy__monarchical_reading, 0.74).
domain_priors:suppression_score(sovereign_legitimacy__monarchical_reading, 0.78).
domain_priors:theater_ratio(sovereign_legitimacy__monarchical_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sovereign_legitimacy__monarchical_reading, extractiveness, 0.74).
narrative_ontology:constraint_metric(sovereign_legitimacy__monarchical_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(sovereign_legitimacy__monarchical_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sovereign_legitimacy__monarchical_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(sovereign_legitimacy__monarchical_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sovereign_legitimacy__monarchical_reading, tangled_rope).
narrative_ontology:human_readable(sovereign_legitimacy__monarchical_reading, "Hereditary Sacral Sovereignty (Monarchical Reading of Sovereign Legitimacy)").
narrative_ontology:topic_domain(sovereign_legitimacy__monarchical_reading, "political/constitutional/legitimacy").

domain_priors:requires_active_enforcement(sovereign_legitimacy__monarchical_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sovereign_legitimacy__monarchical_reading, '41d9a1b9-7483-4a97-97d9-de0e86673214').
narrative_ontology:cs_kernel_codification('41d9a1b9-7483-4a97-97d9-de0e86673214', formalized).
narrative_ontology:cs_authority_grounding('41d9a1b9-7483-4a97-97d9-de0e86673214', lineage).
narrative_ontology:cs_interpretation_layer_present('41d9a1b9-7483-4a97-97d9-de0e86673214').
narrative_ontology:cs_reading_relation('41d9a1b9-7483-4a97-97d9-de0e86673214', sovereign_legitimacy__republican_reading, forecloses).
narrative_ontology:cs_reading_relation('41d9a1b9-7483-4a97-97d9-de0e86673214', sovereign_legitimacy__constitutional_hybrid_reading, influences).
narrative_ontology:cs_axiom('41d9a1b9-7483-4a97-97d9-de0e86673214', foundational, hereditary_descent_grounds_sovereign_authority).
narrative_ontology:cs_axiom_status(hereditary_descent_grounds_sovereign_authority, holdable).
narrative_ontology:cs_axiom_grounding('41d9a1b9-7483-4a97-97d9-de0e86673214', hereditary_descent_grounds_sovereign_authority, conventional).
narrative_ontology:cs_axiom('41d9a1b9-7483-4a97-97d9-de0e86673214', foundational, divine_sanction_founds_royal_legitimacy).
narrative_ontology:cs_axiom_status(divine_sanction_founds_royal_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('41d9a1b9-7483-4a97-97d9-de0e86673214', divine_sanction_founds_royal_legitimacy, theological).
narrative_ontology:cs_axiom('41d9a1b9-7483-4a97-97d9-de0e86673214', secondary, sovereign_legibus_solutus).
narrative_ontology:cs_axiom_status(sovereign_legibus_solutus, overridden).
narrative_ontology:cs_axiom_grounding('41d9a1b9-7483-4a97-97d9-de0e86673214', sovereign_legibus_solutus, conventional).
narrative_ontology:cs_reference_frame('41d9a1b9-7483-4a97-97d9-de0e86673214', sacral_hereditary_sovereignty).
narrative_ontology:cs_drift_state('41d9a1b9-7483-4a97-97d9-de0e86673214', contemporary_constitutional_order, gap(repudiation_pressure, severe, true)).
narrative_ontology:cs_created_at('41d9a1b9-7483-4a97-97d9-de0e86673214', '').
narrative_ontology:cs_kernel_id(sovereign_legitimacy__monarchical_reading, sovereign_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sovereign_legitimacy__monarchical_reading, hereditary_ruling_class).
narrative_ontology:constraint_beneficiary(sovereign_legitimacy__monarchical_reading, landed_aristocracy).
narrative_ontology:constraint_victim(sovereign_legitimacy__monarchical_reading, taxpaying_commoners).
narrative_ontology:constraint_victim(sovereign_legitimacy__monarchical_reading, excluded_dissenters).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(sovereign_legitimacy__monarchical_reading, ecclesiastical_legitimators).
narrative_ontology:constraint_vindicates(sovereign_legitimacy__monarchical_reading, hereditary_succession_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Occupies the throne by birth and is anointed as the source from which all offices descend. Appoints ministers, commands the army, convenes the courts, and grants privileges while the fisc renders accounts to the royal household. Cannot lay the crown down without ceasing to be who he is; wars, marriages, and heirs are matters of state rather than personal choice.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__monarchical_reading, crowned_sovereign, agenda_setter,
    institutional, generational, identity_locked, national).

% Holds hereditary claim to the throne and to the highest offices, commands, and appanages. Marries across courts to accumulate claims, so its horizon is continental: a prince may inherit in one realm and lose in another. Receives revenues, command, and precedence by birth, and supplies regents and generals when the sovereign is a minor or incapacitated.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__monarchical_reading, hereditary_ruling_class, beneficiary,
    institutional, generational, arbitrage, continental).

% Holds seigneurial rights over land and people: dues, mills, manor courts, hunting rights, and exemption from the principal direct taxes. Serves the crown as officers, diplomats, and commanders in exchange for privilege, and can move between estates and the court. Its standing depends on the sovereign's recognition of inherited status, so it both supports and bargains with the throne.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__monarchical_reading, landed_aristocracy, beneficiary,
    organized, generational, mobile, regional).

% Performs the anointing and coronation that turn a claimant into a sovereign, and preaches the duty of obedience. Holds tithes, lands, and endowments and controls schooling and poor relief. Is at once a recipient of royal favor and a subordinate: the crown appoints bishops, claims the revenues of vacant sees, and confines church jurisdiction. Its doctrinal authority can also be turned against a king, which makes the relationship tense.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__monarchical_reading, ecclesiastical_legitimators, agenda_setter,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(sovereign_legitimacy__monarchical_reading, ecclesiastical_legitimators, beneficiary).

% Cultivate or trade and pay the taille, the salt tax, the tithe, seigneurial dues, and labor services; their sons are pressed into militia service. Have no standing to consent to the obligations they carry, though they petition, litigate, and sometimes revolt. Flight is limited by land, debt, and residence law: movement is possible, exit from the obligation is not.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__monarchical_reading, taxpaying_commoners, payer,
    powerless, biographical, constrained, regional).

% Hold religious or political beliefs outside the established order: Protestant congregations, Jansenists, freethinkers, seditious pamphleteers. Face censorship, prosecution, confiscation, imprisonment, or forced conversion, and can recant, hide, flee, or be executed. Their exclusion is not incidental: the authority's unity claim requires a single public cult, so their existence is treated as disorder.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__monarchical_reading, excluded_dissenters, payer,
    powerless, biographical, trapped, local).

% Assert a right to the same authority by another route: a rival prince or pretender, a noble faction, a sovereign court claiming to check the king, or an assembly claiming the nation's voice. Have resources and platforms that ordinary subjects lack, but the sovereign controls the army and the courts. Their claim is both the most dangerous challenge and the very thing the succession rules are designed to prevent.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__monarchical_reading, rival_legitimacy_claimants, excluded,
    powerful, biographical, constrained, national).

% Analyze the arrangement from outside the seat structure: historians of political thought, constitutional theorists, anthropologists of kingship. Take no rents and bear no dues; access to archives, court records, and comparative cases lets them assess how the legitimacy claim operates across regimes. Their classification has no authority over the arrangement itself.
narrative_ontology:constraint_stakeholder(sovereign_legitimacy__monarchical_reading, political_theorists_observers, observer,
    analytical, generational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(sovereign_legitimacy__monarchical_reading, crowned_sovereign).
narrative_ontology:fixing_cost_class(sovereign_legitimacy__monarchical_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Produces a single, publicly recognized answer to 'who holds authority' when a ruler dies, so that courts, tax collectors, and armies converge on one successor instead of fragmenting; it also supplies one adjudication hierarchy and one ritual calendar across a large territory with no standing bureaucracy or mass communication.
% TRANSFER_FUNCTION: Moves surplus upward: taxes, seigneurial dues, labor services, conscription, and judicial fees from cultivators and towns to the crown and the privileged orders. Moves legitimacy downward: sacral anointing and dynastic bloodline authorize office-holders in return for homage and service.
% ABSENT_VOICES: Those with the strongest objection are structurally least present: peasants and serfs bearing dues and conscription, women excluded from succession by Salic law, religious minorities outside the established confession, and colonial subjects under the same sovereignty but never represented. They appear in the record mainly as revolt, petition, or legal defendants, not as participants in the legitimacy question.
% DISAPPEARANCE_RATIONALE: If hereditary sacral legitimacy vanished overnight, succession law, court offices, noble privilege, ecclesiastical establishment, and the fiscal apparatus built to fund them would all have to be re-founded on another principle. Historically the removal was violent and took decades (revolution, regicide, empire, restoration). Adjudication, defense, and ritual integration would be re-instantiated by successor institutions; the allocation of authority by bloodline would not.
% FOUNDING_PROBLEM: How to make authority transferable without a war each generation, in a society without standing bureaucracies, professional armies, or mass communication: a ruler dies, and thousands of local power-holders must know whom to obey.
% FOUNDING_PROBLEM_CORROBORATION: External witnesses: constitutional historians and political anthropologists document that hereditary succession reduces succession wars, by contrast with elective monarchies such as the Holy Roman Empire and the Polish-Lithuanian Commonwealth. Contradicting witnesses: republican theorists and constitutional jurists testify that the problem is now solved by constitutionally specified transfer of power, making the hereditary solution obsolete. The crown's chancery and court historians attest that the problem is still live, but that is the interested seat, not corroboration.
narrative_ontology:disappearance_verdict(sovereign_legitimacy__monarchical_reading, world_rearranges).
narrative_ontology:founding_problem_status(sovereign_legitimacy__monarchical_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sovereign_legitimacy__monarchical_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sovereign_legitimacy__monarchical_reading, 'none', 1).
narrative_ontology:epsilon_provenance(sovereign_legitimacy__monarchical_reading, 0.74, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sovereign_legitimacy__monarchical_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(sovereign_legitimacy__monarchical_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(sovereign_legitimacy__monarchical_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.74 at interval end) is substantial because the transfers are not payment for a service rendered at the margin: the taille, salt tax, dues, and militia levies are obligations attached to birth and land, collected by an apparatus that also exempts the classes closest to it. Suppression (0.78) is higher still because persistence depended on actively removing rival legitimacy claims: censorship, heresy prosecution, sedition law, and control of schooling and pulpits - a rival legitimacy claim is a direct threat to a structure whose whole substance is the claim. Theater (0.52 by interval end, rising from 0.30) reflects the growing share of court ceremonial, precedence ritual, and theatrical display relative to the actual work of adjudication and defense; the rise is authored honestly as a symptom, not used as a test. Accessibility collapse (0.62) is moderate-high: within the realm the roads, the church, and the army made alternatives hard to conceive, but city-state republics, elective monarchies, and natural-law contract theory were live and increasingly available. Resistance (0.55) is real: peasant revolts, the Fronde, Jansenist defiance, parlementary remonstrance, and the republican press. The measurement grid is a single shared one for all three metrics so that no metric's value is silently substituted across time points; the 1705 dip in suppression reflects post-war exhaustion and a slackening of prosecutions, not a change in the underlying claim.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently by design. From the crowned_sovereign's position the arrangement is a burden of office: the sovereign is bound by duties, heirs, marriages, and war, and is identity_locked to a role he cannot renounce - directionality near the beneficiary end, but with a trapped flavor that a purely rent-collecting model misses. From the landed_aristocracy's position the arrangement is a bargain: privilege and revenue in exchange for service, with real exit (movement between estates and courts) - the most nearly symmetric seat. From taxpaying_commoners and excluded_dissenters the same structure is a one-way transfer enforced by coercion, with constrained or trapped exit - the full-target end. The ecclesiastical seat is genuinely split: it receives tithes and endowments, yet it is subordinate to a sovereign who appoints its bishops and claims its revenues, so it sits nearer the middle than a pure beneficiary. This asymmetry, not a dispute about facts, is what makes the same rule look like order from above and like domination from below.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations name the seats that collect without running the arrangement: hereditary_ruling_class and landed_aristocracy. Victim declarations name the seats that bear its costs: taxpaying_commoners (fiscal and labor obligations) and excluded_dissenters (coercion over belief). Exit options modulate the derivation: commoners are constrained (movement without exit from obligation), dissenters trapped (belief cannot be abandoned without identity loss), aristocrats mobile, the dynastic house at arbitrage (alliances across courts), and the sovereign identity_locked - which is why the sovereign's derived position is not simply 'full beneficiary' despite being the apex. A directionality override was considered for ecclesiastical_legitimators, since the atom-level override dial applies uniformly to every institutional seat and would therefore also mis-set the crowned_sovereign and the dynastic house; because the derivation cannot separate seats sharing one power atom, no override was authored and the church's dual position is carried by its secondary_role and situation instead.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the problem the arrangement was built to solve - transfer of authority without a war each generation - is still the problem it is solving, or whether the hereditary principle now persists as a ceremony around a function that constitutions, standing bureaucracies, and professional armies perform. This story does not settle it: founding_problem_status is contested, and the disappearance verdict is world_rearranges, which means the mismatch consumer should NOT read this as capture/zombie. The honest reading is that the arrangement still carries a real coordination function (a recognized succession answer) while its sacral-justification component has atrophied into ritual - the theater series rising toward 0.52 is the temporal trace of that atrophy. The classification as tangled_rope rather than snare rests on the presence of a genuine coordination function that the payers also rely on (adjudication, defense, and succession stability), not on the absence of asymmetric transfer. Should later evidence show the coordination function is separable from the hereditary allocation, the piton/theater path - not this claim - would become the right descriptor.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_decomposition,
    'This constraint is one reading of the sovereign_legitimacy kernel - what would a sibling reading change structurally, and where exactly is the disagreement located?',
    'Compare this story against the republican_reading and constitutional_hybrid_reading stories of the same kernel: the seats, beneficiary/victim declarations, and cs_structure axioms. The disagreement should appear at the grounding premise (inheritance vs consent), not at the existence of authority.',
    'If a sibling reading changes the beneficiary set (republican: the citizen body as beneficiary, hereditary incumbents as payers), the directionality of every seat flips while the referent stays fixed. If the difference is only in justification rhetoric, the readings are observationally equivalent and the kernel decomposition is doing no work.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_decomposition, conceptual, 'What the sibling readings would change, and where the real disagreement sits.').

omega_variable(
    divine_sanction_epistemic_status,
    'Is ''authority is divinely sanctioned'' an empirical claim that could be falsified, a theological commitment not responsive to evidence, or a ritual-constitutive fact (the anointing makes the sovereign by being performed)?',
    'Analysis of how the claim behaves under challenge: does evidence of misrule or of papal/clerical opposition to a king revise the claim, or is it reinterpreted (the king is presumed Christian, the evil counselor is blamed)? Comparative study of sacral kingship where the ritual is repeated after regime change.',
    'If constitutive, the claim is not suppressing a rival truth but maintaining a boundary of a shared form of life, which softens the suppression reading; if empirical, the same suppression of rivals is straightforward coercion of conscience.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(divine_sanction_epistemic_status, conceptual, 'Whether divine sanction is falsifiable, non-cognitive, or ritual-constitutive.').

omega_variable(
    lineage_naturalness_ambiguity,
    'Is hereditary authority a natural feature of human lineages and their competence differences, or a constructed narrative that identified agents gain from treating as inevitable?',
    'Comparative record of elective and non-hereditary authority systems (Holy Roman Empire, Polish-Lithuanian Commonwealth, Venetian republic, papal election) and evidence of the costs each bore; plus the historical record of how often the sacral claim was asserted precisely when the incumbent''s competence was weakest (minor kings, regents, favorites).',
    'If constructed, the natural-law framing is a false summit and the constraint is a sustained claim by identifiable beneficiaries; if natural, a share of the extraction is the unavoidable cost of any stable transfer of authority. The declared beneficiaries make this a real question rather than a settled one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(lineage_naturalness_ambiguity, empirical, 'Natural fact of lineage versus legitimating construction.').

omega_variable(
    suppression_structural_vs_internalized,
    'Is the measured suppression structural (sedition law, heresy prosecution, confession requirements) or internalized (subjects believe the king is ordained and that obedience is a duty, so no coercion is needed)?',
    'Post-removal trajectory: observe deference after the coercive apparatus is dismantled. Loyalist insurrections (the VendÃ©e, royalist risings of the 1790s) after the monarchy was abolished indicate suppression carried inside the subjects; rapid normalization after the removal indicates structural suppression only.',
    'If substantially internalized, effective suppression is higher than the scalar suggests, because it travels with the subjects after exit and is not relieved by legal reform - which changes the expected effect of toleration edicts on the constraint''s persistence.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_vs_internalized, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    succession_coordination_separability,
    'Is the coordination function (a recognized answer to who rules) separable from the hereditary allocation that carries it - could an elective or constitutional mechanism deliver the same coordination at lower cost?',
    'Compare succession stability in hereditary versus elective monarchies and in constitutional republics: wars of succession in the former, contested elections in the latter, and the frequency of peaceful transfer in modern constitutional systems.',
    'If separable, the hereditary element is asymmetric transfer riding on a real coordination need, strengthening the snare-flavored reading of the late-interval profile; if inseparable in pre-modern conditions, a larger share of the measured extraction is the price of the coordination itself and the tangled_rope claim is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(succession_coordination_separability, conceptual, 'Whether succession coordination requires hereditary allocation.').

omega_variable(
    epsilon_reading_indexedness,
    'How much lower is this reading''s Îµ than a republican reading''s Îµ of the same referent, and is the difference a principled reading difference or an evasion?',
    'Compare the authored Îµ and its rationale across the kernel''s readings: this reading counts material extraction (taxes, dues, labor, conscription) and treats sacral ordering as coordination; a republican reading would additionally count the absence of consent as itself extractive.',
    'If the gap is principled, both values are honest reading-indexed measurements of one referent. If the gap is an evasion - sacral ordering hiding real costs - the republican value is closer to the structural truth and this reading''s Îµ is understated by construction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(epsilon_reading_indexedness, conceptual, 'Reading-indexed Îµ: what this reading counts as cost versus coordination.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sovereign_legitimacy__monarchical_reading, 1620, 1788).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sove_tr_t1620, sovereign_legitimacy__monarchical_reading, theater_ratio, 1620, 0.3).
narrative_ontology:measurement(sove_tr_t1645, sovereign_legitimacy__monarchical_reading, theater_ratio, 1645, 0.33).
narrative_ontology:measurement(sove_tr_t1665, sovereign_legitimacy__monarchical_reading, theater_ratio, 1665, 0.36).
narrative_ontology:measurement(sove_tr_t1685, sovereign_legitimacy__monarchical_reading, theater_ratio, 1685, 0.4).
narrative_ontology:measurement(sove_tr_t1705, sovereign_legitimacy__monarchical_reading, theater_ratio, 1705, 0.43).
narrative_ontology:measurement(sove_tr_t1730, sovereign_legitimacy__monarchical_reading, theater_ratio, 1730, 0.44).
narrative_ontology:measurement(sove_tr_t1755, sovereign_legitimacy__monarchical_reading, theater_ratio, 1755, 0.47).
narrative_ontology:measurement(sove_tr_t1788, sovereign_legitimacy__monarchical_reading, theater_ratio, 1788, 0.52).

% Extraction over time
narrative_ontology:measurement(sove_be_t1620, sovereign_legitimacy__monarchical_reading, base_extractiveness, 1620, 0.56).
narrative_ontology:measurement(sove_be_t1645, sovereign_legitimacy__monarchical_reading, base_extractiveness, 1645, 0.6).
narrative_ontology:measurement(sove_be_t1665, sovereign_legitimacy__monarchical_reading, base_extractiveness, 1665, 0.63).
narrative_ontology:measurement(sove_be_t1685, sovereign_legitimacy__monarchical_reading, base_extractiveness, 1685, 0.67).
narrative_ontology:measurement(sove_be_t1705, sovereign_legitimacy__monarchical_reading, base_extractiveness, 1705, 0.64).
narrative_ontology:measurement(sove_be_t1730, sovereign_legitimacy__monarchical_reading, base_extractiveness, 1730, 0.67).
narrative_ontology:measurement(sove_be_t1755, sovereign_legitimacy__monarchical_reading, base_extractiveness, 1755, 0.7).
narrative_ontology:measurement(sove_be_t1788, sovereign_legitimacy__monarchical_reading, base_extractiveness, 1788, 0.74).

% Suppression requirement over time
narrative_ontology:measurement(sove_su_t1620, sovereign_legitimacy__monarchical_reading, suppression_requirement, 1620, 0.55).
narrative_ontology:measurement(sove_su_t1645, sovereign_legitimacy__monarchical_reading, suppression_requirement, 1645, 0.62).
narrative_ontology:measurement(sove_su_t1665, sovereign_legitimacy__monarchical_reading, suppression_requirement, 1665, 0.7).
narrative_ontology:measurement(sove_su_t1685, sovereign_legitimacy__monarchical_reading, suppression_requirement, 1685, 0.76).
narrative_ontology:measurement(sove_su_t1705, sovereign_legitimacy__monarchical_reading, suppression_requirement, 1705, 0.68).
narrative_ontology:measurement(sove_su_t1730, sovereign_legitimacy__monarchical_reading, suppression_requirement, 1730, 0.7).
narrative_ontology:measurement(sove_su_t1755, sovereign_legitimacy__monarchical_reading, suppression_requirement, 1755, 0.73).
narrative_ontology:measurement(sove_su_t1788, sovereign_legitimacy__monarchical_reading, suppression_requirement, 1788, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sovereign_legitimacy__monarchical_reading, identity_coordination).
narrative_ontology:affects_constraint(sovereign_legitimacy__monarchical_reading, sovereign_legitimacy__republican_reading).
narrative_ontology:affects_constraint(sovereign_legitimacy__monarchical_reading, sovereign_legitimacy__constitutional_hybrid_reading).

% DUAL FORMULATION NOTE:
% The sovereign_legitimacy kernel decomposes into three structurally distinct constraints by the Îµ-invariance principle: monarchical_reading (authority descends by inherited right), republican_reading (authority ascends by delegated consent), constitutional_hybrid_reading (authority is dual-sourced, mediated by constitutional law). They share the kernel - the commitment that authority must be legitimate - but differ in Îµ, beneficiary/victim structure, and directionality. This reading influences the hybrid downstream: absolutist fiscal crisis and succession contests are the pressure that made dual-sourced codification live.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
